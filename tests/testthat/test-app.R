# Every package the dashboard code uses must be in Imports, so installing
# syrona installs it. The app files are read as R code, not as text: every
# library() / require() / requireNamespace() argument and every pkg:: prefix.

packages_used <- function(e) {
  if (!is.call(e)) return(character(0))
  fn <- e[[1]]
  if (identical(fn, as.name("::")) || identical(fn, as.name(":::"))) {
    return(as.character(e[[2]]))
  }
  own <- if (is.name(fn) && as.character(fn) %in% c("library", "require", "requireNamespace")) {
    as.character(e[[2]])
  }
  c(own, unlist(lapply(as.list(e), packages_used)))
}

test_that("every package the dashboard uses is in Imports", {
  app_files <- list.files(system.file("shiny", package = "syrona"), pattern = "\\.R$", full.names = TRUE)
  used <- unique(unlist(lapply(app_files, function(f) unlist(lapply(parse(f), packages_used)))))
  used <- setdiff(used, "syrona")
  expect_gt(length(used), 0)

  desc <- read.dcf(system.file("DESCRIPTION", package = "syrona"), fields = "Imports")
  imports <- trimws(sub("\\s*\\(.*", "", strsplit(desc[1, "Imports"], ",")[[1]]))

  expect_equal(setdiff(used, imports), character(0))
})

# run_app() without starting Shiny: the stand-in for shiny::runApp() records
# the data folder the dashboard would read.
data_dir_seen_by_app <- function(...) {
  seen <- NULL
  local_mocked_bindings(
    runApp = function(...) {
      seen <<- getOption("syrona.data_dir")
      invisible(NULL)
    },
    .package = "shiny"
  )
  run_app(..., launch.browser = FALSE)
  seen
}

new_app_dir <- function() {
  path <- tempfile("app_data_")
  dir.create(path)
  normalizePath(path)
}

test_that("run_app() uses the folder set with options(syrona.data_dir)", {
  from_option <- new_app_dir()
  old <- options(syrona.data_dir = from_option)
  on.exit(options(old), add = TRUE)

  expect_equal(data_dir_seen_by_app(), from_option)
})

test_that("run_app(data_dir = ) takes priority over the option", {
  from_option <- new_app_dir()
  from_argument <- new_app_dir()
  old <- options(syrona.data_dir = from_option)
  on.exit(options(old), add = TRUE)

  expect_equal(data_dir_seen_by_app(data_dir = from_argument), from_argument)
})

test_that("run_app() uses the working directory when no folder is set", {
  work_dir <- new_app_dir()
  old <- options(syrona.data_dir = NULL)
  on.exit(options(old), add = TRUE)
  old_wd <- setwd(work_dir)
  on.exit(setwd(old_wd), add = TRUE, after = FALSE)

  expect_equal(data_dir_seen_by_app(), work_dir)
})

test_that("run_app() restores the user's data folder when it exits", {
  from_option <- new_app_dir()
  old <- options(syrona.data_dir = from_option)
  on.exit(options(old), add = TRUE)

  data_dir_seen_by_app(data_dir = new_app_dir())

  expect_equal(getOption("syrona.data_dir"), from_option)
})

test_that("run_app() leaves the user's global environment as it was", {
  user_object <- "syrona_test_user_object"
  app_object <- "syrona_test_app_object"
  assign(user_object, "mine", envir = globalenv())
  on.exit(
    rm(list = intersect(c(user_object, app_object), ls(globalenv())), envir = globalenv()),
    add = TRUE
  )

  # Stand-in for Shiny sourcing global.R into the global environment
  local_mocked_bindings(
    runApp = function(...) {
      assign(user_object, "changed by the app", envir = globalenv())
      assign(app_object, 1, envir = globalenv())
      invisible(NULL)
    },
    .package = "shiny"
  )
  run_app(data_dir = new_app_dir(), launch.browser = FALSE)

  expect_false(exists(app_object, envir = globalenv(), inherits = FALSE))
  expect_equal(get(user_object, envir = globalenv()), "mine")
})

test_that("run_app() also cleans the global environment when the app fails", {
  app_object <- "syrona_test_app_object"
  on.exit(rm(list = intersect(app_object, ls(globalenv())), envir = globalenv()), add = TRUE)

  local_mocked_bindings(
    runApp = function(...) {
      assign(app_object, 1, envir = globalenv())
      stop("app failed", call. = FALSE)
    },
    .package = "shiny"
  )

  expect_error(run_app(data_dir = new_app_dir(), launch.browser = FALSE), "app failed")
  expect_false(exists(app_object, envir = globalenv(), inherits = FALSE))
})

# A library holding the code under test. R CMD check has already installed it.
# In a source tree, only the package code is installed into a temporary library.
test_library <- new.env(parent = emptyenv())

library_with_syrona <- function() {
  if (!is.null(test_library$paths)) return(test_library$paths)

  root <- test_path("..", "..")
  if (!file.exists(file.path(root, "DESCRIPTION"))) return(.libPaths())

  source_copy <- tempfile("syrona_src_")
  dir.create(file.path(source_copy, "syrona"), recursive = TRUE)
  package_dir <- file.path(source_copy, "syrona")
  file.copy(file.path(root, c("DESCRIPTION", "NAMESPACE")), package_dir)
  file.copy(file.path(root, c("R", "inst")), package_dir, recursive = TRUE)

  library_dir <- tempfile("syrona_lib_")
  dir.create(library_dir)
  log <- system2(
    file.path(R.home("bin"), "R"),
    c("CMD", "INSTALL", "--no-docs", "--no-test-load",
      paste0("--library=", shQuote(library_dir)), shQuote(package_dir)),
    stdout = TRUE, stderr = TRUE
  )
  if (!is.null(attr(log, "status"))) {
    stop("Test install failed:\n", paste(log, collapse = "\n"), call. = FALSE)
  }
  test_library$paths <- c(library_dir, .libPaths())
  test_library$paths
}

# Runs R code in a clean session that sees the code under test. The code saves
# its answer to `result_file`. Returns that answer, or an empty list with the
# last lines of output as the "output" attribute when the session failed.
run_in_fresh_session <- function(code, result_file) {
  script <- tempfile(fileext = ".R")
  writeLines(c(paste0(".libPaths(", deparse1(library_with_syrona()), ")"), code), script)

  # system2() warns on a non-zero exit. The status is checked below instead.
  output <- suppressWarnings(system2(
    file.path(R.home("bin"), "Rscript"),
    c("--vanilla", shQuote(script)),
    stdout = TRUE, stderr = TRUE
  ))
  if (!is.null(attr(output, "status")) || !file.exists(result_file)) {
    return(structure(list(), output = paste(utils::tail(output, 3), collapse = " ")))
  }
  readRDS(result_file)
}

test_that("the dashboard starts when syrona is loaded but not attached", {
  skip_on_cran()

  data_dir <- new_app_dir()
  dir.create(file.path(data_dir, "data", "sources", "A"), recursive = TRUE)
  dir.create(file.path(data_dir, "data", "sources", "B"))
  dir.create(file.path(data_dir, "data", "comparisons", "A_vs_B"), recursive = TRUE)

  result_file <- tempfile(fileext = ".rds")
  result <- run_in_fresh_session(c(
    paste0("options(syrona.data_dir = ", deparse1(data_dir), ")"),
    "loadNamespace('syrona')",
    "setwd(system.file('shiny', package = 'syrona'))",
    "source('global.R')",
    "helpers <- c('load_dataset', 'load_comparison', 'build_heatmap',",
    "             'build_forest_overview', 'format_fold')",
    "saveRDS(list(",
    "  attached = 'package:syrona' %in% search(),",
    "  data_dir = DATA_DIR,",
    "  comparisons = available_comparisons,",
    "  missing_helpers = helpers[!vapply(helpers, exists, logical(1), mode = 'function')],",
    "  theme_loaded = exists('COLOR_DS_REF')",
    paste0("), ", deparse1(result_file), ")")
  ), result_file)

  started <- length(result) > 0
  expect_true(started, label = attr(result, "output"))
  if (!started) return(invisible(NULL))

  expect_false(result$attached)
  expect_equal(result$data_dir, data_dir)
  expect_equal(result$comparisons, "A_vs_B")
  expect_equal(unname(result$missing_helpers), character(0))
  expect_true(result$theme_loaded)
})
