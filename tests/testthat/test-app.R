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

test_that("filter_min_weight() keeps concepts at or above the minimum", {
  concepts <- data.frame(concept_id = 1:5, pop_weight = c(0, 0.5, 1, 5, NA))

  expect_equal(filter_min_weight(concepts, "1")$concept_id, c(3L, 4L))
  expect_equal(filter_min_weight(concepts, 1)$concept_id, c(3L, 4L))
  expect_equal(filter_min_weight(concepts, "5")$concept_id, 4L)
})

test_that("filter_min_weight() keeps every row when the filter is off", {
  concepts <- data.frame(concept_id = 1:3, pop_weight = c(0, 1, NA))

  expect_identical(filter_min_weight(concepts, "0"), concepts)
  expect_identical(filter_min_weight(concepts, 0), concepts)
  expect_identical(filter_min_weight(concepts, NULL), concepts)
})

test_that("filter_min_weight() stops when the data has no pop_weight column", {
  expect_error(filter_min_weight(data.frame(concept_id = 1:3), "1"), "pop_weight")
})

test_that("the Min weight setting filters the dashboard rows, with and without a top button", {
  skip_on_cran()

  # Known answer: the demo gets 1,000,000 persons per dataset, so a concept's
  # weight is its larger n_patients_total / 10,000. Of the 17 demo conditions,
  # 10 reach 1% and two reach 5%: 437530 (5.7459%) and 319034 (10.581%).
  result_file <- tempfile(fileext = ".rds")
  result <- run_in_fresh_session(c(
    "library(syrona)",
    "base <- tempfile(); dir.create(base)",
    "file.copy(system.file('extdata', 'demo', package = 'syrona'), base, recursive = TRUE)",
    "demo <- file.path(base, 'demo')",
    "options(syrona.data_dir = demo)",
    "for (d in c('demo_population', 'demo_selected')) write.csv(",
    "  data.frame(sex = 'F', birth_year = 1970L, patient_count = 1000000L),",
    "  file.path(demo, 'data', 'sources', d, 'demographics.csv'), row.names = FALSE)",
    "compare_all('demo_population', 'demo_selected')",
    "kept <- list()",
    "shiny::testServer(system.file('shiny', package = 'syrona'), {",
    "  shown <- function() sort(unique(filtered_meta_ag()$concept_id))",
    "  session$setInputs(comparison_select = 'demo_population_vs_demo_selected',",
    "                    f_sex = c('F', 'M'), min_weight = '0')",
    "  kept$off <<- shown()",
    "  session$setInputs(min_weight = '1')",
    "  kept$one <<- shown()",
    "  session$setInputs(min_weight = '5')",
    "  kept$five <<- shown()",
    "  session$setInputs(rank_over = 1)",
    "  kept$five_top <<- shown()",
    "  session$setInputs(min_weight = '0')",
    "  kept$off_top <<- shown()",
    "})",
    paste0("saveRDS(kept, ", deparse1(result_file), ")")
  ), result_file)

  ran <- length(result) > 0
  expect_true(ran, label = attr(result, "output"))
  if (!ran) return(invisible(NULL))

  expect_length(result$off, 17)
  expect_length(result$one, 10)
  expect_equal(result$five, c(319034L, 437530L))
  expect_equal(result$five_top, c(319034L, 437530L))
  expect_length(result$off_top, 17)
})

test_that("format_concept_code() names the concept's own vocabulary", {
  expect_equal(format_concept_code("60899001", "SNOMED"), "SNOMED 60899001")
  expect_equal(format_concept_code("1991302", "RxNorm"), "RxNorm 1991302")
  expect_equal(
    format_concept_code("OMOP1131483", "RxNorm Extension"),
    "RxNorm Extension OMOP1131483"
  )
})

test_that("format_concept_code() shows the code alone when the vocabulary is unknown", {
  expect_equal(format_concept_code("60899001", NA_character_), "60899001")
  expect_equal(format_concept_code("60899001", ""), "60899001")
  expect_equal(format_concept_code("60899001", NULL), "60899001")
})

# The code line of the Detail title in the real dashboard server, on the demo
# data after `prepare` has changed the source files.
demo_detail_titles <- function(prepare) {
  result_file <- tempfile(fileext = ".rds")
  run_in_fresh_session(c(
    "library(syrona)",
    "base <- tempfile(); dir.create(base)",
    "file.copy(system.file('extdata', 'demo', package = 'syrona'), base, recursive = TRUE)",
    "demo <- file.path(base, 'demo')",
    "options(syrona.data_dir = demo)",
    "sources <- file.path(demo, 'data', 'sources', c('demo_population', 'demo_selected'))",
    prepare,
    "compare_all('demo_population', 'demo_selected')",
    "titles <- list()",
    "shiny::testServer(system.file('shiny', package = 'syrona'), {",
    "  title_of <- function(concept_id) {",
    "    session$setInputs(concept_search = as.character(concept_id))",
    "    html <- as.character(output$detail_panel$html)",
    "    sub('.*>', '', regmatches(html, regexpr('concept-card-code[^>]*>[^<]*', html)))",
    "  }",
    "  session$setInputs(comparison_select = 'demo_population_vs_demo_selected',",
    "                    f_sex = c('F', 'M'), min_weight = '0')",
    "  titles$condition <<- title_of(319034)",
    "  session$setInputs(domain_drug = 1)",
    "  titles$rxnorm <<- title_of(1307046)",
    "  titles$extension <<- title_of(1332418)",
    "})",
    paste0("saveRDS(titles, ", deparse1(result_file), ")")
  ), result_file)
}

test_that("the Detail title shows each concept's vocabulary", {
  skip_on_cran()

  # Known answers from the demo files. One drug is relabelled as an RxNorm
  # Extension concept, the vocabulary the demo does not contain.
  titles <- demo_detail_titles(c(
    "for (s in sources) {",
    "  path <- file.path(s, 'drug_info.csv')",
    "  info <- read.csv(path, colClasses = c(concept_code = 'character'))",
    "  info$vocabulary_id[info$concept_id == 1332418] <- 'RxNorm Extension'",
    "  info$concept_code[info$concept_id == 1332418] <- 'OMOP1131483'",
    "  write.csv(info, path, row.names = FALSE)",
    "}"
  ))

  ran <- length(titles) > 0
  expect_true(ran, label = attr(titles, "output"))
  if (!ran) return(invisible(NULL))

  expect_equal(titles$condition, "SNOMED 60899001")
  expect_equal(titles$rxnorm, "RxNorm 6918")
  expect_equal(titles$extension, "RxNorm Extension OMOP1131483")
})

test_that("the Detail title shows the code alone for a dataset without vocabulary_id", {
  skip_on_cran()

  titles <- demo_detail_titles(c(
    "for (s in sources) for (d in c('condition', 'procedure', 'drug')) {",
    "  path <- file.path(s, paste0(d, '_info.csv'))",
    "  info <- read.csv(path, colClasses = c(concept_code = 'character'))",
    "  info$vocabulary_id <- NULL",
    "  write.csv(info, path, row.names = FALSE)",
    "}"
  ))

  ran <- length(titles) > 0
  expect_true(ran, label = attr(titles, "output"))
  if (!ran) return(invisible(NULL))

  expect_equal(titles$condition, "60899001")
  expect_equal(titles$rxnorm, "6918")
  expect_equal(titles$extension, "17767")
})
