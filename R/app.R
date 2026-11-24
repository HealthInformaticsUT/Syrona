# ── Syrona Dashboard Launcher ─────────────────────────────────────────────────

#' Run the Syrona dashboard
#'
#' Launches the Shiny dashboard for exploring prevalence comparisons.
#' The app reads \code{data/sources/} and \code{data/comparisons/} under
#' \code{data_dir}: the same folder you set with
#' \code{options(syrona.data_dir = )} when extracting and comparing.
#'
#' The dashboard runs global.R in the global environment, as every Shiny app
#' folder does. When the dashboard closes, the global environment is put back
#' as it was before \code{run_app()}.
#'
#' @param data_dir Path to the directory containing \code{data/sources/} and
#'   \code{data/comparisons/}. Defaults to \code{getOption("syrona.data_dir")},
#'   the folder used by \code{\link{extract_all}} and \code{\link{compare_all}},
#'   and to the current working directory when that option is not set.
#' @param port Port to run the app on (default: auto-select).
#' @param launch.browser Whether to open a browser window (default: TRUE).
#' @param ... Additional arguments passed to \code{\link[shiny]{runApp}}.
#' @return No return value, called for its side effect of launching the Shiny
#'   dashboard.
#' @examples
#' # Copy the bundled demo, generate the comparison, then launch the dashboard.
#' if (interactive()) {
#'   base <- tempdir()
#'   file.copy(system.file("extdata", "demo", package = "syrona"), base, recursive = TRUE)
#'   dir <- file.path(base, "demo")
#'   old <- options(syrona.data_dir = dir)
#'   compare_all("demo_population", "demo_selected")
#'   run_app(data_dir = dir)
#'   options(old)
#' }
#' @export
run_app <- function(data_dir = getOption("syrona.data_dir", getwd()), port = NULL,
                    launch.browser = TRUE, ...) {
  app_dir <- system.file("shiny", package = "syrona")
  if (app_dir == "") {
    stop("Dashboard not found. Is the syrona package installed correctly?",
         call. = FALSE)
  }

  # Store the user's data directory so global.R can find the data,
  # restoring the user's previous setting when run_app() exits.
  old_opts <- options(syrona.data_dir = normalizePath(data_dir, mustWork = TRUE))
  on.exit(options(old_opts), add = TRUE)

  # Shiny sources global.R into the global environment. Keep the user's
  # objects and put them back on exit, also when the app stops with an error.
  user_objects <- mget(.global_object_names(), envir = globalenv())
  on.exit(.restore_global_env(user_objects), add = TRUE)

  args <- list(appDir = app_dir, launch.browser = launch.browser, ...)
  if (!is.null(port)) args$port <- port

  do.call(shiny::runApp, args)
}

# Names in the global environment, except the random seed, which the session
# keeps as it is when the app ends.
.global_object_names <- function() {
  setdiff(ls(globalenv(), all.names = TRUE), ".Random.seed")
}

# Removes the objects added while the app ran and restores the user's objects
# to the values they had before run_app().
.restore_global_env <- function(user_objects) {
  added <- setdiff(.global_object_names(), names(user_objects))
  rm(list = added, envir = globalenv())
  list2env(user_objects, envir = globalenv())
  invisible(NULL)
}
