#' Start the FLacc app
#'
#' Opens the FLacc Shiny app. It starts on **Start here**, which describes FLacc and the steps. The steps in the
#' left panel go from reading data (SS-DL csv files or an example) through the model set-up (life history,
#' settings, fleet table, parameter table) to results, diagnostics and comparisons of runs. The app calls FLacc
#' functions, and each run can be downloaded with an R script that repeats it.
#'
#' @param ... passed to [shiny::runApp()], e.g. `launch.browser = TRUE` or `port = 3838`.
#' @return called for its side effect (runs the app).
#' @export
#' @examples
#' if (interactive()) run_app()
run_app <- function(...) {
  check_graphics()
  dir <- system.file("app", package = "FLaccApp")
  if (!nzchar(dir)) stop("App folder not found: reinstall FLaccApp", call. = FALSE)
  shiny::runApp(dir, ...)
}

# Shiny draws plots with ragg when it is installed; if ragg is installed but does not load, use the base png device.
check_graphics <- function() {
  ragg <- "ragg"
  if (nzchar(system.file(package = ragg)) && !requireNamespace(ragg, quietly = TRUE)) {
    options(shiny.useragg = FALSE)
    message("FLaccApp: the 'ragg' package is installed but does not load, so plots use the base png device. ",
            "To repair it: install.packages(\"ragg\")")
  }
  invisible(TRUE)
}
