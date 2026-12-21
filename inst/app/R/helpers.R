# Shared helpers and reactives used by several steps.

`%||%` <- function(a, b) if (is.null(a)) b else a

app_file <- function(...) {
  f <- file.path(...)
  if (file.exists(f)) return(f)
  system.file("app", ..., package = "FLaccApp")
}

stat_box <- function(label, value, sub = NULL) {
  div(class = "statbox", div(class = "lab", label), div(class = "val", value),
      if (!is.null(sub)) div(class = "note", sub))
}

# a plot that shows a readable message instead of an error
safe_plot <- function(expr) {
  p <- tryCatch(expr, error = function(e) e)
  if (inherits(p, "error"))
    return(ggplot() + annotate("text", 0, 0, label = paste("Not available:", conditionMessage(p)), size = 4.5) + theme_void())
  p
}

fmt <- function(x, d = 3) if (is.null(x) || !length(x) || !is.finite(x[1])) "–" else format(signif(x, d))

make_reactives <- function(input, rv) {
  r <- list()
  r$dat <- reactive(rv$conv$data)

  # model-wide settings from the controls of step 2
  r$settings <- reactive({
    st <- c(rv$ex_settings %||% list(),
            list(ngtg = as.integer(input$ngtg %||% 1), rec_devs = input$rec_devs %||% "penalised",
                 obs_model = input$obs_model %||% "mn", F_method = input$F_method %||% "parameter"))
    if (isTRUE(input$est_growth) && !is.null(rv$conv$data$alk %||% rv$source$inputs$alk) && !isFALSE(input$use_alk))
      st$est_growth <- c("linf", "k")
    if (isTRUE(input$est_h)) { st$est_h <- TRUE; st$h.prior <- c(rv$conv$data$biol$h %||% 0.7, input$h_sd %||% 0.1) }
    if (isTRUE(input$est_sigR)) st$est_sigR <- TRUE
    st
  })

  # the data and settings as fitted: cut to the first year, spin-up if the series starts fished
  r$prep <- reactive({
    d <- r$dat(); req(d)
    st <- r$settings(); y1 <- input$first_year %||% min(d$years); y2 <- input$last_year %||% max(d$years)
    if (!is.finite(y1)) y1 <- min(d$years); if (!is.finite(y2)) y2 <- max(d$years)
    if (y1 > min(d$years) || y2 < max(d$years)) {
      cut <- FLacc::flacc_cut_years(d, first = y1, last = y2, settings = st); d <- cut$data; st <- cut$settings
    }
    if (isTRUE(input$spinup)) st$spinup <- TRUE
    list(data = d, settings = st)
  })

  r$ready <- reactive({
    miss <- character(0)
    if (is.null(rv$conv)) miss <- c(miss, "read the data (step 1)")
    list(ok = !length(miss), missing = miss)
  })

  # what makes a run: compared with the last run to say whether it is out of date
  r$snap <- reactive(list(src = rv$src, data = rv$conv$code, settings = r$settings(),
                          first = input$first_year, last = input$last_year, spinup = input$spinup,
                          fleets = rv$fleets, pars = rv$pars[rv$pars$set %in% TRUE, c("name", "value", "est", "lower", "upper")]))

  r$fit <- reactive({ if (rv$cur > 0 && rv$cur <= length(rv$runs)) rv$runs[[rv$cur]]$fit else NULL })
  r
}

# R script that repeats a run: the data as read (with the data options), settings, years, fleet and parameter tables
run_script <- function(run) {
  c("# FLacc run made with FLaccApp: repeats the run in R",
    sprintf("# run: %s, %s", run$name, format(run$time, "%Y-%m-%d %H:%M")),
    "library(FLacc)", "", run$code, "",
    "# model-wide settings", paste0("st <- ", paste(deparse(run$settings_ui), collapse = "\n")),
    if ((!is.null(run$first) && run$first > min(run$data_years)) || (!is.null(run$last) && run$last < max(run$data_years)))
      c(sprintf("cut <- flacc_cut_years(dat, first = %s, last = %s, settings = st)", run$first %||% min(run$data_years),
                run$last %||% max(run$data_years)), "dat <- cut$data; st <- cut$settings"),
    if (isTRUE(run$spinup)) "st$spinup <- TRUE",
    "", "# fleet and parameter tables as edited in the app (saved next to this script)",
    "fl <- readRDS(\"fleets.rds\")", "pp <- readRDS(\"parameters.rds\")",
    "fit <- fit_flacc(dat, st, fleets = fl, pars = pp)",
    "flacc_pars(fit)", "plot(fit)")
}
