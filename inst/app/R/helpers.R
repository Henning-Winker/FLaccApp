# Shared helpers and reactives used by several steps.

`%||%` <- function(a, b) if (is.null(a)) b else a

app_file <- function(...) {
  f <- file.path(...)
  if (file.exists(f)) return(f)
  system.file("app", ..., package = "FLaccApp")
}

# Built-in examples: SS-DL files in templates/<name>/ with the h, sigR and tmax to read them with
examples <- list(
  emperor = list(label = "Emperor: catch, indices and lengths", dir = "emperor",
                 h = 0.647, sigR = 0.466, tmax = 23, sel = c(traps = "dsnormal", gillnet = "normal", linefish = "logistic", survey = "logistic"),
                 ess = c(traps = 30, gillnet = 30, linefish = 50, survey = 50)),
  emperor_cl = list(label = "Emperor: catch and fleet lengths only", dir = "emperor_cl",
                 h = 0.647, sigR = 0.466, tmax = 23, sel = c(traps = "dsnormal", gillnet = "normal", linefish = "logistic"),
                 ess = c(traps = 30, gillnet = 30, linefish = 50))
)

read_example <- function(name) {
  ex <- examples[[name]]; d <- app_file("templates", ex$dir)
  f <- function(x) { p <- file.path(d, x); if (file.exists(p)) p else NULL }
  FLacc::read_ssdl(catch = f("Catches.csv"), lengths = f("Lengths.csv"), ages = f("Ages.csv"), index = f("Index.csv"),
                   lh = f("Life history file.csv"), h = ex$h, sigR = ex$sigR, tmax = ex$tmax, sel_fun = ex$sel, ess = ex$ess)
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
    st <- list(ngtg = as.integer(input$ngtg %||% 1), rec_devs = input$rec_devs %||% "penalised",
               obs_model = input$obs_model %||% "mn")
    if (isTRUE(input$est_h)) { st$est_h <- TRUE; st$h.prior <- c(rv$conv$data$biol$h %||% 0.7, input$h_sd %||% 0.1) }
    if (isTRUE(input$est_sigR)) st$est_sigR <- TRUE
    st
  })

  # the data and settings as fitted: cut to the first year, spin-up if the series starts fished
  r$prep <- reactive({
    d <- r$dat(); req(d)
    st <- r$settings(); y1 <- input$first_year %||% min(d$years)
    if (!is.null(y1) && is.finite(y1) && y1 > min(d$years)) {
      cut <- FLacc::flacc_cut_years(d, first = y1, settings = st); d <- cut$data; st <- cut$settings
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
  r$snap <- reactive(list(src = rv$src, settings = r$settings(), first = input$first_year, spinup = input$spinup,
                          fleets = rv$fleets, pars = rv$pars[rv$pars$set %in% TRUE, c("name", "value", "est", "lower", "upper")]))

  r$fit <- reactive({ if (rv$cur > 0 && rv$cur <= length(rv$runs)) rv$runs[[rv$cur]]$fit else NULL })
  r
}

# R script that repeats a run (with the files saved next to it in the download)
run_script <- function(run) {
  src <- run$src
  read <- if (identical(src$type, "example"))
    c("# the example data, as SS-DL files (included in the download; FLaccApp::flaccapp_templates() writes them too)",
      sprintf("x <- read_ssdl(catch = \"Catches.csv\", lengths = \"Lengths.csv\", index = %s, lh = \"Life history file.csv\",",
              if (file.exists(file.path(app_file("templates", examples[[src$name]]$dir), "Index.csv"))) "\"Index.csv\"" else "NULL"),
      sprintf("               h = %s, sigR = %s, tmax = %s, sel_fun = %s, ess = %s)", src$h, src$sigR, src$tmax,
              paste(deparse(src$sel), collapse = ""), paste(deparse(src$ess), collapse = "")))
  else c("# the SS-DL files used in the app (put them next to this script)",
         sprintf("x <- read_ssdl(catch = %s, lengths = %s, ages = %s, index = %s, lh = %s,",
                 q(src$files$catch), q(src$files$lengths), q(src$files$ages), q(src$files$index), q(src$files$lh)),
         sprintf("               h = %s, sigR = %s, tmax = %s, sel_fun = %s)", src$h, src$sigR, src$tmax %||% "NULL",
                 paste(deparse(src$sel), collapse = "")))
  c("# FLacc run made with FLaccApp: repeats the run in R",
    sprintf("# run: %s, %s", run$name, format(run$time, "%Y-%m-%d %H:%M")),
    "library(FLacc)", "", read, "dat <- x$data", "",
    "# model-wide settings", paste0("st <- ", paste(deparse(run$settings_ui), collapse = "\n")),
    if (!is.null(run$first) && run$first > min(run$data_years))
      c(sprintf("cut <- flacc_cut_years(dat, first = %s, settings = st)", run$first), "dat <- cut$data; st <- cut$settings"),
    if (isTRUE(run$spinup)) "st$spinup <- TRUE",
    "", "# fleet and parameter tables as edited in the app (saved next to this script)",
    "fl <- readRDS(\"fleets.rds\")", "pp <- readRDS(\"parameters.rds\")",
    "fit <- fit_flacc(dat, st, fleets = fl, pars = pp)",
    "flacc_pars(fit)", "plot_trj_flacc(fit)")
}
q <- function(x) if (is.null(x) || !nzchar(x)) "NULL" else sprintf("\"%s\"", x)
