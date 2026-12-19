# Download: the run shown as a zip (fit, tables, time series, an R script that repeats it).

export_ui <- function() {
  fluidRow(box(width = 12, title = "Download the run shown", status = "primary",
    uiOutput("exp_none"),
    tags$ul(
      tags$li(tags$code("fit.rds"), ": the FLacc fit (readRDS(); all FLacc functions take it)."),
      tags$li(tags$code("timeseries.csv"), ": SSB, F, recruitment, catch and ratios by year, with 95% intervals."),
      tags$li(tags$code("parameters.csv"), ": the parameter table with estimates and standard errors."),
      tags$li(tags$code("fleets.rds"), ", ", tags$code("parameters.rds"), ": the fleet and parameter tables as used."),
      tags$li(tags$code("run.R"), ": an R script that repeats the run from the data files (included for the examples).")),
    downloadButton("dl_run", "Download (zip)")))
}

export_server <- function(input, output, session, rv, r) {
  output$exp_none <- renderUI(if (is.null(r$fit())) div(class = "infobox", "Run the model first."))
  output$dl_run <- downloadHandler(
    filename = function() paste0("FLacc_", gsub("[^A-Za-z0-9_-]+", "_", rv$runs[[rv$cur]]$name), ".zip"),
    content = function(file) {
      run <- rv$runs[[rv$cur]]; f <- run$fit
      d <- file.path(tempfile("flacc_run_")); dir.create(d)
      saveRDS(f, file.path(d, "fit.rds"))
      utils::write.csv(FLacc::flacc_ts(f), file.path(d, "timeseries.csv"), row.names = FALSE)
      pt <- as.data.frame(unclass(FLacc::flacc_pars(f)))
      pt$prior <- vapply(pt$prior, function(p) if (is.null(p)) "" else paste0(p$type, "(", p$mu, ", ", p$sd, ")"), "")
      utils::write.csv(pt[, intersect(c("name", "block", "gear", "n", "value", "est", "lower", "upper", "se", "grad", "at_bound", "set", "prior"), names(pt))],
                       file.path(d, "parameters.csv"), row.names = FALSE)
      saveRDS(run$fleets, file.path(d, "fleets.rds")); saveRDS(run$pars, file.path(d, "parameters.rds"))
      writeLines(run_script(run), file.path(d, "run.R"))
      if (identical(run$src$type, "example")) file.copy(list.files(app_file("templates", examples[[run$src$name]]$dir), full.names = TRUE), d)
      old <- setwd(d); on.exit(setwd(old), add = TRUE)
      zip::zip(file, list.files(".", recursive = TRUE))
    })
}
