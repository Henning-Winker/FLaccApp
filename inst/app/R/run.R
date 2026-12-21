# Run the model (FLacc::fit_flacc), keep runs, choose the run shown, status line, start over.

max_runs <- 8

run_server <- function(input, output, session, rv, r) {
  run_names <- reactive(vapply(rv$runs, function(x) x$name, character(1)))

  output$checklist <- renderUI({
    item <- function(ok, text) tags$div(style = "font-size:13px; margin:3px 0;",
      tags$span(style = paste0("color:", if (ok) "#6fdca8" else "#f5a623", "; font-weight:700; margin-right:8px;"), if (ok) "✓" else "✗"), text)
    tagList(item(!is.null(rv$conv), "Data read *"),
            item(TRUE, "Model choices (defaults set)"))
  })

  output$run_help <- renderText({
    rd <- r$ready()
    if (!rd$ok) return(paste0("To run: ", paste(rd$missing, collapse = ", "), "."))
    if (!length(rv$runs)) return("Model not run yet.")
    if (!identical(r$snap(), rv$runs[[length(rv$runs)]]$snap)) return("Out of date: the data or choices changed since the last run.")
    "Model up to date."
  })
  output$saved_line <- renderText(paste0("Saved runs: ", length(rv$runs), " of ", max_runs, "."))

  observeEvent(input$run, {
    rd <- r$ready()
    if (!rd$ok) { showNotification(paste("To run:", paste(rd$missing, collapse = ", ")), type = "warning"); return() }
    p <- tryCatch(r$prep(), error = function(e) e)
    if (inherits(p, "error")) { showNotification(conditionMessage(p), type = "error", duration = 12); return() }
    key <- list(p$settings, rv$fleets, input$first_year, input$last_year, input$spinup, rv$conv$code)
    pars <- if (!is.null(rv$pars) && identical(rv$pars_key, key)) rv$pars else NULL
    if (!is.null(rv$pars) && is.null(pars))
      showNotification("The parameter table is out of date and is not used: show it again in step 2.", type = "warning", duration = 10)
    t0 <- Sys.time()
    fit <- withProgress(message = "Fitting FLacc", detail = "seconds to a few minutes", value = 0.3,
      tryCatch(suppressWarnings(FLacc::fit_flacc(p$data, p$settings, fleets = rv$fleets, pars = pars)), error = function(e) e))
    if (inherits(fit, "error")) { showNotification(paste("The fit failed:", conditionMessage(fit)), type = "error", duration = 15); return() }
    nm <- trimws(input$run_name %||% "")
    if (!nzchar(nm) || nm %in% run_names()) nm <- paste("Run", length(rv$runs) + 1)
    run <- list(name = nm, fit = fit, settings_ui = r$settings(), first = input$first_year, last = input$last_year, spinup = isTRUE(input$spinup),
                data_years = rv$conv$data$years, src = rv$src, code = rv$conv$code, truth = rv$truth,
                use = data_label(rv$conv$data, rv$source$full), fleets = rv$fleets, pars = pars, time = Sys.time(),
                secs = as.numeric(difftime(Sys.time(), t0, units = "secs")), snap = r$snap())
    runs <- c(rv$runs, list(run))
    if (length(runs) > max_runs) { runs <- runs[-1]; showNotification("Only the last 8 runs are kept.", type = "message") }
    rv$runs <- runs; rv$cur <- length(runs)
    updateTextInput(session, "run_name", value = "")
    msg <- if (fit$opt$convergence == 0 && isTRUE(fit$maxgrad < 0.1)) "Converged." else
      sprintf("Check convergence: largest gradient %s.", fmt(fit$maxgrad, 2))
    showNotification(paste(nm, "done in", round(run$secs, 1), "s.", msg), type = "message", duration = 8)
    updateTabItems(session, "step", "results")
  })

  output$run_selector <- renderUI({
    nm <- run_names(); req(length(nm) > 0)
    div(style = "display:flex; align-items:center; gap:8px;", tags$strong("Showing:"),
        div(style = "width:200px; margin-bottom:-15px;", selectInput("cur_run", NULL, choices = nm, selected = nm[isolate(rv$cur)])))
  })
  observeEvent(input$cur_run, { k <- match(input$cur_run, run_names()); if (!is.na(k)) rv$cur <- k })
  observeEvent(rv$cur, { nm <- run_names(); if (rv$cur > 0) updateSelectInput(session, "cur_run", selected = nm[rv$cur]) })

  output$status_pill <- renderUI({
    f <- r$fit(); req(f)
    ok <- f$opt$convergence == 0 && isTRUE(f$maxgrad < 0.1)
    tags$span(style = paste0("padding:4px 10px; border-radius:12px; font-size:13px; background:", if (ok) "#e3f6ec" else "#fff4e0", ";"),
              if (ok) "converged" else paste("check convergence (gradient", fmt(f$maxgrad, 2), ")"))
  })

  observeEvent(input$start_over, {
    rv$conv <- NULL; rv$source <- NULL; rv$truth <- NULL; rv$ex_settings <- NULL; rv$src <- NULL; rv$fleets <- NULL; rv$pars <- NULL; rv$pars_key <- NULL
    rv$runs <- list(); rv$cur <- 0; rv$retro <- list()
    updateCheckboxInput(session, "spinup", value = FALSE)
    updateTabItems(session, "step", "data")
  })
}
