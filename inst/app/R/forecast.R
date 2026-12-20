# Step 5: forecasts of the run shown at constant F (fractions of Fmsy) or constant catch, with uncertainty from
# parameter draws (FLacc::flacc_project()).

forecast_ui <- function() {
  tagList(
    uiOutput("fc_none"),
    fluidRow(box(width = 12, title = "Forecast settings", status = "primary",
      fluidRow(
        column(3, selectInput("fc_type", "Scenarios", choices = c("Constant F (fractions of Fmsy)" = "fmsy",
                                                                   "Constant catch (fractions of the recent catch)" = "catch"))),
        column(3, textInput("fc_levels", "Levels (comma separated)", value = "0, 0.5, 0.75, 1, 1.25")),
        column(2, numericInput("fc_years", "Years", value = 10, min = 2, max = 50)),
        column(2, numericInput("fc_draws", "Draws", value = 500, min = 50, max = 2000, step = 50)),
        column(2, div(style = "margin-top:25px;", actionButton("fc_run", "Run forecasts", class = "btn-primary", icon = icon("forward"))))),
      div(class = "note", "Recruitment follows the stock-recruitment relationship with the estimated deviation SD and",
          " autocorrelation; uncertainty from draws of the estimates and their covariance (the Hessian)."))),
    fluidRow(box(width = 12, title = "Projections", status = "primary", plotOutput("fc_plot", height = "560px"))),
    fluidRow(
      box(width = 7, title = "Final year: probabilities and medians", status = "primary", DT::DTOutput("fc_tbl")),
      box(width = 5, title = "Kobe matrix: P(B > Bmsy and F < Fmsy) by year", status = "primary",
          plotOutput("fc_kobe", height = "420px")))
  )
}

forecast_server <- function(input, output, session, rv, r) {
  output$fc_none <- renderUI(if (is.null(r$fit())) div(class = "infobox", "Run the model first (left panel)."))
  run_key <- function() rv$runs[[rv$cur]]$name

  observeEvent(input$fc_run, {
    f <- r$fit(); req(f)
    lev <- suppressWarnings(as.numeric(strsplit(input$fc_levels, "[,; ]+")[[1]])); lev <- lev[is.finite(lev)]
    if (!length(lev)) { showNotification("Give at least one level, e.g. 0, 0.5, 1", type = "error"); return() }
    args <- list(f, nyears = as.integer(input$fc_years), ndraws = as.integer(input$fc_draws))
    if (input$fc_type == "fmsy") args$fmsy <- lev
    else args$scenarios <- stats::setNames(lapply(lev, function(v) c(Csq = v)), paste0(lev, " x last catch"))
    pj <- withProgress(message = "Forecasts", value = 0.3,
      tryCatch(do.call(FLacc::flacc_project, args), error = function(e) e))
    if (inherits(pj, "error")) { showNotification(conditionMessage(pj), type = "error", duration = 12); return() }
    x <- rv$forecast; x[[run_key()]] <- pj; rv$forecast <- x
  })
  cur_fc <- reactive({ req(rv$cur > 0); rv$forecast[[run_key()]] })
  output$fc_plot <- renderPlot({ pj <- cur_fc(); req(pj); safe_plot(FLacc::plot_flacc_projection(pj)) })
  output$fc_tbl <- DT::renderDT({ pj <- cur_fc(); req(pj)
    ft <- as.data.frame(FLacc::flacc_fwdtable(pj))
    num <- vapply(ft, is.numeric, TRUE); ft[num] <- lapply(ft[num], signif, 3)
    DT::datatable(ft, rownames = FALSE, options = list(dom = "t", pageLength = 50, scrollX = TRUE)) })
  output$fc_kobe <- renderPlot({ pj <- cur_fc(); req(pj); safe_plot(FLacc::plot_flacc_kobematrix(FLacc::flacc_kobematrix(pj))) })
}
