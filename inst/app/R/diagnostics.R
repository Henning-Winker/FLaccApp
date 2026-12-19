# Step 4: fits to the data, residuals, runs tests and a retrospective analysis of the run shown.

diagnostics_ui <- function() {
  tagList(
    uiOutput("diag_none"),
    fluidRow(
      box(width = 6, title = "Fits to the indices", status = "primary", plotOutput("idx_plot", height = "420px")),
      box(width = 6, title = "Runs tests: index residuals", status = "primary", plotOutput("runs_idx_plot", height = "420px"),
          div(class = "note", "Green: residuals random (runs test passed); red: a pattern. Shaded: 3 SD limits."))),
    fluidRow(
      box(width = 6, title = "Mean length by gear", status = "primary", plotOutput("mlen_plot", height = "420px")),
      box(width = 6, title = "Runs tests: mean length", status = "primary", plotOutput("runs_mlen_plot", height = "420px"))),
    fluidRow(box(width = 12, title = "Length compositions", status = "primary",
      uiOutput("len_gear_ui"), plotOutput("len_plot", height = "560px"))),
    fluidRow(box(width = 12, title = "Residuals", status = "primary", plotOutput("resid_plot", height = "420px"))),
    fluidRow(box(width = 12, title = "Retrospective analysis", status = "primary",
      div(class = "note", "Refits with the last 1 to 5 years of index and composition data removed (catch kept).",
          " Mohn's rho between -0.15 and 0.20 is usually taken as acceptable for long-lived species."),
      actionButton("retro_run", "Run the retrospective", icon = icon("clock-rotate-left")),
      uiOutput("retro_rho"), plotOutput("retro_plot", height = "420px")))
  )
}

diagnostics_server <- function(input, output, session, rv, r) {
  output$diag_none <- renderUI(if (is.null(r$fit())) div(class = "infobox", "Run the model to see its fits (left panel)."))
  has_idx <- reactive({ f <- r$fit(); !is.null(f) && length(f$data$indices) > 0 })

  output$idx_plot <- renderPlot({ f <- r$fit(); req(f)
    if (!has_idx()) return(safe_plot(stop("this run has no index")))
    safe_plot(FLacc::plot_index_flacc(f)) })
  output$runs_idx_plot <- renderPlot({ f <- r$fit(); req(f)
    if (!has_idx()) return(safe_plot(stop("this run has no index")))
    safe_plot(FLacc::plot_runs_flacc(f, "index")) })
  output$mlen_plot <- renderPlot({ f <- r$fit(); req(f); safe_plot(FLacc::plot_mlen_flacc(f)) })
  output$runs_mlen_plot <- renderPlot({ f <- r$fit(); req(f); safe_plot(FLacc::plot_runs_flacc(f, "mlen")) })
  output$len_gear_ui <- renderUI({ f <- r$fit(); req(f)
    selectInput("len_gear", "Gear", choices = f$data$gears, width = "260px") })
  output$len_plot <- renderPlot({ f <- r$fit(); req(f, input$len_gear)
    safe_plot(FLacc::plot_len_flacc(f, gear = input$len_gear)) })
  output$resid_plot <- renderPlot({ f <- r$fit(); req(f); safe_plot(FLacc::plot_resid_flacc(f)) })

  # retrospective, kept per run
  observeEvent(input$retro_run, {
    f <- r$fit(); req(f)
    nm <- rv$runs[[rv$cur]]$name
    cores <- if (.Platform$OS.type == "unix") 2 else 1
    ro <- withProgress(message = "Retrospective: 5 refits", value = 0.3,
      tryCatch(FLacc::flacc_retro(f, peels = 0:5, fast = TRUE, cores = cores), error = function(e) e))
    if (inherits(ro, "error")) { showNotification(conditionMessage(ro), type = "error", duration = 12); return() }
    x <- rv$retro; x[[nm]] <- ro; rv$retro <- x
  })
  cur_retro <- reactive({ req(rv$cur > 0); rv$retro[[rv$runs[[rv$cur]]$name]] })
  output$retro_plot <- renderPlot({ ro <- cur_retro(); req(ro)
    ro <- ro[vapply(ro, function(p) !is.null(p$report$SSB), TRUE)]
    safe_plot(FLacc::plot_compare_flacc(ro, type = c("SSB", "F"))) })
  output$retro_rho <- renderUI({
    ro <- cur_retro(); req(ro)
    full <- ro[[1]]; yf <- full$data$years
    ylast <- suppressWarnings(as.numeric(names(ro)))           # flacc_retro(): named by each peel's last data year
    ok <- vapply(ro, function(p) !is.null(p$report$SSB), TRUE)
    rho <- function(q) mean(vapply(seq_along(ro)[-1], function(k) {
      p <- ro[[k]]; if (!ok[k]) return(NA_real_)
      y <- ylast[k]; i <- match(y, yf); j <- match(y, p$data$years)
      a <- if (q == "SSB") p$report$SSB[j] else p$report$Ftot[j]; b <- if (q == "SSB") full$report$SSB[i] else full$report$Ftot[i]
      if (length(a) != 1 || length(b) != 1) NA_real_ else a / b - 1 }, 0), na.rm = TRUE)
    nf <- sum(!ok[-1])
    div(class = "infobox", sprintf("Mohn's rho: SSB %+.2f, F %+.2f", rho("SSB"), rho("F")),
        if (nf) sprintf(" (%d of %d peels did not fit and are left out)", nf, length(ro) - 1))
  })
}
