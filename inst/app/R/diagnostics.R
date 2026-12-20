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
      uiOutput("retro_rho"), plotOutput("retro_plot", height = "420px"))),
    fluidRow(
      box(width = 6, title = "Hindcasts: indices", status = "primary", plotOutput("hc_idx_plot", height = "420px")),
      box(width = 6, title = "Hindcasts: mean length", status = "primary", plotOutput("hc_len_plot", height = "420px"),
          div(class = "note", "One-step-ahead predictions of the removed years. MASE below 1: better than a naive",
              " (last value) prediction. From the retrospective; needs ss3diags2."))),
    fluidRow(box(width = 12, title = "Diagnostic scorecard", status = "primary",
      div(class = "note", "Convergence, runs tests, residual SD, Mohn's rho and hindcast skill in one table (ss3diags2).",
          " Run the retrospective first for rho and MASE."),
      DT::DTOutput("score_tbl"))),
    fluidRow(
      box(width = 6, title = "Jitter", status = "primary",
          div(class = "note", "Refits from jittered start values: if one ends lower, the fit was not at the minimum."),
          actionButton("jit_run", "Run 6 jitter refits", icon = icon("shuffle")), tableOutput("jit_tbl")),
      box(width = 6, title = "Likelihood profile over R0", status = "primary",
          div(class = "note", "The objective by data source over unfished recruitment: which data pull the scale up or down."),
          actionButton("prof_run", "Run the profile (9 refits)", icon = icon("chart-line")),
          plotOutput("prof_plot", height = "380px")))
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
  has_ss3d <- requireNamespace("ss3diags2", quietly = TRUE)
  retro_ss3 <- reactive({ ro <- cur_retro(); req(ro, has_ss3d)
    lapply(Filter(function(p) !is.null(p$report$SSB), ro), FLacc::flacc2ss3rep) })
  output$hc_idx_plot <- renderPlot({
    if (!has_ss3d) return(safe_plot(stop("install ss3diags2 for hindcasts")))
    if (!has_idx()) return(safe_plot(stop("this run has no index")))
    rr <- retro_ss3(); safe_plot(ss3diags2::ss3plot_hcxval(ss3diags2::ss3_hindcast(rr))) })
  output$hc_len_plot <- renderPlot({
    if (!has_ss3d) return(safe_plot(stop("install ss3diags2 for hindcasts")))
    rr <- retro_ss3(); safe_plot(ss3diags2::ss3plot_hcxval(ss3diags2::ss3_hindcast(rr, "len"))) })
  output$score_tbl <- DT::renderDT({
    f <- r$fit(); req(f)
    if (!has_ss3d) return(DT::datatable(data.frame(note = "install ss3diags2 for the scorecard"), rownames = FALSE))
    ro <- cur_retro()
    rr <- if (length(ro)) lapply(Filter(function(p) !is.null(p$report$SSB), ro), FLacc::flacc2ss3rep) else NULL
    sc <- tryCatch(if (length(rr) > 1) ss3diags2::ss3_scorecard(list(run = FLacc::flacc2ss3rep(f)), retro = list(run = rr), quant = "len")
                   else ss3diags2::ss3_scorecard(list(run = FLacc::flacc2ss3rep(f)), quant = "len"),
                   error = function(e) data.frame(note = conditionMessage(e)))
    if (!is.data.frame(sc) && is.list(sc)) sc <- sc$values %||% sc$table   # newer ss3diags2: a list of tables
    if ("value" %in% names(sc)) sc$value <- signif(sc$value, 3)
    DT::datatable(as.data.frame(sc), rownames = FALSE, options = list(dom = "t", scrollX = TRUE))
  })

  # jitter and profile, kept per run
  run_key <- function() rv$runs[[rv$cur]]$name
  observeEvent(input$jit_run, {
    f <- r$fit(); req(f)
    jt <- withProgress(message = "Jitter: 6 refits", value = 0.3,
      tryCatch(FLacc::flacc_jitter(f, n = 6, fast = TRUE, cores = if (.Platform$OS.type == "unix") 2 else 1), error = function(e) e))
    if (inherits(jt, "error")) { showNotification(conditionMessage(jt), type = "error", duration = 12); return() }
    x <- rv$jitter; x[[run_key()]] <- jt; rv$jitter <- x
  })
  output$jit_tbl <- renderTable({ req(rv$cur > 0); jt <- rv$jitter[[run_key()]]; req(jt); as.data.frame(jt) }, digits = 3)
  observeEvent(input$prof_run, {
    f <- r$fit(); req(f)
    lr0 <- log(f$report$R0 %||% exp(f$par$log_R0))
    pr <- withProgress(message = "Profile over R0: 9 refits", value = 0.3,
      tryCatch(FLacc::flacc_profile(f, "R0", values = exp(lr0 + seq(-0.4, 0.4, by = 0.1)), fast = TRUE,
                                    cores = if (.Platform$OS.type == "unix") 2 else 1), error = function(e) e))
    if (inherits(pr, "error")) { showNotification(conditionMessage(pr), type = "error", duration = 12); return() }
    x <- rv$profile; x[[run_key()]] <- pr; rv$profile <- x
  })
  output$prof_plot <- renderPlot({ req(rv$cur > 0); pr <- rv$profile[[run_key()]]; req(pr); safe_plot(plot(pr)) })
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
