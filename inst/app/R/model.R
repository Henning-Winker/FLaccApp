# Step 2: model-wide settings, the fleet table (FLacc::flacc_fleets / fleet_set) and the parameter table
# (FLacc::flacc_pars / par_set). Edits in the tables go through fleet_set() and par_set(), which check them.

fleet_edit_cols <- c("catch_sd", "F_method", "sel", "lambda_lfd", "ess_mult", "dm_fixed", "comp_part",
                     "lambda_index", "se_add", "q_group", "var_group")
par_edit_cols <- c("value", "est", "lower", "upper")

model_ui <- function() {
  tagList(
    fluidRow(
      box(width = 4, title = "Years and initial state", status = "primary",
        numericInput("first_year", "First model year", value = NA, step = 1),
        checkboxInput("spinup", "Spin-up before the first year (the stock was already fished)", FALSE),
        div(class = "note", "Start later than the catch series (e.g. when the lengths start) and switch on the spin-up:",
            " FLacc adds a few years in which F rises from the unfished state. Without it, the first year is unfished."),
        uiOutput("spinup_info")),
      box(width = 4, title = "Model structure", status = "primary",
        selectInput("ngtg", "Growth-type groups", c("1 (fast; usually enough with a catch series)" = 1, "5" = 5, "13 (FLicc default)" = 13)),
        selectInput("rec_devs", "Recruitment deviations", c("penalised" = "penalised", "random effects (Laplace)" = "random", "none" = "none")),
        selectInput("obs_model", "Compositions likelihood", c("multinomial" = "mn", "Dirichlet-multinomial (weights estimated)" = "dm"))),
      box(width = 4, title = "Stock-recruitment", status = "primary",
        checkboxInput("est_h", "Estimate steepness (prior centred on the life-history value)", FALSE),
        conditionalPanel("input.est_h", numericInput("h_sd", "Prior SD of h", 0.1, min = 0.01, max = 0.5, step = 0.01)),
        checkboxInput("est_sigR", "Estimate the recruitment SD", FALSE),
        div(class = "note", "Steepness and the recruitment SD are set in step 1 (with the data)."))
    ),
    fluidRow(box(width = 12, title = "Fleet table: one row per fleet, gear and index", status = "primary",
      div(class = "note", "Double-click a cell to change it. Grey columns describe the data. ",
          tags$code("q_group"), " / ", tags$code("var_group"), ": indices with the same name share a catchability / variance. ",
          tags$code("sel"), ": dsnormal, normal, logistic, dnormal and others (FLacc sel_functions())."),
      DT::DTOutput("fleet_tbl"),
      actionButton("fleets_reset", "Reset the fleet table", icon = icon("rotate-left"), style = "margin-top:8px;"))),
    fluidRow(box(width = 12, title = "Parameter table (optional)", status = "primary",
      div(class = "note", "All estimable parameters by name, on the natural scale. Change value, est (TRUE/FALSE = fix),",
          " lower and upper by double-clicking; add a prior below. Rows you change are marked set."),
      actionButton("pars_build", "Show the parameter table", icon = icon("table")),
      uiOutput("pars_stale"),
      DT::DTOutput("par_tbl"),
      fluidRow(
        column(4, uiOutput("prior_par_ui")),
        column(2, selectInput("prior_type", "Prior", c("lognormal" = "lnorm", "normal" = "norm"))),
        column(2, numericInput("prior_mu", "Median / mean", NA)),
        column(2, numericInput("prior_sd", "SD (log scale for lognormal)", 0.3, min = 0.001)),
        column(2, div(style = "margin-top:25px;", actionButton("prior_add", "Set prior")))),
      actionButton("pars_reset", "Reset the parameter table", icon = icon("rotate-left"))))
  )
}

model_server <- function(input, output, session, rv, r) {
  output$spinup_info <- renderUI({
    req(isTRUE(input$spinup), rv$conv)
    p <- tryCatch(r$prep(), error = function(e) NULL); req(p)
    n <- FLacc::flacc_spinup_n(p$data)
    div(class = "infobox", sprintf("Spin-up: %d years before %s (set from M and the maximum age).", n, min(p$data$years)))
  })

  # ---- fleet table ----
  fleet_view <- reactive({
    fl <- rv$fleets; req(fl)
    v <- as.data.frame(unclass(fl), stringsAsFactors = FALSE)
    for (k in c("catch", "comps", "index")) v[[k]] <- ifelse(v[[k]], "x", "")
    v
  })
  output$fleet_tbl <- DT::renderDT({
    v <- fleet_view()
    ro <- match(c("name", "catch", "comps", "index"), names(v)) - 1
    DT::datatable(v, rownames = FALSE, selection = "none", class = "compact stripe",
                  editable = list(target = "cell", disable = list(columns = ro)),
                  options = list(dom = "t", paging = FALSE, scrollX = TRUE, ordering = FALSE)) |>
      DT::formatStyle(c("name", "catch", "comps", "index"), backgroundColor = "#f3f6f8")
  })
  observeEvent(input$fleet_tbl_cell_edit, {
    e <- input$fleet_tbl_cell_edit; v <- fleet_view()
    col <- names(v)[e$col + 1]; row <- v$name[e$row]
    if (!col %in% fleet_edit_cols) return()
    val <- trimws(e$value)
    val <- if (col %in% c("catch_sd", "lambda_lfd", "ess_mult", "lambda_index", "se_add")) suppressWarnings(as.numeric(val))
           else if (col == "dm_fixed") toupper(val) %in% c("TRUE", "T", "1", "YES", "X") else val
    if (is.numeric(val) && is.na(val)) { showNotification(paste(col, "must be a number"), type = "error"); return() }
    res <- tryCatch(do.call(FLacc::fleet_set, c(list(rv$fleets, row), setNames(list(val), col))), error = function(err) err)
    if (inherits(res, "error")) showNotification(conditionMessage(res), type = "error", duration = 10) else rv$fleets <- res
  })
  observeEvent(input$fleets_reset, { req(rv$conv); rv$fleets <- FLacc::flacc_fleets(rv$conv$data, rv$conv$settings) })

  # ---- parameter table ----
  pars_key <- reactive(list(r$prep()$settings, rv$fleets, input$first_year, input$spinup))
  observeEvent(input$pars_build, {
    req(rv$conv)
    p <- r$prep()
    pp <- withProgress(message = "Building the model", value = 0.5,
      tryCatch(FLacc::flacc_pars(p$data, settings = p$settings, fleets = rv$fleets), error = function(e) e))
    if (inherits(pp, "error")) { showNotification(conditionMessage(pp), type = "error", duration = 10); return() }
    # keep earlier changes where the same parameters exist
    old <- rv$pars
    if (!is.null(old)) for (k in which(old$set %in% TRUE)) {
      i <- match(old$name[k], pp$name); if (is.na(i)) next
      fin <- function(x) if (is.finite(x)) x else NULL
      pp <- tryCatch(FLacc::par_set(pp, old$name[k], value = if (old$n[k] == 1) old$value[k] else NULL,
                                    est = old$est[k] %in% c(TRUE, "TRUE"), lo = fin(old$lower[k]), hi = fin(old$upper[k]),
                                    prior = old$prior[[k]]), error = function(e) pp)
    }
    rv$pars <- pp; rv$pars_key <- pars_key()
  })
  observeEvent(input$pars_reset, { rv$pars <- NULL; rv$pars_key <- NULL })
  output$pars_stale <- renderUI({
    req(rv$pars)
    if (!identical(rv$pars_key, pars_key()))
      div(class = "warnbox", "The settings or fleet table changed: press Show the parameter table again (your changes are kept).")
  })
  par_view <- reactive({
    pp <- rv$pars; req(pp)
    pr <- vapply(pp$prior, function(p) if (is.null(p)) "" else
      paste0(p$type, "(", signif(p$mu, 3), ", ", p$sd, ")"), "")
    data.frame(name = pp$name, n = pp$n, value = signif(pp$value, 4), est = as.character(pp$est),
               lower = signif(pp$lower, 4), upper = signif(pp$upper, 4), prior = pr,
               set = ifelse(pp$set %in% TRUE, "*", ""), stringsAsFactors = FALSE)
  })
  output$par_tbl <- DT::renderDT({
    v <- par_view()
    ro <- match(c("name", "n", "prior", "set"), names(v)) - 1
    DT::datatable(v, rownames = FALSE, selection = "none", class = "compact stripe",
                  editable = list(target = "cell", disable = list(columns = ro)),
                  options = list(dom = "ft", paging = FALSE, scrollY = "360px", scrollCollapse = TRUE, ordering = FALSE))
  })
  observeEvent(input$par_tbl_cell_edit, {
    e <- input$par_tbl_cell_edit; v <- par_view()
    col <- names(v)[e$col + 1]; nm <- v$name[e$row]
    if (!col %in% par_edit_cols) return()
    if (v$n[e$row] > 1 && col == "value") { showNotification("vector parameters: change est or bounds only", type = "warning"); return() }
    val <- trimws(e$value)
    args <- switch(col,
      value = list(value = suppressWarnings(as.numeric(val))),
      est = list(est = toupper(val) %in% c("TRUE", "T", "1", "YES")),
      lower = list(lo = suppressWarnings(as.numeric(val))),
      upper = list(hi = suppressWarnings(as.numeric(val))))
    if (is.numeric(args[[1]]) && is.na(args[[1]])) { showNotification(paste(col, "must be a number"), type = "error"); return() }
    res <- tryCatch(do.call(FLacc::par_set, c(list(rv$pars, nm), args)),
                    error = function(err) err)
    if (inherits(res, "error")) showNotification(conditionMessage(res), type = "error", duration = 10) else rv$pars <- res
  })
  output$prior_par_ui <- renderUI({
    req(rv$pars); nm <- rv$pars$name[rv$pars$n == 1]
    selectInput("prior_par", "Parameter", choices = nm)
  })
  observeEvent(input$prior_add, {
    req(rv$pars, input$prior_par)
    if (is.na(input$prior_mu) || is.na(input$prior_sd)) { showNotification("give the median/mean and SD", type = "error"); return() }
    pr <- if (input$prior_type == "lnorm") FLacc::pr_lnorm(input$prior_mu, input$prior_sd) else FLacc::pr_norm(input$prior_mu, input$prior_sd)
    res <- tryCatch(FLacc::par_set(rv$pars, input$prior_par, prior = pr),
                    error = function(err) err)
    if (inherits(res, "error")) showNotification(conditionMessage(res), type = "error", duration = 10) else rv$pars <- res
  })
}
