# Step 3: stock status, trajectories, selectivity and estimates of the run shown.

results_ui <- function() {
  tagList(
    uiOutput("res_none"),
    fluidRow(uiOutput("res_boxes")),
    fluidRow(box(width = 12, title = "Trajectories", status = "primary",
      checkboxGroupInput("trj_type", NULL, inline = TRUE,
        choices = c("SSB", "SSB/SSB0", "F", "Recruitment", "Catch", "SSB/SSBmsy", "F/Fmsy"),
        selected = c("SSB/SSB0", "F", "Recruitment", "Catch")),
      plotOutput("trj_plot", height = "520px"))),
    fluidRow(
      box(width = 6, title = "Stock status (Kobe)", status = "primary", plotOutput("kobe_plot", height = "420px"),
          div(class = "note", "Uncertainty of the last year from the model's standard errors.")),
      box(width = 6, title = "Selectivity", status = "primary", plotOutput("sel_plot", height = "420px"))),
    fluidRow(box(width = 12, title = "More results", status = "primary",
      selectInput("more_plot", NULL, width = "420px", choices = c(
        "Equilibrium curves (yield and SSB against F)" = "eq",
        "F at age by fleet (apical F)" = "fapic",
        "Dynamic B0 (the stock without fishing)" = "dynB0",
        "Fishing impact by fleet" = "impact",
        "Cohorts (numbers at age)" = "cohort",
        "Sex ratio (two sexes)" = "sexratio")),
      plotOutput("more_plot_out", height = "480px"),
      div(class = "note", "Dynamic B0 projects the estimated recruitment without fishing; the fleet impact splits the",
          " difference between dynamic B0 and SSB among the fleets."))),
    fluidRow(box(width = 12, title = "Estimates (natural scale)", status = "primary", DT::DTOutput("est_tbl")))
  )
}

results_server <- function(input, output, session, rv, r) {
  output$res_none <- renderUI(if (is.null(r$fit())) div(class = "infobox", "Run the model to see results (left panel)."))

  output$res_boxes <- renderUI({
    f <- r$fit(); req(f)
    rr <- f$report; ny <- length(rr$SSB); y <- max(f$data$years); rp <- f$refpts
    dep <- rr$SSB[ny] / rr$SSB0
    bb <- if (!is.null(rp)) rr$SSB[ny] / rp[["SSBmsy"]] else NA
    ff <- if (!is.null(rp)) rr$Ftot[ny] / rp[["Fmsy"]] else NA
    run <- rv$runs[[rv$cur]]
    tagList(
      column(3, stat_box(paste("SSB/SSB0", y), fmt(dep, 2))),
      column(3, stat_box(paste("SSB/SSBmsy", y), fmt(bb, 2))),
      column(3, stat_box(paste("F/Fmsy", y), fmt(ff, 2))),
      column(3, stat_box("Largest gradient", fmt(f$maxgrad, 2), sprintf("%s s; %d parameters", round(run$secs, 1), length(f$opt$par)))))
  })

  output$trj_plot <- renderPlot({
    f <- r$fit(); req(f, length(input$trj_type))
    tp <- input$trj_type
    safe_plot({
      d <- FLacc::flacc_ts(f); d <- d[d$quant %in% tp, ]; d$quant <- factor(d$quant, levels = tp)
      ggplot(d, aes(year, est)) + geom_ribbon(aes(ymin = lci, ymax = uci), fill = "grey80", na.rm = TRUE) +
        geom_line(colour = "#1f5f74", linewidth = 0.9) + facet_wrap(~quant, scales = "free_y") + expand_limits(y = 0) +
        geom_hline(data = data.frame(quant = factor(intersect(c("SSB/SSBmsy", "F/Fmsy"), tp), levels = tp), y = 1),
                   aes(yintercept = y), linetype = 2, colour = "grey40") +
        labs(x = NULL, y = NULL) + theme_bw(base_size = 13)
    })
  })
  output$kobe_plot <- renderPlot({ f <- r$fit(); req(f); safe_plot(FLacc::plot_kobe_flacc(f)) })
  output$sel_plot <- renderPlot({ f <- r$fit(); req(f); safe_plot(FLacc::plot_sel_flacc(f)) })
  output$more_plot_out <- renderPlot({
    f <- r$fit(); req(f, input$more_plot)
    safe_plot(switch(input$more_plot,
      eq = FLacc::plot_eqcurves_flacc(f),
      fapic = FLacc::plot_fapic_flacc(f),
      dynB0 = FLacc::plot_dynB0_flacc(FLacc::flacc_dynB0(f)),
      impact = FLacc::plot_partial_impact(FLacc::flacc_partial_impact(f)),
      cohort = FLacc::plot_cohort_flacc(FLacc::flacc_cohort(f)),
      sexratio = if (isTRUE(f$data$biol$nsex == 2)) FLacc::plot_sexratio_flacc(f) else stop("this run has one sex")))
  })
  output$est_tbl <- DT::renderDT({
    f <- r$fit(); req(f)
    pt <- FLacc::flacc_pars(f, est_only = TRUE)
    v <- data.frame(name = pt$name, n = pt$n, value = signif(pt$value, 4), se = signif(pt$se, 3),
                    gradient = signif(pt$grad, 2), at_bound = ifelse(pt$at_bound %in% TRUE, "yes", ""), stringsAsFactors = FALSE)
    DT::datatable(v, rownames = FALSE, class = "compact stripe", options = list(pageLength = 15, dom = "ftp"))
  })
}
