# Step 6: compare saved runs.

compare_ui <- function() {
  tagList(
    fluidRow(box(width = 12, title = "Runs to compare", status = "primary",
      uiOutput("cmp_runs_ui"),
      checkboxGroupInput("cmp_type", NULL, inline = TRUE, choices = c("SSB", "F", "Recruitment", "Catch"),
                         selected = c("SSB", "F", "Recruitment", "Catch")))),
    fluidRow(box(width = 12, title = "Trajectories", status = "primary", plotOutput("cmp_plot", height = "520px"))),
    fluidRow(box(width = 12, title = "Summary", status = "primary", tableOutput("cmp_tbl")))
  )
}

compare_server <- function(input, output, session, rv, r) {
  output$cmp_runs_ui <- renderUI({
    nm <- vapply(rv$runs, function(x) x$name, "")
    if (!length(nm)) return(div(class = "infobox", "Save two or more runs to compare them."))
    checkboxGroupInput("cmp_runs", NULL, choices = nm, selected = nm, inline = TRUE)
  })
  sel <- reactive({
    nm <- vapply(rv$runs, function(x) x$name, ""); req(length(input$cmp_runs))
    setNames(lapply(rv$runs[match(input$cmp_runs, nm)], function(x) x$fit), input$cmp_runs)
  })
  output$cmp_plot <- renderPlot({ req(length(input$cmp_type)); safe_plot(FLacc::plot_compare_flacc(sel(), type = input$cmp_type)) })
  output$cmp_tbl <- renderTable({
    nm <- vapply(rv$runs, function(x) x$name, ""); req(length(nm))
    do.call(rbind, lapply(rv$runs, function(x) {
      f <- x$fit; rr <- f$report; ny <- length(rr$SSB); rp <- f$refpts
      data.frame(run = x$name, years = paste(range(f$data$years), collapse = "-"), data = x$use %||% "", spin_up = if (isTRUE(x$spinup)) "yes" else "",
                 `SSB/SSB0` = round(rr$SSB[ny] / rr$SSB0, 3),
                 `SSB/SSBmsy` = if (!is.null(rp)) round(rr$SSB[ny] / rp[["SSBmsy"]], 3) else NA,
                 `F/Fmsy` = if (!is.null(rp)) round(rr$Ftot[ny] / rp[["Fmsy"]], 3) else NA,
                 `-log L` = round(f$opt$objective, 2), parameters = length(f$opt$par), gradient = signif(f$maxgrad, 2),
                 seconds = round(x$secs, 1), check.names = FALSE)
    }))
  })
}
