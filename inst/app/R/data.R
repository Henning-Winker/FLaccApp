# Step 1: read the data (an example, or SS-DL csv files) with FLacc::read_ssdl().

data_ui <- function() {
  tagList(
    fluidRow(
      box(width = 5, title = "Data source", status = "primary",
        radioButtons("data_src", NULL, choices = c("Example: emperor (catch, indices, lengths)" = "emperor",
                                                   "Example: emperor, catch and lengths only" = "emperor_cl",
                                                   "My SS-DL files" = "upload")),
        conditionalPanel("input.data_src == 'upload'",
          fileInput("f_catch", "Catches.csv *", accept = ".csv"),
          fileInput("f_lengths", "Lengths.csv *", accept = ".csv"),
          fileInput("f_ages", "Ages.csv (optional)", accept = ".csv"),
          fileInput("f_index", "Index.csv (optional)", accept = ".csv"),
          fileInput("f_lh", "Life history file.csv *", accept = ".csv"),
          fluidRow(
            column(4, numericInput("u_h", "Steepness h", 0.7, min = 0.21, max = 1, step = 0.05)),
            column(4, numericInput("u_sigR", "Recruitment SD", 0.5, min = 0.1, max = 1.5, step = 0.05)),
            column(4, numericInput("u_tmax", "Max. age", NA, min = 2, max = 120, step = 1))),
          selectInput("u_sel", "Selectivity of every gear (change by gear in step 2)",
                      choices = c("logistic", "dsnormal", "normal"), selected = "logistic"),
          div(class = "note", "Max. age empty: from M, ceiling(log(100) / M).")),
        actionButton("read_data", "Read data", class = "btn-primary", icon = icon("file-import")),
        div(class = "formatbox",
          tags$b("Format (SS-DL tool)."),
          tags$ul(
            tags$li(tags$code("Catches.csv"), ": Year, then one column per fleet."),
            tags$li(tags$code("Lengths.csv"), ": Year, Month, Fleet, Sex, Nsamps, then one column per length bin (lower limit, cm).",
                    " Fleet numbers after the catch fleets are surveys; Sex 0 unsexed, 1 females, 2 males, 3 both in one row."),
            tags$li(tags$code("Ages.csv"), ": Year, Month, Fleet, Sex, Ageing_error, Lbin_low, Lbin_hi, Nsamps, then ages",
                    " (Lbin_low = -1: age composition; otherwise conditional age at length)."),
            tags$li(tags$code("Index.csv"), ": Year, Month, Fleet, Index, CV, Label."),
            tags$li(tags$code("Life history file.csv"), ": Parameter, Female, Male (M, Linf, k, t0, CV, L50%, L95%, W-L a, W-L b).")),
          downloadButton("dl_templates", "Templates and example files"))),
      box(width = 7, title = "What was read", status = "primary",
        uiOutput("data_summary"), uiOutput("data_notes"))),
    fluidRow(box(width = 12, title = "Data by year", status = "primary", plotOutput("data_plot", height = "480px")))
  )
}

data_server <- function(input, output, session, rv, r) {
  observeEvent(input$read_data, {
    res <- tryCatch({
      if (input$data_src %in% names(examples)) {
        ex <- examples[[input$data_src]]
        conv <- read_example(input$data_src)
        list(conv = conv, src = list(type = "example", name = input$data_src, h = ex$h, sigR = ex$sigR,
                                     tmax = ex$tmax, sel = ex$sel, ess = ex$ess))
      } else {
        need <- c(catch = "f_catch", lengths = "f_lengths", lh = "f_lh")
        miss <- names(need)[vapply(need, function(k) is.null(input[[k]]), TRUE)]
        if (length(miss)) stop("please choose the file(s): ", paste(miss, collapse = ", "))
        p <- function(k) if (is.null(input[[k]])) NULL else input[[k]]$datapath
        tm <- if (is.na(input$u_tmax)) NULL else input$u_tmax
        conv <- FLacc::read_ssdl(catch = p("f_catch"), lengths = p("f_lengths"), ages = p("f_ages"), index = p("f_index"),
                                 lh = p("f_lh"), h = input$u_h, sigR = input$u_sigR, tmax = tm, sel_fun = input$u_sel)
        nm <- function(k) if (is.null(input[[k]])) "" else input[[k]]$name
        list(conv = conv, src = list(type = "upload", h = input$u_h, sigR = input$u_sigR, tmax = tm, sel = input$u_sel,
                                     files = list(catch = nm("f_catch"), lengths = nm("f_lengths"), ages = nm("f_ages"),
                                                  index = nm("f_index"), lh = nm("f_lh"))))
      }
    }, error = function(e) e)
    if (inherits(res, "error")) { showNotification(paste("Could not read the data:", conditionMessage(res)), type = "error", duration = 12); return() }
    rv$conv <- res$conv; rv$src <- res$src
    rv$fleets <- res$conv$fleets; rv$pars <- NULL; rv$pars_key <- NULL
    d <- res$conv$data
    updateNumericInput(session, "first_year", value = min(d$years), min = min(d$years), max = max(d$years) - 5)
    showNotification("Data read. Next: 2 Model.", type = "message")
  })

  output$data_summary <- renderUI({
    x <- rv$conv
    if (is.null(x)) return(div(class = "infobox", "Choose a data source and press Read data."))
    d <- x$data; b <- d$biol
    yr <- function(m) { y <- as.numeric(rownames(m)); y <- y[rowSums(m) > 0]; if (length(y)) paste(range(y), collapse = "-") else "–" }
    lrows <- lapply(d$gears, function(g) tags$tr(tags$td(g), tags$td(d$sel_fun[[g]]),
                                                 tags$td(yr(d$comps[[g]]$obs)), tags$td(if (isTRUE(d$comps[[g]]$sexed)) "by sex" else "unsexed")))
    tagList(
      tags$p(tags$b("Years: "), paste(range(d$years), collapse = "-"), " · ", tags$b("fleets: "), paste(d$fleets, collapse = ", "),
             " · ", tags$b("sexes: "), b$nsex),
      tags$table(class = "table table-condensed", tags$thead(tags$tr(tags$th("gear"), tags$th("selectivity"), tags$th("length years"), tags$th("sex"))),
                 tags$tbody(lrows)),
      if (length(d$indices)) tags$p(tags$b("Indices: "), paste(names(d$indices), collapse = ", ")),
      tags$p(tags$b("Life history: "), sprintf("Linf %s, k %s, M %s, L50 %s, h %s, sigR %s, max. age %s",
             fmt(b$linf), fmt(b$k), fmt(mean(b$M_a)), fmt(b$L50), fmt(b$h), fmt(b$sigR), max(b$ages))))
  })

  output$data_notes <- renderUI({
    n <- rv$conv$notes
    if (!length(n)) return(NULL)
    div(class = "warnbox", tags$b("Notes"), tags$ul(lapply(n, tags$li)))
  })

  output$data_plot <- renderPlot({ req(rv$conv); safe_plot(FLacc::plot_data_flacc(rv$conv$data)) })

  output$dl_templates <- downloadHandler(
    filename = function() "FLaccApp_templates.zip",
    content = function(file) {
      src <- app_file("templates"); old <- setwd(src); on.exit(setwd(old))
      zip::zip(file, list.files(".", recursive = TRUE))
    })
}
