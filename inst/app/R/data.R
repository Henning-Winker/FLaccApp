# Step 1: read the data (an example, or csv files) with FLacc::read_ssdl().

data_ui <- function() {
  tagList(
    fluidRow(
      box(width = 5, title = "Data source", status = "primary",
        selectInput("data_src", NULL, choices = example_choices, width = "100%"),
        div(class = "note", "The three examples are simulated stocks shipped with FLacc: the truth is drawn in",
            " the trajectories of step 3."),
        conditionalPanel("input.data_src == 'upload'",
        div(class = "formatbox",
          tags$b("CSV files: "), tags$code("Catches.csv"), " and ", tags$code("Lengths.csv"), " (required), ",
          tags$code("Ages.csv"), " and ", tags$code("Index.csv"), " (optional), ", tags$code("Life history file.csv"),
          " (required). The ", actionLink("go_format", "Input format"), " page explains their columns.", tags$br(),
          downloadButton("dl_templates", "Templates and example files")),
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
        tags$hr(),
        tags$b("Data used"),
        radioButtons("data_use", NULL, choices = data_use_choices, selected = "all"),
        uiOutput("alk_ui"),
        tags$b("Model years"),
        selectInput("start_at", NULL, choices = c("Start with the catch series" = "catch",
                                                  "Start with the index" = "index",
                                                  "Start with the fleet lengths" = "length",
                                                  "Other first year" = "custom")),
        numericInput("first_year", "First model year", value = NA, step = 1),
        checkboxInput("spinup", "Spin-up before the first year (the stock was already fished)", FALSE),
        div(class = "note", "Starting later than the catch: tick the spin-up, so that F rises from unfished in a few",
            " years before the first year; without it the first year is unfished. Change these and run again to",
            " compare the set-ups of one example."),
        uiOutput("spinup_info")),
      box(width = 7, title = "What was read", status = "primary",
        uiOutput("data_summary"), uiOutput("data_notes"))),
    fluidRow(box(width = 12, title = "Data by year", status = "primary", plotOutput("data_plot", height = "480px")))
  )
}

data_server <- function(input, output, session, rv, r) {
  observeEvent(input$go_format, shinydashboard::updateTabItems(session, "step", "format"))
  observeEvent(input$read_data, {
    res <- tryCatch({
      if (input$data_src != "upload") {
        ex <- load_example(input$data_src)
        c(ex, list(src = list(type = "example", name = input$data_src)))
      } else {
        need <- c(catch = "f_catch", lengths = "f_lengths", lh = "f_lh")
        miss <- names(need)[vapply(need, function(k) is.null(input[[k]]), TRUE)]
        if (length(miss)) stop("please choose the file(s): ", paste(miss, collapse = ", "))
        p <- function(k) if (is.null(input[[k]])) NULL else input[[k]]$datapath
        tm <- if (is.na(input$u_tmax)) NULL else input$u_tmax
        conv <- FLacc::read_ssdl(catch = p("f_catch"), lengths = p("f_lengths"), ages = p("f_ages"), index = p("f_index"),
                                 lh = p("f_lh"), h = input$u_h, sigR = input$u_sigR, tmax = tm, sel_fun = input$u_sel)
        nm <- function(k) if (is.null(input[[k]])) "" else input[[k]]$name
        q <- function(k) if (is.null(input[[k]])) "NULL" else sprintf("\"%s\"", nm(k))
        code <- c("# the csv files used in the app (put them next to this script)",
                  sprintf("x <- read_ssdl(catch = %s, lengths = %s, ages = %s, index = %s, lh = %s,",
                          q("f_catch"), q("f_lengths"), q("f_ages"), q("f_index"), q("f_lh")),
                  sprintf("               h = %s, sigR = %s, tmax = %s, sel_fun = \"%s\")", input$u_h, input$u_sigR,
                          tm %||% "NULL", input$u_sel), "inp <- x$inputs")
        list(inputs = conv$inputs, settings = list(), truth = NULL, code = code, notes = conv$notes,
             est_growth = !is.null(conv$inputs$alk), src = list(type = "upload"))
      }
    }, error = function(e) e)
    if (inherits(res, "error")) { showNotification(paste("Could not read the data:", conditionMessage(res)), type = "error", duration = 12); return() }
    rv$source <- res; rv$src <- res$src; rv$truth <- res$truth; rv$ex_settings <- res$settings
    rv$pars <- NULL; rv$pars_key <- NULL
    updateCheckboxInput(session, "est_growth", value = isTRUE(res$est_growth))
    updateRadioButtons(session, "data_use", selected = "all")
    updateSelectInput(session, "start_at", selected = "catch")
    updateCheckboxInput(session, "spinup", value = FALSE)
    showNotification("Data read. Choose the data used and the first year below, then 2 Model.", type = "message")
  })

  # the data as used: the source with the data options, as a flacc_data object (rv$conv keeps it for the other steps)
  built <- reactive({
    s <- rv$source; req(s)
    sub <- subset_inputs(s$inputs, input$data_use %||% "all", alk = !isFALSE(input$use_alk), settings = s$settings)
    d <- do.call(FLacc::flacc_data, sub$inputs)
    list(data = d, inputs = sub$inputs, code = c(s$code, sub$code), first = data_first_years(sub$inputs, d))
  })
  observeEvent(built(), {
    b <- built()
    rv$conv <- list(data = b$data, notes = rv$source$notes, code = b$code, first = b$first)
    rv$fleets <- FLacc::flacc_fleets(b$data, r$settings()); rv$pars <- NULL; rv$pars_key <- NULL
    set_first()
  })
  set_first <- function() {
    b <- rv$conv; req(b)
    y <- switch(input$start_at %||% "catch", catch = b$first[["catch"]], index = b$first[["index"]],
                length = b$first[["length"]], custom = input$first_year)
    if (is.null(y) || !is.finite(y)) { y <- b$first[["catch"]]
      if (!identical(input$start_at, "catch")) showNotification("No such data in this set: starting with the catch.", type = "warning") }
    yrs <- b$data$years
    updateNumericInput(session, "first_year", value = y, min = min(yrs), max = max(yrs) - 5)
    if (!identical(input$start_at, "custom")) updateCheckboxInput(session, "spinup", value = y > min(yrs))
  }
  observeEvent(input$start_at, set_first(), ignoreInit = TRUE)
  output$alk_ui <- renderUI({
    req(rv$source)
    if (is.null(rv$source$inputs$alk)) return(NULL)
    checkboxInput("use_alk", sprintf("Use the age-length samples (%d fish)", nrow(rv$source$inputs$alk)), TRUE)
  })
  output$spinup_info <- renderUI({
    req(isTRUE(input$spinup), rv$conv)
    p <- tryCatch(r$prep(), error = function(e) NULL); req(p)
    n <- FLacc::flacc_spinup_n(p$data)
    div(class = "note", sprintf("Spin-up: %d years before %s.", n, input$first_year))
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

  output$data_plot <- renderPlot({ req(rv$conv); safe_plot(plot(rv$conv$data)) })

  output$dl_templates <- downloadHandler(
    filename = function() "FLaccApp_templates.zip",
    content = function(file) {
      src <- app_file("templates"); old <- setwd(src); on.exit(setwd(old))
      zip::zip(file, list.files(".", recursive = TRUE))
    })
}
