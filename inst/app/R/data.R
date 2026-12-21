# Step 1: the data. A source (an example shipped with FLacc, or csv files read with FLacc::read_ssdl()), then the
# selection of the data that go into the model, by data type in tabs (as JABBA3App): catch years and the first year,
# indices and index values, length compositions (years, gears, sample-size weights) and age-length samples.

data_ui <- function() {
  tagList(
    div(class = "infobox", tags$b("About this step. "),
        "Choose an example or read your csv files, then choose the data that go into the model. Everything after this",
        " step (the model, the results, the checks) uses this selection; the data themselves are not changed."),
    fluidRow(
      box(width = 12, title = "Data source", status = "primary",
        fluidRow(
          column(5, selectInput("data_src", "Example or your own data", choices = example_choices, width = "100%"),
                 actionButton("read_data", "Read data", class = "btn-primary", icon = icon("file-import"))),
          column(7, uiOutput("data_preview"),
                 div(class = "note", "The examples are simulated stocks shipped with FLacc (the truth is drawn in the",
                     " trajectories of step 3): emperor (catch, CPUE, survey and lengths of three fleets), snapper (two",
                     " sexes, sexed and unsexed lengths, age-length samples) and rabbitfish (four seasons)."))),
        conditionalPanel("input.data_src == 'upload'",
          div(class = "formatbox",
            tags$b("CSV files: "), tags$code("Catches.csv"), " and ", tags$code("Lengths.csv"), " (required), ",
            tags$code("Ages.csv"), " and ", tags$code("Index.csv"), " (optional), ", tags$code("Life history file.csv"),
            " (required). The ", actionLink("go_format", "Input format"), " page explains their columns.", tags$br(),
            downloadButton("dl_templates", "Templates and example files")),
          fluidRow(
            column(4, fileInput("f_catch", "Catches.csv *", accept = ".csv"), fileInput("f_lengths", "Lengths.csv *", accept = ".csv")),
            column(4, fileInput("f_ages", "Ages.csv (optional)", accept = ".csv"), fileInput("f_index", "Index.csv (optional)", accept = ".csv")),
            column(4, fileInput("f_lh", "Life history file.csv *", accept = ".csv"))),
          fluidRow(
            column(3, numericInput("u_h", "Steepness h", 0.7, min = 0.21, max = 1, step = 0.05)),
            column(3, numericInput("u_sigR", "Recruitment SD", 0.5, min = 0.1, max = 1.5, step = 0.05)),
            column(3, numericInput("u_tmax", "Max. age", NA, min = 2, max = 120, step = 1)),
            column(3, selectInput("u_sel", "Selectivity of every gear", choices = c("logistic", "dsnormal", "normal")))),
          div(class = "note", "Max. age empty: from M, ceiling(log(100) / M). Selectivity forms can be changed by gear in step 2.")),
        uiOutput("data_notes"))),
    fluidRow(
      box(width = 12, title = "Select data", status = "primary",
        tabsetPanel(id = "data_tab", type = "tabs",
          tabPanel("Catch", value = "catch",
            fluidRow(
              column(4,
                tags$b("Model years (first and last)"),
                uiOutput("year_ui"),
                radioButtons("start_at", "Start the model with", inline = FALSE,
                             choices = c("the catch series" = "catch", "the first index year" = "index",
                                         "the first year of fleet lengths" = "length", "the years set above" = "custom")),
                checkboxInput("spinup", "Spin-up before the first year (the stock was already fished)", FALSE),
                uiOutput("spinup_info"),
                div(class = "note", "Starting later than the catch, tick the spin-up: F rises from unfished in a few years",
                    " before the first year; without it the first year is unfished.")),
              column(8, plotOutput("catch_plot", height = "380px"), tableOutput("catch_tab")))),
          tabPanel("Index", value = "index",
            fluidRow(
              column(4, uiOutput("index_ui"),
                tags$b("Remove index values (e.g. outliers)"),
                textInput("index_rm", NULL, placeholder = "survey: 2010; cpue_traps: 2001-2003; 1995", width = "100%"),
                div(class = "note", "Name: years, separated by semicolons; years without a name are removed from every",
                    " index. Ranges as 1990-1992.")),
              column(8, plotOutput("index_plot", height = "380px"),
                     div(class = "note", "Each index divided by its mean, with 95% intervals from its standard errors;",
                         " open circles: removed values.")))),
          tabPanel("LFD", value = "lfd",
            fluidRow(
              column(4, uiOutput("lfd_ui"),
                tags$b("Remove length samples"),
                textInput("lfd_rm", NULL, placeholder = "traps: 2001-2005; survey: 2010", width = "100%"),
                div(class = "note", "Gear: years; years without a gear are removed from every gear."),
                tags$b("Sample size (ESS) multiplier by gear"),
                uiOutput("ess_ui"),
                div(class = "note", "Scales the effective sample size of the gear's length compositions (SS3's",
                    " variance adjustment): below 1 down-weights them, 0.5 halves their weight.")),
              column(8, selectInput("lfd_gear", "Gear to show", choices = NULL),
                     plotOutput("lfd_plot", height = "420px")))),
          tabPanel("ALK", value = "alk",
            fluidRow(
              column(4, uiOutput("alk_ui")),
              column(8, plotOutput("alk_plot", height = "380px"), tableOutput("alk_tab")))),
          tabPanel("All data", value = "all",
            fluidRow(column(5, uiOutput("data_summary")), column(7, plotOutput("data_plot", height = "480px"))))
        )))
  )
}

# "a: 2001; b: 2003-2005; 1999" -> list(a = 2001, b = 2003:2005, .all = 1999)
parse_years <- function(txt) {
  out <- list(); if (is.null(txt) || !nzchar(trimws(txt))) return(out)
  for (part in strsplit(txt, ";")[[1]]) {
    part <- trimws(part); if (!nzchar(part)) next
    nm <- ".all"; if (grepl(":", part)) { nm <- trimws(sub(":.*", "", part)); part <- sub("^[^:]*:", "", part) }
    yrs <- unlist(lapply(strsplit(part, ",")[[1]], function(z) {
      z <- trimws(z); if (grepl("^[0-9]{4} *- *[0-9]{4}$", z)) { r <- as.integer(strsplit(z, " *- *")[[1]]); seq(r[1], r[2]) }
      else suppressWarnings(as.integer(z)) }))
    out[[nm]] <- sort(unique(c(out[[nm]], yrs[is.finite(yrs)])))
  }
  out
}
yrs_for <- function(rm, name) sort(unique(c(rm[[name]], rm[[".all"]])))

# the selection applied to a flacc_data object, with the R lines that do the same
select_data <- function(d, keep_idx, idx_rm, keep_lfd, lfd_rm) {
  code <- character(0); dq <- function(x) paste0("\"", x, "\"", collapse = ", ")
  if (length(d$indices)) {
    nm <- vapply(d$indices, function(i) i$name, "")
    drop <- setdiff(nm, keep_idx)
    if (length(drop)) {
      d$indices <- d$indices[nm %in% keep_idx]
      code <- c(code, sprintf("dat$indices <- Filter(function(i) !i$name %%in%% c(%s), dat$indices)   # indices left out", dq(drop)))
    }
    for (k in seq_along(d$indices)) {
      y <- intersect(as.character(yrs_for(idx_rm, d$indices[[k]]$name)), as.character(d$years))
      if (length(y)) {
        d$indices[[k]]$obs[match(y, d$years)] <- NA; d$indices[[k]]$se[match(y, d$years)] <- NA
        code <- c(code, sprintf("k <- which(vapply(dat$indices, function(i) i$name, \"\") == \"%s\"); y <- match(c(%s), dat$years)",
                                d$indices[[k]]$name, paste(y, collapse = ", ")),
                  "dat$indices[[k]]$obs[y] <- NA; dat$indices[[k]]$se[y] <- NA   # index values removed")
      }
    }
  }
  zero <- function(cp, y) {
    for (f in c("obs", "obsF", "obsM", "obsU")) if (is.matrix(cp[[f]])) cp[[f]][y, ] <- 0
    for (f in c("n", "ess", "ess_s", "ess_u")) if (length(cp[[f]]) == length(d$years)) cp[[f]][y] <- 0
    cp
  }
  zcode <- function(g, ylab) c(sprintf("g <- \"%s\"; y <- %s", g, ylab),
    "for (f in c(\"obs\", \"obsF\", \"obsM\", \"obsU\")) if (is.matrix(dat$comps[[g]][[f]])) dat$comps[[g]][[f]][y, ] <- 0",
    "for (f in c(\"n\", \"ess\", \"ess_s\", \"ess_u\")) if (length(dat$comps[[g]][[f]]) == length(dat$years)) dat$comps[[g]][[f]][y] <- 0")
  for (g in names(d$comps)) {
    if (!g %in% keep_lfd) { d$comps[[g]] <- zero(d$comps[[g]], seq_along(d$years))
      code <- c(code, paste0("# lengths of ", g, " not used"), zcode(g, "seq_along(dat$years)")); next }
    y <- match(intersect(yrs_for(lfd_rm, g), d$years), d$years)
    if (length(y)) { d$comps[[g]] <- zero(d$comps[[g]], y)
      code <- c(code, paste0("# length samples of ", g, " removed"), zcode(g, sprintf("match(c(%s), dat$years)", paste(d$years[y], collapse = ", ")))) }
  }
  list(data = d, code = code)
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
    full <- tryCatch(do.call(FLacc::flacc_data, res$inputs), error = function(e) e)
    if (inherits(full, "error")) { showNotification(paste("Could not build the data:", conditionMessage(full)), type = "error", duration = 12); return() }
    res$full <- full
    rv$source <- res; rv$src <- res$src; rv$truth <- res$truth; rv$ex_settings <- res$settings
    rv$pars <- NULL; rv$pars_key <- NULL
    yrs <- full$years
    updateCheckboxInput(session, "est_growth", value = isTRUE(res$est_growth))
    updateRadioButtons(session, "start_at", selected = "catch")
    updateCheckboxInput(session, "spinup", value = FALSE)
    updateTextInput(session, "index_rm", value = ""); updateTextInput(session, "lfd_rm", value = "")
    updateSelectInput(session, "lfd_gear", choices = names(full$comps))
    showNotification("Data read. Choose the data in the tabs below, then 2 Model.", type = "message")
  })

  # selection controls, built from the data read
  output$year_ui <- renderUI({
    d <- rv$source$full; req(d); y <- range(d$years)
    tagList(sliderInput("years", NULL, min = y[1], max = y[2], value = y, step = 1, sep = "", width = "100%"),
            fluidRow(column(6, numericInput("first_year", "First", y[1], min = y[1], max = y[2] - 5, step = 1)),
                     column(6, numericInput("last_year", "Last", y[2], min = y[1] + 5, max = y[2], step = 1))))
  })
  observeEvent(input$years, {
    if (!identical(input$first_year, input$years[1])) updateNumericInput(session, "first_year", value = input$years[1])
    if (!identical(input$last_year, input$years[2])) updateNumericInput(session, "last_year", value = input$years[2])
    if (!is.null(rv$conv) && !identical(input$start_at, "custom") && !identical(as.numeric(input$years[1]), as.numeric(first_of(input$start_at))))
      updateRadioButtons(session, "start_at", selected = "custom")
  }, ignoreInit = TRUE)
  observeEvent(list(input$first_year, input$last_year), {
    req(input$first_year, input$last_year)
    if (!identical(as.numeric(input$years), as.numeric(c(input$first_year, input$last_year))))
      updateSliderInput(session, "years", value = c(input$first_year, input$last_year))
  }, ignoreInit = TRUE)
  output$index_ui <- renderUI({
    d <- rv$source$full; req(d)
    if (!length(d$indices)) return(div(class = "note", "No index in these data."))
    nm <- vapply(d$indices, function(i) i$name, "")
    checkboxGroupInput("idx_keep", "Indices to include", choices = nm, selected = nm, inline = TRUE)
  })
  output$lfd_ui <- renderUI({
    d <- rv$source$full; req(d)
    checkboxGroupInput("lfd_keep", "Length compositions to include", choices = names(d$comps), selected = names(d$comps), inline = TRUE)
  })
  output$ess_ui <- renderUI({
    d <- rv$source$full; req(d)
    tagList(lapply(names(d$comps), function(g)
      div(style = "display:inline-block; width:31%; margin-right:2%",
          numericInput(paste0("ess_", g), g, value = 1, min = 0, max = 10, step = 0.1))))
  })
  output$alk_ui <- renderUI({
    d <- rv$source$full; req(d)
    if (is.null(rv$source$inputs$alk)) return(div(class = "note", "No age-length samples in these data."))
    tagList(checkboxInput("use_alk", sprintf("Use the age-length samples (%d fish)", nrow(rv$source$inputs$alk)), TRUE),
            div(class = "note", "With the samples, growth (Linf and k, by sex) can be estimated in step 2."))
  })
  # ESS multipliers go into the fleet table (its ess_mult column, also editable in step 2)
  ess_mult <- reactive({
    d <- rv$source$full; req(d)
    m <- vapply(names(d$comps), function(g) as.numeric(input[[paste0("ess_", g)]] %||% 1), 0)
    m[is.finite(m)]
  })
  apply_ess <- function(fl) {
    m <- tryCatch(ess_mult(), error = function(e) NULL)
    for (g in intersect(names(m), fl$name)) {
      cur <- suppressWarnings(as.numeric(fl$ess_mult[fl$name == g][1]))
      if (isTRUE(all.equal(cur, m[[g]])) || (is.na(cur) && m[[g]] == 1)) next
      res <- tryCatch(FLacc::fleet_set(fl, g, ess_mult = m[[g]]), error = function(e) e)
      if (inherits(res, "error")) showNotification(paste0(g, ": ", conditionMessage(res)), type = "warning", duration = 8) else fl <- res
    }
    fl
  }
  observeEvent(ess_mult(), { req(rv$fleets); rv$fleets <- apply_ess(rv$fleets) }, ignoreInit = TRUE)

  # the data as used (rv$conv keeps it for the other steps)
  built <- reactive({
    s <- rv$source; req(s)
    inp <- s$inputs; code <- s$code
    if (isFALSE(input$use_alk) && !is.null(inp$alk)) { inp$alk <- NULL; code <- c(code, "inp$alk <- NULL   # without the age-length samples") }
    d <- if (identical(inp, s$inputs)) s$full else do.call(FLacc::flacc_data, inp)
    code <- c(code, "dat <- do.call(flacc_data, inp)")
    keep_idx <- input$idx_keep %||% vapply(d$indices, function(i) i$name, "")
    sel <- select_data(d, keep_idx, parse_years(input$index_rm), input$lfd_keep %||% names(d$comps), parse_years(input$lfd_rm))
    list(data = sel$data, code = c(code, sel$code))
  })
  first_of <- function(what) {
    d <- rv$source$full; if (is.null(d)) return(NA)
    switch(what %||% "catch", catch = min(d$years),
           index = { y <- unlist(lapply(d$indices[vapply(d$indices, function(i) i$name, "") %in% (input$idx_keep %||% character(0))],
                                          function(i) d$years[is.finite(i$obs)])); if (length(y)) min(y) else NA },
           length = { fl <- intersect(setdiff(names(d$comps), d$surveys), input$lfd_keep %||% names(d$comps))
                       y <- unlist(lapply(d$comps[fl], function(cp) d$years[rowSums(cp$obs) > 0])); if (length(y)) min(y) else NA },
           custom = input$first_year)
  }
  observeEvent(built(), {
    b <- built()
    rv$conv <- list(data = b$data, notes = rv$source$notes, code = b$code)
    rv$fleets <- apply_ess(FLacc::flacc_fleets(b$data, r$settings())); rv$pars <- NULL; rv$pars_key <- NULL
  })
  observeEvent(input$start_at, {
    req(rv$source, input$start_at != "custom")
    y <- first_of(input$start_at); yrs <- rv$source$full$years
    if (!is.finite(y)) { y <- min(yrs); showNotification("No such data in this selection: starting with the catch.", type = "warning") }
    updateNumericInput(session, "first_year", value = y)
    updateCheckboxInput(session, "spinup", value = y > min(yrs))
  }, ignoreInit = TRUE)
  output$spinup_info <- renderUI({
    req(isTRUE(input$spinup), rv$conv)
    p <- tryCatch(r$prep(), error = function(e) NULL); req(p)
    n <- FLacc::flacc_spinup_n(p$data)
    div(class = "note", sprintf("Spin-up: %d years before %s.", n, input$first_year))
  })

  # previews and plots
  output$data_preview <- renderUI({
    d <- rv$source$full
    if (is.null(d)) return(div(class = "infobox", "Choose a data source and press Read data."))
    ni <- length(d$indices); yl <- function(cp) { y <- d$years[rowSums(cp$obs) > 0]; if (length(y)) paste(range(y), collapse = "-") else "-" }
    div(class = "infobox", tags$b("Preview. "),
        sprintf("%d fleets with catch (%s) | %d %s%s | length compositions: %s%s | %d sex%s",
                length(d$fleets), paste(range(d$years), collapse = "-"), ni, if (ni == 1) "index" else "indices",
                if (ni) paste0(": ", paste(vapply(d$indices, function(i) i$name, ""), collapse = ", ")) else "",
                paste(sprintf("%s (%s)", names(d$comps), vapply(d$comps, yl, "")), collapse = ", "),
                if (!is.null(rv$source$inputs$alk)) sprintf(" | %d age-length samples", nrow(rv$source$inputs$alk)) else "",
                d$biol$nsex, if (d$biol$nsex > 1) "es" else ""))
  })
  output$catch_plot <- renderPlot({
    d <- rv$conv$data; req(d)
    df <- data.frame(year = rep(d$years, ncol(d$C)), fleet = rep(colnames(d$C), each = nrow(d$C)), catch = as.vector(d$C))
    y <- c(input$first_year %||% min(d$years), input$last_year %||% max(d$years))
    ggplot(df, aes(year, catch, fill = fleet)) + geom_col(width = 0.9) +
      annotate("rect", xmin = -Inf, xmax = y[1] - 0.5, ymin = -Inf, ymax = Inf, alpha = 0.25, fill = "grey40") +
      annotate("rect", xmin = y[2] + 0.5, xmax = Inf, ymin = -Inf, ymax = Inf, alpha = 0.25, fill = "grey40") +
      labs(x = "Year", y = "Catch", fill = NULL, caption = "Grey: years outside the model (or covered by the spin-up)") +
      theme_bw(base_size = 14) + theme(legend.position = "top")
  })
  output$catch_tab <- renderTable({
    d <- rv$conv$data; req(d)
    data.frame(fleet = colnames(d$C), first = as.integer(apply(d$C, 2, function(x) min(d$years[x > 0]))),
               last = as.integer(apply(d$C, 2, function(x) max(d$years[x > 0]))), total = format(round(colSums(d$C)), big.mark = ","),
               check.names = FALSE)
  })
  output$index_plot <- renderPlot({
    d0 <- rv$source$full; d <- rv$conv$data; req(d0, d)
    if (!length(d0$indices)) return(ggplot() + annotate("text", 0, 0, label = "No index in these data", size = 5) + theme_void())
    df <- do.call(rbind, lapply(d0$indices, function(i) {
      used <- vapply(d$indices, function(j) j$name, "") == i$name
      ob_used <- if (any(used)) d$indices[[which(used)]]$obs else rep(NA, length(d$years))
      m <- mean(i$obs, na.rm = TRUE); ok <- is.finite(i$obs)
      data.frame(index = i$name, year = d0$years[ok], y = i$obs[ok] / m, lo = (i$obs[ok] / m) * exp(-1.96 * i$se[ok]),
                 hi = (i$obs[ok] / m) * exp(1.96 * i$se[ok]), used = is.finite(ob_used[ok]))
    }))
    ggplot(df, aes(year, y, colour = index)) + geom_errorbar(aes(ymin = lo, ymax = hi), width = 0, alpha = 0.5) +
      geom_line(data = df[df$used, ]) + geom_point(aes(shape = used), size = 2.5) + scale_shape_manual(values = c(`TRUE` = 16, `FALSE` = 1), guide = "none") +
      labs(x = "Year", y = "Index / mean", colour = NULL) + theme_bw(base_size = 14) + theme(legend.position = "top")
  })
  output$lfd_plot <- renderPlot({
    d <- rv$conv$data; req(d, input$lfd_gear %in% names(d$comps))
    cp <- d$comps[[input$lfd_gear]]; ob <- cp$obs; yy <- which(rowSums(ob) > 0)
    if (!length(yy)) return(ggplot() + annotate("text", 0, 0, label = "No length samples used for this gear", size = 5) + theme_void())
    df <- do.call(rbind, lapply(yy, function(y) data.frame(year = d$years[y], len = as.numeric(colnames(ob)), p = ob[y, ] / sum(ob[y, ]))))
    m <- tapply(df$len * df$p, df$year, sum)
    ggplot(df, aes(len, p)) + geom_col(fill = "steelblue", width = diff(as.numeric(colnames(ob)))[1]) +
      geom_vline(data = data.frame(year = as.numeric(names(m)), m = m), aes(xintercept = m), colour = "firebrick", linetype = 2) +
      facet_wrap(~year) + labs(x = "Length", y = "Proportion", caption = "Dashed: mean length") +
      theme_bw(base_size = 12) + theme(axis.text.y = element_blank())
  })
  output$alk_plot <- renderPlot({
    a <- rv$source$inputs$alk
    if (is.null(a)) return(ggplot() + annotate("text", 0, 0, label = "No age-length samples in these data", size = 5) + theme_void())
    ggplot(a, aes(age, len, colour = if ("sex" %in% names(a)) sex else "all")) + geom_jitter(width = 0.15, height = 0, alpha = 0.5) +
      labs(x = "Age", y = "Length", colour = NULL) + theme_bw(base_size = 14) + theme(legend.position = "top")
  })
  output$alk_tab <- renderTable({
    a <- rv$source$inputs$alk; req(a)
    as.data.frame.matrix(table(year = a$year, gear = a$gear))
  }, rownames = TRUE, digits = 0)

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
      if (length(d$indices)) tags$p(tags$b("Indices: "), paste(vapply(d$indices, function(i) i$name, ""), collapse = ", ")),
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
