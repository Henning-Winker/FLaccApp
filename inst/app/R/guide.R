# Start here: what FLacc is, the steps, links.

links <- list(
  flacc_gh = "https://github.com/Henning-Winker/FLacc",
  flacc_ug = "https://henning-winker.github.io/FLacc/",
  app_gh   = "https://github.com/Henning-Winker/FLaccApp",
  ssdl     = "https://github.com/shcaba/SS-DL-tool"
)

link_card <- function(href, icon_name, title, text) {
  tags$a(class = "lcard", href = href, target = "_blank", rel = "noopener",
    div(class = "lcard-icon", icon(icon_name)),
    div(div(class = "lcard-title", title), div(class = "lcard-text", text)))
}

marine_hero <- function(family, title, description, start_id = "go_data", art = "marine-banner.webp") {
  tags$section(class = "marine-hero",
    tags$div(class = "marine-copy",
      tags$div(class = "marine-family", family),
      tags$h1(title), tags$p(description),
      tags$div(class = "marine-actions",
        actionButton(start_id, "Start: 1 Data", icon = icon("play"), class = "marine-start"),
        tags$a(class = "marine-link", href = links$flacc_ug, target = "_blank", rel = "noopener noreferrer",
               icon("book-open"), "FLacc user guide"))),
    tags$img(class = "marine-art", src = art, alt = "", `aria-hidden` = "true"))
}

md <- function(txt) HTML(commonmark::markdown_html(txt, extensions = TRUE))

guide_ui <- function() {
  div(class = "start",
    marine_hero("Integrated stock assessment",
      "FLacc: from catch and lengths to an integrated assessment",
      paste("Fit an age-structured model to catches, abundance indices, length and age compositions,",
            "with one or two sexes, several fleets and a spin-up for series that start in a fished state.")),
    fluidRow(
      column(7, box(width = 12, title = "What FLacc does", status = "primary", div(class = "guide", md(paste(
        "FLacc is an integrated, age-structured assessment model in RTMB. With a catch series and length",
        "compositions it is an age-structured production model that also reads the length data; abundance indices",
        "and age data add information on stock size and growth. It covers the range from data-limited",
        "(catch and lengths) to the structure of Stock Synthesis assessments, and fits in seconds.",
        "",
        "The app reads catches, lengths, ages, an index and the life history from csv files (see **Input format**);",
        "the format is the SS-DL tool's, so the same files also run there. Every step calls FLacc functions, and each run can be downloaded",
        "with an R script that repeats it.", sep = "\n"))))),
      column(5, box(width = 12, title = "Links", status = "primary", div(class = "lcards",
        link_card(links$flacc_ug, "book", "FLacc user guide", "Worked examples: data-limited, age-based, integrated"),
        link_card(links$flacc_gh, "github", "FLacc on GitHub", "The R package: source, issues, installation"),
        link_card(links$app_gh, "github", "FLaccApp on GitHub", "This app"),
        link_card(links$ssdl, "table", "SS-DL tool", "The data format the app reads (J. Cope)"))))
    ),
    fluidRow(box(width = 12, title = "The steps", status = "primary", div(class = "guide", md(paste(
      "| Step | What you do | FLacc functions |",
      "|---|---|---|",
      "| 1 Data | an example (emperor, snapper, rabbitfish: simulated, with the truth) or csv files; then tabs by data type: Catch (first and last year, start with the catch, index or lengths, spin-up), Index (indices, removed values), LFD (gears, removed years, ESS multiplier by gear), ALK | `flacc_data()`, `read_ssdl()`, `flacc_cut_years()`, `plot(dat)` |",
      "| 2 Model | F method, growth estimation, growth groups, recruitment, composition likelihood; fleet table; parameter table | `flacc_settings()`, `flacc_cut_years()`, `flacc_fleets()`, `fleet_set()`, `flacc_pars()`, `par_set()` |",
      "| Run | fit the model; up to 8 runs are kept | `fit_flacc()` |",
      "| 3 Results | stock status, trajectories, selectivity, estimates; equilibrium curves, F at age, dynamic B0, fleet impact, cohorts | `plot_trj_flacc()`, `plot_kobe_flacc()`, `plot_sel_flacc()`, `flacc_dynB0()`, `flacc_partial_impact()` |",
      "| 4 Fits and diagnostics | fits to indices and lengths, residuals, runs tests, retrospective, hindcasts, scorecard, jitter, R0 profile | `plot_index_flacc()`, `plot_runs_flacc()`, `flacc_retro()`, `flacc_jitter()`, `flacc_profile()` |",
      "| 5 Forecasts | constant F (fractions of Fmsy) or catch, with uncertainty; final-year table and Kobe matrix | `flacc_project()`, `flacc_fwdtable()`, `flacc_kobematrix()` |",
      "| 6 Compare runs | trajectories of several runs | `plot_compare_flacc()` |",
      "| Download | fit, tables, time series and an R script | `flacc_ts()`, `saveRDS()` |",
      "",
      "**Short series.** When the catch series starts after fishing began (or you start the model when the length",
      "data start), switch on the **spin-up** in step 1: the model adds a few years before the first data year in",
      "which fishing rises from the unfished state, instead of assuming the stock was unfished in the first year.",
      sep = "\n")))))
  )
}

guide_server <- function(input, output, session, rv, r) {
  observeEvent(input$go_data, updateTabItems(session, "step", "data"))
}
