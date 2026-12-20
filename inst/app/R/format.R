# Input format: the csv files the app reads, with the first rows of the emperor example.

format_ui <- function() {
  ex <- function(f, cols = NULL, n = 4) {
    p <- file.path(app_file("templates", "emperor"), f)
    if (!file.exists(p)) return(NULL)
    d <- utils::read.csv(p, check.names = FALSE, nrows = n)
    if (!is.null(cols)) d <- d[, seq_len(min(cols, ncol(d))), drop = FALSE]
    tags$div(style = "overflow-x:auto;", tableOutput_static(d))
  }
  tagList(
    fluidRow(box(width = 12, title = "Input format", status = "primary",
      p("The app reads up to five csv files: catches and lengths are needed, ages and an index are optional, and the",
        "life history is needed. Files are plain comma-separated tables with a header row; lengths in cm, catch in",
        "weight (any unit, the same for all fleets). The format is the one of the SS-DL tool (Stock Synthesis",
        "data-limited), so the same files also run there. The emperor example below is in",
        tags$b("Download templates and example files"), "(step 1)."),
      tags$ul(
        tags$li(tags$b("Fleets"), " are numbered 1, 2, ... in the order of the catch columns. Numbers after the last catch",
                " fleet are surveys (no catch of their own); their name comes from the index file's Label."),
        tags$li(tags$b("Sex"), " (lengths and ages): 0 unsexed, 1 females, 2 males, 3 females and males in one row (the",
                " female bins first, then the male bins)."),
        tags$li(tags$b("Month"), " is when the sample or index was taken (1-12); fleets sampled through the year use any month,",
                " surveys the month of the survey."),
        tags$li("Leave optional files out rather than uploading empty ones.")))),
    fluidRow(
      box(width = 6, title = "Catches.csv (required)", status = "primary",
        p("One row per year: ", tags$code("Year"), ", then one column per fleet with the catch in weight."),
        ex("Catches.csv")),
      box(width = 6, title = "Index.csv (optional)", status = "primary",
        p(tags$code("Year, Month, Fleet, Index, CV, Label"), ": the index value, its CV (as SE of the log index),",
          "and a name. A fleet number of a catch fleet makes a CPUE; a higher number a survey."),
        ex("Index.csv"))),
    fluidRow(box(width = 12, title = "Lengths.csv (required)", status = "primary",
      p(tags$code("Year, Month, Fleet, Sex, Nsamps"), ", then one column per length bin, named by its lower limit (cm),",
        "with the numbers measured. Nsamps is the sample size used in the likelihood (often the number of trips or",
        "hauls, capped by the app)."),
      ex("Lengths.csv", cols = 14))),
    fluidRow(
      box(width = 6, title = "Ages.csv (optional)", status = "primary",
        p(tags$code("Year, Month, Fleet, Sex, Ageing_error, Lbin_low, Lbin_hi, Nsamps"), ", then one column per age.",
          tags$code("Lbin_low = -1"), " makes a row an age composition; otherwise it holds the ages of the fish in the",
          "length bin from Lbin_low to Lbin_hi (conditional age at length, read as age-length samples).")),
      box(width = 6, title = "Life history file.csv (required)", status = "primary",
        p(tags$code("Parameter, Female, Male"), ": natural mortality, von Bertalanffy Linf, k and t0, CV of length at age,",
          "length at 50% and 95% maturity, and the weight-length a and b (weight from length in cm). A Male column with",
          "values makes a two-sex model."),
        ex("Life history file.csv", n = 12))),
    fluidRow(box(width = 12, title = "Set in the app, not in the files", status = "primary",
      p("Steepness, recruitment SD and the maximum age (step 1), the selectivity form of each gear and everything else",
        "about the model (step 2).")))
  )
}

# a static table from a data frame (shiny's tableOutput needs a server; this is plain HTML)
tableOutput_static <- function(d) {
  HTML(paste0("<table class='table table-condensed' style='font-size:12px;width:auto;'>",
              "<thead><tr>", paste0("<th>", htmltools::htmlEscape(names(d)), "</th>", collapse = ""), "</tr></thead><tbody>",
              paste0(apply(d, 1, function(r) paste0("<tr>", paste0("<td>", htmltools::htmlEscape(trimws(format(r))), "</td>", collapse = ""), "</tr>")),
                     collapse = ""), "</tbody></table>"))
}
