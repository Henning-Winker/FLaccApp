# The layout: left panel (steps and the Run block) and the page of each step.

app_sidebar <- function() {
  dashboardSidebar(
    width = 280,
    sidebarMenu(
      id = "step",
      menuItem("Start here", tabName = "guide", icon = icon("book-open"), selected = TRUE),
      menuItem("Input format", tabName = "format", icon = icon("file-csv")),
      menuItem("1  Data *", tabName = "data"),
      menuItem("2  Model *", tabName = "model"),
      menuItem("3  Results", tabName = "results"),
      menuItem("4  Fits and diagnostics", tabName = "diagnostics"),
      menuItem("5  Forecasts", tabName = "forecast"),
      menuItem("6  Compare runs", tabName = "compare"),
      menuItem("Download", tabName = "export")
    ),
    conditionalPanel(condition = "input.step != 'guide'",
      div(style = "padding: 4px 16px;",
        tags$p(style = "font-size:12px; color:#8aa4af;", "* required. Defaults are set for every model choice."),
        tags$hr(style = "border-color:#4b646f; margin: 8px 0;"),
        textInput("run_name", "Name this run", placeholder = "Run 1 (e.g. base)"),
        uiOutput("checklist"),
        actionButton("run", "Run model", class = "btn-primary", width = "100%",
                     style = "margin-top:10px; height:44px; font-weight:600;"),
        tags$p(style = "margin-top:8px; font-size:13px;", textOutput("run_help", inline = TRUE)),
        tags$p(style = "font-size:12px; color:#8aa4af;", textOutput("saved_line", inline = TRUE)),
        actionButton("start_over", "Start over", width = "100%",
                     style = "margin-top:10px; height:40px; background:transparent; color:#7fc0e8; border:1px solid #5d7480;")
      ))
  )
}

app_body <- function() {
  dashboardBody(
    tags$head(tags$link(rel = "stylesheet", href = "marine.css")),
    tags$head(tags$style(HTML("
      .box { border-top-color: #3c8dbc; }
      .content-wrapper { background: #ecf0f5; }
      .note { font-size: 13px; color: #555; margin-top: 6px; }
      .warnbox { border: 1px solid #f5a623; background: #fff4e0; color: #5c3b00; padding: 10px 12px; border-radius: 3px; margin: 8px 0; font-size: 14px; }
      .infobox { border: 1px solid #9cc3dc; background: #eef6fb; color: #22404f; padding: 10px 12px; border-radius: 3px; margin: 8px 0; font-size: 14px; }
      .statbox { background:#fff; border-radius:3px; box-shadow:0 1px 1px rgba(0,0,0,0.1); padding:10px 14px; margin-bottom:10px; }
      .statbox .lab { font-size:13px; color:#555; }
      .statbox .val { font-size:26px; font-weight:700; color:#333; }
      .formatbox { border: 1px dashed #b9c3c9; background: #fafbfc; padding: 10px 12px; font-size: 13px; margin-top: 10px; }
      .start { max-width: 1280px; margin: 0 auto; }
      .start .box { border-radius: 8px; }
      .guide { font-size: 15px; line-height: 1.55; }
      .guide h3 { font-size: 19px; margin-top: 18px; }
      .guide table { border-collapse: collapse; margin: 8px 0; }
      .guide th, .guide td { border: 1px solid #d8dee2; padding: 5px 9px; font-size: 13.5px; vertical-align: top; }
      .guide th { background: #f3f6f8; }
      .guide code { color: #22404f; background: #f3f6f8; }
      .lcards { display: flex; flex-direction: column; gap: 8px; }
      .lcard { display: flex; gap: 12px; align-items: center; padding: 10px 12px; border: 1px solid #e2e8f0; border-radius: 8px;
               color: #0f172a; text-decoration: none; }
      .lcard:hover, .lcard:focus { border-color: #2b5c9e; background: #f1f6fd; text-decoration: none; color: #0f172a; }
      .lcard-icon { flex: 0 0 36px; height: 36px; border-radius: 50%; background: #e8f0fb; color: #1e3a5f;
                    display: flex; align-items: center; justify-content: center; font-size: 16px; }
      .lcard-title { font-weight: 700; font-size: 14.5px; }
      .lcard-text { font-size: 13px; color: #475569; }
    "))),
    conditionalPanel(condition = "input.step != 'guide'",
      div(style = "display:flex; flex-wrap:wrap; align-items:center; justify-content:flex-end; gap:14px; margin-bottom:6px;",
          uiOutput("run_selector"), uiOutput("status_pill"))),
    tabItems(
      tabItem("guide", guide_ui()),
      tabItem("format", format_ui()),
      tabItem("data", data_ui()),
      tabItem("model", model_ui()),
      tabItem("results", results_ui()),
      tabItem("diagnostics", diagnostics_ui()),
      tabItem("forecast", forecast_ui()),
      tabItem("compare", compare_ui()),
      tabItem("export", export_ui())
    )
  )
}
