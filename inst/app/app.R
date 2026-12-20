# FLacc Shiny app: entry point. Start it with FLaccApp::run_app().
# Shiny loads every file in the R/ folder next to this file before it runs (one file per step).

library(shiny)
library(shinydashboard)
library(ggplot2)
library(FLacc)

ui <- dashboardPage(
  skin = "blue",
  dashboardHeader(title = "FLacc", titleWidth = 280),
  app_sidebar(),
  app_body()
)

server <- function(input, output, session) {
  # rv: the app's shared state. conv = the data read (FLacc::read_ssdl()), fleets / pars = the edited tables,
  # runs = saved runs (each with its fit and the inputs that made it), cur = the run shown; retro, jitter, profile and
  # forecast hold those results by run name.
  rv <- reactiveValues(conv = NULL, source = NULL, truth = NULL, ex_settings = NULL, src = NULL, fleets = NULL, pars = NULL, pars_key = NULL,
                       runs = list(), cur = 0, retro = list(), jitter = list(), profile = list(),
                       forecast = list(), reset_n = 0)
  r <- make_reactives(input, rv)

  guide_server(input, output, session, rv, r)
  data_server(input, output, session, rv, r)
  model_server(input, output, session, rv, r)
  run_server(input, output, session, rv, r)
  results_server(input, output, session, rv, r)
  diagnostics_server(input, output, session, rv, r)
  forecast_server(input, output, session, rv, r)
  compare_server(input, output, session, rv, r)
  export_server(input, output, session, rv, r)
}

shinyApp(ui, server)
