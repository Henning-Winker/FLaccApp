# FLaccApp 0.1.0 (2026-12-19)

* First version. Steps: Start here, 1 Data (SS-DL csv files via FLacc::read_ssdl(), or the emperor examples),
  2 Model (first year and spin-up, growth-type groups, recruitment, composition likelihood, steepness; fleet table and
  parameter table edited in place), Run (up to 8 runs), 3 Results, 4 Fits and diagnostics (with a retrospective),
  5 Compare runs, Download (fit, tables, time series and an R script that repeats the run).
* `flaccapp_templates()` writes blank SS-DL templates and the example files.
* Test: `tests/testthat/test-app.R` runs the app's server end to end (read, run, edit both tables, spin-up,
  compare, retrospective, download).
