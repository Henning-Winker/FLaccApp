# FLaccApp

A step-by-step Shiny app for [FLacc](https://github.com/Henning-Winker/FLacc), an integrated, age-structured stock
assessment model in RTMB that fits catches, abundance indices, length and age compositions, with one or two sexes and
several fleets. FLaccApp covers the data-limited to data-moderate range: catch and lengths, with or without an index,
and short series that start in a fished state (spin-up).

Data are read from csv files (catches, lengths, optional ages and index, life history), explained on the app's
**Input format** page. The format is the one of the [SS-DL tool](https://github.com/shcaba/SS-DL-tool) (Stock Synthesis
data-limited, J. Cope), so the same files also run there.

## Install and start

```r
install.packages("remotes")
remotes::install_github("Henning-Winker/FLacc")
remotes::install_github("Henning-Winker/FLaccApp")
FLaccApp::run_app()
```

## Steps

| Step | What you do | FLacc functions |
|---|---|---|
| 1 Data | an example (emperor, snapper with two sexes, seasonal rabbitfish; simulated, from FLacc) or csv files (`Catches.csv`, `Lengths.csv`, `Ages.csv`, `Index.csv`, `Life history file.csv`); then tabs by data type: Catch (first and last year, start with catch, index or lengths, spin-up), Index (indices, removed values), LFD (gears, removed years, ESS multiplier by gear), ALK | `flacc_data()`, `read_ssdl()`, `flacc_cut_years()` |
| 2 Model | F method, growth estimation, growth-type groups, recruitment, composition likelihood, steepness; the fleet table and the parameter table, edited in place | `flacc_cut_years()`, `flacc_fleets()`, `fleet_set()`, `flacc_pars()`, `par_set()` |
| Run | fit; up to 8 runs are kept | `fit_flacc()` |
| 3 Results | status (SSB/SSB0, SSB/SSBmsy, F/Fmsy), trajectories, Kobe plot, selectivity, estimates; equilibrium curves, F at age, dynamic B0, fishing impact by fleet, cohorts, sex ratio | `flacc_ts()`, `plot_kobe_flacc()`, `plot_sel_flacc()`, `flacc_dynB0()`, `flacc_partial_impact()` |
| 4 Fits and diagnostics | index and mean-length fits, runs tests, length compositions, residuals, retrospective with Mohn's rho, hindcasts (MASE), the ss3diags2 scorecard, jitter, likelihood profile over R0 | `plot_index_flacc()`, `plot_runs_flacc()`, `flacc_retro()`, `flacc_jitter()`, `flacc_profile()` |
| 5 Forecasts | constant F as fractions of Fmsy or constant catch, with uncertainty from parameter draws; final-year probabilities and the Kobe matrix | `flacc_project()`, `flacc_fwdtable()`, `flacc_kobematrix()` |
| 6 Compare runs | trajectories and a summary table | `plot_compare_flacc()` |
| Download | `fit.rds`, time series, parameter table, the fleet and parameter tables, and `run.R`, a script that repeats the run | |

`FLaccApp::flaccapp_templates("my_folder")` writes blank csv templates and the example files.

## Example data

A simulated reef emperor (*Lethrinus mahsena*) from the FLOSS `reef_3fleets` operating model: three fleets (traps,
gillnet, linefish) with catch from 1971, a survey index and lengths from 2001, fleet lengths and CPUE from 2011-2021.
The simulated truth is in `templates/emperor/truth.csv`, so the app's estimates can be checked.

## Status

Version 0.1.0, development. It needs the FLacc development version with `read_ssdl()`, the fleet and parameter
tables (`fleet_set()`, `par_set()`) and the spin-up.

## Licence

GPL (>= 3). Copyright FAO.
