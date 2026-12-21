# The app's server logic, headless: read the example, run, edit the tables, rerun, compare, download.
test_that("the app runs the emperor example end to end", {
  skip_if_not_installed("FLacc")
  dir <- system.file("app", package = "FLaccApp")
  if (!nzchar(dir)) dir <- testthat::test_path("..", "..", "inst", "app")
  shiny::testServer(dir, {
    session$setInputs(step = "data", data_src = "emperor", ngtg = "1", rec_devs = "penalised", obs_model = "mn",
                      F_method = "parameter", est_growth = FALSE, start_at = "catch", index_rm = "", lfd_rm = "",
                      est_h = FALSE, est_sigR = FALSE, spinup = FALSE, run_name = "")
    session$setInputs(read_data = 1)
    expect_false(is.null(rv$conv))
    expect_equal(rv$conv$data$fleets, c("traps", "gillnet", "linefish"))
    session$setInputs(first_year = min(rv$conv$data$years), last_year = max(rv$conv$data$years))
    session$setInputs(run = 1)
    expect_length(rv$runs, 1)
    f <- rv$runs[[1]]$fit
    expect_equal(f$opt$convergence, 0)
    dep <- tail(f$report$SSB, 1) / f$report$SSB0
    expect_gt(dep, 0.3); expect_lt(dep, 0.7)

    # fleet table edit: shared q for the CPUE indices (row of cpue_gillnet, column q_group)
    v <- as.data.frame(unclass(rv$fleets))
    session$setInputs(fleet_tbl_cell_edit = list(row = match("cpue_gillnet", v$name), col = match("q_group", names(v)) - 1, value = "cpue"))
    expect_equal(rv$fleets$q_group[rv$fleets$name == "cpue_gillnet"], "cpue")

    # parameter table: build, fix the gillnet mode
    session$setInputs(pars_build = 1)
    expect_true(nrow(rv$pars) > 5)
    pv <- rv$pars
    session$setInputs(par_tbl_cell_edit = list(row = match("sel.gillnet.mode", pv$name), col = 3, value = "FALSE"))
    expect_true(rv$pars$set[rv$pars$name == "sel.gillnet.mode"])
    session$setInputs(run_name = "fixed mode", run = 2)
    expect_length(rv$runs, 2)
    p2 <- FLacc::flacc_pars(rv$runs[[2]]$fit)
    expect_equal(p2$est[p2$name == "sel.gillnet.mode"], "FALSE")

    # short series with spin-up
    session$setInputs(first_year = 2001, spinup = TRUE, run_name = "2001 spin-up", run = 3)
    expect_length(rv$runs, 3)
    expect_true(min(rv$runs[[3]]$fit$data$years) < 2001)

    # catch and fleet lengths only (no index, no survey lengths), survey years removed, ESS of traps halved
    session$setInputs(idx_keep = character(0), lfd_keep = c("traps", "gillnet", "linefish"), lfd_rm = "gillnet: 2015-2016", ess_traps = 0.5)
    expect_length(rv$conv$data$indices, 0)
    expect_equal(sum(rv$conv$data$comps$survey$obs), 0)
    expect_equal(sum(rv$conv$data$comps$gillnet$obs[c("2015", "2016"), ]), 0)
    expect_equal(as.numeric(rv$fleets$ess_mult[rv$fleets$name == "traps"]), 0.5)
    session$setInputs(first_year = 2001, spinup = TRUE, run_name = "catch + lengths", run = 4)
    expect_length(rv$runs, 4)
    expect_match(rv$runs[[4]]$use, "indices: none; lengths: traps, gillnet, linefish")
    session$setInputs(idx_keep = c("cpue_traps", "cpue_gillnet", "cpue_linefish", "survey"), lfd_keep = c("traps", "gillnet", "linefish", "survey"),
                      lfd_rm = "", ess_traps = 1, first_year = min(rv$conv$data$years), spinup = FALSE)

    # outputs render
    session$setInputs(trj_type = c("SSB/SSB0", "F"), cmp_runs = c("Run 1", "fixed mode", "2001 spin-up", "catch + lengths"),
                      cmp_type = c("SSB", "F"), len_gear = "linefish")
    expect_type(output$cmp_tbl, "character")
    expect_true(nchar(output$res_boxes$html) > 50)

    # retrospective of the run shown, then the download
    session$setInputs(retro_run = 1)
    expect_length(rv$retro[[rv$runs[[rv$cur]]$name]], 6)
    rho <- output$retro_rho$html
    expect_match(rho, "Mohn's rho: SSB [-+]0\\.[0-9]+, F [-+]")
    # more results, hindcasts and scorecard, jitter, profile, forecasts
    for (k in c("eq", "dynB0", "impact")) { session$setInputs(more_plot = k); expect_true(length(output$more_plot_out$src) > 0) }
    if (requireNamespace("ss3diags2", quietly = TRUE)) expect_true(nchar(output$score_tbl) > 100)
    session$setInputs(jit_run = 1)
    expect_true(nrow(as.data.frame(rv$jitter[[rv$runs[[rv$cur]]$name]])) >= 6)
    session$setInputs(fc_type = "fmsy", fc_levels = "0, 1", fc_years = 5, fc_draws = 50, fc_run = 1)
    pj <- rv$forecast[[rv$runs[[rv$cur]]$name]]
    expect_false(is.null(pj))
    expect_equal(nrow(as.data.frame(FLacc::flacc_fwdtable(pj))), 2)
    expect_true(nchar(output$fc_tbl) > 100)

    zf <- output$dl_run
    expect_true(file.exists(zf))
    ff <- zip::zip_list(zf)$filename
    expect_true(all(c("fit.rds", "timeseries.csv", "parameters.csv", "run.R") %in% ff))
    expect_true(any(grepl("readRDS(system.file(\"extdata\", \"emperor.rds\"", readLines(unz(zf, "run.R")), fixed = TRUE)))
  })
})

test_that("the snapper and rabbitfish examples read", {
  skip_if_not_installed("FLacc")
  dir <- system.file("app", package = "FLaccApp")
  if (!nzchar(dir)) dir <- testthat::test_path("..", "..", "inst", "app")
  shiny::testServer(dir, {
    session$setInputs(data_src = "snapper", ngtg = "1", rec_devs = "penalised", obs_model = "mn", F_method = "parameter",
                      start_at = "catch", est_h = FALSE, est_sigR = FALSE, spinup = FALSE, run_name = "")
    session$setInputs(read_data = 1)
    expect_equal(rv$conv$data$biol$nsex, 2)
    session$setInputs(use_alk = TRUE, est_growth = TRUE)
    expect_equal(r$settings()$est_growth, c("linf", "k"))
    session$setInputs(data_src = "rabbitfish", read_data = 2)
    expect_equal(r$settings()$nseason, 4)
    expect_false(is.null(r$prep()$data))
  })
})
