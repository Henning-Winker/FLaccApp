# Built-in examples (simulated stocks shipped with FLacc, with the truth) and the data options of step 1.
# Each source gives FLacc inputs (the arguments of flacc_data()), example settings, the truth if known, and the R code
# that reads it (for the download script).

example_choices <- c("Emperor: catch, survey index, fleet and survey lengths" = "emperor",
                     "Snapper: two sexes, sexed and unsexed lengths, age-length samples" = "snapper",
                     "Rabbitfish: four seasons" = "rabbitfish",
                     "CSV files" = "upload")

load_example <- function(name) {
  f <- system.file("extdata", paste0(name, ".rds"), package = "FLacc")
  if (!nzchar(f)) stop("the example data are not in this FLacc version: update FLacc")
  x <- readRDS(f)
  tr <- data.frame(year = x$truth$year, quant = "SSB/SSB0", value = x$truth$B_B0)   # the simulated truth
  rd <- sprintf("x <- readRDS(system.file(\"extdata\", \"%s.rds\", package = \"FLacc\"))", name)
  if (name == "snapper") {
    lhF <- c(as.list(x$lh$F), s = x$lh$s, sigR = x$lh$sigR, tmax = x$lh$tmax)
    lhM <- c(as.list(x$lh$M), s = x$lh$s, sigR = x$lh$sigR, tmax = x$lh$tmax)
    inp <- list(catch = x$catch, lfd = x$lfd, lhpar = list(F = lhF, M = lhM), alk = x$alk,
                sel_fun = c(traps = "dsnormal", gillnet = "normal", linefish = "logistic", survey = "logistic"),
                surveys = "survey",
                timing = list(traps = "continuous", gillnet = "continuous", linefish = "continuous", survey = 0),
                indices = list(survey = x$index), index.sel = c(survey = "survey"), index.time = c(survey = 0))
    code <- c(rd,
      "lhF <- c(as.list(x$lh$F), s = x$lh$s, sigR = x$lh$sigR, tmax = x$lh$tmax)",
      "lhM <- c(as.list(x$lh$M), s = x$lh$s, sigR = x$lh$sigR, tmax = x$lh$tmax)",
      "inp <- list(catch = x$catch, lfd = x$lfd, lhpar = list(F = lhF, M = lhM), alk = x$alk,",
      "            sel_fun = c(traps = \"dsnormal\", gillnet = \"normal\", linefish = \"logistic\", survey = \"logistic\"),",
      "            surveys = \"survey\", timing = list(traps = \"continuous\", gillnet = \"continuous\", linefish = \"continuous\", survey = 0),",
      "            indices = list(survey = x$index), index.sel = c(survey = \"survey\"), index.time = c(survey = 0))")
    return(list(inputs = inp, settings = list(), truth = tr, code = code, est_growth = TRUE))
  }
  st <- x$settings %||% list()
  list(inputs = x$inputs, settings = st, truth = tr,
       code = c(rd, "inp <- x$inputs"),
       est_growth = FALSE)
}

# data options: which data are used
data_use_choices <- c("All data" = "all", "No index (keep the survey lengths)" = "noindex",
                      "Catch and fleet lengths only (no survey)" = "cl")

subset_inputs <- function(inp, use = "all", alk = TRUE, settings = list()) {
  code <- character(0)
  if (use %in% c("noindex", "cl") && length(inp$indices)) {
    inp[c("indices", "index.sel", "index.units", "index.time", "index.var")] <- NULL
    code <- c(code, "inp[c(\"indices\", \"index.sel\", \"index.units\", \"index.time\")] <- NULL   # no index")
  }
  s <- setdiff(inp$surveys, names(settings$comp_fleet))   # true surveys (seasonal fleet samples stay)
  if (use == "cl" && length(s)) {
    inp$lfd <- inp$lfd[setdiff(names(inp$lfd), s)]
    for (k in c("sel_fun", "timing", "ess")) if (!is.null(inp[[k]])) inp[[k]] <- inp[[k]][setdiff(names(inp[[k]]), s)]
    inp$surveys <- setdiff(inp$surveys, s); if (!length(inp$surveys)) inp$surveys <- NULL
    code <- c(code, sprintf("svy <- %s   # no survey: drop its lengths", paste(deparse(s), collapse = "")),
              "inp$lfd <- inp$lfd[setdiff(names(inp$lfd), svy)]",
              "for (k in c(\"sel_fun\", \"timing\", \"ess\")) if (!is.null(inp[[k]])) inp[[k]] <- inp[[k]][setdiff(names(inp[[k]]), svy)]",
              "inp$surveys <- setdiff(inp$surveys, svy); if (!length(inp$surveys)) inp$surveys <- NULL")
  }
  if (!alk && !is.null(inp$alk)) {
    inp$alk <- NULL
    code <- c(code, "inp$alk <- NULL   # without the age-length samples")
  }
  list(inputs = inp, code = code)
}

# first years of the data, for the start-year options
data_first_years <- function(inp, d) {
  yi <- if (length(inp$indices)) min(unlist(lapply(inp$indices, function(x) x$year))) else NA
  yl <- function(q) {
    if (is.list(q) && !methods::is(q, "FLQuant")) q <- q[[1]]
    y <- if (methods::is(q, "FLQuant")) as.numeric(dimnames(q)$year)[apply(q@.Data, 2, sum) > 0]
         else as.numeric(colnames(q))[colSums(q) > 0]
    if (length(y)) min(y) else NA
  }
  fl <- setdiff(names(inp$lfd), inp$surveys)
  c(catch = min(d$years), index = yi, length = suppressWarnings(min(vapply(inp$lfd[fl], yl, 0), na.rm = TRUE)))
}
