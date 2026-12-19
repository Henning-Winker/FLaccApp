#' Copy the data templates and example files
#'
#' Writes the csv files that the app reads to a folder. They are in the format of the SS-DL tool (Stock Synthesis
#' data-limited), read by `FLacc::read_ssdl()`:
#'
#' * `Catches.csv`: `Year`, then one column per fleet.
#' * `Lengths.csv`: `Year, Month, Fleet, Sex, Nsamps`, then one column per length bin (lower limit, cm). Fleet
#'   numbers above the number of catch fleets are surveys; sex 0 unsexed, 1 females, 2 males.
#' * `Ages.csv` (optional): `Year, Month, Fleet, Sex, Ageing_error, Lbin_low, Lbin_hi, Nsamps`, then one column per
#'   age; `Lbin_low = -1` for age compositions, else conditional age at length.
#' * `Index.csv` (optional): `Year, Month, Fleet, Index, CV, Label`.
#' * `Life history file.csv`: `Parameter, Female, Male` (M, Linf, k, t0, CV, L50%, L95%, W-L a, W-L b).
#'
#' The folder `templates` holds blank files with these headers; `emperor` a simulated reef emperor (FLOSS reef
#' fishery: three fleets, a survey, catch from 1971, indices and lengths).
#'
#' @param dir folder to write to.
#' @return the paths of the files written, invisibly.
#' @export
#' @examples
#' flaccapp_templates(tempdir())
flaccapp_templates <- function(dir = ".") {
  src <- system.file("app", "templates", package = "FLaccApp")
  if (!nzchar(src)) stop("templates not found: reinstall FLaccApp", call. = FALSE)
  dir.create(dir, showWarnings = FALSE, recursive = TRUE)
  ok <- file.copy(list.files(src, full.names = TRUE), dir, recursive = TRUE, overwrite = TRUE)
  invisible(file.path(dir, list.files(src)))
}
