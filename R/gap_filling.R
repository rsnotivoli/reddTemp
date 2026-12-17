#' Gap Filling / Reconstruction of Climate Series
#'
#' @description
#' Fills the gaps of daily maximum and minimum temperature matrices and computes a
#' complete series of reference values (RV) for every station, using neighbouring
#' stations and static covariates.
#'
#' @details
#' The method is that of STEAD 2019 (Serrano-Notivoli et al., 2019):
#' \enumerate{
#'   \item \strong{Neighbours:} every other station, ranked by distance (coordinates
#'         projected to km). A station is never a predictor of itself in the daily
#'         regressions.
#'   \item \strong{Monthly references:} monthly mean and SD from a mixed model of the
#'         whole network (covariates + random year), refined by a local regression on
#'         the \code{n_neibs} nearest neighbours with data, the mixed-model value and the
#'         station's own monthly statistics when the month has data.
#'   \item \strong{Daily reference values and uncertainty:} for every day and station, a
#'         multiple linear regression on the \code{n_neibs} nearest neighbours with data
#'         that day plus the station's smooth daily climatology as pseudo-observation. The
#'         uncertainty is the residual standard error of that regression.
#'   \item \strong{Standardisation:} the predictions are rescaled to the mean and SD of
#'         the station's monthly references with smooth daily curves (STEAD 2019 did it
#'         month by month, which produced steps between months). This restores the
#'         day-to-day variability lost by the regression.
#'   \item \strong{Station offset} (\code{station_offset = TRUE}): the mean difference
#'         between the station's observations and its reference values, for that month
#'         and for the same calendar month in all years, is added, so filled values keep
#'         the station's local climate.
#'   \item \strong{Gap filling:} observations are kept; RVs fill the \code{NA}s.
#'   \item \strong{Physical consistency:} if TMAX < TMIN after filling, values are swapped.
#' }
#' In tests that hid 10 % of whole station-months and 10 % of single days of a real
#' network, standardisation and the station offset reduced the error of the filled
#' values from 1.37 to 0.97 °C (TMAX, whole months) and from 1.40 to 0.86 °C (single
#' days).
#'
#' \strong{Independence of the reference values.} By default the reference values of a
#' station use its own observations (monthly statistics, station offset), which is
#' desirable for filling gaps but makes them not independent of the station. For
#' validation (for example with \code{\link{calculate_validation_stats}}) use
#' \code{cv_folds = 10}: the stations are split into folds, the mixed model of each
#' fold is fitted without its stations, and neither the station's own monthly
#' statistics nor the offset are used, so the RV of a station never uses its own data.
#' That validation therefore measures the worst case, a station without any data.
#'
#' @param data_list A list (usually the output of \code{\link{quality_control}}) with
#'   \code{tmax}, \code{tmin}, \code{meta}, \code{covars} and \code{dates}.
#' @param n_neibs Integer. Number of nearest neighbours with data used in the
#'   regressions (default 15).
#' @param ncpu Integer. Number of threads (default 1).
#' @param min_neibs Integer. Minimum neighbours with data for a daily value (default 5).
#' @param min_days_month Integer. Minimum days for a station-month to enter the
#'   monthly climatology (default 20).
#' @param cv_folds Integer. 0 (default) for gap filling; a value such as 10 for
#'   independent reference values (validation).
#' @param station_offset Logical. Add the station's own offset to the reference
#'   values (default \code{TRUE}; ignored with \code{cv_folds > 0}).
#' @param verbose Logical. Print progress messages.
#'
#' @return An object of class \code{reddtemp_rec}: a list with
#'   \itemize{
#'     \item \code{rec_tmax}, \code{rec_tmin}: gap-filled matrices.
#'     \item \code{rv_tmax}, \code{rv_tmin}: reference values for every day.
#'     \item \code{unc_tmax}, \code{unc_tmin}: residual standard error of each daily regression.
#'     \item \code{dates}, \code{meta}: inherited from the input.
#'   }
#'   All values are rounded to one decimal. The attribute \code{"cv_folds"} records
#'   how the RVs were computed.
#' @examples
#' d <- simulate_climate_data(n_stations = 60, start = "2001-01-01", end = "2001-12-31")
#' rec <- gap_filling(d, verbose = FALSE)
#' rec
#' @references Serrano-Notivoli, R., Beguería, S. and de Luis, M. (2019). STEAD: a
#'   high-resolution daily gridded temperature dataset for Spain. Earth System
#'   Science Data, 11, 1171-1188. \doi{10.5194/essd-11-1171-2019}
#' @export
gap_filling <- function(data_list, n_neibs = 15, ncpu = 1, min_neibs = 5, min_days_month = 20,
                        cv_folds = 0, station_offset = TRUE,
                        verbose = getOption("reddTemp.verbose", TRUE)) {
  data_list <- .as_reddtemp_data(data_list)
  .msg(verbose, "==================================================")
  .msg(verbose, "   STARTING GAP FILLING / RECONSTRUCTION          ")
  .msg(verbose, "==================================================")
  cv_folds <- as.integer(cv_folds)
  if (cv_folds == 1L || cv_folds < 0L) stop("'cv_folds' must be 0 or at least 2.", call. = FALSE)
  .msg(verbose, sprintf(">> Computing spatial neighbour pool (target: %d neighbours)...", n_neibs))
  ctx <- .spatial_context(data_list)
  nthr <- .nthreads(ncpu)

  reconstruct_var <- function(mat_obs, var_name) {
    .msg(verbose, paste0(">> Processing Variable: ", var_name))
    .msg(verbose, "   1. Computing Monthly Reference Values...")
    refs <- .calc_monthly_refs(mat_obs, ctx, k = n_neibs, min_days = min_days_month, ncpu = nthr,
                               cv_folds = cv_folds, use_self = TRUE)
    .report_skipped(refs, verbose)
    .msg(verbose, "   2. Computing Daily RVs and Uncertainty...")
    res <- .calc_daily_rv(mat_obs, refs, ctx, k = n_neibs, min_valid = min_neibs, ncpu = nthr,
                          unc = TRUE)
    # STEAD 2019: predictions rescaled to the station's monthly references
    res$pred <- .rescale_rv(res$pred, refs, ctx$mp, nthr)
    if (cv_folds == 0L && station_offset) {
      res$pred <- res$pred + .station_offset(mat_obs, res$pred, ctx$mp, ncpu = nthr)
    }
    mat_rec <- mat_obs
    idx_missing <- is.na(mat_rec) & !is.na(res$pred)
    n_filled <- sum(idx_missing)
    if (n_filled > 0) {
      mat_rec[idx_missing] <- res$pred[idx_missing]
      .msg(verbose, sprintf("   3. Filled %d gaps (%.2f%% of total data).", n_filled,
                            100 * n_filled / length(mat_rec)))
    } else {
      .msg(verbose, "   3. No gaps filled (Complete dataset or no RVs available).")
    }
    dimnames(res$pred) <- dimnames(res$unc) <- dimnames(mat_obs)
    list(rec = mat_rec, rv = res$pred, unc = res$unc)
  }

  res_tmax <- reconstruct_var(data_list$tmax, "TMAX")
  res_tmin <- reconstruct_var(data_list$tmin, "TMIN")

  .msg(verbose, ">> Checking Physical Consistency (TMAX >= TMIN)...")
  sw <- .swap_incoherent(res_tmax$rec, res_tmin$rec, verbose)

  out <- list(
    rec_tmax = round(sw$tx, 1),
    rec_tmin = round(sw$tn, 1),
    rv_tmax = round(res_tmax$rv, 1),
    rv_tmin = round(res_tmin$rv, 1),
    unc_tmax = round(res_tmax$unc, 1),
    unc_tmin = round(res_tmin$unc, 1),
    dates = data_list$dates,
    meta = data_list$meta
  )
  attr(out, "cv_folds") <- cv_folds
  class(out) <- "reddtemp_rec"
  out
}
