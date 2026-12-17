#' Master Quality Control Function for Climate Series
#'
#' @description
#' Executes the complete quality control (QC) pipeline for daily maximum and
#' minimum temperature datasets, following the method of STEAD (Serrano-Notivoli
#' et al., 2019).
#'
#' @details
#' \enumerate{
#'   \item \strong{Basic quality control:}
#'     \itemize{
#'       \item \emph{Range checks:} removes values outside physically plausible limits
#'         (by default, TMAX outside -30, 50 °C and TMIN outside -35, 40 °C).
#'       \item \emph{Consistency:} swaps TMAX and TMIN on days where TMAX < TMIN
#'         (STEAD 2019; \code{swap_incoherent = FALSE} removes both values instead).
#'       \item \emph{Data availability:} removes station-months with fewer than
#'         \code{minvals} valid days.
#'       \item \emph{Flat lines:} removes station-months with zero variance in TMAX, TMIN
#'         or the diurnal range, or with TMAX = TMIN on every day.
#'     }
#'   \item \strong{Reference values:} each station-day is predicted by a regression on
#'     the covariates of its \code{n_neibs} nearest neighbours with data that day (the
#'     station itself is never used), with the station's monthly reference as an extra
#'     pseudo-observation. The monthly reference combines a mixed model of the whole
#'     network, the neighbours and the station's own monthly statistics. The
#'     predictions are then rescaled to the mean and SD of the monthly reference
#'     (the "standardised predictions" of STEAD 2019), with smooth daily curves so
#'     that there are no steps between months.
#'   \item \strong{Deep quality control} (\code{cor_method = "stead2019"}, default):
#'     \enumerate{
#'       \item \emph{Correlation check:} for each station-month, the correlation
#'         between observations and reference values is compared with that of the
#'         \code{n_neibs} nearest neighbours, z = (r - median) / (q90 - q10) with the
#'         spread floored at 0.1. The month is removed (flag 2) if r <= 0, or if the
#'         correlation is not significant (p >= 0.05) and z <= \code{qnorm(alpha_cor)}.
#'       \item \emph{Daily differences (iterative):} the difference observation -
#'         reference is compared with the other days of the same station-month (Zt,
#'         median and IQR without the day itself) and with the \code{n_neibs} nearest
#'         neighbours that day (Zs, median and IQR), both in IQR units with the IQR
#'         floored at 0.5 °C. A value is removed (flag 1) if |(Zt + Zs) / 2| exceeds
#'         \code{qnorm(1 - alpha)} when TMAX and TMIN were both observed that day, or
#'         \code{qnorm(1 - alpha / 5)} when only one of them was. References are
#'         recomputed and the check is repeated until nothing is removed.
#'       \item \emph{Final correlation check}, as in 1.
#'     }
#'     With \code{cor_method = "fisher"} an alternative correlation check is used
#'     instead (day-to-day anomalies, Fisher transform, prediction interval
#'     against the neighbours, one-sided p < \code{alpha_cor}), after the daily
#'     check, followed by another daily pass if months were removed.
#' }
#' \strong{Observations are never modified} (except the swap of incoherent days): the
#' output keeps the original values of everything that passed the QC. As in STEAD
#' 2019, homogenisation is applied to the reference values (rescaled to each
#' station's monthly references), not to the observations.
#' \code{\link{homogenize_observations}} returns homogenised observations if needed.
#'
#' With the defaults (\code{alpha = 5e-6}) the thresholds are those of STEAD
#' 2019, about 6 SD for errors that are normally distributed. In tests with
#' injected errors they removed 0.03 % of good values in a synthetic network and
#' detected 93 % of errors of 6-10 °C and all errors above 10 °C;
#' \code{\link{calibrate_qc}} repeats the test on your own data.
#'
#' From the second iteration on, daily reference values are updated exactly instead
#' of being recomputed: only the days where data were removed are recalculated.
#'
#' @param data_list A list (usually created by \code{\link{load_climate_data}}) with
#'   \code{tmax}, \code{tmin}, \code{dates}, \code{meta} and \code{covars}.
#' @param n_neibs Integer. Number of nearest neighbours with data used by the
#'   regressions and by the spatial checks (default 15).
#' @param ncpu Integer. Number of threads (default 1).
#' @param alpha Numeric. Probability threshold of the daily check: values are
#'   removed above \code{qnorm(1 - alpha)} IQR units when TMAX and TMIN were both
#'   observed, and above \code{qnorm(1 - alpha / 5)} when only one was (default
#'   5e-6, the STEAD 2019 thresholds). Lower values remove fewer values.
#' @param tol Numeric. Stop iterating when the proportion of values removed in one
#'   iteration falls below \code{tol} (default 0: iterate until nothing is removed).
#' @param ... Arguments passed to the basic QC:
#'   \itemize{
#'     \item \code{tmax_range}: valid (min, max) range for TMAX (default \code{c(-30, 50)}).
#'     \item \code{tmin_range}: valid (min, max) range for TMIN (default \code{c(-35, 40)}).
#'     \item \code{minvals}: minimum valid days per station-month (default \code{3}).
#'     \item \code{swap_incoherent}: swap TMAX and TMIN when TMAX < TMIN (default
#'       \code{TRUE}); \code{FALSE} removes both.
#'   }
#' @param min_neibs Integer. Minimum neighbours with data needed to compute a daily
#'   reference value (default 5).
#' @param min_days_month Integer. Minimum days for a station-month to enter the
#'   monthly references (default 20).
#' @param adjust_sd Deprecated and ignored: observations are never homogenised by
#'   the QC (see Details and \code{\link{homogenize_observations}}).
#' @param alpha_cor Numeric. Significance of the correlation check (default 0.001).
#' @param cor_method Character. \code{"stead2019"} (default) or \code{"fisher"}; see
#'   Details.
#' @param verbose Logical. Print progress messages (default \code{TRUE}, or the
#'   option \code{reddTemp.verbose}).
#'
#' @return The input object, of class \code{reddtemp_data}, with:
#'   \itemize{
#'     \item \code{tmax}, \code{tmin}: the observations that passed the QC (removed
#'       values are \code{NA}; the rest are the original values).
#'     \item \code{flags_tmax}, \code{flags_tmin}: integer matrices with the reason for
#'       removal in the deep QC (0 kept, 1 daily difference, 2 low correlation in the
#'       station-month).
#'     \item \code{pred_tmax}, \code{pred_tmin}: the final (rescaled) reference values.
#'     \item \code{removed}: a \code{data.table} with one row per value removed by the
#'       deep QC: \code{Variable}, \code{ID}, \code{Date}, \code{Value}, \code{Pred}
#'       (reference value when it was removed), \code{Zt}, \code{Zs}, \code{Flag} and
#'       \code{Iteration}. It is used by \code{\link{qc_plot_diagnostics}}.
#'   }
#' @references Serrano-Notivoli, R., Beguería, S. and de Luis, M. (2019). STEAD: a
#'   high-resolution daily gridded temperature dataset for Spain. Earth System
#'   Science Data, 11, 1171-1188. \doi{10.5194/essd-11-1171-2019}
#' @examples
#' d <- simulate_climate_data(n_stations = 60, start = "2001-01-01", end = "2001-12-31")
#' qc <- quality_control(d, verbose = FALSE)
#' qc_summary_stats(qc, verbose = FALSE)
#' @export
quality_control <- function(data_list, n_neibs = 15, ncpu = 1, alpha = 5e-6, tol = 0, ...,
                            min_neibs = 5, min_days_month = 20, adjust_sd = FALSE,
                            alpha_cor = 0.001, cor_method = c("stead2019", "fisher"),
                            verbose = getOption("reddTemp.verbose", TRUE)) {

  data_list <- .as_reddtemp_data(data_list)
  cor_method <- match.arg(cor_method)
  if (isTRUE(adjust_sd)) {
    warning("'adjust_sd' is ignored: quality_control() keeps the observations and ",
            "rescales the reference values (STEAD 2019). Use homogenize_observations() on ",
            "the output if you want homogenised observations.", call. = FALSE)
  }
  .msg(verbose, "==================================================")
  .msg(verbose, "            STARTING QUALITY CONTROL              ")
  .msg(verbose, "==================================================")

  data_step1 <- .qc_basic_internal(data_list, ..., verbose = verbose)
  data_final <- .qc_deep_internal(data_step1, n_neibs = n_neibs, ncpu = ncpu, alpha = alpha,
                                  tol = tol, min_neibs = min_neibs,
                                  min_days_month = min_days_month, alpha_cor = alpha_cor,
                                  cor_method = cor_method, verbose = verbose)

  .msg(verbose, "==================================================")
  .msg(verbose, "   QUALITY CONTROL COMPLETED SUCCESSFULLY         ")
  .msg(verbose, "==================================================")
  data_final
}

#' Internal Basic Quality Control
#' @noRd
.qc_basic_internal <- function(data_list, tmax_range = c(-30, 50), tmin_range = c(-35, 40),
                               minvals = 3, swap_incoherent = TRUE, verbose = TRUE) {
  .msg(verbose, ">>> [Step 1/2] Running Basic Quality Control...")
  tmax <- data_list$tmax
  tmin <- data_list$tmin

  # 1. Range checks
  bad_tx <- !is.na(tmax) & (tmax > tmax_range[2] | tmax < tmax_range[1])
  bad_tn <- !is.na(tmin) & (tmin > tmin_range[2] | tmin < tmin_range[1])
  tmax[bad_tx] <- NA
  tmin[bad_tn] <- NA
  .msg(verbose, sprintf("    Range Check: Removed %d TMAX and %d TMIN values.", sum(bad_tx), sum(bad_tn)))

  # 2. Consistency check (TMAX < TMIN): swapped (STEAD 2019) or removed
  inc_idx <- which(tmax < tmin)
  if (length(inc_idx) > 0) {
    if (swap_incoherent) {
      tx <- tmax[inc_idx]
      tmax[inc_idx] <- tmin[inc_idx]
      tmin[inc_idx] <- tx
    } else {
      tmax[inc_idx] <- NA
      tmin[inc_idx] <- NA
    }
  }
  .msg(verbose, sprintf("    Consistency Check: %s %d pairs where TMAX < TMIN.",
                        if (swap_incoherent) "Swapped" else "Removed", length(inc_idx)))

  # 3. Station-month checks (one pass over each matrix, no loop over months)
  mi <- .month_index(data_list$dates)
  st_tx <- month_stats_cpp(tmax, mi$starts, mi$ends, 1L)
  st_tn <- month_stats_cpp(tmin, mi$starts, mi$ends, 1L)
  st_df <- month_stats_cpp(tmax - tmin, mi$starts, mi$ends, 1L)

  low <- st_tx$n < minvals | st_tn$n < minvals
  flat <- function(s) s$n >= 2 & s$min == s$max                       # sd == 0
  zero <- (st_df$n >= 1 & st_df$min == 0 & st_df$max == 0) | flat(st_df)  # mean or sd of DTR == 0
  bad_stats <- flat(st_tx) | flat(st_tn) | zero
  bad_ms <- low | bad_stats
  if (any(bad_ms)) {
    bad_days <- bad_ms[mi$mon, , drop = FALSE]
    tmax[bad_days] <- NA
    tmin[bad_days] <- NA
  }
  .msg(verbose, sprintf("    Monthly Check: Cleared %d station-months due to low data.", sum(low)))
  .msg(verbose, sprintf("    Monthly Check: Cleared %d station-months due to zero variance/diff.",
                        sum(bad_stats)))

  data_list$tmax <- tmax
  data_list$tmin <- tmin
  data_list
}

#' Internal Deep Quality Control
#'
#' TMAX and TMIN are processed together in the daily check, because the threshold
#' depends on whether the other variable was observed that day (STEAD 2019).
#' `vars` lists the variables that are checked; the other one is only used for
#' that rule (calibrate_qc() checks TMAX only).
#' @noRd
.qc_deep_internal <- function(data_list, n_neibs = 15, ncpu = 1, alpha = 5e-6, tol = 0,
                              min_neibs = 5, min_days_month = 20, alpha_cor = 0.001,
                              cor_method = "stead2019", incremental = TRUE,
                              vars = c("tmax", "tmin"), verbose = TRUE) {
  .msg(verbose, ">>> [Step 2/2] Running Deep Quality Control ...")
  .msg(verbose, "    Computing spatial neighbour pool...")
  ctx <- .spatial_context(data_list)
  nthr <- .nthreads(ncpu)
  mp <- ctx$mp
  z_both <- stats::qnorm(1 - alpha)
  z_single <- stats::qnorm(1 - alpha / 5)
  all_vars <- c("tmax", "tmin")

  st <- lapply(stats::setNames(all_vars, all_vars), function(v) {
    m <- data_list[[v]]
    list(clean = m, flags = matrix(0L, nrow(m), ncol(m), dimnames = dimnames(m)),
         refs = NULL, raw = NULL, pred = NULL, changed = integer(0))
  })
  log <- list()

  # Reference values for the current clean data (incremental when possible)
  update_refs <- function(v) {
    s <- st[[v]]
    if (!is.null(s$pred) && !length(s$changed)) return(invisible(NULL))
    refs_new <- .calc_monthly_refs(s$clean, ctx, k = n_neibs, min_days = min_days_month,
                                   ncpu = nthr, use_self = TRUE)
    if (is.null(s$refs)) .report_skipped(refs_new, verbose)
    use_update <- incremental && !is.null(s$raw) && length(s$changed) < 0.5 * nrow(s$clean)
    s$raw <- if (use_update) {
      .update_daily_rv(s$raw, s$refs, refs_new, s$clean, s$changed, ctx, n_neibs, min_neibs, nthr)
    } else {
      .calc_daily_rv(s$clean, refs_new, ctx, k = n_neibs, min_valid = min_neibs, ncpu = nthr,
                     unc = FALSE, keep_wa = incremental)
    }
    s$refs <- refs_new
    s$pred <- .rescale_rv(s$raw$pred, refs_new, mp, nthr)
    s$changed <- integer(0)
    st[[v]] <<- s
    invisible(NULL)
  }

  remove_cells <- function(v, bad, flag, iter, zt = NULL, zs = NULL) {
    s <- st[[v]]
    bad <- bad & !is.na(s$clean)
    n <- sum(bad)
    if (n) {
      idx <- which(bad)
      log[[length(log) + 1L]] <<- data.table::data.table(
        Variable = toupper(v), st = ((idx - 1L) %/% nrow(bad)) + 1L, day = ((idx - 1L) %% nrow(bad)) + 1L,
        Value = s$clean[idx], Pred = s$pred[idx],
        Zt = if (is.null(zt)) NA_real_ else zt[idx], Zs = if (is.null(zs)) NA_real_ else zs[idx],
        Flag = flag, Iteration = iter)
      s$clean[bad] <- NA
      s$flags[bad] <- flag
      s$changed <- sort(unique(c(s$changed, which(rowSums(bad) > 0))))
      st[[v]] <<- s
    }
    n
  }

  correlation_step <- function(label, iter) {
    .msg(verbose, sprintf("    --- Correlation Check (%s) ---", label))
    n <- 0
    for (v in vars) {
      update_refs(v)
      s <- st[[v]]
      bad <- if (cor_method == "stead2019") {
        .check_cor_2019(s$clean, s$pred, ctx, k = n_neibs, alpha_cor = alpha_cor, ncpu = nthr)
      } else {
        clim <- .mp_daily(s$refs$C, mp)
        clim[!s$refs$ok[mp$mon, , drop = FALSE]] <- NA
        .check_correlations(s$clean, s$pred, ctx, k = n_neibs, ncpu = nthr, alpha_cor = alpha_cor,
                            stat = "fisher", clim = clim)
      }
      k <- remove_cells(v, bad, 2L, iter)
      .msg(verbose, sprintf("        %s: removed %d days in station-months with low correlation.",
                            toupper(v), k))
      n <- n + k
    }
    n
  }

  iter_global <- 0L
  daily_loop <- function() {
    .msg(verbose, "    --- Daily Difference Check ---")
    for (iteration in 1:100) {
      iter_global <<- iter_global + 1L
      n_valid_start <- sum(vapply(vars, function(v) sum(!is.na(st[[v]]$clean)), numeric(1)))
      if (n_valid_start == 0) break
      for (v in vars) update_refs(v)
      n_it <- 0
      zz <- list()
      for (v in vars) {
        s <- st[[v]]
        z <- anomaly_z_cpp(s$clean, s$pred, mp$starts, mp$ends, ctx$pool, as.integer(n_neibs),
                           3L, 1, 0.5, TRUE, nthr)
        other <- st[[setdiff(all_vars, v)]]$clean
        zm <- (z$zt + z$zs) / 2
        both <- !is.na(other)
        zz[[v]] <- list(z = z, bad = !is.na(zm) & ((both & abs(zm) > z_both) |
                                                     (!both & abs(zm) > z_single)))
      }
      # Both variables are evaluated on the same state before anything is removed
      for (v in vars) {
        k <- remove_cells(v, zz[[v]]$bad, 1L, iter_global, zz[[v]]$z$zt, zz[[v]]$z$zs)
        .msg(verbose, sprintf("        Iter %d %s: removed %d values.", iteration, toupper(v), k))
        n_it <- n_it + k
      }
      if (n_it == 0) {
        .msg(verbose, "        >>> Convergence reached (No new outliers).")
        break
      }
      if (n_it / n_valid_start < tol && iteration > 1L) {
        .msg(verbose, sprintf("        >>> Convergence reached (Change %.5f%% < Tolerance).",
                              100 * n_it / n_valid_start))
        break
      }
    }
    invisible(NULL)
  }

  if (cor_method == "stead2019") {
    correlation_step("monthly", 0L)
    daily_loop()
    correlation_step("final", iter_global + 1L)
  } else {
    daily_loop()
    if (correlation_step("after daily check", iter_global + 1L) > 0) daily_loop()
  }
  for (v in vars) update_refs(v)

  ids <- colnames(data_list$tmax)
  if (is.null(ids)) ids <- as.character(data_list$meta$ID)
  removed <- if (length(log)) data.table::rbindlist(log) else
    data.table::data.table(Variable = character(0), st = integer(0), day = integer(0),
                           Value = numeric(0), Pred = numeric(0), Zt = numeric(0),
                           Zs = numeric(0), Flag = integer(0), Iteration = integer(0))
  removed[, `:=`(ID = ids[st], Date = data_list$dates[day])]
  removed <- removed[, list(Variable, ID, Date, Value, Pred = round(Pred, 1), Zt, Zs, Flag,
                            Iteration)]

  for (v in all_vars) {
    s <- st[[v]]
    pred <- if (is.null(s$pred)) matrix(NA_real_, nrow(s$clean), ncol(s$clean)) else s$pred
    dimnames(pred) <- dimnames(s$clean)
    data_list[[v]] <- s$clean
    data_list[[paste0("flags_", v)]] <- s$flags
    data_list[[paste0("pred_", v)]] <- round(pred, 1)
  }
  data_list$removed <- removed
  data_list
}

#' Correlation check of STEAD 2019
#'
#' Pearson correlation between observations and reference values of each
#' station-month (at least 3 pairs), robust z against the first `k` neighbours with
#' a correlation that month, (r - median) / (q90 - q10) with the spread floored at
#' 0.1. A station-month is removed if r <= 0, or if r is not significant (two-sided
#' p >= 0.05) and z <= qnorm(alpha_cor).
#' @return Logical matrix days x stations (TRUE = remove).
#' @noRd
.check_cor_2019 <- function(mat_obs, mat_pred, ctx, k = 15, alpha_cor = 0.001, ncpu = 1) {
  mp <- ctx$mp
  nthr <- .nthreads(ncpu)
  r <- month_cor_cpp(mat_obs, mat_pred, mp$starts, mp$ends, 3L, nthr, FALSE)
  n <- month_stats_cpp(mat_obs - mat_pred, mp$starts, mp$ends, nthr)$n
  tt <- r * sqrt(pmax(n - 2, 1)) / sqrt(pmax(1 - r^2, 1e-12))
  p <- 2 * stats::pt(-abs(tt), df = pmax(n - 2, 1))
  z <- neighbour_zq_cpp(r, ctx$pool, as.integer(k), 3L, 0.1, nthr)
  bad <- !is.na(r) & (r <= 0 | (p >= 0.05 & !is.na(z) & z <= stats::qnorm(alpha_cor)))
  bad[mp$mon, , drop = FALSE]
}

#' Check Correlations (Structural Check)
#'
#' 1. Monthly correlation between observations and reference values (at least
#'    10 common days): Pearson ("pearson", original), or Fisher-transformed Pearson
#'    ("fisher") or Spearman ("spearman").
#' 2. z-score of each station-month against the first `k` neighbours with a
#'    correlation that month (at least 3). With "fisher" and "spearman" the values
#'    are atanh-transformed and the neighbours' SD is floored at the sampling SD of
#'    atanh(r), 1 / sqrt(n - 3), so a tight group of neighbours cannot turn a small
#'    difference into a large z.
#' 3. Flags the station-month if r <= 0 or the one-sided p-value is below
#'    `alpha_cor`. With "fisher" and "spearman" the p-value comes from the
#'    prediction interval of a new value against n neighbours,
#'    z / sqrt(1 + 1/n) ~ t(n - 1), so few neighbours do not inflate the false
#'    positives; "pearson" (original) uses qnorm(alpha_cor).
#' @return Logical matrix days x stations (TRUE = remove).
#' @noRd
.check_correlations <- function(mat_obs, mat_pred, ctx, k = 15, ncpu = 1, alpha_cor = 0.001,
                                stat = "fisher", clim = NULL) {
  mp <- ctx$mp
  nthr <- .nthreads(ncpu)
  if (!is.null(clim)) {
    # Day-to-day agreement only: remove the smooth climatology from both series, so
    # the within-month seasonal ramp (shared by any series) does not inflate r
    mat_obs <- mat_obs - clim
    mat_pred <- mat_pred - clim
  }
  mat_cor <- month_cor_cpp(mat_obs, mat_pred, mp$starts, mp$ends, 10L, nthr, stat == "spearman")
  if (stat == "pearson") {
    z <- neighbour_z_cpp(mat_cor, ctx$pool, as.integer(k), 3L, FALSE, nthr)$z
    low <- !is.na(z) & z < stats::qnorm(alpha_cor)
  } else {
    n_pairs <- month_stats_cpp(mat_obs - mat_pred, mp$starts, mp$ends, nthr)$n
    zr <- atanh(pmin(pmax(mat_cor, -0.9999), 0.9999))
    nz <- neighbour_z_cpp(zr, ctx$pool, as.integer(k), 3L, FALSE, nthr,
                          1 / sqrt(pmax(n_pairs - 3, 1)))
    # Prediction interval for a new value against n neighbours: t with n - 1 df
    n <- nz$n
    p <- stats::pt(nz$z / sqrt(1 + 1 / pmax(n, 1)), df = pmax(n - 1, 1))
    low <- !is.na(nz$z) & n >= 3 & p < alpha_cor
  }
  bad_ms <- !is.na(mat_cor) & (mat_cor <= 0 | low)
  bad_ms[mp$mon, , drop = FALSE]
}

#' Detect Anomalies (robust, against the first k neighbours with data)
#'
#' Kept as a separate function for testing; the QC loop calls the C++ core directly.
#' @return Logical matrix (TRUE = outlier).
#' @noRd
.detect_anomalies <- function(mat_obs, mat_pred, ctx, k = 15, alpha = 0.0001, ncpu = 1,
                              return_z = FALSE) {
  res <- anomaly_flags_cpp(mat_obs, mat_pred, ctx$mp$starts, ctx$mp$ends, ctx$pool,
                           as.integer(k), 3L, -stats::qnorm(alpha), return_z, .nthreads(ncpu))
  if (return_z) res else res$flags
}

#' Homogenize Observations using Reference Statistics
#'
#' Adjusts observations to match the mean and SD of the reference values for each
#' station, using statistics computed on a centred moving window of \code{window}
#' days and only on days where both the observation and the reference exist.
#' Formula: T_adj = ((T_obs - Mean_obs) / SD_obs) * SD_ref + Mean_ref.
#'
#' @details
#' Statistics computed by calendar month would give a different linear
#' transformation for each month and artificial jumps between the last day of a
#' month and the first day of the next one. The moving window makes the correction
#' parameters vary smoothly from day to day. It is computed with cumulative sums on the matrices,
#' so no long-format table is created.
#'
#' @param mat_obs Matrix. Cleaned observations (with NAs).
#' @param mat_pred Matrix. Reference values for the same days.
#' @param dates Vector of dates (rows must be consecutive days).
#' @param min_days Integer. Minimum overlapping days within the window (default 10).
#' @param window Integer. Odd window length in days (default 31).
#' @param adjust_sd Logical. If \code{FALSE} (default) only the
#'   mean is shifted, which preserves the observed daily variability. If \code{TRUE}
#'   the SD is also matched to that of the reference values. Reference values are
#'   regression estimates, smoother than the observations, so matching their SD
#'   reduces the day-to-day variability of the observations, and more so with few
#'   neighbours.
#' @param verbose Logical. Print progress messages.
#'
#' @return Matrix of homogenised observations.
#' @examples
#' obs <- matrix(rnorm(400, 20, 3), 100)
#' ref <- obs + 1
#' hom <- homogenize_observations(obs, ref, seq(as.Date("2001-01-01"), by = "day",
#'                                length.out = 100), verbose = FALSE)
#' mean(hom - obs)
#' @export
homogenize_observations <- function(mat_obs, mat_pred, dates, min_days = 10, window = 31,
                                    adjust_sd = FALSE, verbose = getOption("reddTemp.verbose", TRUE)) {
  .msg(verbose, ">> Homogenizing observations based on Reference Statistics (moving window)...")
  if (!identical(dim(mat_obs), dim(mat_pred))) {
    stop("'mat_obs' and 'mat_pred' must have the same dimensions.", call. = FALSE)
  }
  n <- nrow(mat_obs)
  h <- window %/% 2
  hi <- pmin(seq_len(n) + h, n) + 1L
  lo <- pmax(seq_len(n) - h, 1L)
  roll <- function(x) {
    cs <- rbind(0, .colcumsum(x))
    cs[hi, , drop = FALSE] - cs[lo, , drop = FALSE]
  }

  both <- !is.na(mat_obs) & !is.na(mat_pred)
  o <- mat_obs
  o[!both] <- 0
  p <- mat_pred
  p[!both] <- 0

  nn <- roll(both * 1)
  mu_o <- roll(o) / nn
  mu_p <- roll(p) / nn

  mat_out <- mat_obs
  if (adjust_sd) {
    sd_o <- sqrt(pmax(roll(o^2) - nn * mu_o^2, 0) / (nn - 1))
    sd_p <- sqrt(pmax(roll(p^2) - nn * mu_p^2, 0) / (nn - 1))
    ok <- !is.na(mat_obs) & nn >= min_days & is.finite(sd_o) & sd_o > 1e-6 & is.finite(sd_p)
    mat_out[ok] <- ((mat_obs[ok] - mu_o[ok]) / sd_o[ok]) * sd_p[ok] + mu_p[ok]
  } else {
    ok <- !is.na(mat_obs) & nn >= min_days & is.finite(mu_p)
    mat_out[ok] <- mat_obs[ok] - mu_o[ok] + mu_p[ok]
  }
  .msg(verbose, sprintf("   Corrected %d daily values (%.1f%% of available obs).",
                        sum(ok), 100 * sum(ok) / max(1, sum(!is.na(mat_obs)))))
  mat_out
}
