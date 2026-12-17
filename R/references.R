# Monthly and daily reference values ------------------------------------------

#' Monthly references (rough and fine)
#'
#' 1. Monthly mean and SD of every station-month with at least `min_days` days.
#' 2. Rough step: for each calendar month, a mixed model with the covariates as
#'    fixed effects and the year as random intercept (Gaussian for the mean,
#'    Gamma with log link for the SD) -> rmRV.
#' 3. Fine step: local regression on the first `k` neighbours with data plus
#'    the rough value of the target as pseudo-observation -> fmRV (C++). With
#'    `use_self = TRUE` the station's own monthly statistics (when the month has
#'    at least `min_days` days) are one more observation, as in STEAD 2019.
#'
#' With `cv_folds > 0` stations are split into folds and the rough models used
#' for the stations of a fold are fitted without them, and `use_self` is ignored,
#' so the references of a station never use its own data.
#'
#' @return list(fm_mean, fm_sd: n_months x n_st; C: mean-preserving curve
#'   coefficients of fm_mean; ok: months with a reference; skipped: calendar
#'   months without a rough model: fewer than 50 complete station-years, or the
#'   model could not be fitted)
#' @noRd
.calc_monthly_refs <- function(mat, ctx, k = 15, min_days = 20, ncpu = 1, cv_folds = 0,
                               use_self = FALSE) {
  mp <- ctx$mp
  X <- ctx$X
  n_st <- ncol(mat)
  p <- ncol(X)
  covars <- colnames(X)[-1]
  nthr <- .nthreads(ncpu)

  ms <- month_stats_cpp(mat, mp$starts, mp$ends, nthr)
  obs_mean <- ms$mean
  obs_sd <- ms$sd
  incomplete <- ms$n < min_days
  obs_mean[incomplete] <- NA
  obs_sd[incomplete] <- NA

  # Rough step -----------------------------------------------------------------
  rm_mean <- matrix(NA_real_, mp$n, n_st)
  rm_sd <- matrix(NA_real_, mp$n, n_st)
  Xc <- X[, -1, drop = FALSE]
  colnames(Xc) <- make.names(covars, unique = TRUE)
  cov_names <- colnames(Xc)
  form_mean <- stats::as.formula(paste("obs_mean ~", paste(cov_names, collapse = "+"), "+ (1|year)"))
  form_sd <- stats::as.formula(paste("sd_safe ~", paste(cov_names, collapse = "+"), "+ (1|year)"))
  folds <- if (cv_folds > 0) ((seq_len(n_st) - 1L) %% cv_folds) + 1L else rep(0L, n_st)
  skipped <- integer(0)

  for (m in 1:12) {
    rows <- which(mp$cal == m)
    if (!length(rows)) next
    sub_mean <- obs_mean[rows, , drop = FALSE]
    cells <- which(!is.na(sub_mean), arr.ind = TRUE)
    dat_all <- data.table::data.table(
      st = cells[, 2], year = factor(mp$year[rows][cells[, 1]]),
      obs_mean = sub_mean[cells], obs_sd = obs_sd[rows, , drop = FALSE][cells])
    dat_all[, sd_safe := pmax(obs_sd, 0.01)]
    dat_all <- cbind(dat_all, Xc[dat_all$st, , drop = FALSE])

    for (f in unique(folds)) {
      targets <- which(folds == f)
      dat_m <- if (f == 0L) dat_all else dat_all[!dat_all$st %in% targets]
      if (nrow(dat_m) < 50) {
        skipped <- union(skipped, m)
        next
      }

      if (length(unique(dat_m$year)) > 1) {
        mod_mean <- tryCatch(
          suppressMessages(lme4::lmer(form_mean, data = dat_m,
                     control = lme4::lmerControl(calc.derivs = FALSE, optimizer = "nloptwrap"))),
          error = function(e) NULL)
        mod_sd <- tryCatch(
          suppressMessages(lme4::glmer(form_sd, data = dat_m, family = stats::Gamma(link = "log"),
                                       nAGQ = 0)),
          error = function(e) {
            tryCatch(suppressMessages(lme4::lmer(form_sd, data = dat_m,
                                control = lme4::lmerControl(calc.derivs = FALSE))),
                     error = function(e2) NULL)
          })
      } else {
        # A single year: the random intercept cannot be estimated (lme4 stops), and it
        # is absorbed by the fixed intercept, so the same model without it is used.
        mod_mean <- tryCatch(stats::lm(stats::update(form_mean, . ~ . - (1 | year)), data = dat_m),
                             error = function(e) NULL)
        mod_sd <- tryCatch(stats::glm(stats::update(form_sd, . ~ . - (1 | year)), data = dat_m,
                                      family = stats::Gamma(link = "log")),
                           error = function(e) NULL)
      }
      if (is.null(mod_mean)) skipped <- union(skipped, m)

      yrs <- as.character(mp$year[rows])
      Xt <- X[targets, , drop = FALSE]
      if (!is.null(mod_mean)) {
        rm_mean[rows, targets] <- .mixed_predict(mod_mean, Xt, yrs, cov_names)
      }
      if (!is.null(mod_sd)) {
        v <- .mixed_predict(mod_sd, Xt, yrs, cov_names)
        v <- if (inherits(mod_sd, c("glmerMod", "glm"))) exp(v) else pmax(v, 0.01)
        rm_sd[rows, targets] <- v
      }
    }
  }

  # Fine step (C++) --------------------------------------------------------------
  fine <- fine_refs_cpp(obs_mean, obs_sd, rm_mean, rm_sd, X, ctx$pool, as.integer(k),
                        as.integer(p + 2L), nthr, isTRUE(use_self) && cv_folds == 0L)
  fm_mean <- fine$fm_mean
  fm_sd <- fine$fm_sd
  fm_mean[is.na(fm_mean)] <- rm_mean[is.na(fm_mean)]
  fm_sd[is.na(fm_sd) | fm_sd < 0.001] <- 0.01

  ok <- !is.na(fm_mean)
  list(fm_mean = fm_mean, fm_sd = fm_sd, C = .mp_coefs(fm_mean, mp), ok = ok,
       obs_mean = obs_mean, skipped = sort(skipped))
}

#' Linear predictor of a fitted (G)LMM: fixed part + year random intercept
#' (zero for years not in the fit, as predict(allow.new.levels = TRUE))
#' @return matrix length(years) x nrow(Xt)
#' @noRd
.mixed_predict <- function(mod, Xt, years, cov_names) {
  beta <- if (inherits(mod, "merMod")) lme4::fixef(mod) else stats::coef(mod)
  beta <- beta[!is.na(beta)]
  b <- numeric(ncol(Xt))
  names(b) <- c("(Intercept)", cov_names)
  b[names(beta)] <- beta
  fixed <- drop(Xt %*% b)
  u <- rep(0, length(years))
  if (inherits(mod, "merMod")) {
    re <- lme4::ranef(mod)$year
    u <- re[match(years, rownames(re)), 1]
    u[is.na(u)] <- 0
  }
  outer(u, fixed, "+")
}

#' Daily reference values (C++)
#'
#' @param days Rows to compute (all by default).
#' @return list(pred, unc, wa) for the requested rows; `wa` is the weight of the
#'   anchor in each prediction, used for exact incremental updates.
#' @noRd
.calc_daily_rv <- function(mat, refs, ctx, k = 15, min_valid = 5, ncpu = 1,
                           unc = TRUE, keep_wa = FALSE, days = seq_len(nrow(mat))) {
  mp <- ctx$mp
  daily_rv_cpp(mat, ctx$X, ctx$pool, refs$C, refs$ok, mp$lo, mp$hi, mp$w, mp$mon,
               as.integer(days), as.integer(k), as.integer(min_valid), unc, keep_wa,
               .nthreads(ncpu))
}

#' Exact incremental update of daily reference values
#'
#' Between two QC iterations the observations change only on the days where data
#' were removed, so the neighbour set (and the regression weights) of every other
#' station-day is unchanged and only the anchor moves:
#' pred_new = pred_old + w_anchor * (anchor_new - anchor_old).
#' Days with removals, or where the anchor availability changed, are recomputed.
#' The result is identical (to rounding error) to a full recomputation.
#' @noRd
.update_daily_rv <- function(prev, refs_old, refs_new, mat, changed_days, ctx, k, min_valid,
                             ncpu) {
  mp <- ctx$mp
  upd <- anchor_delta_cpp(prev$pred, prev$wa, refs_old$C, refs_old$ok, refs_new$C, refs_new$ok,
                          mp$lo, mp$hi, mp$w, mp$mon, .nthreads(ncpu))
  redo <- sort(unique(c(changed_days, which(upd$redo))))
  pred <- upd$pred
  wa <- prev$wa
  if (length(redo)) {
    part <- .calc_daily_rv(mat, refs_new, ctx, k, min_valid, ncpu, unc = FALSE, keep_wa = TRUE,
                           days = redo)
    pred[redo, ] <- part$pred
    wa[redo, ] <- part$wa
  }
  list(pred = pred, wa = wa, n_redo = length(redo))
}

#' Warn about calendar months without monthly climatology
#' @noRd
.report_skipped <- function(refs, verbose) {
  if (length(refs$skipped)) {
    .msg(verbose, sprintf(paste0("   Note: no monthly climatology for %s (fewer than 50 station-years ",
                                 "with complete months, or the model failed); no reference values ",
                                 "on those months."),
                          paste(month.abb[refs$skipped], collapse = ", ")))
  }
}

#' Rescale daily reference values to the monthly references (STEAD 2019, smooth)
#'
#' STEAD 2019 standardised the daily predictions of each station-month to the
#' mean and SD of its fine monthly reference:
#' (pred - mean_m(pred)) / sd_m(pred) * fmRV_sd + fmRV_mean. That restores the
#' day-to-day variability that the regression on neighbours (and its anchor)
#' loses, but changes the transformation at every month boundary. Here the same
#' correction is applied with mean-preserving daily curves: the reference curve,
#' the curve of the monthly means of the predictions and the curve of the ratio
#' fmRV_sd / sd_m(pred) (bounded to [1/3, 3]), so there are no steps.
#' @noRd
.rescale_rv <- function(raw, refs, mp, ncpu = 1) {
  nthr <- .nthreads(ncpu)
  ms <- month_stats_cpp(raw, mp$starts, mp$ends, nthr)
  pm <- ms$mean
  pm[ms$n < 10] <- NA
  ratio <- refs$fm_sd / ms$sd
  ratio[!is.finite(ratio) | ms$n < 10] <- NA
  ratio <- pmin(pmax(ratio, 1 / 3), 3)
  ratio[is.na(ratio)] <- 1
  pm[is.na(pm)] <- refs$fm_mean[is.na(pm)]
  out <- .mp_daily(refs$C, mp) + (raw - .mp_daily(.mp_coefs(pm, mp), mp)) *
    .mp_daily(.mp_coefs(ratio, mp), mp)
  out[!refs$ok[mp$mon, , drop = FALSE]] <- NA
  out
}

#' Station offset for gap filling
#'
#' Mean difference observation - reference value of each station, as a smooth
#' daily curve. For each station-month it combines the mean difference of that
#' month (n days) with the mean difference of the same calendar month in all
#' years of the station (weight n0), so a month with data keeps its own level and
#' a month without data gets the station's usual level for that time of year. It
#' keeps the local climate of the station (a cold valley, a coastal site) in the
#' filled values, which the neighbours cannot provide.
#' @noRd
.station_offset <- function(obs, rv, mp, n0 = 10, ncpu = 1) {
  rs <- month_stats_cpp(obs - rv, mp$starts, mp$ends, .nthreads(ncpu))
  n <- rs$n
  m <- rs$mean
  m[n == 0 | is.na(m)] <- 0
  n[is.na(rs$mean)] <- 0
  off <- matrix(0, nrow(m), ncol(m))
  tot_n <- colSums(n)
  tot <- ifelse(tot_n > 0, colSums(n * m) / pmax(tot_n, 1), 0)
  for (cm in unique(mp$cal)) {
    rows <- which(mp$cal == cm)
    nc <- colSums(n[rows, , drop = FALSE])
    rc <- ifelse(nc > 0, colSums(n[rows, , drop = FALSE] * m[rows, , drop = FALSE]) / pmax(nc, 1), tot)
    off[rows, ] <- (n[rows, , drop = FALSE] * m[rows, , drop = FALSE] + n0 * rep(rc, each = length(rows))) /
      (n[rows, , drop = FALSE] + n0)
  }
  .mp_daily(.mp_coefs(off, mp), mp)
}
