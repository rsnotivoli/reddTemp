#' Calibrate the deep quality control on your own data
#'
#' @description
#' Injects known errors into a copy of the TMAX series and runs the deep quality
#' control for several values of \code{alpha}, reporting how many untouched values
#' are removed and how many injected errors are detected. It helps to choose
#' \code{alpha} (and \code{alpha_cor}) for a particular network, because the false
#' positive rate depends on its density and on how much local variability it has.
#'
#' @details
#' Two kinds of errors are injected:
#' \itemize{
#'   \item \emph{Gross errors:} a proportion \code{gross_rate} of the observations gets
#'         an error of random sign and size uniform in \code{gross_range} (°C).
#'   \item \emph{Structural errors:} a proportion \code{struct_rate} of the station-months
#'         with at least 20 days is replaced by the same station lagged three days
#'         (mean preserved), which mimics a date shift.
#' }
#' \code{removed_untouched_pct} is an upper bound of the false positive rate: real data
#' already contain errors, and removing them is correct. Use \code{years} to run the
#' calibration on a subset of the period and save time.
#'
#' @param data_list Data as for \code{\link{quality_control}}.
#' @param alphas Numeric vector of \code{alpha} values to test.
#' @param alpha_cor Numeric. Significance of the correlation check (one value).
#' @param cor_method Character. Correlation check, as in \code{\link{quality_control}}.
#' @param n_neibs,min_neibs,min_days_month Passed to the deep QC.
#' @param gross_rate Proportion of observations with an injected gross error.
#' @param gross_range Range of the absolute size of gross errors (°C).
#' @param struct_rate Proportion of station-months with an injected date shift.
#' @param years Integer vector of years to use (default: all).
#' @param ncpu Integer. Number of threads.
#' @param seed Integer seed for the injection (the global random state is restored).
#' @param verbose Logical. Print progress messages.
#'
#' @return A data.table with one row per \code{alpha}: \code{removed_untouched_pct},
#'   detection rate of gross errors by size (\code{det_2_4}, \code{det_4_6},
#'   \code{det_6_10}, \code{det_10_15}, as proportions), detection rate of the shifted
#'   station-months (\code{det_struct}) and the number of values removed by each check.
#' @examples
#' \donttest{
#' d <- simulate_climate_data(n_stations = 60, start = "2001-01-01", end = "2002-12-31")
#' calibrate_qc(d, alphas = c(1e-4, 1e-7), verbose = FALSE)
#' }
#' @export
calibrate_qc <- function(data_list, alphas = c(1e-4, 1e-5, 5e-6, 1e-6, 1e-7, 1e-8),
                         alpha_cor = 0.001, n_neibs = 15,
                         min_neibs = 5, min_days_month = 20, gross_rate = 0.002,
                         gross_range = c(2, 15), struct_rate = 0.005, years = NULL, ncpu = 1,
                         seed = 1, cor_method = c("stead2019", "fisher"),
                         verbose = getOption("reddTemp.verbose", TRUE)) {
  cor_method <- match.arg(cor_method)
  data_list <- .as_reddtemp_data(data_list)
  if (!is.null(years)) {
    keep <- as.integer(format(data_list$dates, "%Y")) %in% years
    if (!any(keep)) stop("None of 'years' is in the data.", call. = FALSE)
    data_list$tmax <- data_list$tmax[keep, , drop = FALSE]
    data_list$tmin <- data_list$tmin[keep, , drop = FALSE]
    data_list$dates <- data_list$dates[keep]
  }
  base <- .qc_basic_internal(data_list, verbose = FALSE)

  if (exists(".Random.seed", envir = globalenv(), inherits = FALSE)) {
    old_seed <- get(".Random.seed", envir = globalenv(), inherits = FALSE)
    on.exit(assign(".Random.seed", old_seed, envir = globalenv()), add = TRUE)
  } else {
    on.exit(rm(".Random.seed", envir = globalenv()), add = TRUE)
  }
  set.seed(seed)

  x <- base$tmax
  mi <- .month_index(base$dates)
  obs <- which(!is.na(x))
  # Structural errors: station-months shifted by three days
  cnt <- month_stats_cpp(x, mi$starts, mi$ends, 1L)$n
  ms <- which(cnt >= 20, arr.ind = TRUE)
  ms <- ms[mi$starts[ms[, 1]] > 3, , drop = FALSE]
  n_struct <- round(struct_rate * nrow(ms))
  struct <- matrix(FALSE, nrow(x), ncol(x))
  if (n_struct > 0) {
    pick <- ms[sample(nrow(ms), n_struct), , drop = FALSE]
    for (r in seq_len(nrow(pick))) {
      rows <- mi$starts[pick[r, 1]]:mi$ends[pick[r, 1]]
      j <- pick[r, 2]
      v <- x[rows, j]
      src <- x[rows - 3L, j]
      new <- src - mean(src, na.rm = TRUE) + mean(v, na.rm = TRUE)
      new[is.na(v)] <- NA
      x[rows, j] <- round(new, 1)
      struct[rows, j] <- !is.na(new)
    }
  }
  # Gross errors outside the shifted months
  cand <- setdiff(which(!is.na(x)), which(struct))
  g <- cand[sample.int(length(cand), round(gross_rate * length(obs)))]
  mag <- stats::runif(length(g), gross_range[1], gross_range[2]) * sample(c(-1, 1), length(g), TRUE)
  x[g] <- round(x[g] + mag, 1)
  injected <- base
  injected$tmax <- x
  untouched <- !is.na(x)
  untouched[g] <- FALSE
  untouched[struct] <- FALSE

  bins <- cut(abs(mag), c(2, 4, 6, 10, 15, Inf), right = FALSE)
  res <- lapply(alphas, function(a) {
    .msg(verbose, sprintf(">> Calibration: alpha = %g", a))
    q <- .qc_deep_internal(injected, n_neibs = n_neibs, ncpu = ncpu, alpha = a,
                           min_neibs = min_neibs, min_days_month = min_days_month,
                           alpha_cor = alpha_cor, cor_method = cor_method, vars = "tmax",
                           verbose = FALSE)
    removed <- q$flags_tmax > 0
    det <- tapply(removed[g], bins, mean)
    data.table::data.table(alpha = a, alpha_cor = alpha_cor,
                           removed_untouched_pct = 100 * mean(removed[untouched]),
                           det_2_4 = det[[1]], det_4_6 = det[[2]], det_6_10 = det[[3]],
                           det_10_15 = det[[4]],
                           det_struct = if (any(struct)) mean(removed[struct]) else NA_real_,
                           removed_daily = sum(q$flags_tmax == 1L),
                           removed_correlation = sum(q$flags_tmax == 2L))
  })
  data.table::rbindlist(res)
}
