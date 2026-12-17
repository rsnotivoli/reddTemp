#' Generate Quality Control Summary Statistics
#'
#' @description
#' Summarises the data removed by the deep quality control for TMAX and TMIN.
#'
#' @details
#' \enumerate{
#'   \item \strong{Difference (Anomalies) - Flag 1:} isolated daily outliers.
#'   \item \strong{Similarity (Correlation) - Flag 2:} station-months removed for low
#'         correlation with their reference values.
#' }
#' \code{Percent_Days} is the percentage of the observations that entered the deep QC
#' (values remaining after QC plus values removed by it). If the object has no
#' \code{tmax}/\code{tmin}, all cells of the flag matrix are used as denominator.
#'
#' @param data_list Output of \code{\link{quality_control}}: \code{flags_tmax},
#'   \code{flags_tmin} and \code{dates} (and normally \code{tmax}, \code{tmin}).
#' @param verbose Logical. Show the table as a message.
#'
#' @return A \code{data.frame} with Variable, Metric, Flag_Code, Days_Removed,
#'   Months_Removed and Percent_Days.
#' @examples
#' dates_vec <- seq(as.Date("2020-01-01"), as.Date("2020-02-29"), by = "day")
#' f_tx <- matrix(0L, length(dates_vec), 2)
#' f_tn <- matrix(0L, length(dates_vec), 2)
#' f_tx[c(5, 10, 15), 1] <- 1L
#' f_tn[dates_vec < as.Date("2020-02-01"), 2] <- 2L
#' qc_summary_stats(list(flags_tmax = f_tx, flags_tmin = f_tn, dates = dates_vec))
#' @export
qc_summary_stats <- function(data_list, verbose = getOption("reddTemp.verbose", TRUE)) {
  if (is.null(data_list$flags_tmax) || is.null(data_list$flags_tmin)) {
    stop("'data_list' must contain 'flags_tmax' and 'flags_tmin'.", call. = FALSE)
  }
  mi <- .month_index(as.Date(data_list$dates))
  calc_stats <- function(mat_flags, mat_vals, var_name) {
    f1 <- mat_flags == 1L
    f2 <- mat_flags == 2L
    denom <- if (!is.null(mat_vals)) sum(!is.na(mat_vals)) + sum(mat_flags > 0) else length(mat_flags)
    months_corr <- sum(rowsum(f2 * 1L, mi$mon) > 0)
    days <- c(sum(f2), sum(f1))
    data.frame(Variable = var_name,
               Metric = c("Similarity (Correlation)", "Difference (Anomalies)"),
               Flag_Code = c(2, 1),
               Days_Removed = days,
               Months_Removed = c(months_corr, 0),
               Percent_Days = round(days / max(denom, 1) * 100, 4))
  }
  final_stats <- rbind(calc_stats(data_list$flags_tmax, data_list$tmax, "TMAX"),
                       calc_stats(data_list$flags_tmin, data_list$tmin, "TMIN"))
  if (isTRUE(verbose)) {
    message("========================================================")
    message("             QUALITY CONTROL SUMMARY STATISTICS         ")
    message("========================================================")
    message(paste(utils::capture.output(print(final_stats, row.names = FALSE)), collapse = "\n"))
    message("========================================================")
  }
  final_stats
}

#' Calculate Validation Statistics (Monthly & Altitude)
#'
#' @description
#' Goodness-of-fit tables comparing observations with the reference values (RV).
#'
#' @details
#' Only days with both an observation and a reference value are used.
#' \enumerate{
#'   \item \strong{Monthly table:} monthly means per station (at least 15 common days),
#'         then MAE, ME (bias), RM (ratio of means), RSD (ratio of SDs) and Pearson
#'         correlation for each calendar month.
#'   \item \strong{Altitude table:} daily values grouped in altitude bins: number of
#'         stations (N), mean observed and predicted values, MAE, ME, RM and RSD.
#' }
#' For an independent validation, compute \code{rec_list} with
#' \code{gap_filling(..., cv_folds = 10)}.
#'
#' @param data_list List with \code{tmax}, \code{tmin}, \code{meta} (with \code{ID}
#'   and \code{ALT}) and \code{dates}.
#' @param rec_list Output of \code{\link{gap_filling}} (\code{rv_tmax}, \code{rv_tmin}).
#' @param verbose Logical. Print progress messages.
#'
#' @return A list with two \code{data.table}s: \code{monthly_stats} and \code{altitude_stats}.
#' @examples
#' d <- simulate_climate_data(n_stations = 60, start = "2001-01-01", end = "2001-12-31")
#' rec <- gap_filling(d, cv_folds = 10, verbose = FALSE)
#' calculate_validation_stats(d, rec, verbose = FALSE)$monthly_stats
#' @export
calculate_validation_stats <- function(data_list, rec_list,
                                       verbose = getOption("reddTemp.verbose", TRUE)) {
  data_list <- .as_reddtemp_data(data_list, need = c("temp", "meta"))
  rec_list <- .as_reddtemp_rec(rec_list, need = c("rv_tmax", "rv_tmin"))
  .check_independent(rec_list, verbose)
  .msg(verbose, ">> Calculating Validation Statistics...")
  mi <- .month_index(data_list$dates)
  month_names <- month.abb

  aligned <- function(obs, pred) {
    both <- !is.na(obs) & !is.na(pred)
    obs[!both] <- NA
    pred[!both] <- NA
    list(obs = obs, pred = pred, both = both)
  }

  calc_monthly_table <- function(obs, pred) {
    a <- aligned(obs, pred)
    so <- month_stats_cpp(a$obs, mi$starts, mi$ends, 1L)
    sp <- month_stats_cpp(a$pred, mi$starts, mi$ends, 1L)
    keep <- so$n >= 15
    dt <- data.table::data.table(month = mi$cal[row(so$mean)[keep]],
                                 mean_obs = so$mean[keep], mean_pred = sp$mean[keep])
    results <- dt[, .(MAE = round(mean(abs(mean_pred - mean_obs)), 2),
                      ME = round(mean(mean_pred - mean_obs), 2),
                      RM = round(mean(mean_pred) / mean(mean_obs), 2),
                      RSD = round(stats::sd(mean_pred) / stats::sd(mean_obs), 2),
                      Pearson = round(stats::cor(mean_pred, mean_obs), 2)), by = month]
    data.table::setorder(results, month)
    metrics_long <- data.table::melt(results, id.vars = "month", variable.name = "Metric",
                                     value.name = "Value")
    tbl_wide <- data.table::dcast(metrics_long, Metric ~ month, value.var = "Value")
    present <- intersect(as.character(1:12), names(tbl_wide))
    data.table::setnames(tbl_wide, present, month_names[as.integer(present)])
    tbl_wide[, Metric := factor(Metric, levels = c("MAE", "ME", "RM", "RSD", "Pearson"))]
    data.table::setorder(tbl_wide, Metric)
    tbl_wide
  }

  calc_altitude_table <- function(obs, pred, meta) {
    a <- aligned(obs, pred)
    n <- colSums(a$both)
    o0 <- a$obs
    o0[!a$both] <- 0
    p0 <- a$pred
    p0[!a$both] <- 0
    st <- data.table::data.table(ID = meta$ID, ALT = meta$ALT, n = n, so = colSums(o0),
                                 sp = colSums(p0), so2 = colSums(o0^2), sp2 = colSums(p0^2),
                                 sad = colSums(abs(p0 - o0)))
    st <- st[n > 0 & !is.na(ALT)]
    breaks <- c(0, 100, 300, 500, 700, 900, 1100, 1300, 1500, 2000, Inf)
    labels <- c("0-100", "100-300", "300-500", "500-700", "700-900", "900-1100",
                "1100-1300", "1300-1500", "1500-2000", "> 2000")
    st[, Alt_Bin := cut(ALT, breaks = breaks, labels = labels, right = FALSE)]
    sd_from_sums <- function(s, s2, n) sqrt((s2 - s^2 / n) / (n - 1))
    results <- st[, {
      N_obs <- sum(n)
      list(N = as.numeric(.N),
           OBSm = round(sum(so) / N_obs, 2),
           PREDm = round(sum(sp) / N_obs, 2),
           MAE = round(sum(sad) / N_obs, 2),
           ME = round((sum(sp) - sum(so)) / N_obs, 2),
           RM = round(sum(sp) / sum(so), 2),
           RSD = round(sd_from_sums(sum(sp), sum(sp2), N_obs) / sd_from_sums(sum(so), sum(so2), N_obs), 2))
    }, by = Alt_Bin]
    data.table::setorder(results, Alt_Bin)
    metrics_long <- data.table::melt(results, id.vars = "Alt_Bin", variable.name = "Metric",
                                     value.name = "Value")
    tbl_wide <- data.table::dcast(metrics_long, Metric ~ Alt_Bin, value.var = "Value")
    tbl_wide[, Metric := factor(Metric, levels = c("N", "OBSm", "PREDm", "MAE", "ME", "RM", "RSD"))]
    data.table::setorder(tbl_wide, Metric)
    tbl_wide
  }

  .msg(verbose, "   1. Generating Monthly Aggregates Table...")
  final_monthly <- rbind(cbind(Variable = "TMAX", calc_monthly_table(data_list$tmax, rec_list$rv_tmax)),
                         cbind(Variable = "TMIN", calc_monthly_table(data_list$tmin, rec_list$rv_tmin)))
  .msg(verbose, "   2. Generating Altitude Stats Table...")
  if (!"ALT" %in% names(data_list$meta)) stop("'meta' must contain 'ALT'.", call. = FALSE)
  final_altitude <- rbind(
    cbind(Variable = "TMAX", calc_altitude_table(data_list$tmax, rec_list$rv_tmax, data_list$meta)),
    cbind(Variable = "TMIN", calc_altitude_table(data_list$tmin, rec_list$rv_tmin, data_list$meta)))
  .msg(verbose, ">> Validation Statistics Completed.")
  list(monthly_stats = final_monthly, altitude_stats = final_altitude)
}
