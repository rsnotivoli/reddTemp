# Common style of the package figures ---------------------------------------------

#' Theme shared by the figures of the package (journal-ready: small type, thin lines)
#' @noRd
.theme_rt <- function(base_size = 9) {
  theme_bw(base_size = base_size) +
    theme(
      panel.grid.minor = element_blank(),
      panel.grid.major = element_line(colour = "grey92", linewidth = 0.25),
      panel.border = element_rect(colour = "grey30", linewidth = 0.3, fill = NA),
      axis.ticks = element_line(colour = "grey30", linewidth = 0.25),
      axis.text = element_text(colour = "grey20", size = rel(0.85)),
      axis.title = element_text(colour = "grey10", size = rel(0.95)),
      plot.title = element_text(face = "bold", size = rel(1), hjust = 0,
                                margin = margin(b = 3)),
      strip.background = element_rect(fill = "grey95", colour = "grey30", linewidth = 0.3),
      strip.text = element_text(face = "bold", size = rel(0.9), margin = margin(2, 2, 2, 2)),
      legend.title = element_text(size = rel(0.9)),
      legend.text = element_text(size = rel(0.8)),
      legend.key.size = unit(0.35, "cm"),
      legend.margin = margin(0, 0, 0, 0),
      plot.margin = margin(4, 6, 4, 4)
    )
}

#' Colours of the two variables, used by every figure
#' @noRd
.col_var <- c(TMAX = "#B2182B", TMIN = "#2166AC")

#' Plot Data Availability: Volume, Critical Days, and Station Heatmap
#'
#' @description
#' Three-panel figure to assess data completeness, with a common time axis:
#' 1. Top: total number of valid observations per time step.
#' 2. Middle: days per time step with fewer than \code{daily_threshold} stations
#'    (the y axis spans the maximum possible days, 366 or 31).
#' 3. Bottom: percentage of valid data for each station and time step. Stations are
#'    sorted by completeness; their IDs are shown when there are 50 or fewer.
#'
#' The figure is designed for a full page width: for example
#' \code{ggplot2::ggsave("availability.pdf", p, width = 180, height = 150, units = "mm")}.
#'
#' @param data_list List with the matrix of the variable (\code{tmax} or \code{tmin})
#'   and \code{dates}.
#' @param variable Character. "TMAX" or "TMIN".
#' @param by Character. Aggregation level: "year" (default) or "month".
#' @param daily_threshold Integer. Minimum number of stations required per day.
#' @param verbose Logical. Print progress messages.
#'
#' @return A \code{patchwork} object (requires the 'patchwork' package).
#' @examples
#' if (requireNamespace("patchwork", quietly = TRUE)) {
#'   d <- simulate_climate_data(n_stations = 20, start = "2000-01-01", end = "2002-12-31")
#'   d$tmax[d$dates > as.Date("2000-12-31"), 1] <- NA
#'   p <- plot_data_availability(d, "TMAX", by = "year", daily_threshold = 18, verbose = FALSE)
#' }
#' @export
plot_data_availability <- function(data_list, variable = "TMAX", by = "year", daily_threshold = 15,
                                   verbose = getOption("reddTemp.verbose", TRUE)) {
  if (!requireNamespace("patchwork", quietly = TRUE)) {
    stop("Package 'patchwork' is required. Please install it.", call. = FALSE)
  }
  by <- match.arg(by, c("year", "month"))
  variable <- toupper(variable)
  .msg(verbose, sprintf(">>> Analyzing %s. Threshold: days with < %d stations...", variable,
                        daily_threshold))
  mat <- data_list[[tolower(variable)]]
  if (is.null(mat)) stop(sprintf("Variable '%s' not found.", variable), call. = FALSE)
  dates <- as.Date(data_list$dates)
  station_ids <- colnames(mat)
  if (is.null(station_ids)) station_ids <- as.character(seq_len(ncol(mat)))

  # Time step of each day on a numeric axis shared by the three panels: the year, or
  # the decimal year of the middle of each month
  yr <- as.integer(format(dates, "%Y"))
  if (by == "year") {
    grp <- yr
    width <- 1
    y_limit_max <- 366
  } else {
    grp <- yr + (as.integer(format(dates, "%m")) - 0.5) / 12
    width <- 1 / 12
    y_limit_max <- 31
  }
  ug <- unique(grp)
  gi <- match(grp, ug)
  x_lim <- c(min(ug) - width / 2, max(ug) + width / 2)
  span <- diff(x_lim)
  if (by == "month" && span <= 4) {
    # short periods: a tick every 3 (or 6) months, labelled with month and year
    step <- if (span <= 2) 3 else 6
    brk <- seq(floor(x_lim[1]), ceiling(x_lim[2]), by = step / 12)
    lab <- function(x) {
      y <- floor(x + 1e-6)
      m <- round((x - y) * 12) + 1
      paste(month.abb[pmin(pmax(m, 1), 12)], y)
    }
  } else {
    brk <- function(lims) {
      b <- scales::breaks_pretty(n = 8)(lims)
      unique(round(b[b == round(b)]))
    }
    lab <- function(x) format(round(x), trim = TRUE)
  }
  x_scale <- scale_x_continuous(limits = x_lim, expand = c(0, 0), breaks = brk, labels = lab)

  valid <- !is.na(mat)
  daily_counts <- rowSums(valid)
  dt_summary_global <- data.table::data.table(
    time_group = ug,
    total_volume = as.numeric(rowsum(daily_counts, gi)[, 1]),
    bad_days_count = as.integer(rowsum(as.integer(daily_counts < daily_threshold), gi)[, 1]))

  # Station x group percentages from group sums (no long table of days)
  pct <- rowsum(valid * 1, gi) / as.numeric(table(gi)) * 100      # n_groups x n_st
  ord <- station_ids[order(colMeans(pct))]
  dt_station_summary <- data.table::data.table(
    time_group = rep(ug, times = ncol(pct)),
    ID = factor(rep(station_ids, each = nrow(pct)), levels = ord),
    pct_valid = as.vector(pct))

  no_x <- theme(axis.text.x = element_blank(), axis.title.x = element_blank(),
                axis.ticks.x = element_blank())
  col_line <- .col_var[[if (variable %in% names(.col_var)) variable else "TMAX"]]

  p_vol <- ggplot(dt_summary_global, aes(x = time_group, y = total_volume)) +
    geom_line(colour = col_line, linewidth = 0.4)
  if (length(ug) <= 60) p_vol <- p_vol + geom_point(colour = col_line, size = 0.8)
  p_vol <- p_vol + x_scale +
    scale_y_continuous(labels = scales::label_comma(), limits = c(0, NA),
                       expand = expansion(mult = c(0, 0.05))) +
    labs(y = "Observations", title = variable) +
    .theme_rt() + no_x

  p_crit <- ggplot(dt_summary_global, aes(x = time_group, y = bad_days_count)) +
    geom_col(fill = "grey45", width = width * 0.8) +
    x_scale +
    scale_y_continuous(limits = c(0, y_limit_max), expand = expansion(mult = c(0, 0.02))) +
    labs(y = sprintf("Days with\n< %d stations", daily_threshold)) +
    .theme_rt() + no_x

  many <- length(station_ids) > 50
  p_heat <- ggplot(dt_station_summary, aes(x = time_group, y = ID, fill = pct_valid)) +
    geom_raster() +
    x_scale +
    scale_y_discrete(expand = c(0, 0)) +
    scale_fill_viridis_c(option = "mako", direction = -1, limits = c(0, 100),
                         breaks = c(0, 25, 50, 75, 100), name = "Valid data (%)") +
    labs(x = if (by == "year") "Year" else "Time",
         y = if (many) sprintf("Stations (n = %d)", length(station_ids)) else "Station") +
    .theme_rt() +
    theme(panel.grid = element_blank(),
          axis.text.y = if (many) element_blank() else element_text(size = rel(0.65)),
          axis.ticks.y = if (many) element_blank() else element_line(linewidth = 0.2),
          legend.position = "bottom",
          legend.key.width = unit(2.5, "cm"),
          legend.key.height = unit(0.25, "cm"),
          legend.title = element_text(size = rel(0.85), vjust = 0.9))

  # room on the right for the last time label
  wide_r <- theme(plot.margin = margin(4, 16, 4, 4))
  patchwork::wrap_plots(p_vol + wide_r, p_crit + wide_r, p_heat + wide_r, ncol = 1,
                        heights = c(1, 1, 3.2))
}

#' Plot Correlation Histograms for Temperature Validation
#'
#' @description
#' Histograms of the Pearson correlation between observations and reference values
#' for every station-month with at least 10 common days, for TMAX and TMIN side by
#' side (suggested size: 180 x 75 mm).
#'
#' @details
#' Correlations use only days with both an observation and a reference value. Both
#' panels share the x range, from 1 down to the lowest 0.1 % of the correlations
#' (at least down to 0.8); the dashed line marks the median. For an
#' independent validation, compute \code{rec_list} with \code{gap_filling(..., cv_folds = 10)}.
#'
#' @param data_list List with the observed matrices \code{tmax}, \code{tmin} and \code{dates}.
#' @param rec_list List with \code{rv_tmax} and \code{rv_tmin} (output of \code{\link{gap_filling}}).
#' @param verbose Logical. Print progress messages.
#'
#' @return A \code{patchwork} object with both histograms, or a list with the two
#'   \code{ggplot} objects (\code{$tmax}, \code{$tmin}) if 'patchwork' is not installed.
#' @examples
#' d <- simulate_climate_data(n_stations = 60, start = "2001-01-01", end = "2001-12-31")
#' rec <- gap_filling(d, cv_folds = 10, verbose = FALSE)
#' h <- plot_correlation_histograms(d, rec, verbose = FALSE)
#' @export
plot_correlation_histograms <- function(data_list, rec_list,
                                        verbose = getOption("reddTemp.verbose", TRUE)) {
  data_list <- .as_reddtemp_data(data_list, need = "temp")
  rec_list <- .as_reddtemp_rec(rec_list, need = c("rv_tmax", "rv_tmin"))
  .check_independent(rec_list, verbose)
  .msg(verbose, ">> Calculating Correlation Distributions...")
  mi <- .month_index(data_list$dates)
  cors <- function(o, p) {
    r <- month_cor_cpp(o, p, mi$starts, mi$ends, 10L, 1L)
    r[!is.na(r)]
  }
  # Common x range for both panels: from the lowest 0.1 % of the correlations (at
  # most 0.8, rounded down to 0.1) to 1
  r_tx <- cors(data_list$tmax, rec_list$rv_tmax)
  r_tn <- cors(data_list$tmin, rec_list$rv_tmin)
  lo <- floor(min(stats::quantile(c(r_tx, r_tn), 0.001, names = FALSE), 0.8) * 10) / 10
  lo <- max(lo, -1)
  create_hist <- function(values, v) {
    if (length(values) == 0) return(NULL)
    values <- values[values >= lo]
    ggplot(data.frame(corr = values), aes(x = corr)) +
      geom_histogram(breaks = seq(lo, 1, length.out = 51), fill = .col_var[[v]],
                     colour = "white", linewidth = 0.15) +
      geom_vline(xintercept = stats::median(values), linetype = "dashed", linewidth = 0.3,
                 colour = "grey20") +
      scale_x_continuous(limits = c(lo, 1), breaks = scales::breaks_pretty(n = 6),
                         expand = c(0, 0)) +
      scale_y_continuous(labels = scales::label_comma(), expand = expansion(mult = c(0, 0.05))) +
      labs(x = "Correlation (r)", y = "Station-months",
           title = sprintf("%s  (median r = %.2f)", v, stats::median(values))) +
      .theme_rt()
  }
  p_tmax <- create_hist(r_tx, "TMAX")
  p_tmin <- create_hist(r_tn, "TMIN")
  if (requireNamespace("patchwork", quietly = TRUE) && !is.null(p_tmax) && !is.null(p_tmin)) {
    return(patchwork::wrap_plots(p_tmax, p_tmin, ncol = 2))
  }
  list(tmax = p_tmax, tmin = p_tmin)
}

#' Plot Validation Smooth Scatter
#'
#' @description
#' Four-panel density scatterplot of station statistics computed from the
#' observations and from the reference values (RV) on the same days.
#'
#' @details
#' Panels: (a) TMAX mean, (b) TMAX 95th percentile, (c) TMIN mean, (d) TMIN 5th
#' percentile. The RVs are masked with the \code{NA} pattern of the observations,
#' so both statistics use exactly the same days. Each panel is square and shows the
#' 1:1 line, \eqn{\pm 1} SD of the error and the Pearson correlation. The figure is
#' drawn with base graphics on the active device; a square device of about 170 mm
#' gives the intended proportions, e.g.
#' \code{pdf("validation.pdf", width = 6.7, height = 6.7)}.
#'
#' The comparison uses the reference values (\code{rv_*}), not the gap-filled series
#' (\code{rec_*}), which on observed days are the observations themselves. For an
#' independent validation compute \code{rec_list} with \code{gap_filling(..., cv_folds = 10)}.
#'
#' @param data_list List with the observed matrices \code{tmax} and \code{tmin}.
#' @param rec_list List with \code{rv_tmax} and \code{rv_tmin}.
#' @param verbose Logical. Print progress messages.
#'
#' @return Invisibly, a list with one element per panel (\code{x}, \code{y},
#'   \code{pearson}, \code{sd_error}). The plot is drawn on the active device
#'   (\code{smoothScatter} needs the recommended package 'KernSmooth').
#' @examples
#' if (requireNamespace("KernSmooth", quietly = TRUE)) {
#'   d <- simulate_climate_data(n_stations = 60, start = "2001-01-01", end = "2001-12-31")
#'   rec <- gap_filling(d, cv_folds = 10, verbose = FALSE)
#'   s <- plot_validation_smoothScatter(d, rec, verbose = FALSE)
#'   s$tmax_mean$pearson
#' }
#' @export
plot_validation_smoothScatter <- function(data_list, rec_list,
                                          verbose = getOption("reddTemp.verbose", TRUE)) {
  data_list <- .as_reddtemp_data(data_list, need = "temp")
  rec_list <- .as_reddtemp_rec(rec_list, need = c("rv_tmax", "rv_tmin"))
  .check_independent(rec_list, verbose)
  .msg(verbose, ">> Generating Validation Plots (smoothScatter)...")
  old_par <- graphics::par(no.readonly = TRUE)
  on.exit(graphics::par(old_par))
  graphics::par(mfrow = c(2, 2), mar = c(3.3, 3.5, 2.2, 0.8), mgp = c(2.1, 0.55, 0),
                pty = "s", las = 1, tcl = -0.3, cex.axis = 0.85, cex.lab = 0.95,
                family = "sans")
  my_colramp <- grDevices::colorRampPalette(c("white", "#440154", "#3b528b", "#21908d",
                                              "#5dc863", "#fde725"))
  col_q <- function(m, p) apply(m, 2, stats::quantile, probs = p, na.rm = TRUE, names = FALSE)
  draw_panel <- function(obs_mat, pred_mat, type, title_main, sub_label) {
    both <- !is.na(obs_mat) & !is.na(pred_mat)
    obs_mat[!both] <- NA
    pred_mat[!both] <- NA
    keep <- colSums(both) > 0
    if (sum(keep) < 2) {
      stop("Fewer than two stations have both observations and reference values; ",
           "check that gap_filling() produced reference values (it needs at least 50 ",
           "station-years with complete months per calendar month).", call. = FALSE)
    }
    obs_mat <- obs_mat[, keep, drop = FALSE]
    pred_mat <- pred_mat[, keep, drop = FALSE]
    x <- switch(type, mean = colMeans(obs_mat, na.rm = TRUE), p95 = col_q(obs_mat, 0.95),
                p05 = col_q(obs_mat, 0.05))
    y <- switch(type, mean = colMeans(pred_mat, na.rm = TRUE), p95 = col_q(pred_mat, 0.95),
                p05 = col_q(pred_mat, 0.05))
    r_pearson <- round(stats::cor(x, y), 3)
    sd_val <- stats::sd(x - y)
    lims <- range(c(x, y))
    lims <- lims + c(-1, 1) * diff(lims) * 0.04
    graphics::smoothScatter(x, y, colramp = my_colramp, transformation = function(x) x^0.5,
                            xlim = lims, ylim = lims, main = "", nrpoints = 50,
                            xlab = "Observed (\u00B0C)", ylab = "Reference value (\u00B0C)")
    graphics::abline(a = 0, b = 1, col = "black", lwd = 1)
    graphics::abline(a = sd_val, b = 1, col = "grey40", lty = 2, lwd = 0.8)
    graphics::abline(a = -sd_val, b = 1, col = "grey40", lty = 2, lwd = 0.8)
    graphics::legend("bottomright", bty = "n", cex = 0.85,
                     legend = c(sprintf("r = %.3f", r_pearson), sprintf("SD error = %.2f", sd_val)))
    graphics::mtext(paste(sub_label, title_main), side = 3, line = 0.5, adj = 0, cex = 0.9,
                    font = 2)
    list(x = x, y = y, pearson = r_pearson, sd_error = sd_val)
  }
  out <- list(
    tmax_mean = draw_panel(data_list$tmax, rec_list$rv_tmax, "mean", "TMAX mean", "(a)"),
    tmax_p95 = draw_panel(data_list$tmax, rec_list$rv_tmax, "p95", "TMAX 95th percentile", "(b)"),
    tmin_mean = draw_panel(data_list$tmin, rec_list$rv_tmin, "mean", "TMIN mean", "(c)"),
    tmin_p05 = draw_panel(data_list$tmin, rec_list$rv_tmin, "p05", "TMIN 5th percentile", "(d)"))
  invisible(out)
}

#' Generate Quality Control Diagnostic Plots
#'
#' Visualises the data removed by the deep quality control:
#' \enumerate{
#'   \item \code{hist_reasons}: removed values by reason, for TMAX and TMIN.
#'   \item \code{hist_vars}: removed values by variable.
#'   \item \code{ts_removed_year}: removed values per year.
#'   \item \code{monthly_removed}: removed values per calendar month.
#'   \item \code{removed_summary}: six-panel summary of the removed values, TMAX on
#'     the top row and TMIN on the bottom row: (a, d) distribution of the removed
#'     values, (b, e) difference between each removed value and its reference value,
#'     and (c, f) temporal (Zt) against spatial (Zs) anomaly of the values removed by
#'     the daily check. It shows whether the QC removed gross errors (large
#'     differences, both anomalies high) or plausible extremes. The six panels are
#'     also returned separately in \code{removed_panels}; combining them needs the
#'     'patchwork' package (otherwise only \code{removed_panels} is returned).
#' }
#' Flag 1 = daily anomaly against the station-month and the neighbours;
#' flag 2 = station-month with low correlation with its reference values.
#'
#' Suggested sizes: 180 x 110 mm for \code{removed_summary}, 180 x 80 mm for the
#' histograms and 120 x 90 mm for the yearly and monthly counts.
#'
#' @param data_orig List. Data before QC (\code{tmax}, \code{tmin}, \code{dates}).
#' @param data_qc List. Output of \code{\link{quality_control}} (\code{flags_tmax},
#'   \code{flags_tmin} and \code{removed}). A list with \code{flags$tmax} and
#'   \code{flags$tmin} is also accepted.
#' @param verbose Logical. Print progress messages.
#'
#' @return A list of \code{ggplot} objects, or \code{NULL} if nothing was removed.
#' @examples
#' d <- simulate_climate_data(n_stations = 60, start = "2001-01-01", end = "2001-12-31")
#' d$tmax[100, 3] <- d$tmax[100, 3] + 15
#' qc <- quality_control(d, verbose = FALSE)
#' plots <- qc_plot_diagnostics(d, qc, verbose = FALSE)
#' @export
qc_plot_diagnostics <- function(data_orig, data_qc, verbose = getOption("reddTemp.verbose", TRUE)) {
  .msg(verbose, ">>> Generating QC Diagnostic Plots...")
  flags_tmax <- data_qc$flags_tmax
  flags_tmin <- data_qc$flags_tmin
  if (is.null(flags_tmax) && is.list(data_qc$flags)) {
    flags_tmax <- data_qc$flags$tmax
    flags_tmin <- data_qc$flags$tmin
  }
  if (is.null(flags_tmax) || is.null(flags_tmin)) {
    stop("'data_qc' must contain 'flags_tmax' and 'flags_tmin' (output of quality_control()).",
         call. = FALSE)
  }
  reason_labels <- c("Daily anomaly", "Low correlation (station-month)")
  dates <- as.Date(data_orig$dates)
  get_removed_data <- function(mat_orig, mat_flags, var_label) {
    idx_mat <- which(mat_flags > 0, arr.ind = TRUE)
    if (nrow(idx_mat) == 0) return(NULL)
    data.table::data.table(Date = dates[idx_mat[, 1]], Value = mat_orig[idx_mat],
                           Reason = factor(mat_flags[idx_mat], levels = c(1, 2),
                                           labels = reason_labels),
                           Variable = var_label)
  }
  all_removed <- rbind(get_removed_data(data_orig$tmax, flags_tmax, "TMAX"),
                       get_removed_data(data_orig$tmin, flags_tmin, "TMIN"))
  if (is.null(all_removed) || nrow(all_removed) == 0) {
    .msg(verbose, "   No data removed. Returning NULL.")
    return(NULL)
  }
  colors_reasons <- stats::setNames(c("#E69F00", "#7A7A7A"), reason_labels)
  bottom <- theme(legend.position = "bottom", legend.title = element_blank())

  p_hist_reasons <- ggplot(all_removed, aes(x = Value, fill = Reason)) +
    geom_histogram(bins = 40, position = "stack", colour = "white", linewidth = 0.1) +
    facet_wrap(~Variable, ncol = 2, scales = "free") +
    scale_fill_manual(values = colors_reasons, drop = FALSE) +
    scale_y_continuous(expand = expansion(mult = c(0, 0.05))) +
    labs(x = "Removed value (\u00B0C)", y = "Count") +
    .theme_rt() + bottom

  p_hist_vars <- ggplot(all_removed, aes(x = Value, fill = Variable)) +
    geom_histogram(bins = 40, alpha = 0.6, position = "identity") +
    scale_fill_manual(values = .col_var) +
    scale_y_continuous(expand = expansion(mult = c(0, 0.05))) +
    labs(x = "Removed value (\u00B0C)", y = "Count") +
    .theme_rt() + bottom

  all_removed[, Year := as.integer(format(Date, "%Y"))]
  dt_yearly <- all_removed[, .N, by = .(Year, Variable)]
  template <- data.table::CJ(Year = min(all_removed$Year):max(all_removed$Year),
                             Variable = c("TMAX", "TMIN"))
  dt_yearly <- merge(template, dt_yearly, by = c("Year", "Variable"), all.x = TRUE)
  dt_yearly[is.na(N), N := 0L]
  p_ts_year <- ggplot(dt_yearly, aes(x = Year, y = N, fill = Variable)) +
    geom_col(width = 0.8) +
    facet_wrap(~Variable, ncol = 1, scales = "free_y") +
    scale_fill_manual(values = .col_var) +
    scale_x_continuous(breaks = scales::breaks_pretty(n = 8)) +
    scale_y_continuous(expand = expansion(mult = c(0, 0.08))) +
    labs(x = "Year", y = "Removed values") +
    .theme_rt() + theme(legend.position = "none")

  all_removed[, Month := as.integer(format(Date, "%m"))]
  dt_month <- all_removed[, .N, by = .(Month, Variable)]
  template <- data.table::CJ(Month = 1:12, Variable = c("TMAX", "TMIN"))
  dt_month <- merge(template, dt_month, by = c("Month", "Variable"), all.x = TRUE)
  dt_month[is.na(N), N := 0L]
  dt_month[, MonthLab := factor(month.abb[Month], levels = month.abb)]
  p_monthly <- ggplot(dt_month, aes(x = MonthLab, y = N, fill = Variable)) +
    geom_col(width = 0.7) +
    facet_wrap(~Variable, ncol = 1, scales = "free_y") +
    scale_fill_manual(values = .col_var) +
    scale_y_continuous(expand = expansion(mult = c(0, 0.08))) +
    labs(x = NULL, y = "Removed values") +
    .theme_rt() + theme(legend.position = "none")

  out <- list(hist_reasons = p_hist_reasons, hist_vars = p_hist_vars, ts_removed_year = p_ts_year,
              monthly_removed = p_monthly)
  rem <- data_qc$removed
  if (is.null(rem) || !nrow(rem)) {
    .msg(verbose, "   No 'removed' table in data_qc: the removed-values summary is not drawn.")
    return(out)
  }
  out$removed_panels <- .qc_removed_panels(rem)
  if (requireNamespace("patchwork", quietly = TRUE)) {
    out$removed_summary <- patchwork::wrap_plots(out$removed_panels, ncol = 3, byrow = TRUE)
  }
  out
}

#' Six panels summarising the values removed by the deep QC (TMAX top, TMIN bottom)
#' @noRd
.qc_removed_panels <- function(rem) {
  rem <- data.table::as.data.table(rem)
  rem[, Diff := Value - Pred]
  panels <- list()
  lab <- c("a", "b", "c", "d", "e", "f")
  i <- 0L
  sq <- theme(aspect.ratio = 1)
  for (v in c("TMAX", "TMIN")) {
    dv <- rem[Variable == v]
    i <- i + 1L
    panels[[paste0(v, "_values")]] <- ggplot(dv, aes(x = Value)) +
      geom_histogram(bins = 30, fill = .col_var[[v]], colour = "white", linewidth = 0.1) +
      scale_y_continuous(expand = expansion(mult = c(0, 0.05))) +
      labs(x = paste0("Removed ", v, " (\u00B0C)"), y = "Count",
           title = paste0("(", lab[i], ") ", v, " removed values")) +
      .theme_rt() + sq
    i <- i + 1L
    panels[[paste0(v, "_diff")]] <- ggplot(dv[is.finite(Diff)], aes(x = Diff)) +
      geom_histogram(bins = 30, fill = .col_var[[v]], colour = "white", linewidth = 0.1) +
      geom_vline(xintercept = 0, linewidth = 0.3, colour = "grey20") +
      scale_y_continuous(expand = expansion(mult = c(0, 0.05))) +
      labs(x = "Removed - reference (\u00B0C)", y = "Count",
           title = paste0("(", lab[i], ") Difference")) +
      .theme_rt() + sq
    i <- i + 1L
    dz <- dv[Flag == 1L & is.finite(Zt) & is.finite(Zs)]
    panels[[paste0(v, "_z")]] <- ggplot(dz, aes(x = Zt, y = Zs)) +
      geom_hline(yintercept = 0, linewidth = 0.25, colour = "grey60") +
      geom_vline(xintercept = 0, linewidth = 0.25, colour = "grey60") +
      geom_point(alpha = if (nrow(dz) > 5000) 0.08 else 0.4, size = 0.6, shape = 16,
                 colour = .col_var[[v]]) +
      labs(x = "Temporal anomaly (Zt)", y = "Spatial anomaly (Zs)",
           title = paste0("(", lab[i], ") Anomalies")) +
      .theme_rt() + sq
  }
  panels
}

#' Message when reference values are not independent of the stations
#' @noRd
.check_independent <- function(rec_list, verbose) {
  cv <- attr(rec_list, "cv_folds")
  if (is.null(cv) || cv == 0) {
    .msg(verbose, "   Note: reference values were computed with cv_folds = 0, so each station's ",
         "monthly climatology used its own data. Use gap_filling(..., cv_folds = 10) for an ",
         "independent validation.")
  }
  invisible(NULL)
}
