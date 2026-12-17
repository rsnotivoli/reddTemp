test_that("arguments in ... reach the basic QC (minvals, ranges)", {
  d <- small_data(n = 55, days = 90)
  expect_no_error(qc <- quality_control(d, minvals = 5, tmax_range = c(-20, 45), verbose = FALSE))
  expect_s3_class(qc, "reddtemp_data")
  expect_true(all(qc$flags_tmax %in% 0:2))
})

test_that("incremental updates give the same QC as full recomputation", {
  d <- small_data(n = 55, days = 200, seed = 11)
  d$tmax[c(30, 80, 150), c(2, 7, 11)] <- d$tmax[c(30, 80, 150), c(2, 7, 11)] + 12
  d0 <- reddTemp:::.qc_basic_internal(reddTemp:::.as_reddtemp_data(d), verbose = FALSE)
  a <- reddTemp:::.qc_deep_internal(d0, incremental = TRUE, verbose = FALSE)
  b <- reddTemp:::.qc_deep_internal(d0, incremental = FALSE, verbose = FALSE)
  expect_identical(a$flags_tmax, b$flags_tmax)
  expect_identical(a$flags_tmin, b$flags_tmin)
  expect_equal(a$pred_tmax, b$pred_tmax, tolerance = 1e-8)
})

test_that("gross errors are detected", {
  d <- small_data(n = 55, days = 365, seed = 12)
  st <- which(!is.na(d$tmax[200, ]))[1]
  d$tmax[200, st] <- d$tmax[200, st] + 15
  qc <- quality_control(d, verbose = FALSE)
  # Removed as a daily anomaly, and its station-month is kept
  expect_equal(unname(qc$flags_tmax[200, st]), 1L)
  expect_true(is.na(qc$tmax[200, st]))
  month_rows <- which(format(d$dates, "%Y-%m") == format(d$dates[200], "%Y-%m"))
  expect_lte(sum(qc$flags_tmax[month_rows, st] > 0), 2)
})

test_that("spatial checks use the nearest neighbours, not the whole network", {
  d <- small_data(n = 30, days = 31, seed = 13)
  ctx <- reddTemp:::.spatial_context(d)
  # A far station with a huge bias must not influence the z-score of the others
  pred <- d$tmax
  pred[] <- d$tmax - rnorm(length(d$tmax), 0, 0.5)
  far <- ctx$pool[1, 29]
  z1 <- reddTemp:::.detect_anomalies(d$tmax, pred, ctx, k = 10, return_z = TRUE)$z
  pred[, far] <- pred[, far] - 50
  z2 <- reddTemp:::.detect_anomalies(d$tmax, pred, ctx, k = 10, return_z = TRUE)$z
  near_ok <- !far %in% ctx$pool[1, 1:10]
  expect_true(near_ok)
  expect_equal(z1[, 1], z2[, 1])
})

test_that("qc_summary_stats uses the observations that entered the QC as denominator", {
  dates <- seq(as.Date("2020-01-01"), as.Date("2020-01-10"), by = "day")
  f <- matrix(0L, 10, 2)
  f[1:2, 1] <- 1L
  tx <- matrix(1, 10, 2)
  tx[3:10, 2] <- NA          # never observed
  tx[1:2, 1] <- NA           # removed by QC
  s <- qc_summary_stats(list(flags_tmax = f, flags_tmin = f, tmax = tx, tmin = tx, dates = dates),
                        verbose = FALSE)
  expect_equal(s$Percent_Days[s$Variable == "TMAX" & s$Flag_Code == 1], 100 * 2 / 12,
               tolerance = 1e-5)
})

test_that("qc_plot_diagnostics labels flags by their meaning", {
  d <- small_data(n = 55, days = 120, seed = 14)
  st <- which(!is.na(d$tmax[60, ]))[1]
  d$tmax[60, st] <- d$tmax[60, st] + 15
  qc <- quality_control(d, verbose = FALSE)
  p <- qc_plot_diagnostics(d, qc, verbose = FALSE)
  dat <- p$hist_reasons$data
  labels <- c("Daily anomaly", "Low correlation (station-month)")
  expect_equal(levels(dat$Reason), labels)
  idx <- which(qc$flags_tmax > 0, arr.ind = TRUE)
  expect_equal(as.character(dat$Reason[dat$Variable == "TMAX"]), labels[qc$flags_tmax[idx]])
})

test_that("a shifted station-month is removed by the correlation check", {
  d <- small_data(n = 55, days = 365, seed = 15)
  st <- which.max(colSums(!is.na(d$tmax[152:181, ])))
  truth <- attr(d, "truth")$tmax
  d$tmax[152:181, st] <- round(truth[152:181 - 10, st] - mean(truth[152:181 - 10, st]) +
                                 mean(truth[152:181, st]), 1)
  qc <- quality_control(d, verbose = FALSE)
  expect_gt(mean(qc$flags_tmax[152:181, st] > 0), 0.8)
})

test_that("calibrate_qc reports detection by error size", {
  d <- small_data(n = 55, days = 365, seed = 16)
  cal <- calibrate_qc(d, alphas = c(1e-4, 1e-6), verbose = FALSE)
  expect_equal(nrow(cal), 2)
  expect_true(all(cal$det_10_15 > 0.9))
  expect_true(cal$removed_untouched_pct[1] >= cal$removed_untouched_pct[2])
})
