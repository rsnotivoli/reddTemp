# Components that follow the STEAD 2019 method

test_that("quality_control keeps the original observations", {
  d <- small_data(n = 55, days = 200, seed = 21)
  st <- which(!is.na(d$tmax[100, ]))[1]
  d$tmax[100, st] <- d$tmax[100, st] + 15
  qc <- quality_control(d, verbose = FALSE)
  kept <- !is.na(qc$tmax)
  expect_equal(qc$tmax[kept], d$tmax[kept])
  kept <- !is.na(qc$tmin)
  expect_equal(qc$tmin[kept], d$tmin[kept])
  # The table of removed values matches the flags
  rem <- qc$removed
  expect_s3_class(rem, "data.table")
  expect_equal(nrow(rem[Variable == "TMAX"]), sum(qc$flags_tmax > 0))
  r1 <- rem[Variable == "TMAX" & Date == d$dates[100] & ID == colnames(d$tmax)[st]]
  expect_equal(nrow(r1), 1L)
  expect_equal(r1$Value, unname(d$tmax[100, st]))
  expect_gt(abs((r1$Zt + r1$Zs) / 2), stats::qnorm(1 - 5e-6))
  expect_warning(quality_control(d, adjust_sd = TRUE, verbose = FALSE), "is ignored")
})

test_that("incoherent days are swapped by the basic QC (STEAD 2019)", {
  d <- small_data(n = 20, days = 40, seed = 22)
  i <- which(!is.na(d$tmax[5, ]) & !is.na(d$tmin[5, ]))[1]
  tx <- d$tmax[5, i]
  tn <- d$tmin[5, i]
  d$tmax[5, i] <- tn
  d$tmin[5, i] <- tx
  b <- reddTemp:::.qc_basic_internal(reddTemp:::.as_reddtemp_data(d), verbose = FALSE)
  expect_equal(c(b$tmax[5, i], b$tmin[5, i]), c(tx, tn))
  b2 <- reddTemp:::.qc_basic_internal(reddTemp:::.as_reddtemp_data(d), swap_incoherent = FALSE,
                                      verbose = FALSE)
  expect_true(is.na(b2$tmax[5, i]) && is.na(b2$tmin[5, i]))
})

test_that("anomaly_z_cpp matches the STEAD 2019 definitions", {
  set.seed(23)
  dates <- seq(as.Date("2001-01-01"), by = "day", length.out = 62)
  O <- matrix(rnorm(62 * 8, 20, 3), 62)
  P <- O + rnorm(62 * 8)
  O[sample(length(O), 30)] <- NA
  mi <- reddTemp:::.month_index(dates)
  pool <- t(sapply(1:8, function(i) setdiff(1:8, i)))
  r <- reddTemp:::anomaly_z_cpp(O, P, mi$starts, mi$ends, pool, 5L, 3L, 1, 0.5, TRUE, 2L)
  D <- O - P
  for (j in 1:8) for (dd in c(3, 20, 40, 61)) {
    if (is.na(D[dd, j])) next
    m <- mi$mon[dd]
    rows <- mi$starts[m]:mi$ends[m]
    v <- D[setdiff(rows, dd), j]
    v <- v[!is.na(v)]
    expect_equal(r$zt[dd, j], (D[dd, j] - median(v)) / max(IQR(v), 0.5), tolerance = 1e-10)
    nb <- D[dd, pool[j, ]]
    nb <- head(nb[!is.na(nb)], 5)
    expect_equal(r$zs[dd, j], (D[dd, j] - median(nb)) / max(IQR(nb), 0.5), tolerance = 1e-10)
  }
})

test_that("the correlation check of STEAD 2019 removes a month without correlation", {
  d <- small_data(n = 55, days = 365, seed = 24)
  ctx <- reddTemp:::.spatial_context(d)
  pred <- d$tmax + matrix(rnorm(length(d$tmax), 0, 0.7), nrow(d$tmax))
  st <- which.max(colSums(!is.na(d$tmax[152:181, ])))
  bad_rows <- 152:181
  set.seed(1)
  d$tmax[bad_rows, st] <- sample(d$tmax[bad_rows, st])   # dates scrambled
  bad <- reddTemp:::.check_cor_2019(d$tmax, pred, ctx, k = 15)
  expect_true(all(bad[bad_rows, st]))
  expect_lt(mean(bad[, -st]), 0.01)
})

test_that("own-station monthly statistics enter the fine references", {
  d <- small_data(n = 70, days = 365, seed = 25)
  ctx <- reddTemp:::.spatial_context(d)
  m <- d$tmax
  m[, 1] <- m[, 1] + 4                              # a station 4 degrees warmer
  a <- reddTemp:::.calc_monthly_refs(m, ctx, k = 10, use_self = FALSE)
  b <- reddTemp:::.calc_monthly_refs(m, ctx, k = 10, use_self = TRUE)
  ok <- !is.na(a$obs_mean[, 1])
  expect_gt(mean(b$fm_mean[ok, 1] - a$fm_mean[ok, 1]), 0.3)
  expect_equal(a$fm_mean[, -1], b$fm_mean[, -1], ignore_attr = TRUE, tolerance = 2)
  # cv_folds > 0 ignores use_self
  c1 <- reddTemp:::.calc_monthly_refs(m, ctx, k = 10, cv_folds = 5, use_self = FALSE)
  c2 <- reddTemp:::.calc_monthly_refs(m, ctx, k = 10, cv_folds = 5, use_self = TRUE)
  expect_equal(c1$fm_mean, c2$fm_mean)
})

test_that("rescaled reference values follow the monthly references without steps", {
  d <- small_data(n = 70, days = 365, seed = 26)
  ctx <- reddTemp:::.spatial_context(d)
  refs <- reddTemp:::.calc_monthly_refs(d$tmax, ctx, k = 10, use_self = TRUE)
  raw <- reddTemp:::.calc_daily_rv(d$tmax, refs, ctx, k = 10, unc = FALSE)$pred
  rv <- reddTemp:::.rescale_rv(raw, refs, ctx$mp)
  ms <- reddTemp:::month_stats_cpp(rv, ctx$mp$starts, ctx$mp$ends, 1L)
  ok <- refs$ok & ms$n > 25
  expect_lt(median(abs(ms$mean[ok] - refs$fm_mean[ok])), 0.05)
  expect_lt(abs(median(ms$sd[ok] / refs$fm_sd[ok]) - 1), 0.1)
  ms_raw <- reddTemp:::month_stats_cpp(raw, ctx$mp$starts, ctx$mp$ends, 1L)
  expect_gt(median(ms$sd[ok] / ms_raw$sd[ok]), 1)       # variability restored
  # no steps beyond those of the weather itself (the simulated truth)
  expect_lt(jump_ratio(rv, d$dates), jump_ratio(attr(d, "truth")$tmax, d$dates) + 0.15)
})

test_that("gap filling keeps the local climate of a station (station offset)", {
  d <- small_data(n = 70, days = 730, seed = 27)
  truth <- attr(d, "truth")$tmin
  st <- 5
  d$tmin[, st] <- d$tmin[, st] - 3                  # a cold-air pool, 3 degrees colder
  truth[, st] <- truth[, st] - 3
  gap <- which(format(d$dates, "%Y-%m") == "2002-03")
  d$tmin[gap, st] <- NA
  rec <- gap_filling(d, n_neibs = 10, verbose = FALSE)
  rec0 <- gap_filling(d, n_neibs = 10, station_offset = FALSE, verbose = FALSE)
  e1 <- mean(rec$rec_tmin[gap, st] - truth[gap, st])
  e0 <- mean(rec0$rec_tmin[gap, st] - truth[gap, st])
  expect_lt(abs(e1), 1)
  expect_gt(abs(e0), abs(e1))
  # observations are kept
  ok <- !is.na(d$tmax)
  expect_equal(unname(rec$rec_tmax[ok]), unname(d$tmax[ok]), tolerance = 0.051)
})

test_that("grid_local_cpp method 2 adds the anchor as a pseudo-observation", {
  d <- small_data(n = 20, days = 30)
  X <- reddTemp:::.design_matrix(d$meta, d$covars)
  set.seed(28)
  gX <- cbind(1, matrix(rnorm(4 * 3), 4))
  pool <- t(replicate(4, sample(20)))
  sxyz <- matrix(rnorm(20 * 3, sd = 10), 20)
  gxyz <- matrix(rnorm(4 * 3, sd = 10), 4)
  st_mean <- matrix(rnorm(2 * 20, 15), 2)
  anchor <- matrix(rnorm(30 * 4, 15), 30)
  res <- reddTemp:::grid_local_cpp(st_mean, st_mean / 5, d$tmax, X, gX, pool, sxyz, gxyz,
                                   10L, 5L, 5L, Inf, 2L, 1, 1, 1L, anchor)
  for (q in 1:4) for (dd in 1:30) {
    v <- d$tmax[dd, pool[q, ]]
    s <- which(!is.na(v))[1:10]
    Xq <- rbind(X[pool[q, s], ], gX[q, ])
    y <- c(v[s], anchor[dd, q])
    expect_equal(res$raw[dd, q], ref_lm_predict(Xq, y, gX[q, ])$pred, tolerance = 1e-9)
  }
  r3 <- reddTemp:::grid_local_cpp(st_mean, st_mean / 5, d$tmax, X, gX, pool, sxyz, gxyz,
                                  10L, 5L, 5L, Inf, 3L, 1, 1, 1L)
  expect_true(all(is.na(r3$raw)))
  expect_equal(r3$ref_mean, res$ref_mean)
})

test_that("qc_plot_diagnostics draws the summary of removed values", {
  d <- small_data(n = 55, days = 120, seed = 29)
  st <- which(!is.na(d$tmax[60, ]))[1]
  d$tmax[60, st] <- d$tmax[60, st] + 15
  qc <- quality_control(d, verbose = FALSE)
  p <- qc_plot_diagnostics(d, qc, verbose = FALSE)
  expect_length(p$removed_panels, 6)
  expect_true(all(vapply(p$removed_panels, inherits, logical(1), "ggplot")))
  skip_if_not_installed("patchwork")
  expect_s3_class(p$removed_summary, "patchwork")
})
