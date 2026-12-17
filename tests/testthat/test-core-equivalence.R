# The C++ core must reproduce the plain R reference implementations

test_that("month_stats_cpp matches R aggregates", {
  set.seed(1)
  x <- matrix(rnorm(90 * 4, 20, 3), 90)
  x[sample(length(x), 60)] <- NA
  dates <- seq(as.Date("2001-01-01"), by = "day", length.out = 90)
  mi <- reddTemp:::.month_index(dates)
  s <- reddTemp:::month_stats_cpp(x, mi$starts, mi$ends, 1L)
  for (g in seq_len(mi$n)) for (j in 1:4) {
    v <- x[mi$mon == g, j]
    expect_equal(s$n[g, j], sum(!is.na(v)))
    expect_equal(s$mean[g, j], mean(v, na.rm = TRUE), tolerance = 1e-12)
    expect_equal(s$sd[g, j], sd(v, na.rm = TRUE), tolerance = 1e-12)
  }
})

test_that("month_cor_cpp matches cor()", {
  set.seed(2)
  o <- matrix(rnorm(62 * 3), 62)
  p <- o + matrix(rnorm(62 * 3, 0, 0.5), 62)
  o[1:25, 1] <- NA
  dates <- seq(as.Date("2001-07-01"), by = "day", length.out = 62)
  mi <- reddTemp:::.month_index(dates)
  r <- reddTemp:::month_cor_cpp(o, p, mi$starts, mi$ends, 10L, 1L)
  for (g in 1:2) for (j in 1:3) {
    rows <- mi$mon == g
    ok <- !is.na(o[rows, j])
    expected <- if (sum(ok) >= 10) cor(o[rows, j][ok], p[rows, j][ok]) else NA_real_
    expect_equal(r[g, j], expected, tolerance = 1e-12)
  }
})

test_that("daily_rv_cpp matches .lm.fit regressions, including aliased covariates", {
  d <- small_data(n = 15, days = 60)
  d$meta$DCOAST[1:15] <- 50          # constant covariate -> aliased column
  ctx <- reddTemp:::.spatial_context(d)
  anchor <- matrix(runif(60 * 15, 10, 20), 60)
  anchor[5, 3] <- NA
  # Feed the anchor through a 1-month "curve" with weight 0 so that C = anchor
  mp <- list(lo = seq_len(60), hi = seq_len(60), w = rep(0, 60), mon = seq_len(60))
  ok <- !is.na(anchor)
  res <- reddTemp:::daily_rv_cpp(d$tmax, ctx$X, ctx$pool, anchor, ok, mp$lo, mp$hi, mp$w, mp$mon,
                                 seq_len(60), 10L, 5L, TRUE, TRUE, 1L)
  ref <- ref_daily_rv(d$tmax, ctx$X, ctx$pool, anchor, 10, 5)
  expect_equal(res$pred, ref$pred, tolerance = 1e-9)
  expect_equal(res$unc, ref$unc, tolerance = 1e-9)
  # Anchor weight: changing the anchor moves the prediction by wa * delta
  res2 <- reddTemp:::daily_rv_cpp(d$tmax, ctx$X, ctx$pool, anchor + 1, ok, mp$lo, mp$hi, mp$w,
                                  mp$mon, seq_len(60), 10L, 5L, FALSE, FALSE, 1L)
  expect_equal(res2$pred - res$pred, res$wa, tolerance = 1e-9)
})

test_that("fine_refs_cpp matches .lm.fit and glm.fit(Gamma(log))", {
  set.seed(4)
  d <- small_data(n = 25, days = 30)
  ctx <- reddTemp:::.spatial_context(d)
  nm <- 6
  obs_mean <- matrix(rnorm(nm * 25, 15, 3), nm)
  obs_sd <- matrix(rgamma(nm * 25, 6, 2), nm)
  obs_mean[sample(length(obs_mean), 30)] <- NA
  obs_sd[is.na(obs_mean)] <- NA
  rm_mean <- matrix(rnorm(nm * 25, 15, 3), nm)
  rm_sd <- matrix(rgamma(nm * 25, 6, 2), nm)
  rm_mean[2, 3] <- NA
  res <- reddTemp:::fine_refs_cpp(obs_mean, obs_sd, rm_mean, rm_sd, ctx$X, ctx$pool, 15L, 6L, 1L)
  ref <- ref_fine(obs_mean, obs_sd, rm_mean, rm_sd, ctx$X, ctx$pool, 15, 6)
  expect_equal(res$fm_mean, ref$fm_mean, tolerance = 1e-9)
  expect_equal(res$fm_sd, ref$fm_sd, tolerance = 1e-6)
})

test_that("anomaly z-scores match robust R statistics with k neighbours", {
  d <- small_data(n = 12, days = 45)
  ctx <- reddTemp:::.spatial_context(d)
  set.seed(5)
  pred <- d$tmax + matrix(rnorm(length(d$tmax), 0, 1), nrow(d$tmax))
  res <- reddTemp:::anomaly_flags_cpp(d$tmax, pred, ctx$mp$starts, ctx$mp$ends, ctx$pool, 6L, 3L,
                                      3.5, TRUE, 1L)
  ref <- ref_anomaly_z(d$tmax, pred, ctx$mp$mon, ctx$pool, 6, 3)
  expect_equal(res$z, ref, tolerance = 1e-10)
  expect_identical(res$flags, !is.na(ref) & abs(ref) > 3.5)
})

test_that("grid_local_cpp matches the R local regressions", {
  d <- small_data(n = 20, days = 40)
  X <- reddTemp:::.design_matrix(d$meta, d$covars)
  set.seed(6)
  gX <- cbind(1, matrix(rnorm(5 * 3), 5))
  pool <- t(replicate(5, sample(20)))
  sxyz <- matrix(rnorm(20 * 3, sd = 10), 20)
  gxyz <- matrix(rnorm(5 * 3, sd = 10), 5)
  st_mean <- matrix(rnorm(3 * 20, 15), 3)
  st_mean[1, 1:5] <- NA
  res <- reddTemp:::grid_local_cpp(st_mean, st_mean / 5, d$tmax, X, gX, pool, sxyz, gxyz,
                                   12L, 6L, 5L, Inf, 0L, 1, 1, 1L)
  for (q in 1:5) for (m in 1:3) {
    expect_equal(res$ref_mean[m, q],
                 ref_local_ref(st_mean[m, pool[q, ]], pool[q, ], gX[q, ], X, 12, 6, 5),
                 tolerance = 1e-9)
  }
  for (q in 1:5) for (dd in 1:40) {
    v <- d$tmax[dd, pool[q, ]]
    expect_equal(res$raw[dd, q], ref_local_ref(v, pool[q, ], gX[q, ], X, 12, 6, 5), tolerance = 1e-9)
  }
  # leverage guard: pixels far outside the covariate range enlarge the neighbourhood
  gX2 <- gX
  gX2[, 2] <- gX2[, 2] * 6
  res2 <- reddTemp:::grid_local_cpp(st_mean, st_mean / 5, d$tmax, X, gX2, pool, sxyz, gxyz,
                                    6L, 3L, 5L, 0.8, 0L, 1, 1, 1L)
  for (q in 1:5) for (m in 1:3) {
    expect_equal(res2$ref_mean[m, q],
                 ref_local_guard(st_mean[m, pool[q, ]], pool[q, ], gX2[q, ], X, 6, 3, 5, 0.8),
                 tolerance = 1e-9)
  }
  # anomaly method: inverse-distance weighted mean of the first k stations with data
  A <- d$tmax - 15
  A[sample(length(A), 200)] <- NA
  for (pw in c(0, 1, 2)) {
    res3 <- reddTemp:::grid_local_cpp(st_mean, st_mean / 5, A, X, gX, pool, sxyz, gxyz,
                                      8L, 4L, 5L, 1, 1L, pw, 1, 2L)
    for (q in 1:5) {
      dq <- sqrt(colSums((t(sxyz[pool[q, ], ]) - gxyz[q, ])^2))
      for (dd in 1:40) {
        r <- ref_idw(A[dd, pool[q, ]], dq, 8, 4, pw)
        expect_equal(res3$raw[dd, q], r[1], tolerance = 1e-10)
        expect_equal(res3$unc[dd, q], r[2], tolerance = 1e-10)
      }
    }
  }
})
