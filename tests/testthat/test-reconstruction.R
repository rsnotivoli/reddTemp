test_that("reconstruction has no steps at month boundaries", {
  d <- simulate_climate_data(n_stations = 30, start = "2001-01-01", end = "2002-12-31", seed = 21)
  rec <- gap_filling(quality_control(d, verbose = FALSE), verbose = FALSE)
  truth <- attr(d, "truth")$tmax
  expect_lt(abs(jump_ratio(rec$rec_tmax, d$dates) - jump_ratio(truth, d$dates)), 0.3)
  expect_lt(sqrt(mean((rec$rv_tmax - truth)^2, na.rm = TRUE)), 1.5)
})

test_that("cv_folds makes reference values independent of the station's own data", {
  d <- small_data(n = 70, days = 120, seed = 22)
  d2 <- d
  d2$tmax[, 4] <- d2$tmax[, 4] + 5
  a <- gap_filling(d, cv_folds = 5, verbose = FALSE)
  b <- gap_filling(d2, cv_folds = 5, verbose = FALSE)
  expect_gt(mean(!is.na(a$rv_tmax[, 4])), 0.9)
  expect_equal(a$rv_tmax[, 4], b$rv_tmax[, 4])
  c0 <- gap_filling(d, cv_folds = 0, verbose = FALSE)
  c2 <- gap_filling(d2, cv_folds = 0, verbose = FALSE)
  expect_false(isTRUE(all.equal(c0$rv_tmax[, 4], c2$rv_tmax[, 4])))
  expect_equal(attr(a, "cv_folds"), 5L)
})

test_that("validation uses reference values, not the gap-filled series", {
  d <- small_data(n = 70, days = 120, seed = 23)
  rec <- gap_filling(d, cv_folds = 5, verbose = FALSE)
  skip_if_not_installed("KernSmooth")
  grDevices::pdf(NULL)
  s <- plot_validation_smoothScatter(d, rec, verbose = FALSE)
  grDevices::dev.off()
  expect_false(isTRUE(all.equal(s$tmax_mean$x, s$tmax_mean$y)))
  v <- calculate_validation_stats(d, rec, verbose = FALSE)
  expect_true(all(c("monthly_stats", "altitude_stats") %in% names(v)))
})

test_that("load_climate_data keeps numeric IDs and leading zeros", {
  dir <- tempfile()
  dir.create(dir)
  ids <- c("0101", "0102", "0103")
  m <- data.frame(ID = ids, LON = 0:2, LAT = 40, ALT = 1:3)
  x <- matrix(1:15, 5, dimnames = list(NULL, ids))
  utils::write.csv(m, file.path(dir, "m.csv"), row.names = FALSE, quote = FALSE)
  utils::write.csv(x, file.path(dir, "x.csv"), row.names = FALSE, quote = FALSE)
  d <- load_climate_data(file.path(dir, "x.csv"), file.path(dir, "x.csv"), file.path(dir, "m.csv"),
                         "2000-01-01", "2000-01-05", covars = "ALT", verbose = FALSE)
  expect_equal(d$meta$ID, ids)
  expect_equal(colnames(d$tmax), ids)
  m2 <- data.frame(ID = 101:103, LON = 0:2, LAT = 40, ALT = 1:3)
  x2 <- matrix(1:15, 5, dimnames = list(NULL, 101:103))
  utils::write.csv(m2, file.path(dir, "m2.csv"), row.names = FALSE, quote = FALSE)
  utils::write.csv(x2, file.path(dir, "x2.csv"), row.names = FALSE, quote = FALSE)
  expect_no_error(load_climate_data(file.path(dir, "x2.csv"), file.path(dir, "x2.csv"),
                                    file.path(dir, "m2.csv"), "2000-01-01", "2000-01-05",
                                    covars = "ALT", verbose = FALSE))
})

test_that("plain lists are accepted and the caller's metadata is not modified", {
  d <- unclass(small_data(n = 55, days = 60))
  attr(d, "truth") <- NULL
  meta_before <- data.table::copy(d$meta)
  d$meta[, ID := ID]
  rec <- gap_filling(d, verbose = FALSE)
  expect_identical(d$meta, meta_before)
  expect_s3_class(rec, "reddtemp_rec")
})

test_that("grid_temp writes smooth grids", {
  skip_if_not_installed("terra")
  skip_if_not_installed("ncdf4")
  d <- simulate_climate_data(n_stations = 30, start = "2001-01-01", end = "2001-12-31", seed = 24)
  rec <- gap_filling(d, verbose = FALSE)
  r <- terra::rast(nrows = 8, ncols = 8, xmin = -2, xmax = 2, ymin = 39, ymax = 43)
  xy <- terra::crds(r, na.rm = FALSE)
  covs <- terra::rast(r, nlyrs = 3)
  names(covs) <- c("ALT", "LAT", "DCOAST")
  terra::values(covs) <- cbind(600 + 300 * sin(xy[, 1]), xy[, 2], (xy[, 1] + 2) * 75)
  out <- file.path(tempdir(), "grid_test")
  files <- grid_temp(d, rec, covs, out, min_neibs = 6, verbose = FALSE)
  expect_length(files, 4)
  g <- terra::values(terra::rast(files[1]))
  expect_lt(jump_ratio(t(g), d$dates), 1.6)
  g2 <- terra::values(terra::rast(grid_temp(d, rec, covs, file.path(tempdir(), "grid_test2"),
                                            min_neibs = 6, ncpu = 2, chunk_size = 7,
                                            verbose = FALSE)[1]))
  expect_equal(g, g2)
  expect_null(formals(grid_temp)$scale_variance)
  # the regression method still runs and is also continuous
  f3 <- grid_temp(d, rec, covs, file.path(tempdir(), "grid_test3"), min_neibs = 6,
                  daily_method = "regression", verbose = FALSE)
  expect_lt(jump_ratio(t(terra::values(terra::rast(f3[1]))), d$dates), 1.6)
  # geometry, time and CRS are written as terra expects
  r1 <- terra::rast(files[1])
  expect_equal(as.vector(terra::ext(r1)), as.vector(terra::ext(covs)))
  expect_equal(terra::time(r1), d$dates)
  expect_true(terra::same.crs(r1, covs))
})

test_that("grid_temp stays within the observed range with few low stations", {
  skip_if_not_installed("terra")
  skip_if_not_installed("ncdf4")
  d <- simulate_climate_data(n_stations = 80, start = "2001-01-01", end = "2001-12-31", seed = 31)
  rec <- gap_filling(d, verbose = FALSE)
  # keep the observations of 8 low stations only (as in the first years of a network)
  low <- order(d$meta$ALT)[1:8]
  obs <- d
  obs$tmax[, -low] <- NA
  obs$tmin[, -low] <- NA
  rec$rec_tmax[, low] <- obs$tmax[, low]
  rec$rec_tmin[, low] <- obs$tmin[, low]
  r <- terra::rast(nrows = 10, ncols = 10, xmin = -2, xmax = 2, ymin = 39, ymax = 43)
  xy <- terra::crds(r, na.rm = FALSE)
  covs <- terra::rast(r, nlyrs = 3)
  names(covs) <- c("ALT", "LAT", "DCOAST")
  terra::values(covs) <- cbind(200 + 900 * (xy[, 1] + 2) / 4, xy[, 2], (xy[, 1] + 2) * 75)
  f <- grid_temp(obs, rec, covs, file.path(tempdir(), "grid_sparse"), min_neibs = 5,
                 verbose = FALSE)
  g <- terra::values(terra::rast(f[1]))
  rng <- range(rec$rec_tmax)
  expect_true(all(g >= rng[1] - 10 & g <= rng[2] + 10, na.rm = TRUE))
  u <- terra::values(terra::rast(f[2]))
  expect_lt(max(u, na.rm = TRUE), 10)
})

test_that("grid_temp warns when rec_list does not hold the observations of obs_list", {
  skip_if_not_installed("terra")
  skip_if_not_installed("ncdf4")
  d <- simulate_climate_data(n_stations = 30, start = "2001-01-01", end = "2001-03-31", seed = 24)
  rec <- gap_filling(d, verbose = FALSE)
  rec$rec_tmax <- rec$rec_tmax + 1
  r <- terra::rast(nrows = 4, ncols = 4, xmin = -2, xmax = 2, ymin = 39, ymax = 43)
  covs <- terra::rast(r, nlyrs = 3)
  names(covs) <- c("ALT", "LAT", "DCOAST")
  xy <- terra::crds(r, na.rm = FALSE)
  terra::values(covs) <- cbind(600 + 300 * sin(xy[, 1]), xy[, 2], (xy[, 1] + 2) * 75)
  expect_warning(grid_temp(d, rec, covs, file.path(tempdir(), "grid_warn"), min_neibs = 6,
                           verbose = FALSE), "differ from")
})

test_that("NetCDF writer keeps a projected geometry", {
  skip_if_not_installed("terra")
  skip_if_not_installed("ncdf4")
  r <- terra::rast(nrows = 5, ncols = 7, xmin = 400000, xmax = 470000, ymin = 4400000,
                   ymax = 4450000, crs = "EPSG:25831")
  cells <- c(1, 5, 12, 35)
  vals <- matrix(as.numeric(1:8), 4)
  dates <- as.Date(c("2001-01-01", "2001-01-02"))
  f <- tempfile(fileext = ".nc")
  reddTemp:::.write_nc_layers(r, cells, vals, dates, "TMAX", f)
  g <- terra::rast(f)
  expect_equal(as.vector(terra::ext(g)), as.vector(terra::ext(r)))
  expect_true(terra::same.crs(g, r))
  expect_equal(unname(terra::values(g)[cells, ]), vals)
  expect_true(all(is.na(terra::values(g)[-cells, ])))
  expect_equal(terra::time(g), dates)
})
