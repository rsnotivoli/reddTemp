test_that("simulate_region_data builds a consistent example", {
  ex <- simulate_region_data(n_stations = 30, start = "2020-01-01", end = "2020-03-31")
  d <- ex$data
  expect_s3_class(d, "reddtemp_data")
  expect_equal(ncol(d$tmax), 30)
  expect_equal(length(d$dates), 91)
  tr <- attr(d, "truth")
  expect_true(all(tr$tmax > tr$tmin))
  ok <- !is.na(d$tmax)
  expect_lt(max(abs(d$tmax[ok] - tr$tmax[ok])), 0.051)
  # stations are on land and colder with altitude
  expect_true(all(d$meta$DCOAST > 0))
  expect_lt(stats::cor(d$meta$ALT, colMeans(tr$tmax)), -0.5)
  skip_if_not_installed("terra")
  expect_s4_class(ex$covars, "SpatRaster")
  expect_equal(names(ex$covars), c("ALT", "LAT", "DCOAST"))
  # same seed, same data
  ex2 <- simulate_region_data(n_stations = 30, start = "2020-01-01", end = "2020-03-31")
  expect_identical(ex$data$tmax, ex2$data$tmax)
})
