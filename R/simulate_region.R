#' Simulate a station network and its covariates over a synthetic region
#'
#' @description
#' Builds a complete, reproducible example: a synthetic region with relief and a
#' coastline, a network of stations with daily TMAX and TMIN, and the covariate
#' raster needed by \code{\link{grid_temp}}. It is meant for tutorials and tests of
#' the whole workflow (quality control, gap filling, validation and gridding).
#'
#' @details
#' The region spans 1.6\eqn{^\circ}W to 0.4\eqn{^\circ}E and 40 to 41.5\eqn{^\circ}N
#' (WGS84). The sea lies to the east of an irregular coastline near 0.2\eqn{^\circ}E. The relief has a mountain range in
#' the north-west (about 1 800 m), a central plateau and a valley that runs to the
#' coast. Covariates are altitude (\code{ALT}, m), latitude (\code{LAT}) and distance
#' to the coast (\code{DCOAST}, km).
#'
#' Daily temperatures combine a seasonal cycle whose mean and amplitude depend on
#' altitude, latitude and distance to the coast (the sea cools summer maxima and
#' warms minima); regional anomalies with spatial gradients (west-east, south-north
#' and altitude) that persist from day to day; and independent local noise. Stations
#' are placed preferably at low altitudes, start on different dates, and have random
#' gaps.
#'
#' @param n_stations Integer. Number of stations.
#' @param start,end Start and end dates.
#' @param res Numeric. Resolution of the covariate raster in degrees (default 0.02,
#'   about 2 km).
#' @param missing Proportion of station-days removed at random.
#' @param late_start Proportion of stations that start after \code{start} (at a random
#'   date in the first half of the period).
#' @param seed Integer seed (the global random state is restored afterwards).
#'
#' @return A list with
#'   \itemize{
#'     \item \code{data}: a \code{reddtemp_data} object (stations), with an attribute
#'       \code{"truth"} that holds the complete true series (\code{tmax}, \code{tmin}).
#'     \item \code{covars}: a \code{SpatRaster} with the layers \code{ALT}, \code{LAT}
#'       and \code{DCOAST} (sea cells are \code{NA}), or \code{NULL} if the 'terra'
#'       package is not installed.
#'   }
#' @examples
#' ex <- simulate_region_data(n_stations = 40, start = "2020-01-01", end = "2020-12-31")
#' ex$data
#' if (!is.null(ex$covars)) terra::plot(ex$covars[["ALT"]])
#' @seealso \code{\link{simulate_climate_data}} for a simpler network without relief.
#' @export
simulate_region_data <- function(n_stations = 80, start = "2019-01-01", end = "2020-12-31",
                                 res = 0.02, missing = 0.05, late_start = 0.3, seed = 1) {
  if (exists(".Random.seed", envir = globalenv(), inherits = FALSE)) {
    old_seed <- get(".Random.seed", envir = globalenv(), inherits = FALSE)
    on.exit(assign(".Random.seed", old_seed, envir = globalenv()), add = TRUE)
  } else {
    on.exit(rm(".Random.seed", envir = globalenv()), add = TRUE)
  }
  set.seed(seed)
  xmin <- -1.6; xmax <- 0.4; ymin <- 40; ymax <- 41.5; coast <- 0.2

  # Pixel centres of the region (land and sea)
  lon <- seq(xmin + res / 2, xmax - res / 2, by = res)
  lat <- seq(ymax - res / 2, ymin + res / 2, by = -res)
  grid <- expand.grid(lon = lon, lat = lat)        # row-major order, as in 'terra'
  cov_grid <- .region_covariates(grid$lon, grid$lat, coast)
  land <- cov_grid$DCOAST > 0

  # Stations: land pixels, preferably low
  cand <- which(land & cov_grid$DCOAST > 1)
  p <- exp(-cov_grid$ALT[cand] / 700)
  pick <- cand[sample.int(length(cand), n_stations, prob = p)]
  st_lon <- grid$lon[pick] + stats::runif(n_stations, -res / 3, res / 3)
  st_lat <- grid$lat[pick] + stats::runif(n_stations, -res / 3, res / 3)
  cov_st <- .region_covariates(st_lon, st_lat, coast)
  ids <- sprintf("ST%03d", seq_len(n_stations))
  meta <- data.table::data.table(ID = ids, LON = round(st_lon, 4), LAT = round(st_lat, 4),
                                 ALT = round(cov_st$ALT), DCOAST = round(cov_st$DCOAST, 1))

  # Daily temperatures
  dates <- seq(as.Date(start), as.Date(end), by = "day")
  nd <- length(dates)
  w <- cos(2 * pi * (as.integer(format(dates, "%j")) - 200) / 365.25)   # 1 in summer
  sea <- exp(-meta$DCOAST / 20)                                          # 1 at the coast
  tx_mean <- 27 - 0.0065 * meta$ALT - 0.6 * (meta$LAT - 40)
  tx_amp <- 9.5 - 3 * sea
  tn_mean <- 11.5 - 0.0050 * meta$ALT - 0.5 * (meta$LAT - 40) + 2.5 * sea
  tn_amp <- 7.5 - 2.5 * sea
  ar <- function(sd, phi = 0.75) as.numeric(stats::arima.sim(list(ar = phi), nd, sd = sd))
  # Regional anomaly and three spatial modes (west-east, south-north, altitude)
  m1 <- (meta$LON + 0.6) / 0.6
  m2 <- (meta$LAT - 40.75) / 0.45
  m3 <- (meta$ALT - 500) / 500
  a0 <- ar(1.8); a1 <- ar(0.6); a2 <- ar(0.5); a3 <- ar(0.6, 0.6)
  anom_x <- outer(a0, rep(1, n_stations)) + outer(a1, m1) + outer(a2, m2) + outer(a3, m3)
  anom_n <- 0.8 * outer(a0, rep(1, n_stations)) + outer(a1, m1) + outer(a2, m2) -
    outer(a3, m3)
  tx <- outer(rep(1, nd), tx_mean) + outer(w, tx_amp) - outer(pmax(w, 0), 2.5 * sea) +
    anom_x + matrix(stats::rnorm(nd * n_stations, 0, 0.7), nd)
  tn <- outer(rep(1, nd), tn_mean) + outer(w, tn_amp) + anom_n +
    matrix(stats::rnorm(nd * n_stations, 0, 0.8), nd)
  tn <- pmin(tn, tx - 0.5)
  colnames(tx) <- colnames(tn) <- ids

  # Gaps: late starts and random missing days
  otx <- round(tx, 1)
  otn <- round(tn, 1)
  late <- sample.int(n_stations, round(late_start * n_stations))
  for (j in late) {
    first <- sample.int(max(1L, nd %/% 2), 1)
    otx[seq_len(first), j] <- NA
    otn[seq_len(first), j] <- NA
  }
  mask <- matrix(stats::runif(nd * n_stations) < missing, nd)
  otx[mask] <- NA
  otn[mask] <- NA

  data <- new_reddtemp_data(otx, otn, meta, dates, c("ALT", "LAT", "DCOAST"))
  attr(data, "truth") <- list(tmax = tx, tmin = tn)

  covars <- NULL
  if (requireNamespace("terra", quietly = TRUE)) {
    covars <- terra::rast(nrows = length(lat), ncols = length(lon), xmin = xmin, xmax = xmax,
                          ymin = ymin, ymax = ymax, crs = "EPSG:4326", nlyrs = 3)
    v <- cbind(cov_grid$ALT, grid$lat, cov_grid$DCOAST)
    v[!land, ] <- NA
    terra::values(covars) <- v
    names(covars) <- c("ALT", "LAT", "DCOAST")
  }
  list(data = data, covars = covars)
}

#' Relief and distance to the coast of the synthetic region
#' @noRd
.region_covariates <- function(lon, lat, coast) {
  g <- function(x0, y0, sx, sy, h) h * exp(-((lon - x0)^2 / (2 * sx^2) + (lat - y0)^2 / (2 * sy^2)))
  # mountain range (NW), plateau (centre), secondary ridge (SW)
  alt <- 150 + g(-1.25, 41.25, 0.18, 0.12, 1650) + g(-1.0, 41.15, 0.25, 0.08, 700) +
    g(-0.8, 40.55, 0.35, 0.25, 550) + g(-1.4, 40.25, 0.12, 0.1, 900)
  # valley from the plateau to the coast
  valley <- exp(-((lat - (40.9 - 0.3 * (lon + 0.4)))^2) / (2 * 0.06^2)) *
    stats::plogis((lon + 0.95) / 0.06)
  alt <- alt * (1 - 0.7 * valley)
  # irregular coastline (east) and relief that falls towards it
  shore <- coast + 0.06 * sin(lat * 9) + 0.04 * sin(lat * 23 + 1)
  dcoast <- pmax(0, (shore - lon) * 111.32 * cos(lat * pi / 180))
  alt <- alt * (1 - exp(-dcoast / 12)) + 2
  list(ALT = pmax(round(alt), 0), DCOAST = dcoast)
}
