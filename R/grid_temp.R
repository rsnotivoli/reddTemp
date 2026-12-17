#' Generate gridded temperature data
#'
#' @description
#' Generates daily temperature grids (TMAX and TMIN) and their uncertainties by
#' interpolating station data onto a covariate raster. The climatology of every pixel
#' comes from the gap-filled series and the day-to-day variability from the
#' observations.
#'
#' @details
#' For each pixel:
#' \enumerate{
#'   \item \strong{Neighbour search with altitude penalty:} stations are ranked by
#'         horizontal distance (km) plus 1.11 km per 100 m of elevation difference.
#'   \item \strong{Monthly references:} local mean and standard deviation for every
#'         month, by multiple linear regression on the gap-filled station statistics of
#'         the \code{n_neibs} nearest stations. When the pixel lies outside the
#'         covariate range of those stations (leverage \eqn{h_0} above
#'         \code{max_leverage}), the neighbourhood is doubled until it does not, or
#'         until every station is used. This avoids extrapolating the covariate effects
#'         from a cluster of similar stations.
#'   \item \strong{Smooth daily curves:} monthly values are converted to daily curves
#'         with a mean-preserving interpolation: the monthly average of the daily curve
#'         equals the monthly value exactly, and the curve has no steps at month
#'         boundaries.
#'   \item \strong{Daily value}, according to \code{daily_method}:
#'     \itemize{
#'       \item \code{"anomaly"} (default): every observation is converted to an anomaly
#'             with respect to the smooth daily curve of its own station (from the
#'             gap-filled series), and the anomalies of the \code{n_neibs} nearest
#'             stations with data are averaged with inverse-distance weights
#'             (\eqn{1/(d + 1\,km)^{p}}, \eqn{p} = \code{idw_power}, \eqn{d} in the
#'             search metric). The value is the reference curve plus that anomaly.
#'             The interpolated anomaly is always between the anomalies of the
#'             neighbours, so the result cannot drift outside the observed range even
#'             when only a few, low stations are available.
#'       \item \code{"regression"}: the method of STEAD 2019. A multiple linear
#'             regression on the covariates of the observed neighbours plus the pixel's
#'             daily reference as a pseudo-observation, which keeps the regression from
#'             extrapolating where the neighbours do not cover the pixel's covariates.
#'             Its departure from the smooth curve of its own monthly means is rescaled
#'             to the reference SD (\code{scale_variance = TRUE}, the standardisation of
#'             STEAD 2019, here with smooth curves) and added to the reference curve.
#'             Where the network is sparse, \code{"anomaly"} is usually more robust.
#'     }
#'   \item \strong{Uncertainty:} for \code{"anomaly"},
#'         \eqn{\sqrt{s_a^2 + s_c^2}}, where \eqn{s_a} is the weighted root mean square
#'         of the leave-one-out errors of the anomaly interpolation among the
#'         neighbours and \eqn{s_c} the standard error of prediction of the monthly
#'         regression (as a smooth daily curve). For \code{"regression"}, the standard
#'         error of prediction of the daily regression, \eqn{\sigma \sqrt{1 + h}}.
#'   \item \strong{Physical consistency:} pixel-days with TMAX < TMIN are swapped
#'         (STEAD 2019).
#' }
#' Years are processed independently: the daily values are computed for the year plus
#' one month on each side, and the interpolation is conditioned on three months on
#' each side, so 31 December / 1 January is as smooth as any other day.
#' Pixels are processed in chunks of \code{chunk_size} with \code{ncpu} threads.
#'
#' \code{rec_list} must be the output of \code{\link{gap_filling}} applied to
#' \code{obs_list} (it keeps the observations and fills the gaps). A warning is given
#' when the observations of both objects differ, because the anomalies are computed
#' from the observations of \code{obs_list} and the climatology of \code{rec_list}.
#'
#' @param obs_list List with the observed daily data: \code{tmax}, \code{tmin},
#'   \code{covars}, \code{meta} (with LON, LAT and the covariates) and \code{dates}.
#' @param rec_list List with the gap-filled matrices \code{rec_tmax} and \code{rec_tmin}.
#' @param r_covars \code{SpatRaster} in geographic coordinates (longitude and latitude,
#'   e.g. EPSG:4326) with one layer per covariate, named as \code{obs_list$covars}
#'   (\code{ALT}, altitude in metres, is required). Cells that are \code{NA} are not
#'   gridded.
#' @param out_dir Directory for the NetCDF files (created if needed).
#' @param n_neibs Integer. Target number of valid neighbours (default 15).
#' @param min_neibs Integer. Minimum valid neighbours; otherwise the value is NA (default 10).
#' @param ncpu Integer. Number of threads (default 1).
#' @param pool_size Integer or NULL. Number of nearest stations kept as candidates per
#'   pixel. NULL (default) keeps all stations. Smaller values save memory but the pool
#'   must contain at least \code{n_neibs} stations with data on every day, also in the
#'   years with the fewest stations.
#' @param min_days_month Integer. Minimum days for a station-month statistic (default 10).
#' @param scale_variance Logical. Only for \code{daily_method = "regression"}: rescale
#'   the departure of the regression to the reference SD. Default \code{NULL}:
#'   \code{TRUE} for \code{"regression"} (STEAD 2019); ignored for \code{"anomaly"}.
#' @param chunk_size Integer. Pixels processed at once (default 20000).
#' @param daily_method Character. \code{"anomaly"} (default) or \code{"regression"};
#'   see Details.
#' @param max_leverage Numeric. Maximum leverage of a pixel in the monthly regressions
#'   before the neighbourhood is enlarged (default 1; \code{Inf} disables it).
#' @param idw_power Numeric. Power of the inverse-distance weights of the anomalies
#'   (default 1; 0 gives equal weights).
#' @param years Integer vector or NULL. Years to grid (default NULL: every year of
#'   \code{obs_list$dates}). Useful to resume an interrupted run: each year is
#'   conditioned on the observations of the surrounding months as in a full run, so
#'   the result is identical.
#' @param verbose Logical. Print progress messages.
#'
#' @return Invisibly, the paths of the files written. For each variable and year, two
#'   NetCDF files are written to \code{out_dir}: \code{<VAR>_MEAN_<year>.nc} and
#'   \code{<VAR>_UNC_<year>.nc}.
#' @examples
#' \donttest{
#' if (requireNamespace("terra", quietly = TRUE) && requireNamespace("ncdf4", quietly = TRUE)) {
#'   d <- simulate_climate_data(n_stations = 60, start = "2001-01-01", end = "2001-12-31")
#'   rec <- gap_filling(d, verbose = FALSE)
#'   r <- terra::rast(nrows = 10, ncols = 10, xmin = -2, xmax = 2, ymin = 39, ymax = 43)
#'   xy <- terra::crds(r, na.rm = FALSE)
#'   covs <- terra::rast(r, nlyrs = 3)
#'   names(covs) <- c("ALT", "LAT", "DCOAST")
#'   terra::values(covs) <- cbind(500 + 300 * sin(xy[, 1]), xy[, 2], (xy[, 1] + 2) * 75)
#'   files <- grid_temp(d, rec, covs, file.path(tempdir(), "grids"), verbose = FALSE)
#'   basename(files)
#' }
#' }
#' @export
grid_temp <- function(obs_list, rec_list, r_covars, out_dir, n_neibs = 15, min_neibs = 10,
                      ncpu = 1, pool_size = NULL, min_days_month = 10, scale_variance = NULL,
                      chunk_size = 20000, daily_method = c("anomaly", "regression"),
                      max_leverage = 1, idw_power = 1, years = NULL,
                      verbose = getOption("reddTemp.verbose", TRUE)) {
  if (!requireNamespace("terra", quietly = TRUE)) {
    stop("Package 'terra' is required by grid_temp(). Please install it.", call. = FALSE)
  }
  if (!requireNamespace("ncdf4", quietly = TRUE)) {
    stop("Package 'ncdf4' is required by grid_temp(). Please install it.", call. = FALSE)
  }
  daily_method <- match.arg(daily_method)
  method_id <- if (daily_method == "anomaly") 1L else 2L
  if (is.null(scale_variance)) scale_variance <- daily_method == "regression"
  if (!is.numeric(max_leverage) || length(max_leverage) != 1 || is.na(max_leverage) ||
      max_leverage <= 0) {
    stop("'max_leverage' must be a positive number (Inf to disable).", call. = FALSE)
  }
  if (!is.numeric(idw_power) || length(idw_power) != 1 || is.na(idw_power) || idw_power < 0) {
    stop("'idw_power' must be a non-negative number.", call. = FALSE)
  }
  obs_list <- .as_reddtemp_data(obs_list, arg = "obs_list")
  rec_list <- .as_reddtemp_rec(rec_list)
  .msg(verbose, "==========================================================")
  .msg(verbose, "                STARTING GRID RECONSTRUCTION              ")
  .msg(verbose, "==========================================================")
  covar_names <- obs_list$covars
  if (!"ALT" %in% covar_names) stop("'ALT' must be in covariates.", call. = FALSE)
  if (!all(covar_names %in% names(r_covars))) {
    stop("Raster layers must include all covariates.", call. = FALSE)
  }
  e <- as.vector(terra::ext(r_covars))
  if (isFALSE(suppressWarnings(terra::is.lonlat(r_covars, warn = FALSE))) ||
      any(abs(e[1:2]) > 180) || any(abs(e[3:4]) > 90)) {
    stop("'r_covars' must be in geographic coordinates (longitude and latitude in ",
         "degrees, e.g. EPSG:4326), like 'LON' and 'LAT' of the stations. ",
         "Use terra::project() first.", call. = FALSE)
  }
  if (!identical(dim(rec_list$rec_tmax), dim(obs_list$tmax))) {
    stop("'rec_list' and 'obs_list' matrices must have the same dimensions.", call. = FALSE)
  }
  .check_rec_consistency(obs_list, rec_list)
  if (!dir.exists(out_dir)) dir.create(out_dir, recursive = TRUE)
  nthr <- .nthreads(ncpu)
  .msg(verbose, sprintf(">> Daily method: %s", daily_method))

  # GRID ----
  grid_df <- terra::as.data.frame(r_covars, xy = TRUE, na.rm = TRUE, cells = TRUE)
  valid_cell_indices <- grid_df$cell
  n_pixels_valid <- nrow(grid_df)
  n_pixels_total <- terra::ncell(r_covars)
  .msg(verbose, sprintf(">> Grid info: Processing %d valid pixels out of %d total.",
                        n_pixels_valid, n_pixels_total))

  # STATIONS AND SCALING ----
  meta <- obs_list$meta
  st_X1 <- .design_matrix(meta, covar_names)
  grid_X1 <- .design_matrix(grid_df, covar_names, attr(st_X1, "center"), attr(st_X1, "scale"))
  dimnames(st_X1) <- dimnames(grid_X1) <- NULL
  min_pts_reg <- ncol(st_X1) + 1L

  # NEIGHBOUR SEARCH (km + altitude penalty), chunked, indices only ----
  .msg(verbose, ">> Neighbor search...")
  lat0 <- mean(meta$LAT)
  ALT_KM_PER_M <- 0.0111      # 100 m of elevation ~ 1.11 km (1e-4 degrees per m before)
  st_search <- cbind(.project_km(meta$LON, meta$LAT, lat0), meta$ALT * ALT_KM_PER_M)
  grid_search <- cbind(.project_km(grid_df$x, grid_df$y, lat0), grid_df$ALT * ALT_KM_PER_M)
  dimnames(st_search) <- dimnames(grid_search) <- NULL
  k_pool <- if (is.null(pool_size)) nrow(st_search) else min(as.integer(pool_size), nrow(st_search))
  idx_pool <- matrix(0L, n_pixels_valid, k_pool)
  for (ch in split(seq_len(n_pixels_valid), ceiling(seq_len(n_pixels_valid) / 50000))) {
    idx_pool[ch, ] <- FNN::get.knnx(data = st_search, query = grid_search[ch, , drop = FALSE],
                                    k = k_pool)$nn.index
  }
  rm(grid_df)

  # DATES ----
  all_dates <- obs_list$dates
  mp_all <- .mp_setup(all_dates)
  yr_all <- as.integer(format(all_dates, "%Y"))
  if (is.null(years)) {
    years <- unique(yr_all)
  } else {
    years <- as.integer(years)
    bad <- setdiff(years, yr_all)
    if (length(bad)) {
      stop("Years without dates in 'obs_list': ", paste(bad, collapse = ", "), call. = FALSE)
    }
    years <- intersect(unique(yr_all), years)
  }
  chunk_size <- max(1L, as.integer(chunk_size))
  pixel_chunks <- split(seq_len(n_pixels_valid), ceiling(seq_len(n_pixels_valid) / chunk_size))

  # Post-processing of one chunk: smooth curves and final value ----
  finish_chunk <- function(core, blk) {
    ref_mean_m <- core$ref_mean
    n_mb <- nrow(ref_mean_m)
    mon_yr <- blk$mp$mon[blk$pos_core]
    curve <- function(M) .mp_daily(.mp_coefs(M, blk$mp), blk$mp, blk$pos_core)
    no_ref <- is.na(ref_mean_m[mon_yr, , drop = FALSE])

    if (method_id == 1L) {
      se_c <- curve(core$ref_se)
      se_c[is.na(se_c)] <- 0
      pred <- curve(ref_mean_m) + core$raw
      unc <- sqrt(core$unc^2 + se_c^2)
      pred[no_ref] <- NA
      unc[no_ref | is.na(pred)] <- NA
      return(list(pred = pred[blk$core_yr, , drop = FALSE], unc = unc[blk$core_yr, , drop = FALSE]))
    }

    ref_sd_m <- core$ref_sd
    raw <- core$raw
    n_p <- ncol(ref_mean_m)
    cnt_m <- rowsum((!is.na(raw)) * 1, mon_yr, reorder = TRUE)
    raw0 <- raw
    raw0[is.na(raw0)] <- 0
    m_ids <- as.integer(rownames(cnt_m))
    raw_m <- matrix(NA_real_, n_mb, n_p)
    raw_m[m_ids, ] <- rowsum(raw0, mon_yr, reorder = TRUE) / cnt_m
    raw_m[m_ids, ][cnt_m < 10] <- NA
    offset <- colMeans(raw_m - ref_mean_m, na.rm = TRUE)
    pad <- is.na(raw_m)
    raw_m[pad] <- (ref_mean_m + rep(offset, each = n_mb))[pad]
    dev <- raw - curve(raw_m)

    ratio_d <- 1
    if (scale_variance) {
      dev0 <- dev
      dev0[is.na(dev0)] <- 0
      raw_sd <- matrix(NA_real_, n_mb, n_p)
      raw_sd[m_ids, ] <- sqrt(rowsum(dev0^2, mon_yr, reorder = TRUE) / pmax(cnt_m - 1, 1))
      raw_sd[m_ids, ][cnt_m < 10] <- NA
      ratio <- ref_sd_m / raw_sd
      ratio[!is.finite(ratio) | raw_sd < 1e-4] <- NA
      r_mean <- colMeans(ratio, na.rm = TRUE)
      r_mean[!is.finite(r_mean)] <- 1
      ratio[is.na(ratio)] <- rep(r_mean, each = n_mb)[is.na(ratio)]
      ratio_d <- curve(ratio)
    }
    no_ref <- no_ref | is.na(ref_sd_m[mon_yr, , drop = FALSE])
    pred <- curve(ref_mean_m) + dev * ratio_d
    pred[no_ref] <- NA
    list(pred = pred[blk$core_yr, , drop = FALSE], unc = core$unc[blk$core_yr, , drop = FALSE])
  }

  files_out <- character(0)
  # Station statistics for the whole period (computed once per variable)
  prep_var <- function(mat_rec, mat_obs) {
    ms <- month_stats_cpp(mat_rec, mp_all$starts, mp_all$ends, nthr)
    st_mean <- ms$mean
    st_mean[ms$n < min_days_month] <- NA
    clim_st <- .mp_daily(.mp_coefs(st_mean, mp_all), mp_all)
    dv2 <- (mat_rec - clim_st)^2
    dv2[is.na(dv2)] <- 0
    st_sd <- sqrt(rowsum(dv2, mp_all$mon) / pmax(ms$n - 1, 1))
    st_sd[ms$n < min_days_month] <- NA
    rm(dv2)
    if (method_id == 1L) {
      # Daily anomalies of the observations with respect to their own station curve
      mat_in <- mat_obs - clim_st
      mat_in[is.na(st_mean[mp_all$mon, , drop = FALSE])] <- NA
    } else {
      mat_in <- mat_obs
    }
    list(st_mean = st_mean, st_sd = st_sd, mat_in = mat_in)
  }
  .msg(verbose, ">> Station statistics...")
  PV <- list(TMAX = prep_var(rec_list$rec_tmax, obs_list$tmax),
             TMIN = prep_var(rec_list$rec_tmin, obs_list$tmin))
  n_months <- nrow(PV$TMAX$st_mean)

  grid_block <- function(pv, blk, mb, d_core, n_days) {
    blk_mean <- pv$st_mean[mb, , drop = FALSE]
    blk_sd <- pv$st_sd[mb, , drop = FALSE]
    blk_in <- pv$mat_in[d_core, , drop = FALSE]
    pred_v <- matrix(NA_real_, nrow = n_pixels_valid, ncol = n_days)
    unc_v <- matrix(NA_real_, nrow = n_pixels_valid, ncol = n_days)
    for (ch in pixel_chunks) {
      run <- function(method, anchor = NULL) {
        grid_local_cpp(blk_mean, blk_sd, blk_in, st_X1, grid_X1[ch, , drop = FALSE],
                       idx_pool[ch, , drop = FALSE], st_search, grid_search[ch, , drop = FALSE],
                       as.integer(n_neibs), as.integer(min_neibs), as.integer(min_pts_reg),
                       as.numeric(max_leverage), method, as.numeric(idw_power), 1.0, nthr, anchor)
      }
      if (method_id == 1L) {
        core <- run(1L)
      } else {
        # STEAD 2019: the pixel's daily reference is a pseudo-observation of the regression
        refs <- run(3L)
        anchor <- .mp_daily(.mp_coefs(refs$ref_mean, blk$mp), blk$mp, blk$pos_core)
        core <- run(2L, anchor)
      }
      res <- finish_chunk(core, blk)
      pred_v[ch, ] <- t(res$pred)
      unc_v[ch, ] <- t(res$unc)
    }
    list(pred = pred_v, unc = unc_v)
  }

  for (yr in years) {
    idx_yr <- which(yr_all == yr)
    m_yr <- unique(mp_all$mon[idx_yr])
    mb <- seq.int(max(1L, min(m_yr) - 3L), min(n_months, max(m_yr) + 3L))
    d_blk <- which(mp_all$mon %in% mb)
    m_core <- seq.int(max(1L, min(m_yr) - 1L), min(n_months, max(m_yr) + 1L))
    d_core <- which(mp_all$mon %in% m_core)
    blk <- list(mp = .mp_setup(all_dates[d_blk]), pos_core = match(d_core, d_blk),
                core_yr = match(idx_yr, d_core))
    out <- lapply(PV, grid_block, blk = blk, mb = mb, d_core = d_core, n_days = length(idx_yr))

    # Physical consistency (STEAD 2019): swap where TMAX < TMIN
    sw <- which(out$TMAX$pred < out$TMIN$pred)
    if (length(sw)) {
      for (what in c("pred", "unc")) {
        tmp <- out$TMAX[[what]][sw]
        out$TMAX[[what]][sw] <- out$TMIN[[what]][sw]
        out$TMIN[[what]][sw] <- tmp
      }
    }

    .msg(verbose, sprintf("   Saving Year %d...%s", yr,
                          if (length(sw)) sprintf(" (%d pixel-days with TMAX < TMIN swapped)",
                                                  length(sw)) else ""))
    for (var_name in c("TMAX", "TMIN")) {
      for (what in c("MEAN", "UNC")) {
        vals <- if (what == "MEAN") out[[var_name]]$pred else out[[var_name]]$unc
        vals[!is.finite(vals)] <- NA_real_
        rng <- suppressWarnings(range(vals, na.rm = TRUE))
        .msg(verbose, sprintf("      %s [%s] Range: %.2f to %.2f", var_name, what, rng[1], rng[2]))
        fname <- file.path(out_dir, sprintf("%s_%s_%d.nc", var_name, what, yr))
        .write_nc_layers(r_covars, valid_cell_indices, vals, all_dates[idx_yr], var_name, fname)
        files_out <- c(files_out, fname)
      }
    }
    rm(out)
    if (yr == years[1] && length(years) > 1) {
      # Disk check after the first year: warn if the rest will not fit
      need <- sum(file.size(utils::tail(files_out, 4)), na.rm = TRUE) * (length(years) - 1) / 1024^3
      free <- .free_disk_gb(out_dir)
      .msg(verbose, sprintf("   Disk: about %.1f GB more needed for %d years%s", need,
                            length(years) - 1,
                            if (is.na(free)) "" else sprintf("; %.1f GB free", free)))
      if (!is.na(free) && free < 1.1 * need) {
        warning(sprintf(paste0("The remaining years need about %.1f GB in '%s' and only %.1f GB ",
                               "are free: the run will probably stop with a NetCDF/HDF error."),
                        need, out_dir, free), call. = FALSE, immediate. = TRUE)
      }
    }
  }
  .msg(verbose, "GRID GENERATION COMPLETED")
  ord <- order(!grepl("^TMAX", basename(files_out)))
  invisible(files_out[ord])
}

#' Warn when the observations of obs_list are not those kept in rec_list
#' @noRd
.check_rec_consistency <- function(obs_list, rec_list, tol = 0.051, max_frac = 0.01) {
  for (v in c("tmax", "tmin")) {
    o <- obs_list[[v]]
    r <- rec_list[[paste0("rec_", v)]]
    has <- !is.na(o)
    if (!any(has)) next
    frac <- mean(is.na(r[has]) | abs(r[has] - o[has]) > tol)
    if (frac > max_frac) {
      warning(sprintf(paste0(
        "%.1f%% of the observations of 'obs_list$%s' differ from 'rec_list$rec_%s'. ",
        "'rec_list' should be gap_filling() applied to the same 'obs_list'; otherwise the ",
        "daily anomalies and the climatology of the grid come from different data."),
        100 * frac, v, v), call. = FALSE)
    }
  }
  invisible(TRUE)
}

#' Write a multi-layer NetCDF file one layer at a time
#'
#' Writing through terra::writeCDF() needs several copies of the whole year in
#' memory (about 15 times the size of the values); here only one layer is expanded
#' to the full raster at a time.
#' @param template SpatRaster with the target geometry.
#' @param cells Cell numbers of the rows of \code{vals}.
#' @param vals Matrix (length(cells) x n_layers).
#' @noRd
.write_nc_layers <- function(template, cells, vals, dates, var_name, fname) {
  nr <- terra::nrow(template)
  nc <- terra::ncol(template)
  lonlat <- terra::is.lonlat(template)
  xs <- terra::xFromCol(template, seq_len(nc))
  ys <- terra::yFromRow(template, seq_len(nr))
  xname <- if (lonlat) "longitude" else "x"
  yname <- if (lonlat) "latitude" else "y"
  xunit <- if (lonlat) "degrees_east" else "meter"
  yunit <- if (lonlat) "degrees_north" else "meter"
  dx <- ncdf4::ncdim_def(xname, xunit, xs)
  dy <- ncdf4::ncdim_def(yname, yunit, ys)
  dt <- ncdf4::ncdim_def("time", "days since 1970-01-01",
                         as.numeric(dates - as.Date("1970-01-01")), calendar = "standard")
  v <- ncdf4::ncvar_def(var_name, "", list(dx, dy, dt), missval = -9999, prec = "float",
                        compression = 5, chunksizes = c(nc, nr, 1))
  vcrs <- ncdf4::ncvar_def("crs", "", list(), prec = "integer")
  # Written to a temporary name, checked and then renamed: a failed write (full disk,
  # quota) never leaves a truncated file with the final name. ncdf4 only prints the
  # errors of nc_close(), so they are captured and the file is read back.
  tmp <- paste0(fname, ".part")
  if (file.exists(tmp)) file.remove(tmp)
  f <- NULL
  ok <- FALSE
  on.exit({
    if (!is.null(f)) try(utils::capture.output(ncdf4::nc_close(f)), silent = TRUE)
    if (!ok) unlink(tmp)
  }, add = TRUE)
  fail <- function(msg) {
    free <- .free_disk_gb(dirname(fname))
    stop(sprintf(paste0("Writing '%s' failed (%s). The most common cause is a full disk or ",
                        "an exceeded quota%s. No partial file was kept; after freeing space, ",
                        "resume with grid_temp(..., years = %s:<last year>)."),
                 basename(fname), msg,
                 if (is.na(free)) "" else sprintf(" (free space now: %.1f GB)", free),
                 sub(".*_(\\d{4})\\.nc$", "\\1", basename(fname))), call. = FALSE)
  }
  n_t <- ncol(vals)
  z <- rep(NA_real_, nr * nc)
  layer <- function(t) {
    z[cells] <- vals[, t]
    matrix(z, nc, nr)
  }
  err <- tryCatch({
    f <- ncdf4::nc_create(tmp, list(v, vcrs), force_v4 = TRUE)
    wkt <- terra::crs(template)
    if (nzchar(wkt)) {
      ncdf4::ncatt_put(f, vcrs, "spatial_ref", wkt)
      ncdf4::ncatt_put(f, vcrs, "crs_wkt", wkt)
      ncdf4::ncatt_put(f, v, "grid_mapping", "crs")
    }
    ncdf4::ncatt_put(f, xname, "axis", "X")
    ncdf4::ncatt_put(f, yname, "axis", "Y")
    ncdf4::ncatt_put(f, "time", "axis", "T")
    ncdf4::ncatt_put(f, 0, "Conventions", "CF-1.4")
    for (t in seq_len(n_t)) {
      ncdf4::ncvar_put(f, v, layer(t), start = c(1, 1, t), count = c(-1, -1, 1))
    }
    msg_close <- utils::capture.output(ncdf4::nc_close(f))
    f <- NULL
    if (any(grepl("error", msg_close, ignore.case = TRUE))) {
      paste(trimws(msg_close), collapse = " ")
    } else {
      # Read back the first and the last layer
      g <- ncdf4::nc_open(tmp)
      bad <- tryCatch({
        any(vapply(unique(c(1L, n_t)), function(t) {
          got <- ncdf4::ncvar_get(g, var_name, start = c(1, 1, t), count = c(-1, -1, 1))
          ref <- layer(t)
          !identical(is.na(got), is.na(ref)) || any(abs(got - ref) > 1e-3, na.rm = TRUE)
        }, logical(1)))
      }, error = function(e) TRUE, finally = ncdf4::nc_close(g))
      if (bad) "the file read back differs from the values written" else NULL
    }
  }, error = function(e) conditionMessage(e))
  if (!is.null(err)) fail(err)
  if (file.exists(fname)) file.remove(fname)
  if (!file.rename(tmp, fname)) stop("Could not rename '", tmp, "'.", call. = FALSE)
  ok <- TRUE
  invisible(fname)
}

#' Free disk space (GB) of the file system holding 'path'; NA if unknown
#' @noRd
.free_disk_gb <- function(path) {
  if (.Platform$OS.type != "unix") return(NA_real_)
  out <- tryCatch(suppressWarnings(system2("df", c("-Pk", shQuote(path)), stdout = TRUE,
                                           stderr = FALSE)),
                  error = function(e) character(0))
  if (length(out) < 2) return(NA_real_)
  fld <- strsplit(trimws(out[length(out)]), "\\s+")[[1]]
  if (length(fld) < 4) return(NA_real_)
  as.numeric(fld[4]) / 1024^2
}
