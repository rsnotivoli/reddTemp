# Internal helpers ------------------------------------------------------------

#' Conditional message
#' @noRd
.msg <- function(verbose, ...) {
  if (isTRUE(verbose)) message(...)
  invisible(NULL)
}

#' Number of threads, validated
#' @noRd
.nthreads <- function(ncpu) {
  ncpu <- suppressWarnings(as.integer(ncpu)[1])
  if (is.na(ncpu) || ncpu < 1L) ncpu <- 1L
  ncpu
}

#' Month index of a sorted daily date vector
#'
#' One `format()` call per date (never per matrix cell). Rows of the same calendar
#' month are contiguous, so groups are described by their first and last row.
#' @return list(mon = month index of each day, starts, ends, tid = YYYYMM,
#'   year, cal = calendar month 1-12, n = number of months)
#' @noRd
.month_index <- function(dates) {
  y  <- as.integer(format(dates, "%Y"))
  m  <- as.integer(format(dates, "%m"))
  ym <- y * 100L + m
  tid <- unique(ym)
  mon <- match(ym, tid)
  if (is.unsorted(mon)) stop("'dates' must be sorted in increasing order.", call. = FALSE)
  list(mon = mon,
       starts = match(seq_along(tid), mon),
       ends = length(mon) - match(seq_along(tid), rev(mon)) + 1L,
       tid = tid, year = tid %/% 100L, cal = tid %% 100L, n = length(tid))
}

#' Mean-preserving monthly-to-daily interpolation: setup
#'
#' Precomputes, for a sorted daily date vector, the two calendar months that
#' bracket each day (by mid-month position), the linear weight, and the matrix
#' A such that (A %*% C)[m, ] is the average over month m of the daily curve
#' interpolated from monthly coefficients C. Solving A C = M gives coefficients
#' whose daily curve averages exactly to M in every month (no steps, no bias).
#' @noRd
.mp_setup <- function(dates) {
  mi  <- .month_index(dates)
  mon <- mi$mon
  nm  <- mi$n
  pos <- seq_along(dates)
  mid <- (mi$starts + mi$ends) / 2
  lo  <- pmax(findInterval(pos, mid), 1L)
  hi  <- pmin(lo + 1L, nm)
  w   <- ifelse(hi > lo, (pos - mid[lo]) / (mid[hi] - mid[lo]), 0)
  w   <- pmin(pmax(w, 0), 1)                      # flat extrapolation at the ends
  A   <- matrix(0, nm, nm)
  s   <- rowsum(c(1 - w, w), c((lo - 1L) * nm + mon, (hi - 1L) * nm + mon))
  A[as.integer(rownames(s))] <- s[, 1]
  A   <- A / tabulate(mon, nm)
  list(tid = mi$tid, mon = mon, lo = as.integer(lo), hi = as.integer(hi), w = w, A = A,
       starts = mi$starts, ends = mi$ends, year = mi$year, cal = mi$cal, n = nm)
}

#' Mean-preserving monthly-to-daily interpolation: coefficients
#'
#' @param M Matrix (n_months x n_series) of monthly values aligned with setup$tid.
#'   Missing months are bridged by linear interpolation before solving (the caller
#'   still masks days whose own month has no reference).
#' @return Matrix of coefficients C; daily value = (1-w) C[lo, ] + w C[hi, ].
#' @noRd
.mp_coefs <- function(M, mp) {
  C <- matrix(NA_real_, nrow(M), ncol(M))
  idx <- seq_len(nrow(M))
  ok_col <- colSums(!is.na(M)) >= 2
  if (!any(ok_col)) return(C)
  Mf <- M[, ok_col, drop = FALSE]
  na_any <- which(colSums(is.na(Mf)) > 0)
  for (j in na_any) {
    v <- Mf[, j]
    Mf[, j] <- stats::approx(idx[!is.na(v)], v[!is.na(v)], xout = idx, rule = 2)$y
  }
  C[, ok_col] <- solve(mp$A, Mf)
  C
}

#' Daily curve from mean-preserving coefficients (days x series)
#' @noRd
.mp_daily <- function(C, mp, rows = seq_along(mp$mon)) {
  w <- mp$w[rows]
  (1 - w) * C[mp$lo[rows], , drop = FALSE] + w * C[mp$hi[rows], , drop = FALSE]
}

#' Column-wise cumulative sum that keeps the matrix shape (also for 1 row/column)
#' @noRd
.colcumsum <- function(m) {
  r <- apply(m, 2, cumsum)
  dim(r) <- dim(m)
  r
}

#' Planar coordinates in km (equirectangular projection around a reference latitude)
#'
#' Euclidean distances on raw degrees overweight longitude by 1 / cos(latitude)
#' (about 30 % at 40 degrees). Projecting first makes the neighbour ranking isotropic.
#' @noRd
.project_km <- function(lon, lat, lat0) {
  cbind(x = lon * 111.32 * cos(lat0 * pi / 180), y = lat * 110.57)
}

#' Neighbour pool of every station: all other stations ordered by distance
#' @return Integer matrix n_st x (n_st - 1), 1-based station indices.
#' @noRd
.station_pool <- function(meta) {
  lon <- meta[["LON"]]
  lat <- meta[["LAT"]]
  xy  <- .project_km(lon, lat, mean(lat))
  n   <- nrow(xy)
  if (n < 2) stop("At least two stations are needed.", call. = FALSE)
  nn <- FNN::get.knnx(data = xy, query = xy, k = n)$nn.index
  # Remove each station from its own row (it is normally, but not always with
  # duplicated coordinates, in the first column)
  pool <- t(vapply(seq_len(n), function(i) {
    r <- nn[i, ]
    r[r != i][seq_len(n - 1L)]
  }, integer(n - 1L)))
  dim(pool) <- c(n, n - 1L)
  storage.mode(pool) <- "integer"
  pool
}

#' Design matrix with intercept and standardised covariates
#'
#' Standardising does not change linear predictions, but keeps the mixed models
#' and the C++ least squares well conditioned and makes station and grid models
#' identical.
#' @noRd
.design_matrix <- function(meta, covars, center = NULL, scale = NULL) {
  X <- as.matrix(as.data.frame(meta)[, covars, drop = FALSE])
  storage.mode(X) <- "double"
  if (is.null(center)) center <- colMeans(X, na.rm = TRUE)
  if (is.null(scale)) {
    scale <- apply(X, 2, stats::sd, na.rm = TRUE)
    scale[!is.finite(scale) | scale == 0] <- 1
  }
  Xs <- sweep(sweep(X, 2, center, "-"), 2, scale, "/")
  out <- cbind(`(Intercept)` = 1, Xs)
  attr(out, "center") <- center
  attr(out, "scale") <- scale
  out
}

#' Shared spatial context for QC and gap filling
#' @noRd
.spatial_context <- function(data_list) {
  list(X = .design_matrix(data_list$meta, data_list$covars),
       pool = .station_pool(data_list$meta),
       mp = .mp_setup(data_list$dates))
}

#' Swap TMAX/TMIN where TMAX < TMIN
#' @noRd
.swap_incoherent <- function(tx, tn, verbose, label = "") {
  bad <- which(tx < tn)
  if (length(bad) > 0) {
    .msg(verbose, sprintf("   %sFound %d incoherent days (TMAX < TMIN). Swapping values...",
                          label, length(bad)))
    v <- tx[bad]
    tx[bad] <- tn[bad]
    tn[bad] <- v
  }
  list(tx = tx, tn = tn)
}
