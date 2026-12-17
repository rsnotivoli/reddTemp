# S3 classes -------------------------------------------------------------------
#
# Objects stay plain named lists (every `$` access in existing scripts keeps
# working); the class only adds validation on entry and a compact print method.
# Every exported function also accepts an unclassed list with the same fields.

#' Create a reddTemp data object
#'
#' Builds the object that \code{\link{load_climate_data}} returns from matrices
#' already in memory, and validates it.
#'
#' @param tmax,tmin Numeric matrices (days x stations). Column names, if present,
#'   must match \code{meta$ID} in the same order.
#' @param meta data.frame or data.table with one row per station: \code{ID},
#'   \code{LON}, \code{LAT} and the covariates.
#' @param dates Date vector of consecutive days (one per matrix row).
#' @param covars Character vector of covariate names present in \code{meta}.
#' @param ... Further named elements to keep in the object (for example QC flags).
#'
#' @return An object of class \code{reddtemp_data}: a list with \code{tmax},
#'   \code{tmin}, \code{meta} (a data.table), \code{dates}, \code{covars} and any
#'   element passed in \code{...}.
#' @examples
#' d <- simulate_climate_data(n_stations = 10, start = "2001-01-01", end = "2001-03-31")
#' d2 <- new_reddtemp_data(d$tmax, d$tmin, d$meta, d$dates, d$covars)
#' d2
#' @export
new_reddtemp_data <- function(tmax, tmin, meta, dates, covars, ...) {
  x <- c(list(tmax = tmax, tmin = tmin, meta = meta, dates = dates, covars = covars),
         list(...))
  .as_reddtemp_data(x)
}

#' Validate and normalise an input list
#'
#' @param x List with the data fields.
#' @param need Which groups of checks to apply: "temp" (tmax/tmin/dates),
#'   "meta" (meta with ID), "spatial" (LON, LAT and covariates).
#' @noRd
.as_reddtemp_data <- function(x, need = c("temp", "meta", "spatial"), arg = "data_list") {
  if (!is.list(x)) stop(sprintf("'%s' must be a list.", arg), call. = FALSE)
  fields <- c(if ("temp" %in% need) c("tmax", "tmin", "dates"),
              if ("meta" %in% need) "meta",
              if ("spatial" %in% need) "covars")
  miss <- setdiff(fields, names(x))
  if (length(miss)) {
    stop(sprintf("'%s' is missing: %s.", arg, paste(miss, collapse = ", ")), call. = FALSE)
  }
  cls <- class(x)
  x <- unclass(x)

  if ("temp" %in% need) {
    x$dates <- as.Date(x$dates)
    if (anyNA(x$dates)) stop("'dates' contains NA.", call. = FALSE)
    if (length(x$dates) > 1 && any(diff(as.integer(x$dates)) != 1L)) {
      stop("'dates' must be consecutive days in increasing order.", call. = FALSE)
    }
    for (v in c("tmax", "tmin")) {
      m <- x[[v]]
      if (is.data.frame(m)) m <- as.matrix(m)
      if (!is.matrix(m) || !is.numeric(m)) {
        stop(sprintf("'%s$%s' must be a numeric matrix (days x stations).", arg, v), call. = FALSE)
      }
      storage.mode(m) <- "double"
      if (nrow(m) != length(x$dates)) {
        stop(sprintf("'%s$%s' has %d rows but there are %d dates.", arg, v, nrow(m),
                     length(x$dates)), call. = FALSE)
      }
      x[[v]] <- m
    }
    if (!identical(dim(x$tmax), dim(x$tmin))) {
      stop("'tmax' and 'tmin' must have the same dimensions.", call. = FALSE)
    }
  }

  if ("meta" %in% need) {
    # Always a copy: the caller's object is never modified by reference
    meta <- data.table::copy(data.table::as.data.table(x$meta))
    if (!"ID" %in% names(meta)) stop("'meta' must contain an 'ID' column.", call. = FALSE)
    meta[, ID := as.character(ID)]
    if (anyDuplicated(meta$ID)) stop("'meta$ID' contains duplicated IDs.", call. = FALSE)
    if ("temp" %in% need) {
      if (nrow(meta) != ncol(x$tmax)) {
        stop(sprintf("'meta' has %d stations but the matrices have %d columns.",
                     nrow(meta), ncol(x$tmax)), call. = FALSE)
      }
      for (v in c("tmax", "tmin")) {
        cn <- colnames(x[[v]])
        if (is.null(cn)) {
          colnames(x[[v]]) <- meta$ID
        } else if (!identical(as.character(cn), meta$ID)) {
          stop(sprintf("Columns of '%s' do not match 'meta$ID' (same IDs in the same order).", v),
               call. = FALSE)
        }
      }
    }
    x$meta <- meta
  }

  if ("spatial" %in% need) {
    req <- unique(c("LON", "LAT", x$covars))
    miss <- setdiff(req, names(x$meta))
    if (length(miss)) {
      stop(sprintf("'meta' is missing columns: %s.", paste(miss, collapse = ", ")), call. = FALSE)
    }
    for (v in req) {
      if (!is.numeric(x$meta[[v]]) || anyNA(x$meta[[v]])) {
        stop(sprintf("'meta$%s' must be numeric without NA.", v), call. = FALSE)
      }
    }
  }

  class(x) <- unique(c(setdiff(cls, "list"), "reddtemp_data"))
  x
}

#' Validate a gap-filling result
#' @noRd
.as_reddtemp_rec <- function(x, need = c("rec_tmax", "rec_tmin"), arg = "rec_list") {
  if (!is.list(x)) stop(sprintf("'%s' must be a list.", arg), call. = FALSE)
  miss <- setdiff(need, names(x))
  if (length(miss)) {
    stop(sprintf("'%s' is missing: %s.", arg, paste(miss, collapse = ", ")), call. = FALSE)
  }
  for (v in need) {
    m <- x[[v]]
    if (is.data.frame(m)) m <- as.matrix(m)
    storage.mode(m) <- "double"
    x[[v]] <- m
  }
  x
}

#' @export
print.reddtemp_data <- function(x, ...) {
  n_st <- if (!is.null(x$tmax)) ncol(x$tmax) else NA
  cat("<reddtemp_data>\n")
  if (!is.null(x$dates) && length(x$dates)) {
    cat(sprintf("  Period:     %s to %s (%d days)\n", format(min(x$dates)), format(max(x$dates)),
                length(x$dates)))
  }
  cat(sprintf("  Stations:   %s\n", n_st))
  if (!is.null(x$covars)) cat(sprintf("  Covariates: %s\n", paste(x$covars, collapse = ", ")))
  for (v in c("tmax", "tmin")) {
    if (!is.null(x[[v]])) {
      cat(sprintf("  %s:       %.1f %% of station-days with data\n", toupper(v),
                  100 * mean(!is.na(x[[v]]))))
    }
  }
  if (!is.null(x$flags_tmax)) {
    cat(sprintf("  QC flags:   TMAX %d anomalies, %d low-correlation days; TMIN %d, %d\n",
                sum(x$flags_tmax == 1L), sum(x$flags_tmax == 2L),
                sum(x$flags_tmin == 1L), sum(x$flags_tmin == 2L)))
  }
  extra <- setdiff(names(x), c("tmax", "tmin", "meta", "dates", "covars", "flags_tmax",
                               "flags_tmin", "pred_tmax", "pred_tmin"))
  if (length(extra)) cat(sprintf("  Other:      %s\n", paste(extra, collapse = ", ")))
  invisible(x)
}

#' @export
print.reddtemp_rec <- function(x, ...) {
  cat("<reddtemp_rec>\n")
  if (!is.null(x$dates)) {
    cat(sprintf("  Period:   %s to %s (%d days)\n", format(min(x$dates)), format(max(x$dates)),
                length(x$dates)))
  }
  if (!is.null(x$rec_tmax)) cat(sprintf("  Stations: %d\n", ncol(x$rec_tmax)))
  for (v in c("tmax", "tmin")) {
    r <- x[[paste0("rec_", v)]]
    if (!is.null(r)) {
      cat(sprintf("  %s:     %.2f %% of station-days still missing\n", toupper(v), 100 * mean(is.na(r))))
    }
  }
  cv <- attr(x, "cv_folds")
  cat(sprintf("  Reference values: %s\n",
              if (!is.null(cv) && cv > 0) sprintf("independent (%d-fold cross-validation by station)", cv)
              else "use each station's own data in its monthly climatology (not for validation)"))
  invisible(x)
}

#' Simulate a small daily temperature dataset
#'
#' Generates synthetic stations with a smooth seasonal cycle, a regional anomaly
#' shared by all stations, covariate effects and random gaps. Useful to try the
#' package and in examples and tests: the true series are returned as an
#' attribute, so errors can be measured exactly.
#'
#' @param n_stations Integer. Number of stations.
#' @param start,end Start and end dates.
#' @param missing Proportion of station-days removed at random.
#' @param seed Integer seed (the global random state is restored afterwards).
#'
#' @return A \code{reddtemp_data} object with covariates \code{ALT}, \code{LAT} and
#'   \code{DCOAST}, and an attribute \code{"truth"} (list with the complete
#'   \code{tmax} and \code{tmin} matrices).
#' @examples
#' d <- simulate_climate_data(n_stations = 60, start = "2001-01-01", end = "2001-12-31")
#' d
#' @export
simulate_climate_data <- function(n_stations = 60, start = "2000-01-01", end = "2001-12-31",
                                  missing = 0.1, seed = 1) {
  if (exists(".Random.seed", envir = globalenv(), inherits = FALSE)) {
    old_seed <- get(".Random.seed", envir = globalenv(), inherits = FALSE)
    on.exit(assign(".Random.seed", old_seed, envir = globalenv()), add = TRUE)
  } else {
    on.exit(rm(".Random.seed", envir = globalenv()), add = TRUE)
  }
  set.seed(seed)
  dates <- seq(as.Date(start), as.Date(end), by = "day")
  nd <- length(dates)
  ids <- sprintf("S%03d", seq_len(n_stations))
  meta <- data.table::data.table(ID = ids,
                                 LON = stats::runif(n_stations, -2, 2),
                                 LAT = stats::runif(n_stations, 39, 43),
                                 ALT = round(stats::runif(n_stations, 0, 1500)),
                                 DCOAST = round(stats::runif(n_stations, 0, 300)))
  doy <- as.integer(format(dates, "%j"))
  seas <- 9 * cos(2 * pi * (doy - 200) / 365.25)
  anom <- as.numeric(stats::arima.sim(list(ar = 0.7), nd, sd = 2))
  base <- with(meta, 20 - 0.0065 * ALT - 0.5 * (LAT - 40) + 0.01 * DCOAST)
  tx <- outer(seas + anom, rep(1, n_stations)) + outer(rep(1, nd), base) +
    matrix(stats::rnorm(nd * n_stations, 0, 0.8), nd)
  tn <- tx - 10 + matrix(stats::rnorm(nd * n_stations, 0, 0.8), nd)
  colnames(tx) <- colnames(tn) <- ids
  mask <- matrix(stats::runif(nd * n_stations) < missing, nd)
  otx <- round(tx, 1)
  otx[mask] <- NA
  otn <- round(tn, 1)
  otn[mask] <- NA
  out <- new_reddtemp_data(otx, otn, meta, dates, c("ALT", "LAT", "DCOAST"))
  attr(out, "truth") <- list(tmax = tx, tmin = tn)
  out
}
