#' Load and synchronize climate data
#'
#' Reads raw TMAX, TMIN and station metadata files, keeps the stations present in
#' the three files and returns the matrices and metadata aligned, ready for
#' \code{\link{quality_control}}.
#'
#' @param f_tmax Character. Path to the maximum temperature file (CSV/TXT).
#'   Rows must be days, columns must be station IDs.
#' @param f_tmin Character. Path to the minimum temperature file (CSV/TXT).
#'   Rows must be days, columns must be station IDs.
#' @param f_sts Character. Path to the station metadata file. Must contain an
#'   \code{ID} column, and \code{LON}, \code{LAT} columns with the coordinates.
#'   IDs are always read as text, so leading zeros are kept and numeric IDs work.
#' @param start_date Character or Date. Start date of the series ("YYYY-MM-DD").
#' @param end_date Character or Date. End date of the series ("YYYY-MM-DD").
#' @param covars Character vector. Columns of \code{f_sts} used as covariates.
#' @param verbose Logical. Print progress messages.
#'
#' @return An object of class \code{reddtemp_data}: a list with
#' \itemize{
#'   \item \code{tmax}, \code{tmin}: numeric matrices (days x stations), columns named by ID.
#'   \item \code{meta}: data.table of metadata, rows in the same order as the columns.
#'   \item \code{dates}: Date vector.
#'   \item \code{covars}: character vector of covariate names.
#' }
#' @examples
#' f_tmax <- tempfile(fileext = ".csv")
#' f_tmin <- tempfile(fileext = ".csv")
#' f_sts <- tempfile(fileext = ".csv")
#' stations <- c("001", "002", "003")
#' set.seed(123)
#' tx <- matrix(round(runif(30, 10, 25), 1), nrow = 10, dimnames = list(NULL, stations))
#' tn <- tx - 8
#' meta <- data.frame(ID = stations, LON = c(-0.5, 0, 0.5), LAT = c(40, 40.5, 41),
#'                    ALT = c(100, 200, 500))
#' write.csv(tx, f_tmax, row.names = FALSE, quote = FALSE)
#' write.csv(tn, f_tmin, row.names = FALSE, quote = FALSE)
#' write.csv(meta, f_sts, row.names = FALSE, quote = FALSE)
#' d <- load_climate_data(f_tmax, f_tmin, f_sts, "2020-01-01", "2020-01-10",
#'                        covars = "ALT", verbose = FALSE)
#' d
#' unlink(c(f_tmax, f_tmin, f_sts))
#' @export
load_climate_data <- function(f_tmax, f_tmin, f_sts, start_date, end_date,
                              covars = c("ALT", "LAT", "DCOAST"),
                              verbose = getOption("reddTemp.verbose", TRUE)) {
  .msg(verbose, ">>> Loading raw climate files...")
  raw_tmax <- data.table::fread(f_tmax, header = TRUE)
  raw_tmin <- data.table::fread(f_tmin, header = TRUE)
  raw_sts <- data.table::fread(f_sts, header = TRUE, colClasses = list(character = "ID"))
  if (!"ID" %in% names(raw_sts)) stop("Metadata file must contain an 'ID' column.", call. = FALSE)
  raw_sts[, ID := trimws(as.character(ID))]

  ids_sts <- raw_sts$ID
  common_ids <- sort(Reduce(intersect, list(names(raw_tmax), names(raw_tmin), ids_sts)))
  if (length(common_ids) == 0) stop("No common station IDs found across the three files.", call. = FALSE)
  .msg(verbose, sprintf("    Synchronized stations: %d (Removed: %d)", length(common_ids),
                        length(ids_sts) - length(common_ids)))

  mat_tmax <- as.matrix(raw_tmax[, common_ids, with = FALSE])
  mat_tmin <- as.matrix(raw_tmin[, common_ids, with = FALSE])
  df_meta <- raw_sts[match(common_ids, raw_sts$ID)]

  missing_covars <- setdiff(covars, names(df_meta))
  if (length(missing_covars) > 0) {
    stop(paste("Covariates missing in metadata file:", paste(missing_covars, collapse = ", ")),
         call. = FALSE)
  }
  dates_vec <- seq(from = as.Date(start_date), to = as.Date(end_date), by = "day")
  for (m in list(mat_tmax, mat_tmin)) {
    if (nrow(m) != length(dates_vec)) {
      stop(sprintf("Dimension mismatch: Files have %d rows, but date range implies %d days.",
                   nrow(m), length(dates_vec)), call. = FALSE)
    }
  }
  .msg(verbose, ">>> Data successfully loaded and structured.")
  new_reddtemp_data(mat_tmax, mat_tmin, df_meta, dates_vec, covars)
}
