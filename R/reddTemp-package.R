#' reddTemp: Reconstruction of Daily Data of Temperature
#'
#' Quality control, gap filling and gridding of daily maximum and minimum
#' temperature series.
#'
#' The usual workflow is:
#' \enumerate{
#'   \item \code{\link{load_climate_data}} (or \code{\link{simulate_climate_data}} to try the package),
#'   \item \code{\link{quality_control}},
#'   \item \code{\link{gap_filling}},
#'   \item \code{\link{grid_temp}},
#' }
#' with \code{\link{qc_summary_stats}}, \code{\link{qc_plot_diagnostics}},
#' \code{\link{calculate_validation_stats}} and the plotting functions for diagnostics.
#'
#' @section Options:
#' \describe{
#'   \item{\code{reddTemp.verbose}}{Default for the \code{verbose} argument of every
#'     exported function (\code{TRUE} unless set).}
#' }
#'
#' @section Parallelism:
#' The \code{ncpu} arguments set the number of 'OpenMP' threads used by the C++ core.
#' Where the compiler does not support 'OpenMP' (for example some macOS set-ups) the
#' code runs on one thread with identical results.
#'
#' @keywords internal
#' @useDynLib reddTemp, .registration = TRUE
#' @importFrom Rcpp evalCpp
#' @importFrom data.table data.table as.data.table copy fread rbindlist setnames setorder
#'   uniqueN melt dcast CJ := .N .SD
"_PACKAGE"

# data.table syntax inside the package (needed because data.table is imported
# selectively rather than with @import)
.datatable.aware <- TRUE
