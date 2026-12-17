# Load and synchronize climate data

Reads raw TMAX, TMIN and station metadata files, keeps the stations
present in the three files and returns the matrices and metadata
aligned, ready for
[`quality_control`](https://rsnotivoli.github.io/reddTemp/reference/quality_control.md).

## Usage

``` r
load_climate_data(
  f_tmax,
  f_tmin,
  f_sts,
  start_date,
  end_date,
  covars = c("ALT", "LAT", "DCOAST"),
  verbose = getOption("reddTemp.verbose", TRUE)
)
```

## Arguments

- f_tmax:

  Character. Path to the maximum temperature file (CSV/TXT). Rows must
  be days, columns must be station IDs.

- f_tmin:

  Character. Path to the minimum temperature file (CSV/TXT). Rows must
  be days, columns must be station IDs.

- f_sts:

  Character. Path to the station metadata file. Must contain an `ID`
  column, and `LON`, `LAT` columns with the coordinates. IDs are always
  read as text, so leading zeros are kept and numeric IDs work.

- start_date:

  Character or Date. Start date of the series ("YYYY-MM-DD").

- end_date:

  Character or Date. End date of the series ("YYYY-MM-DD").

- covars:

  Character vector. Columns of `f_sts` used as covariates.

- verbose:

  Logical. Print progress messages.

## Value

An object of class `reddtemp_data`: a list with

- `tmax`, `tmin`: numeric matrices (days x stations), columns named by
  ID.

- `meta`: data.table of metadata, rows in the same order as the columns.

- `dates`: Date vector.

- `covars`: character vector of covariate names.

## Examples

``` r
f_tmax <- tempfile(fileext = ".csv")
f_tmin <- tempfile(fileext = ".csv")
f_sts <- tempfile(fileext = ".csv")
stations <- c("001", "002", "003")
set.seed(123)
tx <- matrix(round(runif(30, 10, 25), 1), nrow = 10, dimnames = list(NULL, stations))
tn <- tx - 8
meta <- data.frame(ID = stations, LON = c(-0.5, 0, 0.5), LAT = c(40, 40.5, 41),
                   ALT = c(100, 200, 500))
write.csv(tx, f_tmax, row.names = FALSE, quote = FALSE)
write.csv(tn, f_tmin, row.names = FALSE, quote = FALSE)
write.csv(meta, f_sts, row.names = FALSE, quote = FALSE)
d <- load_climate_data(f_tmax, f_tmin, f_sts, "2020-01-01", "2020-01-10",
                       covars = "ALT", verbose = FALSE)
d
#> <reddtemp_data>
#>   Period:     2020-01-01 to 2020-01-10 (10 days)
#>   Stations:   3
#>   Covariates: ALT
#>   TMAX:       100.0 % of station-days with data
#>   TMIN:       100.0 % of station-days with data
unlink(c(f_tmax, f_tmin, f_sts))
```
