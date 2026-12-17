# Create a reddTemp data object

Builds the object that
[`load_climate_data`](https://rsnotivoli.github.io/reddTemp/reference/load_climate_data.md)
returns from matrices already in memory, and validates it.

## Usage

``` r
new_reddtemp_data(tmax, tmin, meta, dates, covars, ...)
```

## Arguments

- tmax, tmin:

  Numeric matrices (days x stations). Column names, if present, must
  match `meta$ID` in the same order.

- meta:

  data.frame or data.table with one row per station: `ID`, `LON`, `LAT`
  and the covariates.

- dates:

  Date vector of consecutive days (one per matrix row).

- covars:

  Character vector of covariate names present in `meta`.

- ...:

  Further named elements to keep in the object (for example QC flags).

## Value

An object of class `reddtemp_data`: a list with `tmax`, `tmin`, `meta`
(a data.table), `dates`, `covars` and any element passed in `...`.

## Examples

``` r
d <- simulate_climate_data(n_stations = 10, start = "2001-01-01", end = "2001-03-31")
d2 <- new_reddtemp_data(d$tmax, d$tmin, d$meta, d$dates, d$covars)
d2
#> <reddtemp_data>
#>   Period:     2001-01-01 to 2001-03-31 (90 days)
#>   Stations:   10
#>   Covariates: ALT, LAT, DCOAST
#>   TMAX:       89.9 % of station-days with data
#>   TMIN:       89.9 % of station-days with data
```
