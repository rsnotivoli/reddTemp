# Simulate a small daily temperature dataset

Generates synthetic stations with a smooth seasonal cycle, a regional
anomaly shared by all stations, covariate effects and random gaps.
Useful to try the package and in examples and tests: the true series are
returned as an attribute, so errors can be measured exactly.

## Usage

``` r
simulate_climate_data(
  n_stations = 60,
  start = "2000-01-01",
  end = "2001-12-31",
  missing = 0.1,
  seed = 1
)
```

## Arguments

- n_stations:

  Integer. Number of stations.

- start, end:

  Start and end dates.

- missing:

  Proportion of station-days removed at random.

- seed:

  Integer seed (the global random state is restored afterwards).

## Value

A `reddtemp_data` object with covariates `ALT`, `LAT` and `DCOAST`, and
an attribute `"truth"` (list with the complete `tmax` and `tmin`
matrices).

## Examples

``` r
d <- simulate_climate_data(n_stations = 60, start = "2001-01-01", end = "2001-12-31")
d
#> <reddtemp_data>
#>   Period:     2001-01-01 to 2001-12-31 (365 days)
#>   Stations:   60
#>   Covariates: ALT, LAT, DCOAST
#>   TMAX:       89.8 % of station-days with data
#>   TMIN:       89.8 % of station-days with data
```
