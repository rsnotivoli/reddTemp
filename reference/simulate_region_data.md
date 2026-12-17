# Simulate a station network and its covariates over a synthetic region

Builds a complete, reproducible example: a synthetic region with relief
and a coastline, a network of stations with daily TMAX and TMIN, and the
covariate raster needed by
[`grid_temp`](https://rsnotivoli.github.io/reddTemp/reference/grid_temp.md).
It is meant for tutorials and tests of the whole workflow (quality
control, gap filling, validation and gridding).

## Usage

``` r
simulate_region_data(
  n_stations = 80,
  start = "2019-01-01",
  end = "2020-12-31",
  res = 0.02,
  missing = 0.05,
  late_start = 0.3,
  seed = 1
)
```

## Arguments

- n_stations:

  Integer. Number of stations.

- start, end:

  Start and end dates.

- res:

  Numeric. Resolution of the covariate raster in degrees (default 0.02,
  about 2 km).

- missing:

  Proportion of station-days removed at random.

- late_start:

  Proportion of stations that start after `start` (at a random date in
  the first half of the period).

- seed:

  Integer seed (the global random state is restored afterwards).

## Value

A list with

- `data`: a `reddtemp_data` object (stations), with an attribute
  `"truth"` that holds the complete true series (`tmax`, `tmin`).

- `covars`: a `SpatRaster` with the layers `ALT`, `LAT` and `DCOAST`
  (sea cells are `NA`), or `NULL` if the 'terra' package is not
  installed.

## Details

The region spans 1.6\\^\circ\\W to 0.4\\^\circ\\E and 40 to
41.5\\^\circ\\N (WGS84). The sea lies to the east of an irregular
coastline near 0.2\\^\circ\\E. The relief has a mountain range in the
north-west (about 1 800 m), a central plateau and a valley that runs to
the coast. Covariates are altitude (`ALT`, m), latitude (`LAT`) and
distance to the coast (`DCOAST`, km).

Daily temperatures combine a seasonal cycle whose mean and amplitude
depend on altitude, latitude and distance to the coast (the sea cools
summer maxima and warms minima); regional anomalies with spatial
gradients (west-east, south-north and altitude) that persist from day to
day; and independent local noise. Stations are placed preferably at low
altitudes, start on different dates, and have random gaps.

## See also

[`simulate_climate_data`](https://rsnotivoli.github.io/reddTemp/reference/simulate_climate_data.md)
for a simpler network without relief.

## Examples

``` r
ex <- simulate_region_data(n_stations = 40, start = "2020-01-01", end = "2020-12-31")
ex$data
#> <reddtemp_data>
#>   Period:     2020-01-01 to 2020-12-31 (366 days)
#>   Stations:   40
#>   Covariates: ALT, LAT, DCOAST
#>   TMAX:       86.4 % of station-days with data
#>   TMIN:       86.4 % of station-days with data
if (!is.null(ex$covars)) terra::plot(ex$covars[["ALT"]])
```
