# Generate gridded temperature data

Generates daily temperature grids (TMAX and TMIN) and their
uncertainties by interpolating station data onto a covariate raster. The
climatology of every pixel comes from the gap-filled series and the
day-to-day variability from the observations.

## Usage

``` r
grid_temp(
  obs_list,
  rec_list,
  r_covars,
  out_dir,
  n_neibs = 15,
  min_neibs = 10,
  ncpu = 1,
  pool_size = NULL,
  min_days_month = 10,
  scale_variance = NULL,
  chunk_size = 20000,
  daily_method = c("anomaly", "regression"),
  max_leverage = 1,
  idw_power = 1,
  years = NULL,
  verbose = getOption("reddTemp.verbose", TRUE)
)
```

## Arguments

- obs_list:

  List with the observed daily data: `tmax`, `tmin`, `covars`, `meta`
  (with LON, LAT and the covariates) and `dates`.

- rec_list:

  List with the gap-filled matrices `rec_tmax` and `rec_tmin`.

- r_covars:

  `SpatRaster` in geographic coordinates (longitude and latitude, e.g.
  EPSG:4326) with one layer per covariate, named as `obs_list$covars`
  (`ALT`, altitude in metres, is required). Cells that are `NA` are not
  gridded.

- out_dir:

  Directory for the NetCDF files (created if needed).

- n_neibs:

  Integer. Target number of valid neighbours (default 15).

- min_neibs:

  Integer. Minimum valid neighbours; otherwise the value is NA (default
  10).

- ncpu:

  Integer. Number of threads (default 1).

- pool_size:

  Integer or NULL. Number of nearest stations kept as candidates per
  pixel. NULL (default) keeps all stations. Smaller values save memory
  but the pool must contain at least `n_neibs` stations with data on
  every day, also in the years with the fewest stations.

- min_days_month:

  Integer. Minimum days for a station-month statistic (default 10).

- scale_variance:

  Logical. Only for `daily_method = "regression"`: rescale the departure
  of the regression to the reference SD. Default `NULL`: `TRUE` for
  `"regression"` (STEAD 2019); ignored for `"anomaly"`.

- chunk_size:

  Integer. Pixels processed at once (default 20000).

- daily_method:

  Character. `"anomaly"` (default) or `"regression"`; see Details.

- max_leverage:

  Numeric. Maximum leverage of a pixel in the monthly regressions before
  the neighbourhood is enlarged (default 1; `Inf` disables it).

- idw_power:

  Numeric. Power of the inverse-distance weights of the anomalies
  (default 1; 0 gives equal weights).

- years:

  Integer vector or NULL. Years to grid (default NULL: every year of
  `obs_list$dates`). Useful to resume an interrupted run: each year is
  conditioned on the observations of the surrounding months as in a full
  run, so the result is identical.

- verbose:

  Logical. Print progress messages.

## Value

Invisibly, the paths of the files written. For each variable and year,
two NetCDF files are written to `out_dir`: `<VAR>_MEAN_<year>.nc` and
`<VAR>_UNC_<year>.nc`.

## Details

For each pixel:

1.  **Neighbour search with altitude penalty:** stations are ranked by
    horizontal distance (km) plus 1.11 km per 100 m of elevation
    difference.

2.  **Monthly references:** local mean and standard deviation for every
    month, by multiple linear regression on the gap-filled station
    statistics of the `n_neibs` nearest stations. When the pixel lies
    outside the covariate range of those stations (leverage \\h_0\\
    above `max_leverage`), the neighbourhood is doubled until it does
    not, or until every station is used. This avoids extrapolating the
    covariate effects from a cluster of similar stations.

3.  **Smooth daily curves:** monthly values are converted to daily
    curves with a mean-preserving interpolation: the monthly average of
    the daily curve equals the monthly value exactly, and the curve has
    no steps at month boundaries.

4.  **Daily value**, according to `daily_method`:

    - `"anomaly"` (default): every observation is converted to an
      anomaly with respect to the smooth daily curve of its own station
      (from the gap-filled series), and the anomalies of the `n_neibs`
      nearest stations with data are averaged with inverse-distance
      weights (\\1/(d + 1\\km)^{p}\\, \\p\\ = `idw_power`, \\d\\ in the
      search metric). The value is the reference curve plus that
      anomaly. The interpolated anomaly is always between the anomalies
      of the neighbours, so the result cannot drift outside the observed
      range even when only a few, low stations are available.

    - `"regression"`: the method of STEAD 2019. A multiple linear
      regression on the covariates of the observed neighbours plus the
      pixel's daily reference as a pseudo-observation, which keeps the
      regression from extrapolating where the neighbours do not cover
      the pixel's covariates. Its departure from the smooth curve of its
      own monthly means is rescaled to the reference SD
      (`scale_variance = TRUE`, the standardisation of STEAD 2019, here
      with smooth curves) and added to the reference curve. Where the
      network is sparse, `"anomaly"` is usually more robust.

5.  **Uncertainty:** for `"anomaly"`, \\\sqrt{s_a^2 + s_c^2}\\, where
    \\s_a\\ is the weighted root mean square of the leave-one-out errors
    of the anomaly interpolation among the neighbours and \\s_c\\ the
    standard error of prediction of the monthly regression (as a smooth
    daily curve). For `"regression"`, the standard error of prediction
    of the daily regression, \\\sigma \sqrt{1 + h}\\.

6.  **Physical consistency:** pixel-days with TMAX \< TMIN are swapped
    (STEAD 2019).

Years are processed independently: the daily values are computed for the
year plus one month on each side, and the interpolation is conditioned
on three months on each side, so 31 December / 1 January is as smooth as
any other day. Pixels are processed in chunks of `chunk_size` with
`ncpu` threads.

`rec_list` must be the output of
[`gap_filling`](https://rsnotivoli.github.io/reddTemp/reference/gap_filling.md)
applied to `obs_list` (it keeps the observations and fills the gaps). A
warning is given when the observations of both objects differ, because
the anomalies are computed from the observations of `obs_list` and the
climatology of `rec_list`.

## Examples

``` r
# \donttest{
if (requireNamespace("terra", quietly = TRUE) && requireNamespace("ncdf4", quietly = TRUE)) {
  d <- simulate_climate_data(n_stations = 60, start = "2001-01-01", end = "2001-12-31")
  rec <- gap_filling(d, verbose = FALSE)
  r <- terra::rast(nrows = 10, ncols = 10, xmin = -2, xmax = 2, ymin = 39, ymax = 43)
  xy <- terra::crds(r, na.rm = FALSE)
  covs <- terra::rast(r, nlyrs = 3)
  names(covs) <- c("ALT", "LAT", "DCOAST")
  terra::values(covs) <- cbind(500 + 300 * sin(xy[, 1]), xy[, 2], (xy[, 1] + 2) * 75)
  files <- grid_temp(d, rec, covs, file.path(tempdir(), "grids"), verbose = FALSE)
  basename(files)
}
#> [1] "TMAX_MEAN_2001.nc" "TMAX_UNC_2001.nc"  "TMIN_MEAN_2001.nc"
#> [4] "TMIN_UNC_2001.nc" 
# }
```
