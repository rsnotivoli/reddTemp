# Gridding

``` r

library(reddTemp)
library(terra)
library(ggplot2)
options(reddTemp.verbose = FALSE)

ex <- simulate_region_data(n_stations = 100, start = "2019-01-01", end = "2020-12-31",
                           seed = 2)
qc <- quality_control(ex$data)
rec <- gap_filling(qc)
```

[`grid_temp()`](https://rsnotivoli.github.io/reddTemp/reference/grid_temp.md)
needs three inputs: the quality-controlled observations, their
gap-filled version
([`gap_filling()`](https://rsnotivoli.github.io/reddTemp/reference/gap_filling.md)
of the same object) and a raster of covariates.

## The covariate raster

The raster must be in geographic coordinates (longitude and latitude,
for example EPSG:4326), like the `LON` and `LAT` columns of the
stations, and must have one layer per covariate, with the same names as
`qc$covars`. `ALT` (altitude in metres) is always required, because
neighbours are searched in distance and altitude. Cells that are `NA`
(the sea, areas outside the domain) are not gridded.

``` r

ex$covars
#> class       : SpatRaster
#> size        : 75, 100, 3  (nrow, ncol, nlyr)
#> resolution  : 0.02, 0.02  (x, y)
#> extent      : -1.6, 0.4, 40, 41.5  (xmin, xmax, ymin, ymax)
#> coord. ref. : lon/lat WGS 84 (EPSG:4326)
#> source(s)   : memory
#> names       :  ALT,   LAT,     DCOAST
#> min values  :    2, 40.01,   0.004786
#> max values  : 2049, 41.49, 158.779845
plot(ex$covars, nc = 3, col = hcl.colors(50, "Earth"))
```

![](gridding_files/figure-html/covars-1.png)

## Running the grid

``` r

out <- file.path(tempdir(), "grids")
files <- grid_temp(qc, rec, ex$covars, out_dir = out, n_neibs = 15, min_neibs = 10,
                   ncpu = 2)
basename(files)
#> [1] "TMAX_MEAN_2019.nc" "TMAX_UNC_2019.nc"  "TMAX_MEAN_2020.nc"
#> [4] "TMAX_UNC_2020.nc"  "TMIN_MEAN_2019.nc" "TMIN_UNC_2019.nc" 
#> [7] "TMIN_MEAN_2020.nc" "TMIN_UNC_2020.nc"
```

For each variable and year two NetCDF files are written:
`<VAR>_MEAN_<year>.nc`, with one layer per day, and
`<VAR>_UNC_<year>.nc`, with the uncertainty of each value (°C).

### How each day is computed

1.  **Monthly references.** For every pixel, the monthly mean and
    standard deviation of TMAX and TMIN are estimated by a local
    regression on the covariates of the nearest stations. If the pixel
    lies outside the covariate range of its neighbours (a summit
    surrounded by valley stations), the neighbourhood is enlarged until
    the regression no longer extrapolates (`max_leverage`).
2.  **Daily value.** With `daily_method = "anomaly"` (default), each
    station’s observation becomes an anomaly from its own smooth daily
    climatology. The anomalies of the `n_neibs` nearest stations with
    data that day are interpolated with inverse-distance weights
    (`idw_power`) and added to the pixel’s climatology. With
    `daily_method = "regression"` (the method of STEAD), a regression on
    the covariates of the neighbours that day, anchored to the pixel’s
    daily reference, is used instead.
3.  **Uncertainty.** For the anomaly method, the leave-one-out error of
    the anomaly interpolation among the neighbours is combined with the
    standard error of the monthly regression.
4.  **Consistency.** Pixel-days where TMAX is lower than TMIN are
    swapped.

## Reading the results

The files are standard NetCDF and can be read with ‘terra’, ‘stars’,
‘ncdf4’, Python’s ‘xarray’, CDO, QGIS or Panoply.

``` r

tx <- rast(file.path(out, "TMAX_MEAN_2020.nc"))
tn <- rast(file.path(out, "TMIN_MEAN_2020.nc"))
ux <- rast(file.path(out, "TMAX_UNC_2020.nc"))
tx
#> class       : SpatRaster
#> size        : 75, 100, 366  (nrow, ncol, nlyr)
#> dimensions  : longitude, latitude, time (100, 75, 366)
#> resolution  : 0.02, 0.02  (x, y)
#> extent      : -1.6, 0.4, 40, 41.5  (xmin, xmax, ymin, ymax)
#> coord. ref. : lon/lat WGS 84 (EPSG:4326)
#> source      : TMAX_MEAN_2020.nc
#> varname     : TMAX
#> names       : TMAX_1, TMAX_2, TMAX_3, TMAX_4, TMAX_5, TMAX_6, ...
#> time (days) : 2020-01-01 to 2020-12-31 (366 steps)
range(time(tx))
#> [1] "2020-01-01" "2020-12-31"
```

A map of one day and of the annual mean, with ‘ggplot2’:

``` r

map_df <- function(r, label) {
  df <- as.data.frame(r, xy = TRUE, na.rm = TRUE)
  names(df)[3] <- "value"
  df$panel <- label
  df
}
day <- which(time(tx) == as.Date("2020-07-15"))
df <- rbind(map_df(tx[[day]], "TMAX 15 July 2020"),
            map_df(tn[[day]], "TMIN 15 July 2020"))
ggplot(df, aes(x, y, fill = value)) +
  geom_raster() +
  facet_wrap(~panel) +
  scale_fill_distiller(palette = "RdYlBu", name = "°C") +
  coord_quickmap(expand = FALSE) +
  labs(x = NULL, y = NULL) +
  theme_bw(base_size = 10)
```

![](gridding_files/figure-html/maps-1.png)

``` r

ggplot(map_df(mean(ux), "Mean uncertainty"), aes(x, y, fill = value)) +
  geom_raster() +
  scale_fill_viridis_c(option = "magma", direction = -1, name = "°C") +
  geom_point(data = qc$meta, aes(LON, LAT), inherit.aes = FALSE, size = 0.6,
             colour = "white") +
  coord_quickmap(expand = FALSE) +
  labs(x = NULL, y = NULL, title = "Mean uncertainty of TMAX and stations") +
  theme_bw(base_size = 10)
```

![](gridding_files/figure-html/unc-1.png)

The uncertainty is lowest near stations and grows in the mountains and
where the network is sparse.

### The series of one location

``` r

pt <- vect(cbind(-1.25, 41.2), crs = "EPSG:4326")      # in the mountains
s <- data.frame(date = time(tx),
                tmax = as.numeric(extract(tx, pt, ID = FALSE)),
                unc = as.numeric(extract(ux, pt, ID = FALSE)),
                tmin = as.numeric(extract(tn, pt, ID = FALSE)))
ggplot(s, aes(date)) +
  geom_ribbon(aes(ymin = tmax - 1.96 * unc, ymax = tmax + 1.96 * unc), fill = "#F4A582",
              alpha = 0.6) +
  geom_line(aes(y = tmax), colour = "#B2182B", linewidth = 0.3) +
  geom_line(aes(y = tmin), colour = "#2166AC", linewidth = 0.3) +
  labs(x = NULL, y = "°C", title = "TMAX (with 95 % band) and TMIN at 1.25°W, 41.2°N") +
  theme_bw(base_size = 10)
```

![](gridding_files/figure-html/pixel-1.png)

## Comparing the two daily methods

``` r

out_r <- file.path(tempdir(), "grids_regression")
invisible(grid_temp(qc, rec, ex$covars, out_dir = out_r, daily_method = "regression",
                    years = 2020, ncpu = 2))
txr <- rast(file.path(out_r, "TMAX_MEAN_2020.nc"))
d_day <- txr[[day]] - tx[[day]]
summary(values(d_day, mat = FALSE))
#>     Min.  1st Qu.   Median     Mean  3rd Qu.     Max.      NAs 
#> -1.08205 -0.17402  0.03097  0.03532  0.21741  1.95744      746
```

Both give similar values where stations are dense. Where the network is
sparse the anomaly method cannot leave the range of the neighbours’
anomalies, which makes it more robust; the regression method follows the
covariates more closely.

## Long runs

- `years` grids only some years. Each year is still computed with the
  observations of the surrounding months, so the result is identical to
  that of a full run: an interrupted run can be resumed with
  `years = <first missing year>:<last year>`.
- Files are written under a temporary name and renamed when complete, so
  an interruption never leaves a truncated file with the final name.
  After the first year, the space needed for the rest is reported.
- `ncpu` sets the number of threads; `chunk_size` the number of pixels
  processed at once (more uses more memory); `pool_size` limits the
  candidate stations per pixel (it must keep at least `n_neibs` stations
  with data on every day, also in the years with the fewest stations).
