# Getting started with reddTemp

‘reddTemp’ turns the daily maximum (TMAX) and minimum (TMIN)
temperatures of a network of stations into complete, quality-controlled
series and into daily grids with their uncertainty. The method is that
of the STEAD dataset (Serrano-Notivoli et al., 2019). This vignette runs
the whole workflow on a small synthetic region that anyone can
reproduce:

1.  [`quality_control()`](https://rsnotivoli.github.io/reddTemp/reference/quality_control.md)
    removes suspicious values;
2.  [`gap_filling()`](https://rsnotivoli.github.io/reddTemp/reference/gap_filling.md)
    completes the series and gives a reference value for every day;
3.  `gap_filling(cv_folds = 10)` and the validation functions measure
    the errors;
4.  [`grid_temp()`](https://rsnotivoli.github.io/reddTemp/reference/grid_temp.md)
    builds the daily grids.

``` r

library(reddTemp)
options(reddTemp.verbose = FALSE)   # no progress messages in this vignette
```

## A synthetic region

[`simulate_region_data()`](https://rsnotivoli.github.io/reddTemp/reference/simulate_region_data.md)
creates a region with mountains, a plateau, a valley and a coastline, a
network of stations with one year of daily data, and the covariate
raster used later for gridding: altitude (`ALT`), latitude (`LAT`) and
distance to the coast (`DCOAST`). Some stations start late and about 5 %
of the days are missing.

``` r

ex <- simulate_region_data(n_stations = 80, start = "2020-01-01", end = "2020-12-31",
                           res = 0.03, late_start = 0.25, seed = 1)
d <- ex$data
d
#> <reddtemp_data>
#>   Period:     2020-01-01 to 2020-12-31 (366 days)
#>   Stations:   80
#>   Covariates: ALT, LAT, DCOAST
#>   TMAX:       88.8 % of station-days with data
#>   TMIN:       88.8 % of station-days with data
head(d$meta)
#>        ID     LON     LAT   ALT DCOAST
#>    <char>   <num>   <num> <num>  <num>
#> 1:  ST001 -0.1463 41.3007   146   36.0
#> 2:  ST002 -0.4107 41.2829   166   58.1
#> 3:  ST003 -0.4770 41.1239   248   50.8
#> 4:  ST004 -1.5585 40.2306   544  147.3
#> 5:  ST005  0.0401 41.2826   125   20.4
#> 6:  ST006 -0.6609 40.7333   540   80.1
```

The object is a list with the matrices `tmax` and `tmin` (days in rows,
stations in columns), the station metadata `meta`, the `dates` and the
names of the covariates `covars`. Your own files are read into the same
structure with
[`load_climate_data()`](https://rsnotivoli.github.io/reddTemp/reference/load_climate_data.md)
(see the article *Using your own data* on the package website).

``` r

terra::plot(ex$covars[["ALT"]], main = "Altitude (m) and stations",
            col = grDevices::terrain.colors(50))
points(d$meta$LON, d$meta$LAT, pch = 21, bg = "white", cex = 0.8)
```

![](reddTemp_files/figure-html/map-stations-1.png)

``` r

plot_data_availability(d, "TMAX", by = "month", daily_threshold = 70)
```

![](reddTemp_files/figure-html/availability-1.png)

## Quality control

Real series contain errors. We add a few gross errors (4 to 12 °C) to
see whether the quality control finds them.

``` r

set.seed(10)
obs <- which(!is.na(d$tmax))
bad <- sample(obs, 25)
d_err <- d
d_err$tmax[bad] <- round(d_err$tmax[bad] +
                          sample(c(-1, 1), 25, replace = TRUE) * runif(25, 4, 12), 1)
```

``` r

qc <- quality_control(d_err)
qc_summary_stats(qc, verbose = FALSE)
#>   Variable                   Metric Flag_Code Days_Removed Months_Removed
#> 1     TMAX Similarity (Correlation)         2            0              0
#> 2     TMAX   Difference (Anomalies)         1           23              0
#> 3     TMIN Similarity (Correlation)         2            4              1
#> 4     TMIN   Difference (Anomalies)         1            1              0
#>   Percent_Days
#> 1       0.0000
#> 2       0.0884
#> 3       0.0154
#> 4       0.0038
```

Every value removed by the deep control is listed in `qc$removed`, with
its reference value, its temporal (`Zt`) and spatial (`Zs`) anomalies
and the reason (`Flag`).

``` r

head(qc$removed)
#>    Variable     ID       Date Value  Pred        Zt        Zs  Flag Iteration
#>      <char> <char>     <Date> <num> <num>     <num>     <num> <int>     <int>
#> 1:     TMIN  ST041 2020-04-27   9.3   9.8        NA        NA     2         0
#> 2:     TMIN  ST041 2020-04-28  10.3  11.8        NA        NA     2         0
#> 3:     TMIN  ST041 2020-04-29  11.1  10.4        NA        NA     2         0
#> 4:     TMIN  ST041 2020-04-30   9.3   9.6        NA        NA     2         0
#> 5:     TMAX  ST002 2020-06-06  23.5  32.9 -9.705465 -8.011306     1         1
#> 6:     TMAX  ST012 2020-02-17  20.6  16.6  4.873023  8.356695     1         1
found <- sum(is.na(qc$tmax[bad]))
cat(found, "of the 25 injected errors were removed\n")
#> 22 of the 25 injected errors were removed
```

``` r

plots <- qc_plot_diagnostics(d_err, qc)
plots$removed_summary
```

![](reddTemp_files/figure-html/qc-plot-1.png)

## Gap filling

[`gap_filling()`](https://rsnotivoli.github.io/reddTemp/reference/gap_filling.md)
estimates a reference value for every station and day from the nearest
stations with data and the covariates, and uses it to fill the gaps. The
observations themselves are kept.

``` r

rec <- gap_filling(qc)
rec
#> <reddtemp_rec>
#>   Period:   2020-01-01 to 2020-12-31 (366 days)
#>   Stations: 80
#>   TMAX:     0.00 % of station-days still missing
#>   TMIN:     0.00 % of station-days still missing
#>   Reference values: use each station's own data in its monthly climatology (not for validation)
```

Because the data are synthetic, the true values of the missing days are
known:

``` r

truth <- attr(d, "truth")
gaps <- is.na(qc$tmax)
sqrt(mean((rec$rec_tmax[gaps] - truth$tmax[gaps])^2, na.rm = TRUE))   # RMSE (°C)
#> [1] 0.8595652
```

## Validation

For an honest validation the reference value of a station must not use
its own data. With `cv_folds = 10` the stations are split into ten
groups and each group is estimated from the others.

``` r

rec_cv <- gap_filling(qc, cv_folds = 10)
val <- calculate_validation_stats(qc, rec_cv)
val$monthly_stats
#>     Variable  Metric   Jan   Feb   Mar   Apr   May   Jun   Jul   Aug   Sep
#>       <char>  <fctr> <num> <num> <num> <num> <num> <num> <num> <num> <num>
#>  1:     TMAX     MAE  0.20  0.22  0.15  0.10  0.20  0.29  0.31  0.29  0.20
#>  2:     TMAX      ME  0.05 -0.01  0.05 -0.04 -0.03 -0.05 -0.05 -0.05 -0.03
#>  3:     TMAX      RM  1.00  1.00  1.00  1.00  1.00  1.00  1.00  1.00  1.00
#>  4:     TMAX     RSD  1.00  1.01  0.97  0.99  0.95  0.89  0.86  0.86  0.93
#>  5:     TMAX Pearson  0.99  0.99  0.99  0.99  0.96  0.93  0.93  0.94  0.96
#>  6:     TMIN     MAE  0.32  0.32  0.29  0.20  0.17  0.13  0.12  0.14  0.16
#>  7:     TMIN      ME  0.08  0.02  0.07 -0.01  0.00  0.01  0.00 -0.01  0.00
#>  8:     TMIN      RM  1.03  1.00  1.01  1.00  1.00  1.00  1.00  1.00  1.00
#>  9:     TMIN     RSD  0.97  0.99  0.94  0.97  1.00  1.01  0.99  0.97  1.00
#> 10:     TMIN Pearson  0.98  0.96  0.96  0.97  0.98  0.98  0.99  0.99  0.98
#>       Oct   Nov   Dec
#>     <num> <num> <num>
#>  1:  0.11  0.14  0.18
#>  2:  0.02  0.05  0.07
#>  3:  1.00  1.00  1.00
#>  4:  1.01  0.98  0.98
#>  5:  0.99  0.99  0.99
#>  6:  0.22  0.24  0.27
#>  7:  0.04  0.06  0.09
#>  8:  1.00  1.01  1.02
#>  9:  0.97  0.96  0.97
#> 10:  0.97  0.97  0.98
```

``` r

plot_validation_smoothScatter(qc, rec_cv)
```

![](reddTemp_files/figure-html/smooth-1.png)

## Daily grids

[`grid_temp()`](https://rsnotivoli.github.io/reddTemp/reference/grid_temp.md)
writes, for each variable and year, one NetCDF file with the daily
values and another with their uncertainty. The covariate raster must
have one layer per covariate, with the same names as in the station
metadata.

``` r

out <- file.path(tempdir(), "grids")
files <- grid_temp(qc, rec, ex$covars, out_dir = out)
basename(files)
#> [1] "TMAX_MEAN_2020.nc" "TMAX_UNC_2020.nc"  "TMIN_MEAN_2020.nc"
#> [4] "TMIN_UNC_2020.nc"
```

``` r

tx <- terra::rast(file.path(out, "TMAX_MEAN_2020.nc"))
ux <- terra::rast(file.path(out, "TMAX_UNC_2020.nc"))
day <- which(terra::time(tx) == as.Date("2020-07-15"))
op <- par(mfrow = c(1, 2))
terra::plot(tx[[day]], main = "TMAX, 15 July 2020 (°C)",
            col = rev(grDevices::hcl.colors(50, "RdYlBu")))
terra::plot(ux[[day]], main = "Uncertainty (°C)", col = grDevices::hcl.colors(50, "YlOrRd", rev = TRUE))
```

![](reddTemp_files/figure-html/grid-maps-1.png)

``` r

par(op)
```

## Where next

The articles on the package website describe each step in more detail:

- *Quality control*: the checks, their thresholds and how to calibrate
  them;
- *Gap filling and validation*: reference values, cross-validation and
  error statistics;
- *Gridding*: methods, uncertainty, reading and mapping the NetCDF
  files;
- *Using your own data*: input files, covariates and settings for large
  networks.

## Reference

Serrano-Notivoli, R., Beguería, S. and de Luis, M. (2019). STEAD: a
high-resolution daily gridded temperature dataset for Spain. *Earth
System Science Data*, 11, 1171-1188.
<https://doi.org/10.5194/essd-11-1171-2019>
