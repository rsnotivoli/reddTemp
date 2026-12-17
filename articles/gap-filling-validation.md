# Gap filling and validation

``` r

library(reddTemp)
library(ggplot2)
options(reddTemp.verbose = FALSE)

ex <- simulate_region_data(n_stations = 100, start = "2019-01-01", end = "2020-12-31",
                           seed = 2)
d <- ex$data
truth <- attr(d, "truth")
qc <- quality_control(d)
```

## Reference values

[`gap_filling()`](https://rsnotivoli.github.io/reddTemp/reference/gap_filling.md)
computes a **reference value** (RV) for every station and day, in three
steps:

1.  **Monthly references.** A mixed model of the whole network
    (covariates and a random year effect) gives a first estimate of each
    station’s monthly mean and standard deviation. A local regression on
    the nearest stations refines it, using the station’s own monthly
    statistics when that month has data.
2.  **Daily values.** For each day, a linear regression on the
    covariates of the `n_neibs` nearest stations with data predicts the
    station’s value. The station’s smooth daily climatology is added as
    a pseudo-observation, which keeps the regression from extrapolating
    when the neighbours do not represent the station.
3.  **Rescaling.** The daily predictions are rescaled to the mean and
    variability of the monthly references, with smooth daily curves, so
    there are no steps between months. With `station_offset = TRUE` the
    station’s own mean difference from its references is added, which
    keeps local features (a cold valley, a sheltered site) in the filled
    values.

The output keeps the observations and fills the gaps with the RVs
(`rec_tmax`, `rec_tmin`), and also returns the RVs for every day
(`rv_tmax`, `rv_tmin`) and the residual standard error of each daily
regression (`unc_tmax`, `unc_tmin`).

``` r

rec <- gap_filling(qc, n_neibs = 15)
rec
#> <reddtemp_rec>
#>   Period:   2019-01-01 to 2020-12-31 (731 days)
#>   Stations: 100
#>   TMAX:     0.00 % of station-days still missing
#>   TMIN:     0.00 % of station-days still missing
#>   Reference values: use each station's own data in its monthly climatology (not for validation)
```

## Filled series

With synthetic data we can compare the filled values with the truth.
Below, a station that started late: before its first observation the
series is entirely reconstructed.

``` r

j <- which.max(colSums(is.na(qc$tmax)))
per <- d$dates >= as.Date("2019-06-01") & d$dates <= as.Date("2019-09-30")
df <- data.frame(date = d$dates[per],
                 Truth = truth$tmax[per, j],
                 Reconstructed = rec$rec_tmax[per, j],
                 Observed = qc$tmax[per, j])
ggplot(df, aes(date)) +
  geom_line(aes(y = Truth, colour = "Truth"), linewidth = 0.4) +
  geom_line(aes(y = Reconstructed, colour = "Reconstructed"), linewidth = 0.4) +
  geom_point(aes(y = Observed, colour = "Observed"), size = 0.6, na.rm = TRUE) +
  scale_colour_manual(values = c(Truth = "grey60", Reconstructed = "#B2182B",
                                 Observed = "black"), name = NULL) +
  labs(x = NULL, y = "TMAX (°C)", title = paste("Station", colnames(qc$tmax)[j])) +
  theme_bw(base_size = 10) + theme(legend.position = "bottom")
```

![](gap-filling-validation_files/figure-html/series-1.png)

Errors of the filled days:

``` r

gaps <- is.na(qc$tmax) & !is.na(rec$rec_tmax)
err <- rec$rec_tmax[gaps] - truth$tmax[gaps]
c(RMSE = sqrt(mean(err^2)), bias = mean(err))
#>         RMSE         bias 
#>  0.854136023 -0.001198113
```

## Independent validation

The RVs above are good for filling gaps but not for validation: the
monthly reference of a station uses its own data. With `cv_folds = 10`
the stations are split into ten groups and the references of each group
are computed without its stations, so the RV of a station never uses its
own observations. This measures the worst case, a location without any
data, which is the situation of a grid cell.

``` r

rec_cv <- gap_filling(qc, cv_folds = 10)
val <- calculate_validation_stats(qc, rec_cv)
```

[`calculate_validation_stats()`](https://rsnotivoli.github.io/reddTemp/reference/calculate_validation_stats.md)
returns two tables. The monthly table compares the monthly means of
observations and RVs (MAE, mean error, ratio of means and of standard
deviations, and correlation):

``` r

val$monthly_stats
#>     Variable  Metric   Jan   Feb   Mar   Apr   May   Jun   Jul   Aug   Sep
#>       <char>  <fctr> <num> <num> <num> <num> <num> <num> <num> <num> <num>
#>  1:     TMAX     MAE  0.22  0.19  0.20  0.14  0.20  0.27  0.32  0.27  0.21
#>  2:     TMAX      ME  0.02  0.04 -0.02  0.00  0.00 -0.04 -0.05 -0.03 -0.02
#>  3:     TMAX      RM  1.00  1.00  1.00  1.00  1.00  1.00  1.00  1.00  1.00
#>  4:     TMAX     RSD  1.00  0.98  0.98  0.99  0.93  0.94  0.85  0.87  0.95
#>  5:     TMAX Pearson  0.99  0.99  0.99  0.99  0.98  0.98  0.96  0.96  0.98
#>  6:     TMIN     MAE  0.31  0.29  0.28  0.21  0.17  0.14  0.18  0.13  0.16
#>  7:     TMIN      ME  0.04  0.04  0.00  0.04  0.02  0.00  0.01  0.01  0.01
#>  8:     TMIN      RM  1.01  1.01  1.00  1.00  1.00  1.00  1.00  1.00  1.00
#>  9:     TMIN     RSD  0.99  0.97  0.96  0.99  0.98  0.99  0.95  0.99  0.98
#> 10:     TMIN Pearson  0.99  0.98  0.98  0.99  0.99  0.99  0.98  0.99  0.99
#>       Oct   Nov   Dec
#>     <num> <num> <num>
#>  1:  0.14  0.16  0.20
#>  2: -0.02  0.02  0.01
#>  3:  1.00  1.00  1.00
#>  4:  0.99  1.00  0.98
#>  5:  0.99  0.99  0.99
#>  6:  0.18  0.22  0.28
#>  7:  0.00  0.04  0.03
#>  8:  1.00  1.01  1.01
#>  9:  0.98  0.97  0.97
#> 10:  0.99  0.99  0.99
```

The altitude table groups the daily values by altitude band:

``` r

val$altitude_stats
#>     Variable Metric 0-100 100-300 300-500 500-700 700-900 900-1100
#>       <char> <fctr> <num>   <num>   <num>   <num>   <num>    <num>
#>  1:     TMAX      N 13.00   52.00   22.00    6.00    6.00     1.00
#>  2:     TMAX   OBSm 26.28   25.85   24.69   23.54   22.25    20.96
#>  3:     TMAX  PREDm 26.33   25.83   24.66   23.56   22.28    20.97
#>  4:     TMAX    MAE  0.74    0.66    0.61    0.67    0.78     0.89
#>  5:     TMAX     ME  0.05   -0.02   -0.02    0.02    0.04     0.01
#>  6:     TMAX     RM  1.00    1.00    1.00    1.00    1.00     1.00
#>  7:     TMAX    RSD  1.02    0.98    0.99    0.99    1.01     1.01
#>  8:     TMIN      N 13.00   52.00   22.00    6.00    6.00     1.00
#>  9:     TMIN   OBSm 13.17   11.20    9.78    8.86    7.74     6.51
#> 10:     TMIN  PREDm 12.97   11.29    9.83    8.84    7.60     6.31
#> 11:     TMIN    MAE  0.80    0.74    0.71    0.77    0.86     0.98
#> 12:     TMIN     ME -0.20    0.09    0.04   -0.02   -0.14    -0.20
#> 13:     TMIN     RM  0.98    1.01    1.00    1.00    0.98     0.97
#> 14:     TMIN    RSD  1.01    0.99    1.00    1.00    1.01     0.98
```

### Plots

The distribution of the monthly correlations between observations and
RVs:

``` r

plot_correlation_histograms(qc, rec_cv)
```

![](gap-filling-validation_files/figure-html/corr-1.png)

Station statistics from the observations against the same statistics
from the RVs (mean, 95th percentile of TMAX and 5th percentile of TMIN):

``` r

v <- plot_validation_smoothScatter(qc, rec_cv)
```

![](gap-filling-validation_files/figure-html/scatter-1.png)

## Hiding data

A stricter test hides observations that are known and checks how well
they are recovered. Here we hide 10 % of the station-months, fill them,
and compare.

``` r

set.seed(5)
ym <- format(qc$dates, "%Y-%m")
hidden <- qc
hide_cells <- integer(0)
for (j in seq_len(ncol(qc$tmax))) {
  months <- unique(ym[!is.na(qc$tmax[, j])])
  for (m in sample(months, round(0.1 * length(months)))) {
    rows <- which(ym == m & !is.na(qc$tmax[, j]))
    hide_cells <- c(hide_cells, rows + (j - 1) * nrow(qc$tmax))
  }
}
hidden$tmax[hide_cells] <- NA
hidden$tmin[hide_cells] <- NA
rec_h <- gap_filling(hidden)
e <- rec_h$rec_tmax[hide_cells] - qc$tmax[hide_cells]
c(RMSE = sqrt(mean(e^2, na.rm = TRUE)), bias = mean(e, na.rm = TRUE))
#>        RMSE        bias 
#> 0.844910581 0.001083481
```

## Options

- `n_neibs`: neighbours used in each daily regression (15 by default).
  More neighbours give smoother estimates; fewer follow local detail but
  are noisier.
- `min_neibs`: minimum number of neighbours with data for a daily value
  (5).
- `min_days_month`: minimum days for a station-month to enter the
  monthly references (20).
- `station_offset`: add the station’s own mean difference from its
  references (`TRUE`).
- `ncpu`: number of threads of the C++ core.
