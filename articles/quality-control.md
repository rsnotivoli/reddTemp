# Quality control

``` r

library(reddTemp)
library(ggplot2)
options(reddTemp.verbose = FALSE)
```

[`quality_control()`](https://rsnotivoli.github.io/reddTemp/reference/quality_control.md)
works in two stages. A **basic control** removes values that are
impossible on their own, and a **deep control** compares every
observation with a reference value estimated from the neighbouring
stations, which finds values that are possible but wrong. The
observations that pass are returned unchanged.

## Example data with known errors

We use the synthetic region of
[`simulate_region_data()`](https://rsnotivoli.github.io/reddTemp/reference/simulate_region_data.md)
(two years, 100 stations) and add three kinds of errors whose positions
we keep, to check later what the control finds:

- gross errors of 2 to 15 °C on single days;
- a whole month of one station that holds the data of the same month of
  the previous year (a typical archiving error);
- a month in which TMAX and TMIN are recorded in the wrong columns on a
  few days.

``` r

ex <- simulate_region_data(n_stations = 100, start = "2019-01-01", end = "2020-12-31",
                           seed = 2)
d <- ex$data
truth <- attr(d, "truth")

set.seed(3)
obs <- which(!is.na(d$tmax))
gross <- sample(obs, 120)
size <- runif(120, 2, 15)
d$tmax[gross] <- round(d$tmax[gross] + sample(c(-1, 1), 120, TRUE) * size, 1)

# June 2020 of station 7 holds the data of June 2019
jun <- which(format(d$dates, "%Y-%m") == "2020-06")
d$tmax[jun, 7] <- d$tmax[jun - 366, 7]
d$tmin[jun, 7] <- d$tmin[jun - 366, 7]

# TMAX and TMIN swapped on five days
sw <- which(format(d$dates, "%Y-%m") == "2019-11")[1:5]
tmp <- d$tmax[sw, 12]; d$tmax[sw, 12] <- d$tmin[sw, 12]; d$tmin[sw, 12] <- tmp
```

## Running the control

``` r

qc <- quality_control(d, n_neibs = 15, alpha = 5e-6)
qc_summary_stats(qc, verbose = FALSE)
#>   Variable                   Metric Flag_Code Days_Removed Months_Removed
#> 1     TMAX Similarity (Correlation)         2            0              0
#> 2     TMAX   Difference (Anomalies)         1          104              0
#> 3     TMIN Similarity (Correlation)         2            7              1
#> 4     TMIN   Difference (Anomalies)         1            5              0
#>   Percent_Days
#> 1       0.0000
#> 2       0.1605
#> 3       0.0108
#> 4       0.0077
```

### Basic control

The basic control removes values outside physical limits (by default -30
to 50 °C for TMAX and -35 to 40 °C for TMIN), months with fewer than
`minvals` days and flat lines (months with zero variance or with TMAX
equal to TMIN every day). Days with TMAX lower than TMIN are swapped, as
in STEAD; `swap_incoherent = FALSE` removes them instead. These options
are passed through `...`:

``` r

quality_control(d, tmax_range = c(-25, 48), tmin_range = c(-30, 35), minvals = 10,
                swap_incoherent = FALSE)
```

The swapped days of station 12 are already corrected:

``` r

cbind(tmax = qc$tmax[sw, 12], tmin = qc$tmin[sw, 12])
#>      tmax tmin
#> [1,] 20.8  9.1
#> [2,] 18.9  5.8
#> [3,] 16.1  3.1
#> [4,] 17.0  2.9
#> [5,] 16.4  0.2
```

### Deep control

For each station and day, a reference value is predicted from the
`n_neibs` nearest stations with data that day and the covariates. Three
checks follow:

1.  **Correlation by station-month.** The correlation between a
    station’s observations and its reference values is compared with
    that of its neighbours. A month whose correlation is not significant
    and much lower than that of its neighbours (for example, data that
    belong to another year) is removed (`Flag = 2`).
2.  **Daily anomalies, iterated.** The difference between observation
    and reference is expressed as a temporal anomaly `Zt` (against the
    other days of the same station-month) and a spatial anomaly `Zs`
    (against the neighbours that day). A value is removed (`Flag = 1`)
    when the mean of both exceeds a threshold given by `alpha`.
    References are then recomputed and the check repeated until nothing
    else is removed.
3.  **Final correlation check**, with the cleaned data.

Every value removed by the deep control is listed in `qc$removed`:

``` r

head(qc$removed[order(-abs(Value - Pred))])
#>    Variable     ID       Date Value  Pred        Zt         Zs  Flag Iteration
#>      <char> <char>     <Date> <num> <num>     <num>      <num> <int>     <int>
#> 1:     TMAX  ST021 2019-12-30  31.4  15.6  16.75699  14.978980     1         1
#> 2:     TMAX  ST062 2020-07-31  21.5  36.9 -13.96147 -12.863857     1         1
#> 3:     TMAX  ST022 2019-08-21  45.0  29.8  15.52219   7.761616     1         1
#> 4:     TMAX  ST085 2019-03-11  42.5  27.5  15.29879   9.668731     1         1
#> 5:     TMAX  ST032 2020-06-05  43.3  28.5  29.53895  10.180766     1         1
#> 6:     TMAX  ST035 2020-10-19  41.7  27.0  15.03091  13.943114     1         1
```

## What was found

Because we know where the errors are, we can measure the detection rate
by error size and the proportion of good values that were removed.

``` r

removed <- is.na(qc$tmax) & !is.na(d$tmax)
det <- tapply(removed[gross], cut(size, c(2, 4, 6, 10, 15)), mean)
round(100 * det)                       # % of errors detected, by size (°C)
#>   (2,4]   (4,6]  (6,10] (10,15] 
#>       9      65     100      98

cell <- function(rows, col) rows + (col - 1) * nrow(d$tmax)
good <- setdiff(obs, c(gross, cell(jun, 7), cell(sw, 12)))
round(100 * mean(removed[good]), 3)    # % of good values removed
#> [1] 0.02
mean(is.na(qc$tmax[jun, 7]))           # share of the misplaced month removed
#> [1] 1
```

Errors of a few degrees are often within the normal local variability
and cannot be told apart from it; errors larger than about 6 °C are
almost always found, the misplaced month is removed by the correlation
check, and the rate of good values removed is very low.

## Diagnostic plots

[`qc_plot_diagnostics()`](https://rsnotivoli.github.io/reddTemp/reference/qc_plot_diagnostics.md)
returns a list of plots. `removed_summary` shows, for TMAX (top) and
TMIN (bottom), the removed values, their difference from the reference
values, and their temporal and spatial anomalies. Gross errors appear
far from zero in both anomalies; plausible extremes that were removed
would lie close to the diagonal and near the threshold.

``` r

p <- qc_plot_diagnostics(d, qc)
p$removed_summary
```

![](quality-control_files/figure-html/diag-1.png)

``` r

p$hist_reasons
```

![](quality-control_files/figure-html/diag2-1.png)

## Choosing the threshold

The threshold of the daily check is `qnorm(1 - alpha)` interquartile
ranges when TMAX and TMIN were both observed that day, and
`qnorm(1 - alpha / 5)` when only one was. The default `alpha = 5e-6` is
that of STEAD. Dense networks with little local variability tolerate
higher values (more detection), sparse or noisy networks need lower
ones.

[`calibrate_qc()`](https://rsnotivoli.github.io/reddTemp/reference/calibrate_qc.md)
repeats the control on a copy of your data with injected errors and
reports, for each `alpha`, the percentage of untouched values removed
and the detection rate by error size. Use `years` to calibrate on part
of a long period.

``` r

cal <- calibrate_qc(ex$data, alphas = c(1e-4, 1e-5, 5e-6, 1e-6, 1e-7), years = 2020)
cal[, .(alpha, removed_untouched_pct, det_2_4, det_4_6, det_6_10, det_10_15)]
#>    alpha removed_untouched_pct det_2_4   det_4_6 det_6_10 det_10_15
#>    <num>                 <num>   <num>     <num>    <num>     <num>
#> 1: 1e-04            0.08097634  0.1875 0.8000000 1.000000         1
#> 2: 1e-05            0.03470415  0.1250 0.5333333 1.000000         1
#> 3: 5e-06            0.02313610  0.1250 0.5333333 1.000000         1
#> 4: 1e-06            0.01446006  0.1250 0.4000000 1.000000         1
#> 5: 1e-07            0.00000000  0.0000 0.2666667 0.952381         1
```

`removed_untouched_pct` is an upper bound of the false-positive rate,
because real data already contain errors that the control rightly
removes.

## An alternative correlation check

`cor_method = "fisher"` replaces the correlation check of STEAD by a
test on day-to-day anomalies with the Fisher transform and a prediction
interval against the neighbours. It is stricter with months that have a
weak but real signal and can be compared on your data with
`calibrate_qc(..., cor_method = "fisher")`.
