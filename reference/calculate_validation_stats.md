# Calculate Validation Statistics (Monthly & Altitude)

Goodness-of-fit tables comparing observations with the reference values
(RV).

## Usage

``` r
calculate_validation_stats(
  data_list,
  rec_list,
  verbose = getOption("reddTemp.verbose", TRUE)
)
```

## Arguments

- data_list:

  List with `tmax`, `tmin`, `meta` (with `ID` and `ALT`) and `dates`.

- rec_list:

  Output of
  [`gap_filling`](https://rsnotivoli.github.io/reddTemp/reference/gap_filling.md)
  (`rv_tmax`, `rv_tmin`).

- verbose:

  Logical. Print progress messages.

## Value

A list with two `data.table`s: `monthly_stats` and `altitude_stats`.

## Details

Only days with both an observation and a reference value are used.

1.  **Monthly table:** monthly means per station (at least 15 common
    days), then MAE, ME (bias), RM (ratio of means), RSD (ratio of SDs)
    and Pearson correlation for each calendar month.

2.  **Altitude table:** daily values grouped in altitude bins: number of
    stations (N), mean observed and predicted values, MAE, ME, RM and
    RSD.

For an independent validation, compute `rec_list` with
`gap_filling(..., cv_folds = 10)`.

## Examples

``` r
d <- simulate_climate_data(n_stations = 60, start = "2001-01-01", end = "2001-12-31")
rec <- gap_filling(d, cv_folds = 10, verbose = FALSE)
calculate_validation_stats(d, rec, verbose = FALSE)$monthly_stats
#>     Variable  Metric   Jan   Feb   Mar   Apr   May   Jun   Jul   Aug   Sep
#>       <char>  <fctr> <num> <num> <num> <num> <num> <num> <num> <num> <num>
#>  1:     TMAX     MAE  0.14  0.15  0.14  0.13  0.14  0.17  0.15  0.15  0.13
#>  2:     TMAX      ME  0.04  0.00 -0.01 -0.03  0.02 -0.02  0.01  0.00 -0.02
#>  3:     TMAX      RM  1.01  1.00  1.00  1.00  1.00  1.00  1.00  1.00  1.00
#>  4:     TMAX     RSD  1.00  1.00  0.99  1.01  0.99  1.00  0.98  1.01  1.01
#>  5:     TMAX Pearson  1.00  1.00  1.00  1.00  1.00  1.00  1.00  1.00  1.00
#>  6:     TMIN     MAE  0.23  0.24  0.21  0.21  0.18  0.21  0.20  0.22  0.18
#>  7:     TMIN      ME  0.04  0.01 -0.02 -0.04  0.01 -0.01  0.01 -0.01  0.00
#>  8:     TMIN      RM  0.99  0.99  0.99  0.99  1.00  1.00  1.00  1.00  1.00
#>  9:     TMIN     RSD  1.00  1.00  0.99  1.01  0.99  1.00  0.98  1.01  1.01
#> 10:     TMIN Pearson  1.00  0.99  1.00  1.00  1.00  1.00  1.00  1.00  1.00
#>       Oct   Nov   Dec
#>     <num> <num> <num>
#>  1:  0.18  0.17  0.14
#>  2: -0.02  0.02 -0.03
#>  3:  1.00  1.00  1.00
#>  4:  1.01  0.98  1.00
#>  5:  1.00  1.00  1.00
#>  6:  0.20  0.22  0.21
#>  7: -0.02  0.03 -0.04
#>  8:  1.00  1.06  1.04
#>  9:  1.01  0.98  1.00
#> 10:  1.00  1.00  1.00
```
