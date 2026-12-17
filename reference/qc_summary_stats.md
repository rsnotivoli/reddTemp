# Generate Quality Control Summary Statistics

Summarises the data removed by the deep quality control for TMAX and
TMIN.

## Usage

``` r
qc_summary_stats(data_list, verbose = getOption("reddTemp.verbose", TRUE))
```

## Arguments

- data_list:

  Output of
  [`quality_control`](https://rsnotivoli.github.io/reddTemp/reference/quality_control.md):
  `flags_tmax`, `flags_tmin` and `dates` (and normally `tmax`, `tmin`).

- verbose:

  Logical. Show the table as a message.

## Value

A `data.frame` with Variable, Metric, Flag_Code, Days_Removed,
Months_Removed and Percent_Days.

## Details

1.  **Difference (Anomalies) - Flag 1:** isolated daily outliers.

2.  **Similarity (Correlation) - Flag 2:** station-months removed for
    low correlation with their reference values.

`Percent_Days` is the percentage of the observations that entered the
deep QC (values remaining after QC plus values removed by it). If the
object has no `tmax`/`tmin`, all cells of the flag matrix are used as
denominator.

## Examples

``` r
dates_vec <- seq(as.Date("2020-01-01"), as.Date("2020-02-29"), by = "day")
f_tx <- matrix(0L, length(dates_vec), 2)
f_tn <- matrix(0L, length(dates_vec), 2)
f_tx[c(5, 10, 15), 1] <- 1L
f_tn[dates_vec < as.Date("2020-02-01"), 2] <- 2L
qc_summary_stats(list(flags_tmax = f_tx, flags_tmin = f_tn, dates = dates_vec))
#> ========================================================
#>              QUALITY CONTROL SUMMARY STATISTICS         
#> ========================================================
#>  Variable                   Metric Flag_Code Days_Removed Months_Removed
#>      TMAX Similarity (Correlation)         2            0              0
#>      TMAX   Difference (Anomalies)         1            3              0
#>      TMIN Similarity (Correlation)         2           31              1
#>      TMIN   Difference (Anomalies)         1            0              0
#>  Percent_Days
#>        0.0000
#>        2.5000
#>       25.8333
#>        0.0000
#> ========================================================
#>   Variable                   Metric Flag_Code Days_Removed Months_Removed
#> 1     TMAX Similarity (Correlation)         2            0              0
#> 2     TMAX   Difference (Anomalies)         1            3              0
#> 3     TMIN Similarity (Correlation)         2           31              1
#> 4     TMIN   Difference (Anomalies)         1            0              0
#>   Percent_Days
#> 1       0.0000
#> 2       2.5000
#> 3      25.8333
#> 4       0.0000
```
