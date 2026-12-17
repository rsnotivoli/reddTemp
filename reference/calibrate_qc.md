# Calibrate the deep quality control on your own data

Injects known errors into a copy of the TMAX series and runs the deep
quality control for several values of `alpha`, reporting how many
untouched values are removed and how many injected errors are detected.
It helps to choose `alpha` (and `alpha_cor`) for a particular network,
because the false positive rate depends on its density and on how much
local variability it has.

## Usage

``` r
calibrate_qc(
  data_list,
  alphas = c(1e-04, 1e-05, 5e-06, 1e-06, 1e-07, 1e-08),
  alpha_cor = 0.001,
  n_neibs = 15,
  min_neibs = 5,
  min_days_month = 20,
  gross_rate = 0.002,
  gross_range = c(2, 15),
  struct_rate = 0.005,
  years = NULL,
  ncpu = 1,
  seed = 1,
  cor_method = c("stead2019", "fisher"),
  verbose = getOption("reddTemp.verbose", TRUE)
)
```

## Arguments

- data_list:

  Data as for
  [`quality_control`](https://rsnotivoli.github.io/reddTemp/reference/quality_control.md).

- alphas:

  Numeric vector of `alpha` values to test.

- alpha_cor:

  Numeric. Significance of the correlation check (one value).

- n_neibs, min_neibs, min_days_month:

  Passed to the deep QC.

- gross_rate:

  Proportion of observations with an injected gross error.

- gross_range:

  Range of the absolute size of gross errors (°C).

- struct_rate:

  Proportion of station-months with an injected date shift.

- years:

  Integer vector of years to use (default: all).

- ncpu:

  Integer. Number of threads.

- seed:

  Integer seed for the injection (the global random state is restored).

- cor_method:

  Character. Correlation check, as in
  [`quality_control`](https://rsnotivoli.github.io/reddTemp/reference/quality_control.md).

- verbose:

  Logical. Print progress messages.

## Value

A data.table with one row per `alpha`: `removed_untouched_pct`,
detection rate of gross errors by size (`det_2_4`, `det_4_6`,
`det_6_10`, `det_10_15`, as proportions), detection rate of the shifted
station-months (`det_struct`) and the number of values removed by each
check.

## Details

Two kinds of errors are injected:

- *Gross errors:* a proportion `gross_rate` of the observations gets an
  error of random sign and size uniform in `gross_range` (°C).

- *Structural errors:* a proportion `struct_rate` of the station-months
  with at least 20 days is replaced by the same station lagged three
  days (mean preserved), which mimics a date shift.

`removed_untouched_pct` is an upper bound of the false positive rate:
real data already contain errors, and removing them is correct. Use
`years` to run the calibration on a subset of the period and save time.

## Examples

``` r
# \donttest{
d <- simulate_climate_data(n_stations = 60, start = "2001-01-01", end = "2002-12-31")
calibrate_qc(d, alphas = c(1e-4, 1e-7), verbose = FALSE)
#>    alpha alpha_cor removed_untouched_pct   det_2_4   det_4_6  det_6_10
#>    <num>     <num>                 <num>     <num>     <num>     <num>
#> 1: 1e-04     0.001            0.12222137 0.4000000 0.3846154 0.9130435
#> 2: 1e-07     0.001            0.06620324 0.1333333 0.2307692 0.8260870
#>    det_10_15 det_struct removed_daily removed_correlation
#>        <num>      <num>         <int>               <int>
#> 1:         1  0.7500000            85                 155
#> 2:         1  0.7329545            52                 155
# }
```
