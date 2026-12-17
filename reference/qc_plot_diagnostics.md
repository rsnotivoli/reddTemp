# Generate Quality Control Diagnostic Plots

Visualises the data removed by the deep quality control:

1.  `hist_reasons`: removed values by reason, for TMAX and TMIN.

2.  `hist_vars`: removed values by variable.

3.  `ts_removed_year`: removed values per year.

4.  `monthly_removed`: removed values per calendar month.

5.  `removed_summary`: six-panel summary of the removed values, TMAX on
    the top row and TMIN on the bottom row: (a, d) distribution of the
    removed values, (b, e) difference between each removed value and its
    reference value, and (c, f) temporal (Zt) against spatial (Zs)
    anomaly of the values removed by the daily check. It shows whether
    the QC removed gross errors (large differences, both anomalies high)
    or plausible extremes. The six panels are also returned separately
    in `removed_panels`; combining them needs the 'patchwork' package
    (otherwise only `removed_panels` is returned).

Flag 1 = daily anomaly against the station-month and the neighbours;
flag 2 = station-month with low correlation with its reference values.

## Usage

``` r
qc_plot_diagnostics(
  data_orig,
  data_qc,
  verbose = getOption("reddTemp.verbose", TRUE)
)
```

## Arguments

- data_orig:

  List. Data before QC (`tmax`, `tmin`, `dates`).

- data_qc:

  List. Output of
  [`quality_control`](https://rsnotivoli.github.io/reddTemp/reference/quality_control.md)
  (`flags_tmax`, `flags_tmin` and `removed`). A list with `flags$tmax`
  and `flags$tmin` is also accepted.

- verbose:

  Logical. Print progress messages.

## Value

A list of `ggplot` objects, or `NULL` if nothing was removed.

## Details

Suggested sizes: 180 x 110 mm for `removed_summary`, 180 x 80 mm for the
histograms and 120 x 90 mm for the yearly and monthly counts.

## Examples

``` r
d <- simulate_climate_data(n_stations = 60, start = "2001-01-01", end = "2001-12-31")
d$tmax[100, 3] <- d$tmax[100, 3] + 15
qc <- quality_control(d, verbose = FALSE)
plots <- qc_plot_diagnostics(d, qc, verbose = FALSE)
```
