# Plot Correlation Histograms for Temperature Validation

Histograms of the Pearson correlation between observations and reference
values for every station-month with at least 10 common days, for TMAX
and TMIN side by side (suggested size: 180 x 75 mm).

## Usage

``` r
plot_correlation_histograms(
  data_list,
  rec_list,
  verbose = getOption("reddTemp.verbose", TRUE)
)
```

## Arguments

- data_list:

  List with the observed matrices `tmax`, `tmin` and `dates`.

- rec_list:

  List with `rv_tmax` and `rv_tmin` (output of
  [`gap_filling`](https://rsnotivoli.github.io/reddTemp/reference/gap_filling.md)).

- verbose:

  Logical. Print progress messages.

## Value

A `patchwork` object with both histograms, or a list with the two
`ggplot` objects (`$tmax`, `$tmin`) if 'patchwork' is not installed.

## Details

Correlations use only days with both an observation and a reference
value. Both panels share the x range, from 1 down to the lowest 0.1 (at
least down to 0.8); the dashed line marks the median. For an independent
validation, compute `rec_list` with `gap_filling(..., cv_folds = 10)`.

## Examples

``` r
d <- simulate_climate_data(n_stations = 60, start = "2001-01-01", end = "2001-12-31")
rec <- gap_filling(d, cv_folds = 10, verbose = FALSE)
h <- plot_correlation_histograms(d, rec, verbose = FALSE)
```
