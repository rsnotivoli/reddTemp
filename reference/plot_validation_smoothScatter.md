# Plot Validation Smooth Scatter

Four-panel density scatterplot of station statistics computed from the
observations and from the reference values (RV) on the same days.

## Usage

``` r
plot_validation_smoothScatter(
  data_list,
  rec_list,
  verbose = getOption("reddTemp.verbose", TRUE)
)
```

## Arguments

- data_list:

  List with the observed matrices `tmax` and `tmin`.

- rec_list:

  List with `rv_tmax` and `rv_tmin`.

- verbose:

  Logical. Print progress messages.

## Value

Invisibly, a list with one element per panel (`x`, `y`, `pearson`,
`sd_error`). The plot is drawn on the active device (`smoothScatter`
needs the recommended package 'KernSmooth').

## Details

Panels: (a) TMAX mean, (b) TMAX 95th percentile, (c) TMIN mean, (d) TMIN
5th percentile. The RVs are masked with the `NA` pattern of the
observations, so both statistics use exactly the same days. Each panel
is square and shows the 1:1 line, \\\pm 1\\ SD of the error and the
Pearson correlation. The figure is drawn with base graphics on the
active device; a square device of about 170 mm gives the intended
proportions, e.g. `pdf("validation.pdf", width = 6.7, height = 6.7)`.

The comparison uses the reference values (`rv_*`), not the gap-filled
series (`rec_*`), which on observed days are the observations
themselves. For an independent validation compute `rec_list` with
`gap_filling(..., cv_folds = 10)`.

## Examples

``` r
if (requireNamespace("KernSmooth", quietly = TRUE)) {
  d <- simulate_climate_data(n_stations = 60, start = "2001-01-01", end = "2001-12-31")
  rec <- gap_filling(d, cv_folds = 10, verbose = FALSE)
  s <- plot_validation_smoothScatter(d, rec, verbose = FALSE)
  s$tmax_mean$pearson
}

#> [1] 1
```
