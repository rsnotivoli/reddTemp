# reddTemp: Reconstruction of Daily Data of Temperature

Quality control, gap filling and gridding of daily maximum and minimum
temperature series.

## Details

The usual workflow is:

1.  [`load_climate_data`](https://rsnotivoli.github.io/reddTemp/reference/load_climate_data.md)
    (or
    [`simulate_climate_data`](https://rsnotivoli.github.io/reddTemp/reference/simulate_climate_data.md)
    to try the package),

2.  [`quality_control`](https://rsnotivoli.github.io/reddTemp/reference/quality_control.md),

3.  [`gap_filling`](https://rsnotivoli.github.io/reddTemp/reference/gap_filling.md),

4.  [`grid_temp`](https://rsnotivoli.github.io/reddTemp/reference/grid_temp.md),

with
[`qc_summary_stats`](https://rsnotivoli.github.io/reddTemp/reference/qc_summary_stats.md),
[`qc_plot_diagnostics`](https://rsnotivoli.github.io/reddTemp/reference/qc_plot_diagnostics.md),
[`calculate_validation_stats`](https://rsnotivoli.github.io/reddTemp/reference/calculate_validation_stats.md)
and the plotting functions for diagnostics.

## Options

- `reddTemp.verbose`:

  Default for the `verbose` argument of every exported function (`TRUE`
  unless set).

## Parallelism

The `ncpu` arguments set the number of 'OpenMP' threads used by the C++
core. Where the compiler does not support 'OpenMP' (for example some
macOS set-ups) the code runs on one thread with identical results.

## See also

Useful links:

- <https://github.com/rsnotivoli/reddTemp>

- <https://rsnotivoli.github.io/reddTemp/>

- Report bugs at <https://github.com/rsnotivoli/reddTemp/issues>

## Author

**Maintainer**: Roberto Serrano-Notivoli <roberto.serrano@unizar.es>
([ORCID](https://orcid.org/0000-0001-7663-1202))
