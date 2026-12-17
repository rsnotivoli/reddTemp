# reddTemp

**reddTemp** (*Reconstruction of Daily Data of Temperature*) turns the
daily maximum and minimum temperatures of a network of weather stations
into complete, quality-controlled series and into daily grids with their
uncertainty.

It implements the method of the STEAD dataset ([Serrano-Notivoli et al.,
2019](https://doi.org/10.5194/essd-11-1171-2019)) with a C++ core that
runs in parallel, so that networks of thousands of stations and decades
of daily data can be processed on a single machine.

## What it does

| Step | Function | Result |
|----|----|----|
| Read the data | [`load_climate_data()`](https://rsnotivoli.github.io/reddTemp/reference/load_climate_data.md) | aligned TMAX and TMIN matrices and station metadata |
| Quality control | [`quality_control()`](https://rsnotivoli.github.io/reddTemp/reference/quality_control.md) | observations that pass the checks, and a table of removed values |
| Gap filling | [`gap_filling()`](https://rsnotivoli.github.io/reddTemp/reference/gap_filling.md) | complete series and a reference value for every day |
| Validation | `gap_filling(cv_folds = 10)`, [`calculate_validation_stats()`](https://rsnotivoli.github.io/reddTemp/reference/calculate_validation_stats.md) | independent error statistics |
| Gridding | [`grid_temp()`](https://rsnotivoli.github.io/reddTemp/reference/grid_temp.md) | daily NetCDF grids of TMAX and TMIN with their uncertainty |

Diagnostic plots
([`plot_data_availability()`](https://rsnotivoli.github.io/reddTemp/reference/plot_data_availability.md),
[`qc_plot_diagnostics()`](https://rsnotivoli.github.io/reddTemp/reference/qc_plot_diagnostics.md),
[`plot_correlation_histograms()`](https://rsnotivoli.github.io/reddTemp/reference/plot_correlation_histograms.md),
[`plot_validation_smoothScatter()`](https://rsnotivoli.github.io/reddTemp/reference/plot_validation_smoothScatter.md))
are sized for scientific papers.

## Installation

The development version can be installed from GitHub:

``` r

# install.packages("remotes")
remotes::install_github("rsnotivoli/reddTemp")
```

The package contains C++ code, so a compiler is needed when installing
from source (Rtools on Windows, the Xcode command line tools on macOS).
Gridding also needs the packages ‘terra’ and ‘ncdf4’.

## Example

[`simulate_region_data()`](https://rsnotivoli.github.io/reddTemp/reference/simulate_region_data.md)
creates a synthetic region with stations and covariates, so the whole
workflow can be tried in a few seconds:

``` r

library(reddTemp)

ex  <- simulate_region_data(n_stations = 80, start = "2020-01-01", end = "2020-12-31")
qc  <- quality_control(ex$data)                 # 1. quality control
rec <- gap_filling(qc)                          # 2. gap filling
cv  <- gap_filling(qc, cv_folds = 10)           # 3. independent validation
calculate_validation_stats(qc, cv)$monthly_stats
files <- grid_temp(qc, rec, ex$covars,          # 4. daily grids (NetCDF)
                   out_dir = file.path(tempdir(), "grids"))
```

See the [package website](https://rsnotivoli.github.io/reddTemp/) for a
tutorial and articles on each step.

## Citation

If you use reddTemp, please cite the package and the method:

> Serrano-Notivoli, R. (2026). reddTemp: Reconstruction of Daily Data of
> Temperature. R package version 1.0.0.
> <https://github.com/rsnotivoli/reddTemp>

> Serrano-Notivoli, R., Beguería, S. and de Luis, M. (2019). STEAD: a
> high-resolution daily gridded temperature dataset for Spain. *Earth
> System Science Data*, 11, 1171-1188.
> <https://doi.org/10.5194/essd-11-1171-2019>

`citation("reddTemp")` gives both references in BibTeX.

## License

GPL (\>= 3)
