# Gap Filling / Reconstruction of Climate Series

Fills the gaps of daily maximum and minimum temperature matrices and
computes a complete series of reference values (RV) for every station,
using neighbouring stations and static covariates.

## Usage

``` r
gap_filling(
  data_list,
  n_neibs = 15,
  ncpu = 1,
  min_neibs = 5,
  min_days_month = 20,
  cv_folds = 0,
  station_offset = TRUE,
  verbose = getOption("reddTemp.verbose", TRUE)
)
```

## Arguments

- data_list:

  A list (usually the output of
  [`quality_control`](https://rsnotivoli.github.io/reddTemp/reference/quality_control.md))
  with `tmax`, `tmin`, `meta`, `covars` and `dates`.

- n_neibs:

  Integer. Number of nearest neighbours with data used in the
  regressions (default 15).

- ncpu:

  Integer. Number of threads (default 1).

- min_neibs:

  Integer. Minimum neighbours with data for a daily value (default 5).

- min_days_month:

  Integer. Minimum days for a station-month to enter the monthly
  climatology (default 20).

- cv_folds:

  Integer. 0 (default) for gap filling; a value such as 10 for
  independent reference values (validation).

- station_offset:

  Logical. Add the station's own offset to the reference values (default
  `TRUE`; ignored with `cv_folds > 0`).

- verbose:

  Logical. Print progress messages.

## Value

An object of class `reddtemp_rec`: a list with

- `rec_tmax`, `rec_tmin`: gap-filled matrices.

- `rv_tmax`, `rv_tmin`: reference values for every day.

- `unc_tmax`, `unc_tmin`: residual standard error of each daily
  regression.

- `dates`, `meta`: inherited from the input.

All values are rounded to one decimal. The attribute `"cv_folds"`
records how the RVs were computed.

## Details

The method is that of STEAD 2019 (Serrano-Notivoli et al., 2019):

1.  **Neighbours:** every other station, ranked by distance (coordinates
    projected to km). A station is never a predictor of itself in the
    daily regressions.

2.  **Monthly references:** monthly mean and SD from a mixed model of
    the whole network (covariates + random year), refined by a local
    regression on the `n_neibs` nearest neighbours with data, the
    mixed-model value and the station's own monthly statistics when the
    month has data.

3.  **Daily reference values and uncertainty:** for every day and
    station, a multiple linear regression on the `n_neibs` nearest
    neighbours with data that day plus the station's smooth daily
    climatology as pseudo-observation. The uncertainty is the residual
    standard error of that regression.

4.  **Standardisation:** the predictions are rescaled to the mean and SD
    of the station's monthly references with smooth daily curves (STEAD
    2019 did it month by month, which produced steps between months).
    This restores the day-to-day variability lost by the regression.

5.  **Station offset** (`station_offset = TRUE`): the mean difference
    between the station's observations and its reference values, for
    that month and for the same calendar month in all years, is added,
    so filled values keep the station's local climate.

6.  **Gap filling:** observations are kept; RVs fill the `NA`s.

7.  **Physical consistency:** if TMAX \< TMIN after filling, values are
    swapped.

In tests that hid 10 network, standardisation and the station offset
reduced the error of the filled values from 1.37 to 0.97 °C (TMAX, whole
months) and from 1.40 to 0.86 °C (single days).

**Independence of the reference values.** By default the reference
values of a station use its own observations (monthly statistics,
station offset), which is desirable for filling gaps but makes them not
independent of the station. For validation (for example with
[`calculate_validation_stats`](https://rsnotivoli.github.io/reddTemp/reference/calculate_validation_stats.md))
use `cv_folds = 10`: the stations are split into folds, the mixed model
of each fold is fitted without its stations, and neither the station's
own monthly statistics nor the offset are used, so the RV of a station
never uses its own data. That validation therefore measures the worst
case, a station without any data.

## References

Serrano-Notivoli, R., Beguería, S. and de Luis, M. (2019). STEAD: a
high-resolution daily gridded temperature dataset for Spain. Earth
System Science Data, 11, 1171-1188.
[doi:10.5194/essd-11-1171-2019](https://doi.org/10.5194/essd-11-1171-2019)

## Examples

``` r
d <- simulate_climate_data(n_stations = 60, start = "2001-01-01", end = "2001-12-31")
rec <- gap_filling(d, verbose = FALSE)
rec
#> <reddtemp_rec>
#>   Period:   2001-01-01 to 2001-12-31 (365 days)
#>   Stations: 60
#>   TMAX:     0.00 % of station-days still missing
#>   TMIN:     0.00 % of station-days still missing
#>   Reference values: use each station's own data in its monthly climatology (not for validation)
```
