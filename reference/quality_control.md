# Master Quality Control Function for Climate Series

Executes the complete quality control (QC) pipeline for daily maximum
and minimum temperature datasets, following the method of STEAD
(Serrano-Notivoli et al., 2019).

## Usage

``` r
quality_control(
  data_list,
  n_neibs = 15,
  ncpu = 1,
  alpha = 5e-06,
  tol = 0,
  ...,
  min_neibs = 5,
  min_days_month = 20,
  adjust_sd = FALSE,
  alpha_cor = 0.001,
  cor_method = c("stead2019", "fisher"),
  verbose = getOption("reddTemp.verbose", TRUE)
)
```

## Arguments

- data_list:

  A list (usually created by
  [`load_climate_data`](https://rsnotivoli.github.io/reddTemp/reference/load_climate_data.md))
  with `tmax`, `tmin`, `dates`, `meta` and `covars`.

- n_neibs:

  Integer. Number of nearest neighbours with data used by the
  regressions and by the spatial checks (default 15).

- ncpu:

  Integer. Number of threads (default 1).

- alpha:

  Numeric. Probability threshold of the daily check: values are removed
  above `qnorm(1 - alpha)` IQR units when TMAX and TMIN were both
  observed, and above `qnorm(1 - alpha / 5)` when only one was (default
  5e-6, the STEAD 2019 thresholds). Lower values remove fewer values.

- tol:

  Numeric. Stop iterating when the proportion of values removed in one
  iteration falls below `tol` (default 0: iterate until nothing is
  removed).

- ...:

  Arguments passed to the basic QC:

  - `tmax_range`: valid (min, max) range for TMAX (default
    `c(-30, 50)`).

  - `tmin_range`: valid (min, max) range for TMIN (default
    `c(-35, 40)`).

  - `minvals`: minimum valid days per station-month (default `3`).

  - `swap_incoherent`: swap TMAX and TMIN when TMAX \< TMIN (default
    `TRUE`); `FALSE` removes both.

- min_neibs:

  Integer. Minimum neighbours with data needed to compute a daily
  reference value (default 5).

- min_days_month:

  Integer. Minimum days for a station-month to enter the monthly
  references (default 20).

- adjust_sd:

  Deprecated and ignored: observations are never homogenised by the QC
  (see Details and
  [`homogenize_observations`](https://rsnotivoli.github.io/reddTemp/reference/homogenize_observations.md)).

- alpha_cor:

  Numeric. Significance of the correlation check (default 0.001).

- cor_method:

  Character. `"stead2019"` (default) or `"fisher"`; see Details.

- verbose:

  Logical. Print progress messages (default `TRUE`, or the option
  `reddTemp.verbose`).

## Value

The input object, of class `reddtemp_data`, with:

- `tmax`, `tmin`: the observations that passed the QC (removed values
  are `NA`; the rest are the original values).

- `flags_tmax`, `flags_tmin`: integer matrices with the reason for
  removal in the deep QC (0 kept, 1 daily difference, 2 low correlation
  in the station-month).

- `pred_tmax`, `pred_tmin`: the final (rescaled) reference values.

- `removed`: a `data.table` with one row per value removed by the deep
  QC: `Variable`, `ID`, `Date`, `Value`, `Pred` (reference value when it
  was removed), `Zt`, `Zs`, `Flag` and `Iteration`. It is used by
  [`qc_plot_diagnostics`](https://rsnotivoli.github.io/reddTemp/reference/qc_plot_diagnostics.md).

## Details

1.  **Basic quality control:**

    - *Range checks:* removes values outside physically plausible limits
      (by default, TMAX outside -30, 50 °C and TMIN outside -35, 40 °C).

    - *Consistency:* swaps TMAX and TMIN on days where TMAX \< TMIN
      (STEAD 2019; `swap_incoherent = FALSE` removes both values
      instead).

    - *Data availability:* removes station-months with fewer than
      `minvals` valid days.

    - *Flat lines:* removes station-months with zero variance in TMAX,
      TMIN or the diurnal range, or with TMAX = TMIN on every day.

2.  **Reference values:** each station-day is predicted by a regression
    on the covariates of its `n_neibs` nearest neighbours with data that
    day (the station itself is never used), with the station's monthly
    reference as an extra pseudo-observation. The monthly reference
    combines a mixed model of the whole network, the neighbours and the
    station's own monthly statistics. The predictions are then rescaled
    to the mean and SD of the monthly reference (the "standardised
    predictions" of STEAD 2019), with smooth daily curves so that there
    are no steps between months.

3.  **Deep quality control** (`cor_method = "stead2019"`, default):

    1.  *Correlation check:* for each station-month, the correlation
        between observations and reference values is compared with that
        of the `n_neibs` nearest neighbours, z = (r - median) / (q90 -
        q10) with the spread floored at 0.1. The month is removed
        (flag 2) if r \<= 0, or if the correlation is not significant (p
        \>= 0.05) and z \<= `qnorm(alpha_cor)`.

    2.  *Daily differences (iterative):* the difference observation -
        reference is compared with the other days of the same
        station-month (Zt, median and IQR without the day itself) and
        with the `n_neibs` nearest neighbours that day (Zs, median and
        IQR), both in IQR units with the IQR floored at 0.5 °C. A value
        is removed (flag 1) if \|(Zt + Zs) / 2\| exceeds
        `qnorm(1 - alpha)` when TMAX and TMIN were both observed that
        day, or `qnorm(1 - alpha / 5)` when only one of them was.
        References are recomputed and the check is repeated until
        nothing is removed.

    3.  *Final correlation check*, as in 1.

    With `cor_method = "fisher"` an alternative correlation check is
    used instead (day-to-day anomalies, Fisher transform, prediction
    interval against the neighbours, one-sided p \< `alpha_cor`), after
    the daily check, followed by another daily pass if months were
    removed.

**Observations are never modified** (except the swap of incoherent
days): the output keeps the original values of everything that passed
the QC. As in STEAD 2019, homogenisation is applied to the reference
values (rescaled to each station's monthly references), not to the
observations.
[`homogenize_observations`](https://rsnotivoli.github.io/reddTemp/reference/homogenize_observations.md)
returns homogenised observations if needed.

With the defaults (`alpha = 5e-6`) the thresholds are those of STEAD
2019, about 6 SD for errors that are normally distributed. In tests with
injected errors they removed 0.03 detected 93
[`calibrate_qc`](https://rsnotivoli.github.io/reddTemp/reference/calibrate_qc.md)
repeats the test on your own data.

From the second iteration on, daily reference values are updated exactly
instead of being recomputed: only the days where data were removed are
recalculated.

## References

Serrano-Notivoli, R., Beguería, S. and de Luis, M. (2019). STEAD: a
high-resolution daily gridded temperature dataset for Spain. Earth
System Science Data, 11, 1171-1188.
[doi:10.5194/essd-11-1171-2019](https://doi.org/10.5194/essd-11-1171-2019)

## Examples

``` r
d <- simulate_climate_data(n_stations = 60, start = "2001-01-01", end = "2001-12-31")
qc <- quality_control(d, verbose = FALSE)
qc_summary_stats(qc, verbose = FALSE)
#>   Variable                   Metric Flag_Code Days_Removed Months_Removed
#> 1     TMAX Similarity (Correlation)         2            0              0
#> 2     TMAX   Difference (Anomalies)         1            1              0
#> 3     TMIN Similarity (Correlation)         2            0              0
#> 4     TMIN   Difference (Anomalies)         1            1              0
#>   Percent_Days
#> 1       0.0000
#> 2       0.0051
#> 3       0.0000
#> 4       0.0051
```
