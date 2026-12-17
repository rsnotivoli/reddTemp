# Homogenize Observations using Reference Statistics

Adjusts observations to match the mean and SD of the reference values
for each station, using statistics computed on a centred moving window
of `window` days and only on days where both the observation and the
reference exist. Formula: T_adj = ((T_obs - Mean_obs) / SD_obs) \*
SD_ref + Mean_ref.

## Usage

``` r
homogenize_observations(
  mat_obs,
  mat_pred,
  dates,
  min_days = 10,
  window = 31,
  adjust_sd = FALSE,
  verbose = getOption("reddTemp.verbose", TRUE)
)
```

## Arguments

- mat_obs:

  Matrix. Cleaned observations (with NAs).

- mat_pred:

  Matrix. Reference values for the same days.

- dates:

  Vector of dates (rows must be consecutive days).

- min_days:

  Integer. Minimum overlapping days within the window (default 10).

- window:

  Integer. Odd window length in days (default 31).

- adjust_sd:

  Logical. If `FALSE` (default) only the mean is shifted, which
  preserves the observed daily variability. If `TRUE` the SD is also
  matched to that of the reference values. Reference values are
  regression estimates, smoother than the observations, so matching
  their SD reduces the day-to-day variability of the observations, and
  more so with few neighbours.

- verbose:

  Logical. Print progress messages.

## Value

Matrix of homogenised observations.

## Details

Statistics computed by calendar month would give a different linear
transformation for each month and artificial jumps between the last day
of a month and the first day of the next one. The moving window makes
the correction parameters vary smoothly from day to day. It is computed
with cumulative sums on the matrices, so no long-format table is
created.

## Examples

``` r
obs <- matrix(rnorm(400, 20, 3), 100)
ref <- obs + 1
hom <- homogenize_observations(obs, ref, seq(as.Date("2001-01-01"), by = "day",
                               length.out = 100), verbose = FALSE)
mean(hom - obs)
#> [1] 1
```
