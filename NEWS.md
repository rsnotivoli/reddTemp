# reddTemp 1.0.0

First release on CRAN.

'reddTemp' reconstructs daily maximum (TMAX) and minimum (TMIN) temperature series
from station networks and builds daily grids with their uncertainty. It implements
the method of the STEAD dataset (Serrano-Notivoli et al., 2019,
<doi:10.5194/essd-11-1171-2019>) with a C++ core.

## Data

* `load_climate_data()` reads TMAX, TMIN and station metadata files and aligns
  them; `new_reddtemp_data()` builds the same object from matrices in memory.
* `simulate_climate_data()` generates a synthetic network with known true series,
  to try the package and to measure errors exactly.

## Quality control

* `quality_control()` runs a basic control (physical ranges, TMAX < TMIN swapped,
  minimum days per month, flat lines) and a deep control against reference values
  estimated from the neighbouring stations: a correlation check by station-month,
  a daily check of temporal and spatial anomalies iterated until nothing is
  removed, and a final correlation check.
* Observations are never modified: the output keeps the original values of
  everything that passed the control, and a table `removed` lists every value
  removed with its reference value, anomalies, reason and iteration.
* `calibrate_qc()` injects known errors into a copy of the data to choose the
  threshold of the daily check for a given network.
* `qc_summary_stats()` and `qc_plot_diagnostics()` summarise what was removed;
  the latter includes a six-panel summary of the removed values, their difference
  with the reference values and their temporal and spatial anomalies.

## Gap filling

* `gap_filling()` fills the gaps with daily reference values: local regressions on
  the covariates of the nearest stations with data, anchored to smooth monthly
  climatologies and rescaled to the mean and variability of each station, plus the
  station's own mean difference with its references (`station_offset`).
* `cv_folds` computes reference values that never use the station's own data, for
  an independent validation with `calculate_validation_stats()`,
  `plot_correlation_histograms()` and `plot_validation_smoothScatter()`.

## Gridding

* `grid_temp()` builds daily TMAX and TMIN grids on a covariate raster and writes
  one NetCDF file per variable and year, with the mean and its uncertainty.
  Two daily methods are available: interpolation of station anomalies with
  inverse-distance weights (`"anomaly"`, default) and the anchored regression of
  STEAD (`"regression"`).
* Long runs can be resumed by year (`years`). Files are written under a temporary
  name and renamed when complete, and the disk space needed is reported after the
  first year.

## Differences from the original STEAD implementation

* Daily climatologies are smooth, mean-preserving curves, so there are no steps
  between the last day of a month and the first day of the next.
* Neighbours are ranked on projected distances in km.
* Gridding with station anomalies (`daily_method = "anomaly"`) cannot leave the
  range of the neighbours' anomalies where the network is sparse.
* Monthly references enlarge the neighbourhood when a location lies outside the
  covariate range of its nearest stations (`max_leverage`).
* All heavy computations run in C++ with optional 'OpenMP' parallelism.
