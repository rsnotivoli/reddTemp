# Plot Data Availability: Volume, Critical Days, and Station Heatmap

Three-panel figure to assess data completeness, with a common time
axis: 1. Top: total number of valid observations per time step. 2.
Middle: days per time step with fewer than `daily_threshold` stations
(the y axis spans the maximum possible days, 366 or 31). 3. Bottom:
percentage of valid data for each station and time step. Stations are
sorted by completeness; their IDs are shown when there are 50 or fewer.

The figure is designed for a full page width: for example
`ggplot2::ggsave("availability.pdf", p, width = 180, height = 150, units = "mm")`.

## Usage

``` r
plot_data_availability(
  data_list,
  variable = "TMAX",
  by = "year",
  daily_threshold = 15,
  verbose = getOption("reddTemp.verbose", TRUE)
)
```

## Arguments

- data_list:

  List with the matrix of the variable (`tmax` or `tmin`) and `dates`.

- variable:

  Character. "TMAX" or "TMIN".

- by:

  Character. Aggregation level: "year" (default) or "month".

- daily_threshold:

  Integer. Minimum number of stations required per day.

- verbose:

  Logical. Print progress messages.

## Value

A `patchwork` object (requires the 'patchwork' package).

## Examples

``` r
if (requireNamespace("patchwork", quietly = TRUE)) {
  d <- simulate_climate_data(n_stations = 20, start = "2000-01-01", end = "2002-12-31")
  d$tmax[d$dates > as.Date("2000-12-31"), 1] <- NA
  p <- plot_data_availability(d, "TMAX", by = "year", daily_threshold = 18, verbose = FALSE)
}
```
