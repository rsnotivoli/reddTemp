# Using your own data

``` r

library(reddTemp)
options(reddTemp.verbose = FALSE)
```

## Input files

[`load_climate_data()`](https://rsnotivoli.github.io/reddTemp/reference/load_climate_data.md)
reads three text files (comma, semicolon or tab separated; the separator
is detected):

- **TMAX** and **TMIN**: one row per day, consecutive and without a date
  column, and one column per station, named by its ID. Missing values
  are empty or `NA`.
- **Station metadata**: one row per station with `ID`, `LON` and `LAT`
  (decimal degrees, WGS84) and the covariates, for example `ALT` (m) and
  `DCOAST` (km).

IDs are read as text, so leading zeros are kept. Only the stations
present in the three files are used, in the same order in the matrices
and in the metadata.

To show the format we write the synthetic network to three files and
read them back:

``` r

ex <- simulate_region_data(n_stations = 50, start = "2020-01-01", end = "2020-12-31")
dir <- file.path(tempdir(), "my_network")
dir.create(dir, showWarnings = FALSE)
write.csv(ex$data$tmax, file.path(dir, "tmax.csv"), row.names = FALSE)
write.csv(ex$data$tmin, file.path(dir, "tmin.csv"), row.names = FALSE)
write.csv(ex$data$meta, file.path(dir, "stations.csv"), row.names = FALSE)

readLines(file.path(dir, "tmax.csv"), n = 3)
#> [1] "\"ST001\",\"ST002\",\"ST003\",\"ST004\",\"ST005\",\"ST006\",\"ST007\",\"ST008\",\"ST009\",\"ST010\",\"ST011\",\"ST012\",\"ST013\",\"ST014\",\"ST015\",\"ST016\",\"ST017\",\"ST018\",\"ST019\",\"ST020\",\"ST021\",\"ST022\",\"ST023\",\"ST024\",\"ST025\",\"ST026\",\"ST027\",\"ST028\",\"ST029\",\"ST030\",\"ST031\",\"ST032\",\"ST033\",\"ST034\",\"ST035\",\"ST036\",\"ST037\",\"ST038\",\"ST039\",\"ST040\",\"ST041\",\"ST042\",\"ST043\",\"ST044\",\"ST045\",\"ST046\",\"ST047\",\"ST048\",\"ST049\",\"ST050\""
#> [2] "NA,15.5,NA,NA,14.1,14.6,14.6,15.8,15.6,17.8,19.9,NA,11.5,NA,NA,NA,17.4,NA,13.5,NA,NA,NA,11.9,15.9,16.5,18.7,22.5,NA,12.3,15,11.7,11.1,NA,NA,NA,NA,12.7,20.4,14.9,17.3,13.3,12.3,11.5,17,12.9,13.3,NA,18.1,16,12.3"                                                                                                                                                                                                                                                                                                  
#> [3] "NA,14.1,NA,NA,13,12.7,12.4,13.7,13.9,15.4,18.1,NA,NA,NA,NA,NA,13.9,9.1,9.9,NA,NA,NA,11.7,12.8,13.1,15.2,18.6,NA,10.4,13.4,10.8,11.9,10.3,NA,NA,NA,NA,17.8,14,12.7,10.9,12.2,NA,14.1,12.3,11.5,NA,14.5,14.4,NA"
readLines(file.path(dir, "stations.csv"), n = 3)
#> [1] "\"ID\",\"LON\",\"LAT\",\"ALT\",\"DCOAST\""
#> [2] "\"ST001\",-0.1903,41.1521,147,27.8"       
#> [3] "\"ST002\",-0.3252,41.208,169,44.9"
```

``` r

d <- load_climate_data(file.path(dir, "tmax.csv"), file.path(dir, "tmin.csv"),
                       file.path(dir, "stations.csv"),
                       start_date = "2020-01-01", end_date = "2020-12-31",
                       covars = c("ALT", "LAT", "DCOAST"))
d
#> <reddtemp_data>
#>   Period:     2020-01-01 to 2020-12-31 (366 days)
#>   Stations:   50
#>   Covariates: ALT, LAT, DCOAST
#>   TMAX:       85.7 % of station-days with data
#>   TMIN:       85.7 % of station-days with data
```

If the data are already in R,
[`new_reddtemp_data()`](https://rsnotivoli.github.io/reddTemp/reference/new_reddtemp_data.md)
builds the same object from the matrices and a data frame of metadata:

``` r

d <- new_reddtemp_data(tmax = my_tmax, tmin = my_tmin, meta = my_stations,
                       dates = seq(as.Date("1950-01-01"), as.Date("2020-12-31"), "day"),
                       covars = c("ALT", "LAT", "DCOAST"))
```

## Covariates

The covariates must be known at every station (in the metadata) and at
every cell of the grid (as raster layers with the same names). `ALT` is
required. Typical choices are altitude, latitude, longitude and distance
to the coast; other terrain variables (slope, aspect, topographic
position, or principal components of several of them) can be added.

A sketch of how to derive them from a digital elevation model with
‘terra’:

``` r

library(terra)
dem <- rast("dem.tif")                         # altitude (m), longitude/latitude grid
names(dem) <- "ALT"
lat <- init(dem, "y"); names(lat) <- "LAT"
sea <- ifel(is.na(dem), 1, NA)                 # sea cells of the DEM
dcoast <- distance(sea) / 1000; names(dcoast) <- "DCOAST"
covars <- mask(c(dem, lat, dcoast), dem)

# values at the stations
st <- vect(stations, geom = c("LON", "LAT"), crs = "EPSG:4326")
stations <- cbind(stations, extract(covars, st, ID = FALSE))
```

The grid must be in geographic coordinates (longitude and latitude);
project it with
[`terra::project()`](https://rspatial.github.io/terra/reference/project.html)
if needed. Stations that fall in `NA` cells (on the coast, for example)
can take the values of the nearest valid cell.

## A complete script

``` r

library(reddTemp)

d <- load_climate_data("tmax.csv", "tmin.csv", "stations.csv",
                       start_date = "1950-01-01", end_date = "2020-12-31",
                       covars = c("ALT", "LAT", "DCOAST"))
plot_data_availability(d, "TMAX", daily_threshold = 50)

# 1. Quality control (calibrate alpha first if needed: calibrate_qc())
qc <- quality_control(d, ncpu = 8)
saveRDS(qc, "qc.rds")

# 2. Gap filling, and independent reference values for validation
rec <- gap_filling(qc, ncpu = 8)
rec_cv <- gap_filling(qc, ncpu = 8, cv_folds = 10)
saveRDS(rec, "rec.rds")
calculate_validation_stats(qc, rec_cv)

# 3. Grids
covars <- terra::rast("covariates.tif")
grid_temp(qc, rec, covars, out_dir = "grids", ncpu = 8)
```

## Large networks

The computational core is written in C++ and runs in parallel with
`ncpu` threads (‘OpenMP’; on systems without it the results are the same
on one thread). Some practical points for networks of thousands of
stations and decades of data:

- **Memory.** Every matrix has one row per day and one column per
  station: 5 000 stations over 80 years take about 1.2 GB per matrix in
  double precision, and the functions keep several of them. Save each
  step with
  [`saveRDS()`](https://rspatial.github.io/terra/reference/serialize.html)
  and remove what is no longer needed before the next one.
- **Threads.**
  [`quality_control()`](https://rsnotivoli.github.io/reddTemp/reference/quality_control.md)
  and
  [`gap_filling()`](https://rsnotivoli.github.io/reddTemp/reference/gap_filling.md)
  scale well with `ncpu`.
  [`grid_temp()`](https://rsnotivoli.github.io/reddTemp/reference/grid_temp.md)
  processes pixels in chunks of `chunk_size`; more threads and larger
  chunks are faster but use more memory.
- **Grids.**
  [`grid_temp()`](https://rsnotivoli.github.io/reddTemp/reference/grid_temp.md)
  writes one file per variable and year. If a run stops, it can be
  resumed with `years` without changing the result. Check that the
  output disk has room for every year (the space needed is reported
  after the first year).
- **Messages.** Set `options(reddTemp.verbose = FALSE)` to silence
  progress messages.
