# 05_map_data.R (extra, for the dashboard map only)
# One-time download of the map data for the dashboard (not part of the proposal plots):
#   1. Station latitude, longitude and elevation from NOAA's GHCN-Daily
#      station metadata file (ghcnd-stations.txt).
#   2. The Arizona state boundary from the US Census Bureau (via tigris).
# Results are saved in data/ so the dashboard runs offline afterwards.
# Run from the project root:  source("scripts/05_map_data.R")

library(dplyr)
library(readr)
library(sf)
library(tigris)

# ---- 1. Station coordinates from NOAA GHCN-Daily metadata -------------------
stations_url <- "https://www.ncei.noaa.gov/pub/data/ghcn/daily/ghcnd-stations.txt"
our_ids <- c("USW00023160", "USW00023183", "USW00003103")

# Fixed-width layout documented in NOAA's GHCN-Daily readme.txt
ghcnd_stations <- read_fwf(
  stations_url,
  col_positions = fwf_positions(
    start = c(1, 13, 22, 32, 39, 42),
    end   = c(11, 20, 30, 37, 40, 71),
    col_names = c("station_id", "latitude", "longitude",
                  "elevation_m", "state", "noaa_name")
  ),
  col_types = "cdddcc"
)

station_coords <- ghcnd_stations |>
  filter(station_id %in% our_ids) |>
  mutate(noaa_name = trimws(noaa_name),
         source = stations_url,
         retrieved = as.character(Sys.Date()))

stopifnot(nrow(station_coords) == 3)
write_csv(station_coords, "data/station_coords.csv")

# ---- 2. Arizona boundary from the US Census Bureau --------------------------
az_boundary <- states(cb = TRUE, resolution = "20m", year = 2023,
                      progress_bar = FALSE) |>
  filter(STUSPS == "AZ") |>
  st_transform(4326) |>
  select(NAME, geometry)

saveRDS(az_boundary, "data/az_boundary.rds")

# ---- 3. Arizona county outlines (background detail on the map) -------------
az_counties <- counties(state = "AZ", cb = TRUE, resolution = "20m", year = 2023,
                        progress_bar = FALSE) |>
  st_transform(4326) |>
  select(NAME, geometry)

saveRDS(az_counties, "data/az_counties.rds")

message("Saved data/station_coords.csv, data/az_boundary.rds and data/az_counties.rds")
