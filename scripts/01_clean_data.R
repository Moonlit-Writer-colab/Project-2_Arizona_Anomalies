# 01_clean_data.R
# Reads the raw NOAA GHCN-Daily files in data/raw/ and writes the cleaned
# dataset to data/arizona_weather.csv.
# Run from the project root.

library(tidyverse)

# Read every raw file and stack them
files <- list.files("data/raw", pattern = "\\.csv$", full.names = TRUE)
raw <- map_dfr(files, read_csv, show_col_types = FALSE)

arizona_weather <- raw |>
  # Yuma's record stops in June 1996, so it is dropped
  filter(!str_detect(NAME, "YUMA")) |>
  transmute(
    station_id   = STATION,
    station_name = str_to_title(str_remove(NAME, ", AZ US")),
    date         = as.Date(DATE),
    tmax_f       = TMAX,
    tmin_f       = TMIN
  ) |>
  mutate(
    year  = year(date),
    month = month(date),
    season = case_when(
      month %in% 6:8         ~ "summer",
      month %in% c(12, 1, 2) ~ "winter",
      TRUE                   ~ "other"
    ),
    # December is counted with the January and February after it
    season_year = if_else(month == 12, year + 1, year)
  ) |>
  arrange(station_name, date)

write_csv(arizona_weather, "data/arizona_weather.csv")
