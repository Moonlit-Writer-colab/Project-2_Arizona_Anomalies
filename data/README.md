# Arizona Daily Temperatures, 1982 to 2024

This dataset has the daily high and low temperature for three Arizona weather stations: Phoenix, Tucson and Flagstaff. We are using it for Project 2 in INFO 526 to see how Arizona summers and winters have changed over about 40 years, and whether the change is different in the low desert than at high elevation.

The data come from NOAA's Global Historical Climatology Network - Daily (GHCN-Daily). We downloaded it from NOAA's NCEI data service on November 6, 2026, in degrees Fahrenheit, and then cleaned it with the script at the bottom of this page.

## The Data

```r
# Read in the data
arizona_weather <- readr::read_csv("data/arizona_weather.csv")
```

The file has 47,118 rows, one for each station and day, and 9 columns.

## Data Dictionary

### `arizona_weather.csv`

| variable | class | description |
|:---------|:------|:------------|
| station_id | character | NOAA station ID |
| station_name | character | Name of the weather station |
| date | date | Date of the observation |
| tmax_f | double | Highest temperature of the day, in degrees Fahrenheit |
| tmin_f | double | Lowest temperature of the day, in degrees Fahrenheit |
| year | double | Calendar year of the date |
| month | double | Month of the date (1 to 12) |
| season | character | "summer" for June to August, "winter" for December to February, "other" for the rest |
| season_year | double | Year the season is counted in. December is counted with the January and February after it, so winter 1983 is December 1982 to February 1983 |

### Stations

| station_name | station_id | rows | missing tmax_f | missing tmin_f |
|:-------------|:-----------|-----:|---------------:|---------------:|
| Flagstaff Airport | USW00003103 | 15,706 | 48 | 49 |
| Phoenix Airport | USW00023183 | 15,706 | 0 | 0 |
| Tucson International Airport | USW00023160 | 15,706 | 1 | 2 |

Every station has a row for every day from January 1, 1982 to December 31, 2024, so no days are skipped. Days with no reading are kept as `NA`.

## Things to know about the data

We also downloaded Yuma International Airport (USW00023195), but left it out. Its record stops in June 1996 and everything in 1996 is blank, so there are only about 14 usable years. That is not enough to look at change from 1982 to 2024.

The first winter (1982) only has January and February, and the last December (2024) belongs to a winter that has not happened yet in the data. Use `season_year` between 1983 and 2024 if you want complete winters.

Most of the missing readings are at Flagstaff, including 29 days in 1994.

## Cleaning Script

```r
library(tidyverse)

# Raw NOAA files are saved in data/raw/
files <- list.files("data/raw", pattern = "\\.csv$", full.names = TRUE)
raw <- map_dfr(files, read_csv, show_col_types = FALSE)

arizona_weather <- raw |>
  # Yuma stops in 1996, so it is dropped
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
      month %in% 6:8        ~ "summer",
      month %in% c(12, 1, 2) ~ "winter",
      TRUE                  ~ "other"
    ),
    season_year = if_else(month == 12, year + 1, year)
  ) |>
  arrange(station_name, date)

write_csv(arizona_weather, "data/arizona_weather.csv")
```

## Source

NOAA National Centers for Environmental Information. Global Historical Climatology Network - Daily (GHCN-Daily). https://www.ncei.noaa.gov/products/land-based-station/global-historical-climatology-network-daily
