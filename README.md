# When Do the Hot and Freeze Seasons Start and End in Tucson, Phoenix and Flagstaff?

INFO 526 Project 2, Arizona Anomalies: Tanusree Edibilli, Sanjana and Stephanie Wu

We are using daily high and low temperatures from NOAA for three Arizona weather stations (Tucson, Phoenix and Flagstaff) to see how the timing and length of the hot season (100°F days) and freeze season (32°F nights) have changed from 1982 to 2024, and whether the mild windows between them move in line across the three cities. We are also learning the `ggtext` package to label our main chart directly.

## What is in this repo

| folder or file | what it has |
|:---------------|:------------|
| `proposal.qmd` | Our project proposal |
| `data/` | The cleaned data, a README with the data dictionary, and the original NOAA download in `data/raw/` |
| `scripts/` | R code, numbered in the order to run it (see `scripts/README.md`) |
| `figures/` | Charts made by the scripts |
| `dashboard/` | Shiny dashboard (`app.R`) built from the same scripts |
| `presentation/` | Slides for our December presentation |
| `writeup/` | Our final write-up |

Each folder has its own README that says what goes in it.

## How to reproduce

1. Clone the repo and open `Project-2_Arizona_Anomalies.Rproj` in RStudio.
2. Run `scripts/01_clean_data.R` to rebuild `data/arizona_weather.csv` from the raw files.
3. Run `scripts/02_events.R`, `03_season_calendar.R`, `04_event_trends.R` and `06_generative_art.R` to make the event table and the figures.
4. Run `scripts/05_map_data.R` once (needs internet) if `data/station_coords.csv`, `data/az_boundary.rds` or `data/az_counties.rds` are missing.
5. Open the dashboard with `shiny::runApp("dashboard")`.
6. Render `proposal.qmd`, and later the files in `presentation/` and `writeup/`.

Packages: `tidyverse`, `ggtext`, `ggrepel`, `sf`, `tigris`, `shiny`, `bslib`, `DT` and `wordcloud`.

#### Disclosure:
Derived from the original course by Mine Çetinkaya-Rundel @ Duke University
