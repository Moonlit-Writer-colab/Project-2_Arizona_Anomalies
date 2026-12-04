# scripts

R scripts for the project, numbered in the order they should be run. Run them from the project root.

- `01_clean_data.R` reads the raw NOAA files in `data/raw/`, drops Yuma, adds the `year`, `month`, `season` and `season_year` columns, and writes `data/arizona_weather.csv`.
- `02_events.R` finds the first and last 100°F day of each year and the first and last freeze of each July-to-June winter, lines them up by year, and calculates the season and window lengths and the trends. The cutoffs (100°F and 32°F) are set at the top. Writes `data/events.csv`.
- `03_season_calendar.R` draws the main chart, the season calendar for Flagstaff, Tucson and Phoenix. Writes `figures/season_calendar.png`.
- `04_event_trends.R` draws the supporting chart, the event dates by city with trend lines in days per decade. Writes `figures/event_trends.png`.
- `05_map_data.R` downloads the station coordinates (NOAA GHCN-Daily station list) and the Arizona state and county outlines (US Census Bureau, via `tigris`) for the dashboard map. Needs internet once.
- `06_generative_art.R` draws the generative-art skylines made from the data. Writes `figures/generative_skyline.png`.
