# 02_events.R
# Event-date table for the proposal:
#   - first and last 100°F day of each calendar year
#   - first and last freeze night of each July-to-June winter
# lined up by calendar year, plus the season and window lengths.
#
# Run from the project root:  Rscript scripts/02_events.R
# (writes data/events.csv). Other scripts and the dashboard source() it.

library(tidyverse)

# ---- Cutoffs (change here to test nearby values, e.g. 95/105°F, 30°F) -------
HOT_F    <- 100   # hot day: daily high of HOT_F or more
FREEZE_F <- 32    # freeze night: daily low of FREEZE_F or less
MIN_YEARS_FOR_LINE <- 35   # an event needs this many of the 43 years for a trend line

city_order  <- c("Flagstaff", "Tucson", "Phoenix")   # coldest to hottest
city_colors <- c(Flagstaff = "#01665E", Tucson = "#6A3D9A", Phoenix = "#8C510A")
hot_color    <- "#E66101"   # orange
freeze_color <- "#2C7BB6"   # blue
neither_color <- "#E3E3E3"  # light gray

event_order <- c("Last freeze of winter", "First 100°F day",
                 "Last 100°F day", "First freeze of next winter")

# ---- Daily data ----------------------------------------------------------------
weather <- read_csv("data/arizona_weather.csv", show_col_types = FALSE) |>
  mutate(
    city = factor(case_when(
      str_detect(station_name, "Flagstaff") ~ "Flagstaff",
      str_detect(station_name, "Tucson")    ~ "Tucson",
      str_detect(station_name, "Phoenix")   ~ "Phoenix"), levels = city_order),
    # A winter runs July 1 to June 30 and is named by the year it starts
    winter_start = if_else(month >= 7, year, year - 1),
    hot    = tmax_f >= HOT_F,     # NA when the high is missing
    freeze = tmin_f <= FREEZE_F   # NA when the low is missing
  )

first_year <- min(weather$year)
last_year  <- max(weather$year)

# ---- Common date axes (so Feb 29 never shifts the other days) -----------------
# Calendar axis: every date placed in leap year 2000 (Jan 1 to Dec 31)
cal_md <- function(d) as.Date(format(d, "2000-%m-%d"))
# Winter axis: July-December placed in 2003, January-June in leap year 2004,
# so the axis runs Jul 1 to Jun 30 without a break at New Year's Day
winter_md <- function(d) {
  as.Date(if_else(as.integer(format(d, "%m")) >= 7,
                  format(d, "2003-%m-%d"), format(d, "2004-%m-%d")))
}

# ---- Find the first or last event in a span -----------------------------------
# status:
#   "observed"                  - the date is solid
#   "missing readings nearby"   - a missing reading could hide an earlier first
#                                 (or a later last) event, so the date may be off
#   "no event"                  - the event did not happen in that span
#   "no event (readings missing)"
#   "not yet observed"          - the span runs past the end of our data
find_event <- function(date, flag, type, span_complete = TRUE) {
  hits <- which(flag %in% TRUE)
  miss <- which(is.na(flag))
  if (length(hits) == 0) {
    status <- if (!span_complete) "not yet observed"
              else if (length(miss)) "no event (readings missing)" else "no event"
    return(tibble(date = as.Date(NA), status = status))
  }
  i <- if (type == "first") min(hits) else max(hits)
  flagged <- if (type == "first") any(miss < i) else any(miss > i)
  tibble(date = date[i],
         status = if (flagged) "missing readings nearby" else "observed")
}

span_events <- function(d, group_col, flag_col, type) {
  d |>
    arrange(date) |>
    group_by(city, span = .data[[group_col]]) |>
    summarise(span_complete = n() >= 365,
              res = list(find_event(date, .data[[flag_col]], type,
                                    span_complete = first(span_complete))),
              .groups = "drop") |>
    unnest(res)
}

heat_first <- span_events(weather, "year", "hot", "first")
heat_last  <- span_events(weather, "year", "hot", "last")
frz_first  <- span_events(weather, "winter_start", "freeze", "first")
frz_last   <- span_events(weather, "winter_start", "freeze", "last")

# ---- Line events up by calendar year ------------------------------------------
# Spring edge of year Y = last freeze of the winter that started in Y - 1.
# Fall edge of year Y   = first freeze of the winter that starts in Y
#                         (it can fall in January of Y + 1).
events_long <- bind_rows(
  frz_last   |> mutate(year = span + 1, winter_start = span,
                       event = "Last freeze of winter"),
  heat_first |> mutate(year = span, winter_start = NA, event = "First 100°F day"),
  heat_last  |> mutate(year = span, winter_start = NA, event = "Last 100°F day"),
  frz_first  |> mutate(year = span, winter_start = span,
                       event = "First freeze of next winter")
) |>
  filter(year >= first_year, year <= last_year) |>
  mutate(
    event = factor(event, levels = event_order),
    kind  = if_else(str_detect(event, "100"), "heat", "freeze"),
    # Position on the axis each event is plotted against
    axis_date = if_else(kind == "heat", cal_md(date), winter_md(date)),
    has_event = !is.na(date),
    flagged   = status != "observed"
  ) |>
  select(city, year, winter_start, event, kind, date, axis_date, status,
         has_event, flagged)

# How many of the years have each event at each station
event_coverage <- events_long |>
  group_by(city, event) |>
  summarise(years_with_event = sum(has_event),
            years_flagged = sum(has_event & flagged),
            n_years = n(), .groups = "drop") |>
  mutate(draw_line = years_with_event >= MIN_YEARS_FOR_LINE)

# Wide version: one row per station and year (the event-date table)
events_wide <- events_long |>
  select(city, year, event, date, status) |>
  pivot_wider(names_from = event, values_from = c(date, status),
              names_glue = "{event}_{.value}")

# ---- Season and window lengths --------------------------------------------------
day_diff <- function(a, b) as.numeric(b - a)

windows <- events_wide |>
  transmute(
    city, year,
    hot_season    = day_diff(`First 100°F day_date`, `Last 100°F day_date`) + 1,
    spring_window = day_diff(`Last freeze of winter_date`, `First 100°F day_date`) - 1,
    fall_window   = day_diff(`Last 100°F day_date`, `First freeze of next winter_date`) - 1,
    hot_flag    = `First 100°F day_status` != "observed" | `Last 100°F day_status` != "observed",
    spring_flag = `Last freeze of winter_status` != "observed" | `First 100°F day_status` != "observed",
    fall_flag   = `Last 100°F day_status` != "observed" | `First freeze of next winter_status` != "observed"
  )

# Freeze season of each complete winter: first through last freeze night
freeze_seasons <- frz_first |>
  select(city, winter_start = span, first = date, first_status = status, span_complete) |>
  inner_join(frz_last |> select(city, winter_start = span, last = date, last_status = status),
             by = c("city", "winter_start")) |>
  filter(span_complete) |>
  mutate(freeze_season = day_diff(first, last) + 1,
         freeze_flag = first_status != "observed" | last_status != "observed")

# Long table of lengths for plotting
length_order <- c("Hot season", "Freeze season", "Spring window", "Fall window")
lengths_long <- bind_rows(
  windows |> transmute(city, year, measure = "Hot season", days = hot_season, flagged = hot_flag),
  windows |> transmute(city, year, measure = "Spring window", days = spring_window, flagged = spring_flag),
  windows |> transmute(city, year, measure = "Fall window", days = fall_window, flagged = fall_flag),
  freeze_seasons |> transmute(city, year = winter_start, measure = "Freeze season",
                              days = freeze_season, flagged = freeze_flag)
) |>
  mutate(measure = factor(measure, levels = length_order),
         flagged = coalesce(flagged, FALSE),
         # Overlapping edges mean there was no mild window that year
         days = if_else(str_detect(measure, "window") & days < 0, 0, days))

# ---- Straight-line trends (days per decade, 95% confidence interval) ----------
fit_trend <- function(d, y_col, min_n) {
  d <- d |> filter(!is.na(.data[[y_col]]))
  if (nrow(d) < min_n) return(tibble(n = nrow(d), slope = NA_real_, lo = NA_real_, hi = NA_real_))
  m  <- lm(as.numeric(d[[y_col]]) ~ d$year)
  ci <- confint(m)[2, ]
  tibble(n = nrow(d), slope = 10 * coef(m)[[2]], lo = 10 * ci[[1]], hi = 10 * ci[[2]])
}

event_trends <- function(drop_flagged = FALSE, min_n = MIN_YEARS_FOR_LINE) {
  events_long |>
    filter(has_event, !(drop_flagged & flagged)) |>
    group_by(city, event) |>
    group_modify(\(d, k) fit_trend(d, "axis_date", min_n)) |>
    ungroup()
}

# ---- Save the event-date table when run on its own --------------------------------
if (sys.nframe() == 0) {
  write_csv(events_wide, "data/events.csv")
  print(event_coverage, n = Inf)
  message("Saved data/events.csv")
}
