# 03_season_calendar.R
# Main chart: a season calendar, repeated for Flagstaff, Tucson and Phoenix.
#   x = day of the year (Jan-Dec), y = year (1982 at top), one tile per day.
#   orange = hot day, blue = freeze night, light gray = neither, blank = missing.
#   Thin black lines follow the trend of each event date that occurs in at
#   least 35 of the 43 years. Key and window labels use ggtext.
#
# Run from the project root:  Rscript scripts/03_season_calendar.R
# (writes figures/season_calendar.png). The dashboard source()s it.

if (!exists("events_long")) source("scripts/02_events.R")
library(ggtext)

# Trend line of one event, converted back to calendar rows and columns.
# For freeze events the trend is fitted on the July-June axis, so a fall
# freeze that drifts past Dec 31 moves to January of the next row.
calendar_trend_path <- function(ev, cities, drop_flagged = FALSE) {
  ok <- event_coverage |> filter(draw_line, city %in% cities)
  ev |>
    semi_join(ok, by = c("city", "event")) |>
    filter(has_event, !(drop_flagged & flagged)) |>
    group_by(city, event, kind) |>
    group_modify(\(d, k) {
      m <- lm(as.numeric(axis_date) ~ year, data = d)
      yrs <- first_year:last_year
      tibble(year = yrs, fit = as.Date(round(predict(m, tibble(year = yrs)))))
    }) |>
    ungroup() |>
    mutate(
      month = as.integer(format(fit, "%m")),
      # Calendar row the fitted date falls in
      row = case_when(kind == "heat" ~ year,
                      event == "Last freeze of winter" ~ year - (month >= 7),
                      TRUE ~ year + (month <= 6)),
      x = cal_md(fit),
      piece = paste(city, event, month <= 6)   # break the line at New Year
    ) |>
    filter(row >= first_year, row <= last_year)
}

plot_season_calendar <- function(cities = city_order,
                                 show_event_dates = FALSE,
                                 drop_flagged = FALSE,
                                 base_size = 12,
                                 month_breaks = "1 month") {
  days <- weather |>
    filter(city %in% cities) |>
    mutate(
      day_type = case_when(hot %in% TRUE ~ "hot",
                           freeze %in% TRUE ~ "freeze",
                           is.na(tmax_f) | is.na(tmin_f) ~ NA_character_,  # missing -> blank
                           TRUE ~ "neither"),
      x = cal_md(date)
    ) |>
    filter(!is.na(day_type))

  lines <- calendar_trend_path(events_long, cities, drop_flagged)

  # Direct labels for each trend line, above the 1982 row
  line_labels <- lines |>
    filter(row == first_year | (event == "First freeze of next winter" & row == first_year + 1)) |>
    group_by(city, event) |> slice_min(row, n = 1) |> ungroup() |>
    mutate(label = recode(as.character(event),
             "Last freeze of winter" = "last<br>freeze",
             "First 100°F day" = "first<br>100°F",
             "Last 100°F day" = "last<br>100°F",
             "First freeze of next winter" = "first<br>freeze"))

  # Label the spring and fall windows where both edges exist (ggtext)
  mid_row <- round((first_year + last_year) / 2)
  edge_x <- lines |> filter(row == mid_row) |>
    select(city, event, x) |>
    pivot_wider(names_from = event, values_from = x)
  window_labels <- bind_rows(
    if (all(c("Last freeze of winter", "First 100°F day") %in% names(edge_x)))
      edge_x |> filter(!is.na(`Last freeze of winter`), !is.na(`First 100°F day`)) |>
        transmute(city, x = `Last freeze of winter` +
                    (`First 100°F day` - `Last freeze of winter`) / 2,
                  label = "**spring<br>window**"),
    if (all(c("Last 100°F day", "First freeze of next winter") %in% names(edge_x)))
      edge_x |> filter(!is.na(`Last 100°F day`), !is.na(`First freeze of next winter`),
                       `First freeze of next winter` > `Last 100°F day`) |>
        transmute(city, x = `Last 100°F day` +
                    (`First freeze of next winter` - `Last 100°F day`) / 2,
                  label = "**fall<br>window**")
  ) |>
    mutate(year = mid_row)

  subtitle <- paste0(
    "Each row is a year and each tile a day.<br>",
    "<span style='color:", hot_color, "'>**Hot day**</span> = high of ", HOT_F, "°F or more; ",
    "<span style='color:", freeze_color, "'>**freeze night**</span> = low of ", FREEZE_F, "°F or less; ",
    "gray = neither; blank = missing reading.<br>",
    "Black lines follow the trend of each event date seen in at least ",
    MIN_YEARS_FOR_LINE, " of the ", last_year - first_year + 1, " years.")

  p <- ggplot(days, aes(x, year)) +
    geom_tile(aes(fill = day_type), width = 1, height = 0.92) +
    scale_fill_manual(values = c(hot = hot_color, freeze = freeze_color,
                                 neither = neither_color), guide = "none") +
    geom_path(data = lines, aes(x, row, group = piece),
              color = "black", linewidth = 0.6) +
    geom_richtext(data = line_labels, aes(x, first_year - 2.3, label = label),
                  size = base_size / 4.2, lineheight = 0.9, fill = NA,
                  label.color = NA, label.padding = unit(0, "pt")) +
    # Window labels only where a city has both edges (Tucson). Flagstaff has no
    # 100°F days and Phoenix too few freezes, so they get no window labels.
    (if (nrow(window_labels) > 0 && "x" %in% names(window_labels))
      geom_richtext(data = window_labels, aes(x, year, label = label),
                    size = base_size / 3.8, color = "grey20", lineheight = 0.95,
                    fill = scales::alpha("white", 0.8), label.color = NA)) +
    facet_wrap(~city, nrow = 1) +
    scale_x_date(date_breaks = month_breaks, date_labels = "%b",
                 expand = c(0, 0)) +
    scale_y_reverse(breaks = seq(first_year, last_year, 6),
                    expand = expansion(add = c(0.6, 4))) +
    coord_cartesian(clip = "off") +
    labs(title = paste0("When do the hot and freeze seasons start and end? ",
                        first_year, "–", last_year),
         subtitle = subtitle, x = NULL, y = NULL,
         caption = "Source: NOAA GHCN-Daily, airport stations. Panels run coldest to hottest. Freeze dates use July–June winters.") +
    theme_minimal(base_size = base_size) +
    theme(plot.title = element_text(face = "bold"),
          plot.title.position = "plot",
          plot.subtitle = element_markdown(lineheight = 1.3, color = "grey20"),
          plot.caption = element_text(color = "grey40", hjust = 0),
          plot.caption.position = "plot",
          strip.text = element_text(face = "bold", size = base_size + 1),
          panel.grid = element_blank(),
          axis.text.x = element_text(size = base_size - 3),
          panel.spacing = unit(1.2, "lines"))

  if (show_event_dates) {
    pts <- events_long |>
      filter(city %in% cities, has_event) |>
      mutate(x = cal_md(date), row = as.integer(format(date, "%Y")))
    p <- p + geom_point(data = pts, aes(x, row, shape = flagged),
                        size = 1, color = "black", stroke = 0.5) +
      scale_shape_manual(values = c(`FALSE` = 16, `TRUE` = 1), guide = "none")
  }
  p
}

if (sys.nframe() == 0) {
  dir.create("figures", showWarnings = FALSE)
  ggsave("figures/season_calendar.png", plot_season_calendar(),
         width = 15, height = 9, dpi = 200, bg = "white")
  message("Saved figures/season_calendar.png")
}
