# 04_event_trends.R
# Supporting plot: event dates by city.
#   Four panels, one per event. x = year, y = date, one dot per year, one color
#   per city, and a trend line labeled with its slope in days per decade
#   (95% confidence interval). Heat events show Tucson and Phoenix; freeze
#   events show Tucson and Flagstaff and use a July-to-June date axis.
#   Hollow dots = missing readings near the event; x marks = no event that year.
#
# Run from the project root:  Rscript scripts/04_event_trends.R
# (writes figures/event_trends.png). The dashboard source()s it.

if (!exists("events_long")) source("scripts/02_events.R")
library(ggtext)

# Which cities appear in which panel (from the proposal)
default_panel_cities <- list(
  "Last freeze of winter"       = c("Tucson", "Flagstaff"),
  "First 100°F day"             = c("Tucson", "Phoenix"),
  "Last 100°F day"              = c("Tucson", "Phoenix"),
  "First freeze of next winter" = c("Tucson", "Flagstaff")
)

panel_data <- function(panel_cities = default_panel_cities) {
  keep <- enframe(panel_cities, "event", "city") |> unnest(city)
  events_long |>
    semi_join(keep, by = c("event", "city"))
}

fmt_slope <- function(x) sprintf("%+.1f", x)

plot_event_trends <- function(panel_cities = default_panel_cities,
                              drop_flagged = FALSE, show_trend = TRUE,
                              base_size = 12) {
  d <- panel_data(panel_cities)
  pts <- d |> filter(has_event, !(drop_flagged & flagged))

  # Years with no event: x marks along the bottom of the panel
  bottom <- pts |> group_by(event) |>
    summarise(y_lo = min(axis_date), y_hi = max(axis_date), .groups = "drop")
  no_event <- d |> filter(!has_event) |>
    left_join(bottom, by = "event") |>
    mutate(axis_date = y_lo - 6)

  # Trend labels, colored by city, stacked in the top-left of each panel
  trends <- event_trends(drop_flagged) |>
    semi_join(d |> distinct(city, event), by = c("city", "event")) |>
    filter(!is.na(slope)) |>
    left_join(bottom, by = "event") |>
    group_by(event) |>
    summarise(
      label = paste0("<span style='color:", city_colors[as.character(city)], "'>**",
                     city, "**: ", fmt_slope(slope), " days/decade (95% CI ",
                     fmt_slope(lo), " to ", fmt_slope(hi), ")</span>",
                     collapse = "<br>"),
      y = first(y_hi) + 0.32 * (first(y_hi) - first(y_lo)),
      .groups = "drop")

  p <- ggplot(pts, aes(year, axis_date, color = city))

  if (show_trend) {
    p <- p + geom_smooth(aes(fill = city), method = "lm", formula = y ~ x,
                         se = TRUE, alpha = 0.15, linewidth = 0.9)
    if (nrow(trends)) {
      p <- p + geom_richtext(data = trends, aes(x = first_year, y = y, label = label),
                             inherit.aes = FALSE, hjust = 0, vjust = 1,
                             size = base_size / 4.3, fill = scales::alpha("white", 0.85),
                             label.color = NA, lineheight = 1.25)
    }
  }

  p <- p +
    geom_point(aes(shape = flagged), size = 1.9, stroke = 0.8) +
    geom_point(data = no_event, aes(year, axis_date, color = city),
               shape = 4, size = 2.2, stroke = 0.9) +
    facet_wrap(~event, ncol = 2, scales = "free_y") +
    scale_shape_manual(values = c(`FALSE` = 16, `TRUE` = 1), guide = "none") +
    scale_color_manual(values = city_colors, name = NULL) +
    scale_fill_manual(values = city_colors, guide = "none") +
    scale_y_date(date_labels = "%b %d", expand = expansion(mult = c(0.08, 0.05))) +
    scale_x_continuous(breaks = seq(first_year, last_year, 6)) +
    labs(
      title = "How much have the key dates moved?",
      subtitle = paste0(
        "Each dot is one year. Lines are straight-line trends with 95% confidence bands.<br>",
        "A band that could be flat means the change is not clear.<br>",
        "Hollow dot = missing reading near the event, so the date may be off; ",
        "**×** = no event that year (or not yet observed)."),
      x = "Year", y = "Date of event",
      caption = paste0("Freeze panels use July–June winters: 'last freeze' is the spring edge of each year, ",
                       "'first freeze' can fall in January of the next year.\n",
                       "Cutoffs: high ≥ ", HOT_F, "°F, low ≤ ", FREEZE_F,
                       "°F. Source: NOAA GHCN-Daily, airport stations.")) +
    theme_minimal(base_size = base_size) +
    theme(plot.title = element_text(face = "bold"),
          plot.title.position = "plot",
          plot.subtitle = element_markdown(lineheight = 1.3, color = "grey20"),
          plot.caption = element_text(color = "grey40", hjust = 0),
          plot.caption.position = "plot",
          strip.text = element_text(face = "bold", size = base_size + 1, hjust = 0),
          panel.grid.minor = element_blank(),
          legend.position = "top")
  p
}

# Table of the slopes, with and without the flagged years (the proposal's check)
trend_table <- function(panel_cities = default_panel_cities) {
  keep <- panel_data(panel_cities) |> distinct(city, event)
  all_years <- event_trends(FALSE) |> semi_join(keep, by = c("city", "event"))
  no_flag   <- event_trends(TRUE)  |> semi_join(keep, by = c("city", "event")) |>
    select(city, event, n_unflagged = n, slope_unflagged = slope)
  all_years |>
    left_join(no_flag, by = c("city", "event")) |>
    arrange(event, city)
}

if (sys.nframe() == 0) {
  dir.create("figures", showWarnings = FALSE)
  ggsave("figures/event_trends.png", plot_event_trends(),
         width = 13, height = 9, dpi = 200, bg = "white")
  print(trend_table())
  message("Saved figures/event_trends.png")
}
