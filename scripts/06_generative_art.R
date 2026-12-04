# 06_generative_art.R
# Generative art from our weather data (INFO 526, Lec 21: Generative Art).
#
# Same idea as the class GenerativeArt.R city scape (sky + moon + buildings,
# drawn with ggplot2 and theme_void), but every part comes from the data:
#   sky bands  - one band per year, 1982 at the top down to 2024 at the horizon,
#                colored orange by 100°F days or blue by freeze nights
#   buildings  - one per year, height = length of that year's hot season
#   moon       - size = average number of freeze nights per year
#   stars      - one star per freeze night in the most recent year, placed at
#                random (the generative part; change `seed` for a new layout)
# This is art made from the data, not a chart for reading values.
#
# Run from the project root:  Rscript scripts/06_generative_art.R
# (writes figures/generative_skyline.png). The dashboard source()s it.

if (!exists("events_long")) source("scripts/02_events.R")

skyline_parts <- function(cities = city_order, seed = 526) {
  yearly <- weather |>
    filter(city %in% cities) |>
    group_by(city, year) |>
    summarise(hot_days = sum(hot, na.rm = TRUE),
              freeze_nights = sum(freeze, na.rm = TRUE), .groups = "drop")
  n_yr <- n_distinct(yearly$year)

  # Sky: 1982 at the top, 2024 just above the buildings
  sky <- yearly |>
    mutate(i = year - first_year,
           ymax = 2 - i * (2 / n_yr), ymin = ymax - 2 / n_yr,
           # positive = mostly heat, negative = mostly freezes
           balance = hot_days - freeze_nights)

  # Buildings: one per year, height from the hot-season length (0 = none)
  buildings <- windows |>
    filter(city %in% cities) |>
    transmute(city, year,
              x = (year - first_year + 0.5) / n_yr * 4,
              height = coalesce(hot_season, 0) / 366 * 1.6)

  # Moon: size from the average freeze nights per year
  moon <- yearly |>
    group_by(city) |>
    summarise(freeze_avg = mean(freeze_nights), .groups = "drop") |>
    mutate(x = 2.9, y = 1.55, size = 4 + 1.6 * sqrt(freeze_avg))

  # Stars: one per freeze night in the last year, random positions
  set.seed(seed)
  stars <- yearly |>
    filter(year == last_year) |>
    reframe(city = rep(city, freeze_nights)) |>
    mutate(x = runif(n(), 0.05, 3.95), y = runif(n(), 1.05, 1.98),
           size = runif(n(), 0.3, 1.4))

  list(sky = sky, buildings = buildings, moon = moon, stars = stars, n_yr = n_yr)
}

plot_generative_skyline <- function(cities = city_order, seed = 526, base_size = 12) {
  parts <- skyline_parts(cities, seed)
  lim <- max(abs(parts$sky$balance))

  ggplot() +
    geom_rect(data = parts$sky,
              aes(xmin = 0, xmax = 4, ymin = ymin, ymax = ymax, fill = balance),
              color = NA) +
    scale_fill_gradient2(low = freeze_color, mid = "#F2EFE8", high = hot_color,
                         limits = c(-lim, lim), guide = "none") +
    geom_point(data = parts$stars, aes(x, y, size = size),
               color = "white", alpha = 0.9, shape = 8, stroke = 0.4) +
    geom_point(data = parts$moon, aes(x, y, size = size),
               shape = 21, fill = "white", color = "black", stroke = 0.5) +
    scale_size_identity() +
    geom_rect(data = parts$buildings,
              aes(xmin = x - 0.04, xmax = x + 0.04, ymin = 0, ymax = height),
              fill = "black") +
    geom_hline(yintercept = 0, color = "black", linewidth = 1) +
    facet_wrap(~city, nrow = 1) +
    coord_cartesian(expand = FALSE, xlim = c(0, 4), ylim = c(0, 2)) +
    labs(title = "Three skylines, 1982–2024",
         subtitle = paste("Generative art from the daily data. Sky bands: one per year (1982 at top),",
                          "orange for 100°F days, blue for freeze nights.\nBuildings: hot-season length",
                          "each year. Moon: average freeze nights. Stars: freeze nights in", last_year,
                          "(random positions)."),
         caption = "Art made from the data (INFO 526 Lec 21 style), not a chart for reading values.") +
    theme_void(base_size = base_size) +
    theme(plot.title = element_text(face = "bold"),
          plot.subtitle = element_text(color = "grey25", lineheight = 1.2,
                                       margin = margin(b = 8)),
          plot.caption = element_text(color = "grey40", hjust = 0),
          strip.text = element_text(face = "bold", size = base_size + 1,
                                    margin = margin(b = 4)),
          panel.spacing = unit(1, "lines"),
          plot.margin = margin(10, 10, 10, 10))
}

if (sys.nframe() == 0) {
  dir.create("figures", showWarnings = FALSE)
  ggsave("figures/generative_skyline.png", plot_generative_skyline(),
         width = 14, height = 6, dpi = 200, bg = "white")
  message("Saved figures/generative_skyline.png")
}
