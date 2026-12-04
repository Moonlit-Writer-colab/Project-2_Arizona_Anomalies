# =============================================================================
# Arizona Anomalies - Shiny dashboard (INFO 526, Project 2, extra component)
#
# Built AFTER the proposal's plots. It reuses the project scripts, so the
# dashboard shows exactly the same calculations and charts:
#   scripts/02_events.R          event dates, windows, trends
#   scripts/03_season_calendar.R main chart
#   scripts/04_event_trends.R    supporting plot
#   scripts/05_map_data.R        station coordinates + Arizona outline (map only)
#   scripts/06_generative_art.R  generative-art skylines (Lec 21 style)
#
# Run from the project root in R:   shiny::runApp("dashboard")
# =============================================================================

library(shiny)
library(bslib)
library(tidyverse)
library(ggtext)
library(ggrepel)
library(sf)
library(DT)
library(wordcloud)

# ---- Load the project scripts from the project root ---------------------------
root <- if (file.exists("data/arizona_weather.csv")) "." else ".."
owd <- setwd(root)
source("scripts/02_events.R")
source("scripts/03_season_calendar.R")
source("scripts/04_event_trends.R")
source("scripts/06_generative_art.R")
stations <- if (file.exists("data/station_coords.csv")) {
  read_csv("data/station_coords.csv", show_col_types = FALSE) |>
    inner_join(distinct(weather, station_id, city), by = "station_id")
} else NULL
az_boundary <- if (file.exists("data/az_boundary.rds")) readRDS("data/az_boundary.rds") else NULL
az_counties <- if (file.exists("data/az_counties.rds")) readRDS("data/az_counties.rds") else NULL
county_labels <- if (!is.null(az_counties)) {
  suppressWarnings(st_point_on_surface(az_counties)) |>
    mutate(lon = st_coordinates(geometry)[, 1], lat = st_coordinates(geometry)[, 2]) |>
    st_drop_geometry()
} else NULL
proposal_txt <- if (file.exists("proposal.qmd")) {
  paste(readLines("proposal.qmd", warn = FALSE, encoding = "UTF-8"), collapse = " ")
} else NULL
setwd(owd)

n_years <- last_year - first_year + 1

# ---- Station map measures -------------------------------------------------------
map_measures <- c(
  "Average daily high (°F)"                      = "avg_high",
  "Average daily low (°F)"                       = "avg_low",
  "100°F days per year (average)"                = "hot_days",
  "Freeze nights per winter (average)"           = "freeze_nights",
  "Trend: first 100°F day (days/decade)"         = "trend_First 100°F day",
  "Trend: last 100°F day (days/decade)"          = "trend_Last 100°F day",
  "Trend: last freeze of winter (days/decade)"   = "trend_Last freeze of winter",
  "Trend: first freeze of next winter (days/decade)" = "trend_First freeze of next winter"
)

station_measure <- function(measure) {
  all_cities <- tibble(city = factor(city_order, levels = city_order))
  out <- if (startsWith(measure, "trend_")) {
    ev <- sub("trend_", "", measure)
    event_trends() |> filter(event == ev, !is.na(slope)) |>
      transmute(city, value = slope, note = paste0(n, " years"))
  } else if (measure %in% c("avg_high", "avg_low")) {
    col <- if (measure == "avg_high") "tmax_f" else "tmin_f"
    weather |> group_by(city) |>
      summarise(value = mean(.data[[col]], na.rm = TRUE),
                note = paste0(sum(!is.na(.data[[col]])), " days"), .groups = "drop")
  } else if (measure == "hot_days") {
    weather |> group_by(city, year) |>
      summarise(n = sum(hot, na.rm = TRUE), .groups = "drop") |>
      group_by(city) |> summarise(value = mean(n), note = paste0(n(), " years"), .groups = "drop")
  } else {
    # complete July-June winters only (July 1982 to June 2024)
    weather |> filter(winter_start >= first_year, winter_start < last_year) |>
      group_by(city, winter_start) |>
      summarise(n = sum(freeze, na.rm = TRUE), .groups = "drop") |>
      group_by(city) |> summarise(value = mean(n), note = paste0(n(), " winters"), .groups = "drop")
  }
  left_join(all_cities, out, by = "city")
}

# ---- Map styling: each kind of measure gets its own colors and symbol -------------
# Fixed color ranges per measure, so switching measures really changes the
# colors (they are not just re-stretched across the three stations).
hot_pal   <- c("#FFF3B0", "#FFD166", "#F8961E", "#E63946", "#9D0208")   # pale sun -> deep red
cold_pal  <- c("#E0F7FF", "#90E0EF", "#48CAE4", "#0077B6", "#03045E")   # frost -> deep blue
trend_pal <- c("#2166AC", "#92C5DE", "#F7F7F7", "#F4A582", "#B2182B")   # earlier -> later

map_style <- function(measure, values) {
  switch(measure,
    avg_high      = list(kind = "hot",  pal = hot_pal,  lim = c(55, 90),  unit = "°F",
                         reverse = FALSE),
    hot_days      = list(kind = "hot",  pal = hot_pal,  lim = c(0, 150),  unit = " days",
                         reverse = FALSE),
    avg_low       = list(kind = "cold", pal = rev(cold_pal), lim = c(25, 65), unit = "°F",
                         reverse = TRUE),   # lower lows = colder = darker blue
    freeze_nights = list(kind = "cold", pal = cold_pal, lim = c(0, 220),  unit = " nights",
                         reverse = FALSE),
    {
      lim <- max(abs(values), 3, na.rm = TRUE)
      list(kind = if (str_detect(measure, "100")) "hot" else "cold", pal = trend_pal,
           lim = c(-lim, lim), unit = " days/decade", reverse = FALSE, trend = TRUE)
    })
}

# Sun: a filled disc with 12 rays. Snowflake: three crossed bars with branches.
# x is stretched by 1/cos(latitude) so the shapes look round on the map.
glyph_shapes <- function(d, kind) {
  disc <- list(); rays <- list()
  for (i in seq_len(nrow(d))) {
    x <- d$longitude[i]; y <- d$latitude[i]; r <- d$r[i]; col <- d$col[i]
    k <- 1 / cos(y * pi / 180)
    if (kind == "hot") {
      a <- seq(0, 2 * pi, length.out = 60)
      disc[[i]] <- tibble(id = i, x = x + 0.55 * r * cos(a) * k, y = y + 0.55 * r * sin(a), col = col)
      a <- seq(0, 2 * pi, length.out = 13)[-13]
      rays[[i]] <- tibble(x = x + 0.72 * r * cos(a) * k, y = y + 0.72 * r * sin(a),
                          xend = x + 1.15 * r * cos(a) * k, yend = y + 1.15 * r * sin(a),
                          col = col, lw = 1.6)
    } else {
      a <- seq(0, 2 * pi, length.out = 7)[-7] + pi / 2
      arms <- tibble(x = x, y = y, xend = x + r * cos(a) * k, yend = y + r * sin(a),
                     col = col, lw = 2)
      b <- map_dfr(seq_along(a), \(j) {
        bx <- x + 0.6 * r * cos(a[j]) * k; by <- y + 0.6 * r * sin(a[j])
        map_dfr(c(-1, 1), \(s) tibble(x = bx, y = by,
          xend = bx + 0.32 * r * cos(a[j] + s * pi / 4) * k,
          yend = by + 0.32 * r * sin(a[j] + s * pi / 4), col = col, lw = 1.4))
      })
      rays[[i]] <- bind_rows(arms, b)
      cc <- seq(0, 2 * pi, length.out = 30)
      disc[[i]] <- tibble(id = i, x = x + 0.16 * r * cos(cc) * k, y = y + 0.16 * r * sin(cc), col = col)
    }
  }
  list(disc = bind_rows(disc), rays = bind_rows(rays))
}

# ---- Word cloud terms (counted in proposal.qmd; not weather data) -----------------
wc_terms <- c("hot season", "freeze season", "freeze", "spring", "fall",
              "window", "garden", "100°F", "Tucson", "Phoenix", "Flagstaff",
              "calendar", "heat", "first freeze", "last freeze", "planting",
              "winter", "trend", "event", "missing", "cutoff", "NOAA")
wc_counts <- if (!is.null(proposal_txt)) {
  tibble(term = wc_terms,
         n = map_int(wc_terms, \(t) str_count(proposal_txt, fixed(t, ignore_case = TRUE)))) |>
    filter(n > 0)
} else NULL

# ---- Small helpers --------------------------------------------------------------------
note_box <- function(...) div(class = "alert alert-light border small mt-2", ...)

theme_dash <- function(base = 13) {
  theme_minimal(base_size = base) +
    theme(plot.title = element_text(face = "bold"), plot.title.position = "plot",
          plot.caption = element_text(color = "grey40", hjust = 0),
          plot.caption.position = "plot", panel.grid.minor = element_blank(),
          strip.text = element_text(face = "bold", size = base, hjust = 0),
          legend.position = "top")
}

# =============================================================================
# UI
# =============================================================================
ui <- page_navbar(
  title = "When do the hot and freeze seasons start and end?",
  theme = bs_theme(version = 5, bootswatch = "flatly"),
  fillable = FALSE,

  nav_panel("Overview",
    layout_columns(col_widths = c(7, 5),
      card(
        card_header("Our question"),
        p(strong("Since 1982, how have the start, end and length of the hot season (days with
          a high of 100°F or more) and the freeze season (nights with a low of 32°F or less)
          changed in Tucson, Phoenix and Flagstaff, and do the mild windows between them, in
          spring (last freeze of the winter to first 100°F day) and in fall (last 100°F day
          to first freeze of the next winter), grow, shrink or shift in line across the
          three cities?")),
        p("Gardeners plan around dates, not yearly averages: the last freeze in spring, the
          start of extreme heat, the end of the heat, and the first freeze in fall. This
          dashboard shows those dates for every year since 1982 at three NOAA airport
          weather stations. Tucson is our lead example because it has both a hot season and
          a freeze season."),
        h5("Tabs"),
        tags$ol(
          tags$li(strong("Season calendar"), " (main chart): every day since 1982, colored by heat or freeze."),
          tags$li(strong("Event dates"), " (supporting plot): how far each key date has moved, in days per decade."),
          tags$li(strong("Window lengths:"), " the spring and fall windows and the season lengths, year by year."),
          tags$li(strong("Station map:"), " where the stations are and how they compare."),
          tags$li(strong("Generative art:"), " the same data turned into three skylines (art, not evidence)."),
          tags$li(strong("About:"), " sources and a word cloud of the project's vocabulary.")
        ),
        h5("Course connections (INFO 526)"),
        tags$ul(class = "small",
          tags$li(strong("Shiny (Lec 18–19):"), " every tab follows the class pattern: an input you
                  control (checkboxes, a dropdown, a slider), server code that reacts to it, and the
                  plot or table it updates."),
          tags$li(strong("Dashboards (Lec 20):"), " the charts, tables and notes are laid out as one
                  dashboard with a sidebar of controls on each tab."),
          tags$li(strong("Generative art (Lec 21):"), " the skyline tab redraws the class city-scape
                  example from our weather data, with random star positions you can reshuffle."),
          tags$li(strong("ggtext (our new skill):"), " colored key words and window labels on the main chart.")
        )
      ),
      card(
        card_header("Definitions"),
        tags$ul(
          tags$li(strong("Hot day:"), " high of 100°F or more."),
          tags$li(strong("Freeze night:"), " low of 32°F or less."),
          tags$li(strong("Winter:"), " July 1 to June 30, so a freeze season that crosses New
                  Year's Day stays in one piece."),
          tags$li(strong("Hot season:"), " first to last 100°F day of a calendar year."),
          tags$li(strong("Freeze season:"), " first to last freeze night of a winter."),
          tags$li(strong("Spring window:"), " days between the last freeze of the winter and the first 100°F day."),
          tags$li(strong("Fall window:"), " days between the last 100°F day and the first freeze of the next winter.")
        ),
        p(class = "small text-muted", "Cutoffs follow the National Weather Service: its glossary
          defines a freeze as 32°F or below, and NWS Tucson tracks 100°F days.")
      )
    ),
    card(
      card_header("Limits of the data — please read"),
      tags$ul(
        tags$li("Three airport stations do not represent all of Arizona, and an airport is not every backyard."),
        tags$li("Phoenix has freeze nights in only a few years and Flagstaff never reaches 100°F,
                 so each has only one edge. A missing edge is a result, not a gap."),
        tags$li(textOutput("coverage_note", inline = TRUE)),
        tags$li("The cutoffs are conventions. Results can change with nearby cutoffs."),
        tags$li("The trends describe what happened. They do not explain why (urban heat, station
                 moves and regional climate cannot be separated with this data) and they are not forecasts."),
        tags$li("Our data ends December 31, 2024, so the first freeze of the 2024–25 winter may not be observed yet.")
      )
    )
  ),

  nav_panel("Season calendar",
    layout_sidebar(
      sidebar = sidebar(width = 290,
        checkboxGroupInput("cal_cities", "Cities (coldest to hottest)",
                           choices = city_order, selected = city_order),
        checkboxInput("cal_points", "Also show each year's event dates as dots", FALSE),
        checkboxInput("cal_drop", "Leave out years with missing readings near an event", FALSE),
        helpText("Rows are years (1982 at the top). Each tile is one day. February 29 has its
                  own column, empty in non-leap years.")
      ),
      card(
        card_header("Main chart: season calendar"),
        plotOutput("calendar_plot", height = "720px"),
        note_box(strong("How to read it: "), "orange = hot day, blue = freeze night, gray = neither,
          blank = missing reading. Black lines are the trend of each event date (drawn only when
          the event happens in at least 35 of the 43 years). The gray gaps between the colored
          bands are the mild windows: compare the rows near the top (1980s) with the rows near the
          bottom (2020s), and compare the panels row by row to see whether the cities move together.")
      )
    )
  ),

  nav_panel("Event dates",
    layout_sidebar(
      sidebar = sidebar(width = 290,
        checkboxInput("ev_trend", "Show trend lines with 95% bands", TRUE),
        checkboxInput("ev_drop", "Leave out years with missing readings near an event", FALSE),
        helpText("Heat panels show Tucson and Phoenix. Freeze panels show Tucson and Flagstaff,
                  because Phoenix has too few freezes and Flagstaff never reaches 100°F.")
      ),
      card(
        card_header("Supporting plot: how much have the key dates moved?"),
        plotOutput("event_plot", height = "700px"),
        note_box(strong("How to read it: "), "each dot is one year. A line going up means the
          event now comes later; going down means earlier. The label gives the change in days per
          decade and its 95% range. If that range includes 0 (for example −1.7 to +3.8), the data
          cannot rule out no change, so we do not claim one.")
      ),
      card(
        card_header("Trend numbers, with and without years that have missing readings"),
        DTOutput("trend_tbl"),
        note_box("The proposal asks whether leaving out years with missing readings changes the
                  trends. Compare the two slope columns.")
      )
    )
  ),

  nav_panel("Window lengths",
    layout_sidebar(
      sidebar = sidebar(width = 290,
        checkboxGroupInput("len_cities", "Cities", choices = city_order, selected = city_order),
        checkboxInput("len_trend", "Show trend lines with 95% bands (15+ usable years)", TRUE)
      ),
      card(
        card_header("How long are the seasons and the mild windows?"),
        plotOutput("length_plot", height = "640px"),
        note_box("Same event dates as the other tabs, shown as lengths in days. A window of 0 means
          the edges touched or overlapped. Freeze seasons are plotted at the year the winter starts.
          Hollow dots: a missing reading near one of the edges."),
        DTOutput("length_tbl")
      )
    )
  ),

  nav_panel("Station map",
    layout_sidebar(
      sidebar = sidebar(width = 290,
        selectInput("map_measure", "Weather measure", choices = map_measures),
        helpText("All values use 1982–2024. Trend measures are straight-line changes in the event
                  date, in days per decade; negative = earlier.")
      ),
      layout_columns(col_widths = c(8, 4),
        card(
          card_header("Where the three stations are"),
          plotOutput("map_plot", height = "600px")
        ),
        card(
          card_header("Compare the stations"),
          plotOutput("map_bars", height = "600px")
        )
      ),
      uiOutput("map_ranking"),
      note_box(strong("Symbols: "), "a sun for heat measures (pale yellow → deep red as it gets
        hotter) and a snowflake for cold measures (light → deep blue as it gets colder). Bigger and
        darker means more. For the trend measures, red means the date is moving later and blue
        earlier. Highest and lowest are calculated from the data each time. Coordinates and
        elevations are from NOAA's GHCN-Daily station list; county lines from the US Census Bureau.
        These three airport stations do not represent all of Arizona.")
    )
  ),

  nav_panel("Generative art",
    layout_sidebar(
      sidebar = sidebar(width = 290,
        checkboxGroupInput("art_cities", "Cities", choices = city_order, selected = city_order),
        sliderInput("art_seed", "Star layout (random seed)", min = 1, max = 1000,
                    value = 526, step = 1),
        actionButton("art_shuffle", "Shuffle the stars"),
        helpText("Only the star positions are random. Everything else is set by the data.")
      ),
      card(
        card_header("Three skylines, 1982–2024 (generative art from our data)"),
        plotOutput("art_plot", height = "520px"),
        note_box(strong("What each part means: "), "each horizontal sky band is one year (1982 at the
          top, 2024 at the horizon), orange when that year had more 100°F days than freeze nights and
          blue when freezes won. Each building is one year, as tall as that year's hot season
          (Flagstaff has none because it never reaches 100°F). The moon's size follows the average
          number of freeze nights per year, and there is one star for each freeze night in 2024.",
          br(), em("This is art made from the data, in the style of the class generative-art example
          (Lec 21). Use the other tabs to read actual values."))
      )
    )
  ),

  nav_panel("About",
    layout_columns(col_widths = c(6, 6),
      card(
        card_header("Project vocabulary (word cloud — not data)"),
        plotOutput("wordcloud_plot", height = "360px"),
        note_box("Word size shows how often each term appears in proposal.qmd. It contains no
          weather measurements and is not evidence for any result.")
      ),
      card(
        card_header("Sources"),
        tags$ul(
          tags$li("NOAA NCEI, Global Historical Climatology Network - Daily (GHCN-Daily): daily
                   highs and lows, and station coordinates."),
          tags$li("Menne et al. (2012), J. Atmos. Oceanic Technol. 29, 897–910."),
          tags$li("National Weather Service glossary (freeze) and NWS Tucson 100°F statistics."),
          tags$li("University of Arizona Cooperative Extension, March Monthly Gardening Guide for Pima County."),
          tags$li("Wilke and Wiernik, ggtext (direct labels)."),
          tags$li("US Census Bureau Arizona boundary, via tigris (map tab).")
        ),
        p(class = "small text-muted", "INFO 526 Project 2 — Arizona Anomalies.")
      )
    )
  )
)

# =============================================================================
# Server
# =============================================================================
server <- function(input, output, session) {

  output$coverage_note <- renderText({
    m <- weather |> group_by(city) |>
      summarise(hi = sum(is.na(tmax_f)), lo = sum(is.na(tmin_f)), .groups = "drop")
    paste0("Missing readings: ", paste0(m$city, " ", m$hi, " highs / ", m$lo, " lows",
                                        collapse = "; "),
           ". Dates near a missing reading are marked.")
  })

  # ---- Season calendar (scripts/03_season_calendar.R) ----
  output$calendar_plot <- renderPlot({
    validate(need(length(input$cal_cities) > 0, "Pick at least one city."))
    cities <- city_order[city_order %in% input$cal_cities]
    plot_season_calendar(cities, show_event_dates = input$cal_points,
                         drop_flagged = input$cal_drop, base_size = 13,
                         month_breaks = if (length(cities) > 1) "2 months" else "1 month")
  }, res = 96)

  # ---- Event dates (scripts/04_event_trends.R) ----
  output$event_plot <- renderPlot({
    plot_event_trends(drop_flagged = input$ev_drop, show_trend = input$ev_trend,
                      base_size = 13)
  }, res = 96)

  output$trend_tbl <- renderDT({
    f <- \(x) ifelse(is.na(x), "", sprintf("%+.1f", x))
    trend_table() |>
      transmute(Event = event, City = city, `Years used` = n,
                `Days per decade` = f(slope), `95% range` = paste(f(lo), "to", f(hi)),
                `Clear change?` = if_else(lo > 0 | hi < 0, "yes (range excludes 0)", "no"),
                `Days per decade without flagged years` = f(slope_unflagged),
                `Years used (no flagged)` = n_unflagged) |>
      datatable(rownames = FALSE, options = list(dom = "t", ordering = FALSE))
  })

  # ---- Window lengths (scripts/02_events.R: lengths_long) ----
  len_data <- reactive({
    validate(need(length(input$len_cities) > 0, "Pick at least one city."))
    lengths_long |> filter(city %in% input$len_cities, !is.na(days))
  })

  output$length_plot <- renderPlot({
    d <- len_data()
    p <- ggplot(d, aes(year, days, color = city)) +
      geom_point(aes(shape = flagged), size = 1.9, stroke = 0.8)
    if (isTRUE(input$len_trend)) {
      enough <- d |> group_by(city, measure) |> filter(n() >= 15) |> ungroup()
      p <- p + geom_smooth(data = enough, aes(fill = city), method = "lm", formula = y ~ x,
                           alpha = 0.15, linewidth = 0.9)
    }
    missing_panels <- expand_grid(city = factor(input$len_cities, levels = city_order),
                                  measure = factor(length_order, levels = length_order)) |>
      anti_join(d |> distinct(city, measure), by = c("city", "measure"))
    p + facet_wrap(~measure, ncol = 2, scales = "free_y", drop = FALSE) +
      scale_shape_manual(values = c(`FALSE` = 16, `TRUE` = 1), guide = "none") +
      scale_color_manual(values = city_colors, name = NULL) +
      scale_fill_manual(values = city_colors, guide = "none") +
      scale_x_continuous(breaks = seq(first_year, last_year, 6)) +
      labs(x = "Year", y = "Length (days)",
           subtitle = if (nrow(missing_panels)) str_wrap(paste0("Cannot be measured: ",
             paste0(missing_panels$city, " ", tolower(missing_panels$measure), collapse = "; "),
             " (one of its edges never happens there)."), 110)) +
      theme_dash()
  }, res = 96)

  output$length_tbl <- renderDT({
    len_data() |>
      group_by(Measure = measure, City = city) |>
      summarise(`Usable years` = n(),
                `Median days` = median(days),
                `Shortest` = min(days), `Longest` = max(days),
                fit = list(if (n() >= 15) lm(days ~ year) else NULL), .groups = "drop") |>
      mutate(`Days per decade [95% range]` = map_chr(fit, \(m) if (is.null(m)) "" else {
        ci <- 10 * confint(m)[2, ]
        sprintf("%+.1f [%+.1f to %+.1f]", 10 * coef(m)[[2]], ci[[1]], ci[[2]])
      })) |>
      select(-fit) |>
      arrange(Measure, City) |>
      datatable(rownames = FALSE, options = list(dom = "t", ordering = FALSE, pageLength = 20))
  })

  # ---- Station map ----
  map_data <- reactive({
    req(!is.null(stations))
    station_measure(input$map_measure) |> inner_join(stations, by = "city")
  })

  # Values + colors + symbol sizes shared by the map and the bar chart
  map_styled <- reactive({
    d <- map_data()
    st <- map_style(input$map_measure, d$value)
    ok <- d$value[!is.na(d$value)]
    # color position (0-1) on the measure's own fixed range
    s_col <- scales::rescale(d$value, from = st$lim) |> pmin(1) |> pmax(0)
    # symbol size: more of the measure = bigger (colder for avg low)
    s_size <- if (isTRUE(st$trend)) abs(d$value) / max(st$lim)
              else if (st$reverse) 1 - s_col else s_col
    d |> mutate(
      col = if_else(is.na(value), "grey75", scales::gradient_n_pal(st$pal)(s_col)),
      r = 0.2 + 0.22 * coalesce(s_size, 0),
      tag = case_when(is.na(value) ~ "not enough data",
                      length(ok) > 1 & value == max(ok) ~ "highest",
                      length(ok) > 1 & value == min(ok) ~ "lowest",
                      TRUE ~ ""),
      value_txt = if_else(is.na(value), "no value",
                          paste0(if (isTRUE(st$trend)) sprintf("%+.1f", value)
                                 else format(round(value, 1), nsmall = 1), st$unit)),
      lab = paste0(city, " · ", round(elevation_m), " m\n", value_txt,
                   if_else(tag %in% c("highest", "lowest"), paste0("  (", tag, ")"), ""))
    ) |> structure(style = st)
  })

  output$map_plot <- renderPlot({
    validate(need(!is.null(stations),
      "Station coordinates not found. Run scripts/05_map_data.R once (needs internet)."))
    d  <- map_styled()
    st <- attr(d, "style")
    label <- names(map_measures)[map_measures == input$map_measure]
    g <- glyph_shapes(d, st$kind)

    p <- ggplot()
    if (!is.null(az_boundary)) p <- p + geom_sf(data = az_boundary, fill = "#F6E7CB", color = NA)
    if (!is.null(az_counties)) {
      p <- p + geom_sf(data = az_counties, fill = NA, color = "#D2BC94", linewidth = 0.35) +
        geom_text(data = county_labels, aes(lon, lat, label = toupper(NAME)),
                  size = 2.6, color = "#B39B74", fontface = "bold")
    }
    if (!is.null(az_boundary)) p <- p + geom_sf(data = az_boundary, fill = NA, color = "#7A5C3E",
                                                linewidth = 0.9)
    p <- p +
      # invisible points only to draw the color bar legend
      geom_point(data = d, aes(longitude, latitude, fill = value), alpha = 0) +
      scale_fill_gradientn(colors = st$pal, limits = st$lim, oob = scales::squish,
                           na.value = "grey75", name = NULL) +
      # dark outline under each ray/arm so pale symbols still stand out
      geom_segment(data = g$rays, aes(x, y, xend = xend, yend = yend, linewidth = lw + 1.3),
                   color = "grey30", lineend = "round") +
      geom_segment(data = g$rays, aes(x, y, xend = xend, yend = yend, color = col,
                                      linewidth = lw), lineend = "round") +
      geom_polygon(data = g$disc, aes(x, y, group = id, fill = NULL), fill = g$disc$col,
                   color = "grey25", linewidth = 0.3) +
      scale_color_identity() + scale_linewidth_identity() +
      geom_label_repel(data = d, aes(longitude, latitude, label = lab),
                       size = 4.2, fontface = "bold", fill = "white", label.size = 0.6,
                       color = "grey15", box.padding = 1.6, point.padding = 2.2,
                       min.segment.length = 0, segment.color = "grey40", seed = 2) +
      coord_sf(xlim = c(-115, -108.9), ylim = c(31.2, 37.1), expand = FALSE) +
      labs(title = label, x = NULL, y = NULL,
           subtitle = if (isTRUE(st$trend))
                        "Red = date moving later, blue = earlier; bigger = larger change"
                      else if (st$kind == "hot") "Suns: bigger and redder = more heat"
                      else "Snowflakes: bigger and bluer = more cold",
           caption = "Label: station · elevation, and its value for 1982–2024.") +
      theme_dash() +
      theme(legend.position = "right", legend.key.height = unit(2, "cm"),
            panel.background = element_rect(fill = "#EAF4FB", color = NA),
            panel.grid.major = element_line(color = "white", linewidth = 0.4),
            axis.text = element_text(color = "grey50", size = 9))
    p
  })

  output$map_bars <- renderPlot({
    d <- map_styled() |> mutate(city = fct_reorder(city, coalesce(value, -Inf)))
    ggplot(d, aes(coalesce(value, 0), city)) +
      geom_col(aes(fill = I(col)), width = 0.65, color = "grey25", linewidth = 0.3) +
      geom_text(aes(x = pmax(coalesce(value, 0), 0), label = value_txt), hjust = -0.08,
                size = 4, fontface = "bold", color = "grey15") +
      geom_vline(xintercept = 0, color = "grey40") +
      scale_x_continuous(expand = expansion(mult = c(0.25, 1.1))) +
      labs(x = NULL, y = NULL,
           title = names(map_measures)[map_measures == input$map_measure]) +
      theme_dash() +
      theme(panel.grid.major.y = element_blank(),
            axis.text.y = element_text(face = "bold", size = 13),
            plot.title = element_text(size = 12))
  })

  output$map_ranking <- renderUI({
    d <- map_data() |> filter(!is.na(value))
    if (nrow(d) < 2) return(p(em("Not enough stations have data for a ranking.")))
    hi <- slice_max(d, value, n = 1); lo <- slice_min(d, value, n = 1)
    gone <- setdiff(city_order, as.character(d$city))
    tagList(
      p(strong("Highest: "), sprintf("%s (%.1f)", hi$city, hi$value), " · ",
        strong("Lowest: "), sprintf("%s (%.1f)", lo$city, lo$value),
        span(class = "text-muted", paste0(" — based on ",
             paste(d$city, d$note, sep = ": ", collapse = "; ")))),
      if (length(gone)) p(class = "small text-muted", paste0("No value for ",
        paste(gone, collapse = ", "), ": the event does not happen there often enough for a trend.")),
      if (startsWith(input$map_measure, "trend_"))
        p(class = "small text-muted", "Check the Event dates tab for each trend's 95% range
          before reading much into a ranking of trends.")
    )
  })

  # ---- Generative art (scripts/06_generative_art.R) ----
  observeEvent(input$art_shuffle, {
    updateSliderInput(session, "art_seed", value = sample(1:1000, 1))
  })

  output$art_plot <- renderPlot({
    validate(need(length(input$art_cities) > 0, "Pick at least one city."))
    plot_generative_skyline(city_order[city_order %in% input$art_cities],
                            seed = input$art_seed, base_size = 13)
  }, res = 96)

  # ---- Word cloud ----
  output$wordcloud_plot <- renderPlot({
    validate(need(!is.null(wc_counts) && nrow(wc_counts) > 0,
                  "proposal.qmd not found, so the word cloud is not shown."))
    par(mar = c(0, 0, 0, 0))
    # Grays on purpose: orange and blue mean hot and freeze in the data charts
    wordcloud(wc_counts$term, wc_counts$n, scale = c(5, 1.2), min.freq = 1,
              random.order = FALSE, rot.per = 0,
              colors = c("#9E9E9E", "#6B6B6B", "#333333"), fixed.asp = FALSE)
  })
}

shinyApp(ui, server)
