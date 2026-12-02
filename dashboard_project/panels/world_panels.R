# ============================================================
# panels/world_panels.R  -  graphs for the WORLD level
# (change, distribution and ranking are also shown at region level)
#
# HOW TO ADD A GRAPH: copy one block, change id/title/order, the plotly code
# and the note. The tab appears automatically.
#
#   register_plot_panel(
#     id = "my_graph", title = "My graph", scope = "world", order = 5,
#     render = function(ctx) {
#       ind <- ctx$ind()               # chosen indicator
#       d   <- ctx$context()           # countries in view, chosen year, column `value`
#       plot_ly(...) |> style_plot()
#     },
#     note = function(ctx) graph_note(what = "...", how = "...", look = "..."))
#
# ctx gives you (reactives, call them like ctx$year()):
#   year, ind, scope, region, country, year_data, context, map_data, select_country
#
# Colours: use col_country / col_region / col_world / col_bar / region_cols
# (colour-blind safe, defined in shared.R). For time series add event bands with
#   el <- event_layers(); layout(shapes = el$shapes, annotations = el$annotations)
# ============================================================

# yearly value of the indicator per region
region_year <- function(ind) {
  health |>
    group_by(region, year) |>
    summarise(v = agg(.data[[ind]], population, ind), .groups = "drop")
}

# ---- Trends by region (world only) ----
register_plot_panel(
  id = "world_trend", title = "Trends by region", scope = "world",
  order = 1, height = "440px",
  render = function(ctx) {
    ind <- ctx$ind()
    d   <- region_year(ind)
    el  <- event_layers()

    plot_ly(d, x = ~year, y = ~v, color = ~region, colors = region_cols,
            type = "scatter", mode = "lines+markers",
            marker = list(size = 5), line = list(width = 2.5)) |>
      layout(hovermode = "x unified",
             xaxis = list(title = "Year", dtick = 2),
             yaxis = list(title = ind_label(ind), hoverformat = ",.1f"),
             shapes = el$shapes, annotations = el$annotations,
             legend = list(orientation = "h", x = 0, y = -0.2)) |>
      style_plot()
  },
  note = function(ctx) {
    ind <- ctx$ind()

    # data check: biggest regional drop from 2019 to the lowest point in 2020-22
    dip <- NULL
    if (ind == "life_expectancy") {
      d   <- region_year(ind)
      res <- Filter(Negate(is.null), lapply(split(d, d$region), function(x) covid_dip(x$year, x$v)))
      ch  <- vapply(res, function(r) r$change, numeric(1))
      neg <- sort(ch[ch < 0])
      if (length(neg)) {
        neg <- neg[seq_len(min(2, length(neg)))]
        dip <- p(tags$strong("Data check. "),
                 "From 2019 to the lowest point in 2020\u201322, the largest regional declines were ",
                 paste0(names(neg), " (", sprintf("%+.1f", neg), " years)", collapse = " and "), ".")
      }
    }

    graph_note(
      what = paste0("The selected indicator (", ind_label(ind), ") for each World Bank region, year by year. ",
                    "Regional values are population-weighted averages (for population: the regional total)."),
      how  = "Each line is a region. Hover anywhere on the chart to compare all regions in one year. Grey bands mark global events.",
      look = paste("Parallel lines mean regions move at the same pace; converging lines mean catching up.",
                   "For life expectancy, the 2020\u201321 band shows the V-shaped dip and recovery linked to COVID-19."),
      extra = tagList(dip, event_legend())
    )
  }
)

# ---- Change since the first year (world: by region, region: by country) ----
register_plot_panel(
  id = "dumbbell",
  title = c(world = "Change by region", region = "Change by country"),
  scope = c("world", "region"), order = c(world = 2, region = 3),
  height = "440px",
  render = function(ctx) {
    ind <- ctx$ind()
    y0  <- yr_min
    y1  <- ctx$year()          # end year = the year slider
    validate(need(y1 > y0, paste("Pick a year after", y0, "with the year slider.")))

    d <- health |> filter(year %in% c(y0, y1))

    if (ctx$scope() == "region") {
      d   <- filter(d, region == ctx$region())
      big <- d |> filter(year == y1) |>
        slice_max(population, n = 10, with_ties = FALSE) |> pull(country)
      d <- d |> filter(country %in% big) |> mutate(row = country)
    } else {
      d <- mutate(d, row = region)
    }

    wide <- d |>
      group_by(row, year) |>
      summarise(v = agg(.data[[ind]], population, ind), .groups = "drop") |>
      pivot_wider(names_from = year, values_from = v, names_prefix = "y") |>
      rename(start = all_of(paste0("y", y0)), end = all_of(paste0("y", y1))) |>
      filter(!is.na(start), !is.na(end)) |>
      arrange(end) |>
      mutate(row = factor(row, levels = row))
    validate(need(nrow(wide) > 0, "No data for this selection."))

    plot_ly(wide) |>
      add_segments(x = ~start, xend = ~end, y = ~row, yend = ~row,
                   line = list(color = "#b0b0b0", width = 3),
                   showlegend = FALSE, hoverinfo = "none") |>
      add_markers(x = ~start, y = ~row, name = as.character(y0),
                  marker = list(color = col_region, size = 11, symbol = "circle"),
                  hovertemplate = paste0("%{y}, ", y0, ": %{x:,.1f}<extra></extra>")) |>
      add_markers(x = ~end, y = ~row, name = as.character(y1),
                  marker = list(color = col_country, size = 12, symbol = "diamond"),
                  hovertemplate = paste0("%{y}, ", y1, ": %{x:,.1f}<extra></extra>")) |>
      layout(xaxis = list(title = ind_label(ind),
                          type = if (ind == "population") "log" else "linear"),
             yaxis = list(title = "", categoryorder = "array",
                          categoryarray = levels(wide$row)),
             legend = list(orientation = "h", x = 0, y = -0.15)) |>
      style_plot()
  },
  note = function(ctx) {
    graph_note(
      what = paste0("How the selected indicator changed between ", yr_min, " and ", ctx$year(), ", ",
                    if (ctx$scope() == "region") "for the 10 countries with the biggest changes in the region."
                    else "for each World Bank region (population-weighted)."),
      how  = paste("Blue circle = start year; vermillion diamond = the year chosen with the slider.",
                   "The length of the line is the size of the change. Rows are sorted by the latest value."),
      look = paste("A diamond to the left of its circle means the indicator went down.",
                   "Compare slider positions 2019 and 2021 to see how much COVID-19 set back the progress since 2000.")
    )
  }
)

# ---- Distribution for the chosen year (world + region) ----
register_plot_panel(
  id = "distribution", title = "Distribution",
  scope = c("world", "region"), order = c(world = 3, region = 4),
  height = "400px",
  render = function(ctx) {
    d <- ctx$context()
    validate(need(any(!is.na(d$value)), "No data for this selection."))
    med <- median(d$value, na.rm = TRUE)

    plot_ly(d, x = ~value, type = "histogram",
            marker = list(color = col_bar, line = list(color = "white", width = 1))) |>
      layout(xaxis = list(title = ind_label(ctx$ind())),
             yaxis = list(title = "Number of countries"),
             shapes = list(list(type = "line", x0 = med, x1 = med, y0 = 0, y1 = 1, yref = "paper",
                                line = list(color = col_country, dash = "dash", width = 2))),
             annotations = list(list(x = med, y = 1, yref = "paper", xanchor = "left", yanchor = "top",
                                     showarrow = FALSE,
                                     text = paste0("Median: ", prettyNum(round(med, 1), big.mark = ",")),
                                     font = list(color = col_country, size = 12),
                                     bgcolor = "rgba(255,255,255,0.8)"))) |>
      style_plot()
  },
  note = function(ctx) {
    graph_note(
      what = paste0("How many countries fall into each range of the selected indicator (",
                    ind_label(ctx$ind()), ") in ", ctx$year(), ", for the countries in view."),
      how  = "Each bar counts countries; the dashed vermillion line marks the median country.",
      look = paste("Skewed shapes (for example population or spending per capita) and isolated bars far from the rest, which are outliers.",
                   "Move the year slider to see the whole distribution shift over time.")
    )
  }
)

# ---- Top 15 (world) / Ranking (region) ----
register_plot_panel(
  id = "top15", title = c(world = "Top 15", region = "Ranking"),
  scope = c("world", "region"), order = c(world = 4, region = 2),
  height = "460px",
  render = function(ctx) {
    d <- ctx$context() |>
      filter(!is.na(value)) |>
      slice_max(value, n = 15, with_ties = FALSE) |>
      arrange(value)
    validate(need(nrow(d) > 0, "No data for this selection."))

    plot_ly(x = d$value, y = factor(d$country, levels = d$country),
            type = "bar", orientation = "h", marker = list(color = col_bar),
            text = prettyNum(round(d$value, 1), big.mark = ","),
            textposition = "outside", cliponaxis = FALSE, hoverinfo = "x+y") |>
      layout(xaxis = list(title = ind_label(ctx$ind())), yaxis = list(title = "")) |>
      style_plot() |>
      layout(margin = list(l = 55, r = 70, t = 20, b = 45))
  },
  note = function(ctx) {
    graph_note(
      what = paste0("The 15 countries with the highest value of the selected indicator (",
                    ind_label(ctx$ind()), ") in ", ctx$year(), ", for the countries in view."),
      how  = "Longest bar = highest value; the number at the end of each bar is the exact value.",
      look = "Countries with missing data for this indicator are not ranked, so check the coverage line under the map before drawing conclusions."
    )
  }
)

# ---- add more world graphs below ----