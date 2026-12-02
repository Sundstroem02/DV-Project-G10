# ============================================================
# panels/region_country_panels.R  -  graphs for REGION and COUNTRY level
#
# Add a graph the same way as in world_panels.R (see the template there).
# Use scope = "country" for graphs about the selected country,
# scope = "region" for the region view, or c("region", "country") for both.
# ============================================================

# yearly average of an indicator over a set of countries:
# population-weighted mean; for population the mean population per country
# (a regional total would dwarf any single country)
avg_series <- function(d, ind) {
  d |>
    group_by(year) |>
    summarise(v = {
      x   <- .data[[ind]]
      out <- if (ind == "population") mean(x, na.rm = TRUE)
             else weighted.mean(x, population, na.rm = TRUE)
      if (is.nan(out)) NA_real_ else out
    }, .groups = "drop")
}

# ---- Dimmed lines: all countries of the region, selected one highlighted ----
# Clicking a line selects that country. This one needs a custom module because
# of the click handling (the `source` id must be namespaced with session$ns).
register_panel(
  id = "lines",
  title = c(region = "Countries over time", country = "Among its region"),
  scope = c("region", "country"),
  order = c(region = 1, country = 2),
  ui = function(id) tagList(plotlyOutput(NS(id, "plot"), height = "440px"),
                            uiOutput(NS(id, "note"))),
  server = function(id, ctx) {
    moduleServer(id, function(input, output, session) {
      src <- session$ns("lines")

      # selected country is drawn last so it sits on top; the order is also used for clicks
      line_ctry <- reactive({
        cs  <- sort(unique(health$country[health$region == ctx$region()]))
        sel <- ctx$country()
        if (nzchar(sel)) c(setdiff(cs, sel), sel) else cs
      })

      output$plot <- renderPlotly({
        req(nzchar(ctx$region()))
        ind      <- ctx$ind()
        sel      <- ctx$country()
        base_col <- if (nzchar(sel)) "rgba(150,150,150,0.40)" else "rgba(0,114,178,0.55)"
        el       <- event_layers(sel)
        is_pop   <- ind == "population"

        p <- plot_ly(source = src)
        for (cn in line_ctry()) {
          d      <- by_country[[cn]]
          is_sel <- cn == sel
          p <- add_lines(p, x = d$year, y = d[[ind]], name = cn,
                         line = list(color = if (is_sel) col_country else base_col,
                                     width = if (is_sel) 4 else 1.5),
                         hovertemplate = paste0(cn, " (%{x}): %{y:,.1f}<extra></extra>"))
        }

        # name tag at the end of the highlighted line
        ann <- el$annotations
        if (nzchar(sel)) {
          d  <- by_country[[sel]]
          ok <- which(!is.na(d[[ind]]))
          if (length(ok)) {
            k   <- max(ok)
            val <- d[[ind]][k]
            ann <- c(ann, list(list(
              x = d$year[k], y = if (is_pop) log10(val) else val,   # log axes use log10 values
              xref = "x", yref = "y", text = sel, showarrow = FALSE,
              xanchor = "left", xshift = 6,
              font = list(color = col_country, size = 12))))
          }
        }

        p |>
          layout(showlegend = FALSE, hovermode = "closest",
                 xaxis = list(title = "Year", dtick = 2),
                 yaxis = list(title = ind_label(ind), type = if (is_pop) "log" else "linear"),
                 shapes = el$shapes, annotations = ann) |>
          event_register("plotly_click") |>
          style_plot() |>
          layout(margin = list(l = 55, r = 110, t = 20, b = 45))
      })

      output$note <- renderUI({
        req(nzchar(ctx$region()))
        sel <- ctx$country()
        graph_note(
          what = paste0("The selected indicator (", ind_label(ctx$ind()), ") for every country in ",
                        ctx$region(), ", year by year."),
          how  = paste("Each line is a country. The selected country is highlighted in vermillion and the rest are dimmed.",
                       "Click any line to select that country; hover for its name and value. Grey bands mark events."),
          look = paste("Countries that move away from the pack, sudden drops inside a grey band, and lines that stop,",
                       "which means the data is missing for those years."),
          extra = event_legend(sel)
        )
      })

      click <- reactive(event_data("plotly_click", source = src, priority = "event"))

      observeEvent(click(), {
        ctry <- line_ctry()[click()$curveNumber + 1]
        req(length(ctry) == 1, !is.na(ctry))
        ctx$select_country(ctry)
      })
    })
  }
)

# ---- Country vs. its region and the world, for the chosen indicator ----
# Colours and line types: country = vermillion solid, region = blue dashed, world = grey dotted.
register_plot_panel(
  id = "vs_averages", title = "Vs. region and world", scope = "country", order = 1,
  height = "440px",
  render = function(ctx) {
    req(nzchar(ctx$country()))
    ind <- ctx$ind()
    cty <- by_country[[ctx$country()]]
    validate(need(any(!is.na(cty[[ind]])), "No data for this country and indicator."))

    reg <- avg_series(filter(health, region == ctx$region()), ind)
    wld <- avg_series(health, ind)
    reg_name <- paste(ctx$region(), "average")
    el  <- event_layers(ctx$country())

    plot_ly() |>
      add_lines(x = wld$year, y = wld$v, name = "World average",
                line = list(color = col_world, dash = "dot", width = 2.5)) |>
      add_lines(x = reg$year, y = reg$v, name = reg_name,
                line = list(color = col_region, dash = "dash", width = 2.5)) |>
      add_lines(x = cty$year, y = cty[[ind]], name = ctx$country(),
                line = list(color = col_country, width = 4)) |>
      layout(hovermode = "x unified",
             xaxis = list(title = "Year", dtick = 2),
             yaxis = list(title = ind_label(ind), hoverformat = ",.1f",
                          type = if (ind == "population") "log" else "linear"),
             shapes = el$shapes, annotations = el$annotations,
             legend = list(orientation = "h", x = 0, y = -0.2)) |>
      style_plot()
  },
  note = function(ctx) {
    req(nzchar(ctx$country()))
    ind <- ctx$ind()
    cty <- by_country[[ctx$country()]]

    # data check: 2019 vs the lowest value in 2020-22, for country, region and world
    dip <- NULL
    if (ind == "life_expectancy") {
      reg <- avg_series(filter(health, region == ctx$region()), ind)
      wld <- avg_series(health, ind)
      items <- list(
        list(label = ctx$country(),                 r = covid_dip(cty$year, cty[[ind]])),
        list(label = paste(ctx$region(), "average"), r = covid_dip(reg$year, reg$v)),
        list(label = "World average",               r = covid_dip(wld$year, wld$v))
      )
      items <- Filter(function(i) !is.null(i$r), items)
      if (length(items)) {
        dip <- tagList(
          tags$strong("Data check: 2019 vs. the lowest value in 2020\u201322"),
          tags$ul(lapply(items, function(i) {
            tags$li(sprintf("%s: %+.1f years (%.1f in 2019, lowest %.1f in %d)",
                            i$label, i$r$change, i$r$v19, i$r$low, i$r$low_year))
          }))
        )
      }
    }

    graph_note(
      what = paste0("The selected indicator (", ind_label(ind), ") for ", ctx$country(),
                    " compared with the average of its region (", ctx$region(), ") and of the whole world."),
      how  = paste("Solid vermillion line = the country; dashed blue = region average; dotted grey = world average.",
                   "Averages are population-weighted (for population: the mean per country, on a log scale).",
                   "Hover to compare the three values in one year."),
      look = paste("Whether the country is above or below the averages, whether the gap is growing or closing,",
                   "and what happens inside the grey bands. For life expectancy, a V-shaped dip around 2020\u201321 is the COVID-19 effect."),
      extra = tagList(dip, event_legend(ctx$country()))
    )
  }
)

# ---- add more region / country graphs below ----