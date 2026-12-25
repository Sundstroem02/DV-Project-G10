# ============================================================
# panels/change_panels.R  -  tab "Change over time" (world, region and country level)
#
# Bars showing the percent change of chosen measures relative to the first year with
# data (for example 2000), year by year, for the selected country, region or the world.
#   change (%) = (value / first-year value - 1) * 100
# Measures: pick up to 4 in the tab (default: life expectancy, spending per capita,
# spending as % of GDP). Layout: one shared scale, or one panel per measure.
# ============================================================

# one colour per measure (Okabe-Ito, colour-blind safe)
measure_cols <- c(life_expectancy                   = "#0072B2",
                  infant_mortality_per_1000          = "#56B4E9",
                  health_expenditure_per_capita_usd  = "#E69F00",
                  health_expenditure_pct_gdp         = "#D55E00",
                  gdp_per_capita_usd                 = "#009E73",
                  population                         = "#999999",
                  population_65_plus_pct             = "#CC79A7",
                  physicians_per_1000                = "#8C6D1F",
                  hospital_beds_per_1000             = "#000000",
                  out_of_pocket_pct                  = "#7A3E9D")
col_for <- function(m) if (m %in% names(measure_cols)) measure_cols[[m]] else "#444444"

# yearly value of one measure for a set of countries, and its change vs the first year
change_series <- function(d, ind) {
  s <- d |>
    group_by(year) |>
    summarise(v = agg(.data[[ind]], population, ind), .groups = "drop") |>
    filter(!is.na(v)) |>
    arrange(year)
  if (!nrow(s)) return(tibble(year = numeric(), v = numeric(), pct = numeric(), base_year = numeric()))
  s |> mutate(base_year = year[1],
              pct = if (v[1] == 0) NA_real_ else (v / v[1] - 1) * 100)
}

# adds one measure as bars to a plotly object
add_change_bars <- function(p, m, s, show_legend = TRUE) {
  add_bars(p, x = s$year, y = s$pct, name = ind_label(m), legendgroup = m,
           showlegend = show_legend, marker = list(color = col_for(m)),
           hovertext = paste0("<b>", ind_label(m), "</b> (", s$year, ")",
                         "<br>Change since ", s$base_year, ": ", sprintf("%+.1f%%", s$pct),
                         "<br>Value: ", prettyNum(round(s$v, 2), big.mark = ",")),
           hoverinfo = "text")
}

register_panel(
  id = "change_bars", title = "Change over time",
  scope = c("world", "region", "country"),
  order = c(world = 6, region = 6, country = 4),

  ui = function(id) {
    ns <- NS(id)
    tagList(
      fluidRow(
        column(7, selectizeInput(
          ns("measures"), "Measures to compare (up to 4)",
          choices = indicators,
          selected = intersect(c("life_expectancy", "health_expenditure_per_capita_usd",
                                 "health_expenditure_pct_gdp"), unname(indicators)),
          multiple = TRUE, width = "100%",
          options = list(maxItems = 4, plugins = list("remove_button")))),
        column(5, radioButtons(
          ns("layout"), "Scale",
          choices = c("One scale (compare sizes)" = "one", "Separate scales (see each trend)" = "sep"),
          inline = TRUE))
      ),
      plotlyOutput(ns("plot"), height = "520px"),
      uiOutput(ns("note"))
    )
  },

  server = function(id, ctx) {
    moduleServer(id, function(input, output, session) {

      series_list <- reactive({
        sc <- ctx$scope()                                  # also redraws when the tabs are rebuilt
        ms <- input$measures
        validate(need(length(ms) >= 1, "Pick at least one measure above."))
        d <- switch(sc,
                    world   = health,
                    region  = filter(health, region == ctx$region()),
                    country = by_country[[ctx$country()]])
        sl <- setNames(lapply(ms, function(m) change_series(d, m)), ms)
        Filter(function(s) nrow(s) > 0 && any(!is.na(s$pct)), sl)
      })

      output$plot <- renderPlotly({
        sl <- series_list()
        validate(need(length(sl) > 0, "No data for this selection and these measures."))
        el <- event_layers(ctx$country())

        if (identical(input$layout, "sep") && length(sl) > 1) {
          # one panel per measure, each with its own scale
          panels <- lapply(names(sl), function(m) {
            add_change_bars(plot_ly(), m, sl[[m]], show_legend = FALSE) |>
              layout(yaxis = list(title = list(text = ind_label(m), font = list(size = 11)),
                                  zeroline = TRUE, zerolinecolor = "#222222", zerolinewidth = 1.5))
          })
          p <- subplot(panels, nrows = length(panels), shareX = TRUE, titleY = TRUE, margin = 0.04) |>
            layout(shapes = el$shapes, annotations = el$annotations, showlegend = FALSE)
        } else {
          p <- plot_ly()
          for (m in names(sl)) p <- add_change_bars(p, m, sl[[m]])
          p <- p |>
            layout(barmode = "group",
                   xaxis = list(title = "Year", dtick = 2),
                   yaxis = list(title = "Change since the first year with data (%)",
                                zeroline = TRUE, zerolinecolor = "#222222", zerolinewidth = 1.5),
                   shapes = el$shapes, annotations = el$annotations,
                   legend = list(orientation = "h", x = 0, y = -0.2))
        }
        style_plot(p)
      })

      output$note <- renderUI({
        sl <- series_list()
        req(length(sl) > 0)
        sc  <- ctx$scope()
        who <- switch(sc,
                      world   = "the world (population-weighted averages)",
                      region  = paste0(ctx$region(), " (population-weighted averages)"),
                      country = ctx$country())

        # data check for life expectancy around COVID-19
        dip <- NULL
        if ("life_expectancy" %in% names(sl)) {
          s <- sl[["life_expectancy"]]
          r <- covid_dip(s$year, s$v)
          if (!is.null(r)) {
            dip <- p(tags$strong("Data check. "),
                     sprintf("Life expectancy was %.1f in 2019; its lowest value in 2020\u201322 was %.1f (%d), a change of %+.1f years.",
                             r$v19, r$low, r$low_year, r$change))
          }
        }

        graph_note(
          what = paste0("How ", who, " changed, for each selected measure, compared with the first year that has data (usually ",
                        yr_min, "). Change (%) = (value \u00f7 first-year value \u2212 1) \u00d7 100."),
          how  = paste("Each group of bars is one year. Bars above zero mean the measure grew since the first year; bars below zero mean it fell.",
                       "'One scale' lets you compare how big the changes are, but small changes such as life expectancy look tiny next to spending;",
                       "'Separate scales' gives each measure its own panel so its own ups and downs are visible. Hover for the exact value."),
          look = paste("Which measures grow fastest, where spending keeps rising while life expectancy flattens (diminishing returns),",
                       "and dips inside the grey bands, such as life expectancy around 2020\u201321."),
          extra = tagList(
            dip, event_legend(ctx$country()),
            p(class = "mb-0", tags$strong("Reading percentages. "),
              "For measures that are already percentages (such as health spending as % of GDP) the bar shows relative change: ",
              "a fall from 4% to 3% of GDP is shown as \u221225%, not as a fall in absolute spending.")
          )
        )
      })
    })
  }
)