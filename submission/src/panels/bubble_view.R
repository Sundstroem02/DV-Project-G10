# ============================================================
# panels/bubble_view.R  -  a VIEW: shown in the big main area instead of the map
#
# Views appear as extra pills next to "Map" above the main area.
# To add another full-size view (e.g. the custom D3 map), copy this file,
# change the id/title and use register_view().
# ============================================================

# years where a country has both spending and life expectancy
bubble_data <- health |>
  filter(year <= 2023,
         !is.na(health_expenditure_per_capita_usd),
         !is.na(life_expectancy))

register_view(
  id = "bubble", title = "Animated bubble chart", order = 1,

  ui = function(id) {
    tagList(
      plotlyOutput(NS(id, "bubble"), height = "560px"),
      graph_note(
        what = paste("Health spending per capita (horizontal, logarithmic scale) against life expectancy (vertical)",
                     "for every country, year by year. Bubble size = population; colour = region."),
        how  = "Press play, or drag the year slider, to watch the countries move. Hover over a bubble for the country and its values. Click a region in the legend to hide or show it.",
        look = paste("Countries moving up and to the right as they spend more and live longer, the flattening at high spending",
                     "(diminishing returns), and a short downward step in many bubbles around 2020\u201321 (COVID-19).",
                     "A country only appears in years where both values exist.")
      )
    )
  },

  server = function(id, ctx) {
    moduleServer(id, function(input, output, session) {
      output$bubble <- renderPlotly({
        plot_ly(bubble_data,
                x = ~health_expenditure_per_capita_usd, y = ~life_expectancy,
                size = ~population, color = ~region, colors = region_cols,
                frame = ~year, type = "scatter", mode = "markers", sizes = c(6, 60),
                text = ~paste0(country, "<br>Spending: $", round(health_expenditure_per_capita_usd),
                               "<br>Life expectancy: ", round(life_expectancy, 1)),
                hoverinfo = "text",
                marker = list(opacity = 0.75, sizemode = "area",
                              line = list(width = 0.5))) |>
          layout(xaxis = list(type = "log", title = "Health spending per capita (US$, log scale)"),
                 yaxis = list(title = "Life expectancy (years)")) |>
          animation_opts(frame = 500, transition = 300, redraw = FALSE) |>
          animation_slider(currentvalue = list(prefix = "Year: ")) |>
          style_plot()
      })
    })
  }
)