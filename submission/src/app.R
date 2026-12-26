# ============================================================
# app.R  -  Global health explorer (v3, modular)
#
# This file only contains the core: layout, selection state, map, KPI cards.
# All graphs live in panels/ and plug in through the registry in shared.R.
#
# Folder layout:
#   app.R
#   shared.R                       (data, helpers, registry; loaded automatically)
#   panels/world_panels.R          (world graphs)
#   panels/region_country_panels.R (region + country graphs)
#   panels/bubble_view.R           (animated chart, shown instead of the map)
#   data/health_clean.csv          (from 01_cleaning_and_graphs.R)
#   www/manual.pdf                 (add later; enables the download button)
#
# Run it with "Run App" in RStudio (or shiny::runApp()) so shared.R is picked up.
# ============================================================

# load shared setup (data, indicators, colours, helpers, registry)
source("shared.R", local = TRUE)

# load all panels (graphs) and views (the animated chart) from panels/
for (f in sort(list.files("panels", pattern = "\\.R$", full.names = TRUE))) {
  message("loading", f)
  source(f, local = TRUE)
}

# defining a theme and some CSS here is a bit of a hack, but it works and keeps the app self-contained
app_theme <- bs_theme(
  version = 5, bootswatch = "flatly", primary = "#748d92",
  base_font = font_collection("system-ui", "-apple-system", "Segoe UI", "Roboto",
                              "Helvetica Neue", "Arial")
)

app_css <- "
  .card { border: none; box-shadow: 0 1px 4px rgba(0,0,0,.08); border-radius: 12px; }
  .bslib-value-box .value-box-value { font-size: 1.8rem; }
  .scope-crumb { font-size: 1.05rem; font-weight: 600; color: #0f766e; margin: .75rem 0 .35rem .25rem; }

  /* ---- tabs under the map ---- */
  .nav-tabs .nav-link { color: #495057; border-color: transparent; }

  /* hover */
  .nav-tabs .nav-link:hover { color: #777777; background-color: #ccd0cf; border-color: transparent; }

  /* selected tab (the one that stays highlighted after clicking) */
  .nav-tabs .nav-link.active,
  .nav-tabs .nav-item.show .nav-link { color: #ffffff; background-color: #777777; border-color: #6e6c6c; }

  /* outline when a tab has keyboard focus */
  .nav-tabs .nav-link:focus-visible { box-shadow: 0 0 0 .2rem rgba(15,118,110,.25); }

  /* ---- pills above the map (Map / Animated bubble chart) ---- */
  .nav-pills .nav-link { color: #495057; }
  .nav-pills .nav-link:hover { color: #777777; background-color: #ccd0cf; }
  .nav-pills .nav-link.active { color: #ffffff; background-color: #777777; }
"

# ---------------- UI ----------------
# the map plus registered views (the animated chart) as pills
main_area <- do.call(
  navset_card_pill,
  c(list(id = "main_view"),
    c(list(nav_panel("Map",
                     plotlyOutput("map", height = "680px"),
                     div(class = "text-muted small mt-2", textOutput("coverage")))),
      unname(lapply(get_views(), function(v) nav_panel(v$title, v$ui(v$id))))))
)

ui <- page_sidebar(
  theme = app_theme,
  fillable = FALSE,
  tags$head(tags$style(HTML(app_css))),

  # left sidebar selections and KPI cards
  sidebar = sidebar(
    width = 320,
    selectInput("ind", "Indicator", indicators, selected = "life_expectancy"),
    sliderInput("year", "Year", min = yr_min, max = yr_max,
                value = min(max(2023, yr_min), yr_max), sep = "",
                animate = animationOptions(interval = 900)),
    input_switch("show_kpis", "Show KPI cards", value = FALSE),
    hr(),
    selectInput("region", "Region",
                c("Whole world" = "", setNames(regions, regions))),
    selectInput("country", "Country",
                c("(none)" = "", setNames(countries, countries))),
    actionButton("back", "\u2190 Back one level", class = "btn-outline-primary w-100", 
                 style = "color: black; font-weight: bold;"),
    hr(),
    uiOutput("document_downloads")
  ),

  # KPI (key performance indicator) cards
  conditionalPanel(
    condition = "input.show_kpis",
    layout_column_wrap(
      width = 1/5, heights_equal = "row", gap = "0.5rem", height = "100px",
      value_box("Life expectancy",            textOutput("kpi_le"),    theme = "primary"),
      value_box("Population",                 textOutput("kpi_pop"),   theme = "primary"),
      value_box("GDP per capita",             textOutput("kpi_gdp"),   theme = "primary"),
      value_box("Health spending (% of GDP)", textOutput("kpi_spend_pct"), theme = "primary"),
      value_box("Health spending per capita", textOutput("kpi_spend"), theme = "primary")
      )
  ),
  div(class = "scope-crumb", textOutput("scope_label")),

  main_area,
  conditionalPanel(
    condition = "input.main_view == 'Map'",
    uiOutput("detail")
  )
)

# ---------------- SERVER ----------------
server <- function(input, output, session) {

  # selection state for current region and country
  rv <- reactiveValues(region = "", country = "")

  scope <- reactive({
    if (nzchar(rv$country)) "country" else if (nzchar(rv$region)) "region" else "world"
  })

  # select_country() updates the reactive values and the dropdowns, so that all panels and views see the new selection.
  select_country <- function(ctry) {
    req(ctry %in% names(region_of))
    rv$country <- ctry
    rv$region  <- region_of[[ctry]]
    updateSelectInput(session, "region",  selected = rv$region)
    updateSelectInput(session, "country", selected = ctry)
  }

  # dropdowns (only react when the user changed them, not when the app did)
  observeEvent(input$region, {
    if (!identical(input$region, rv$region)) {
      rv$region  <- input$region
      rv$country <- ""
      updateSelectInput(session, "country", selected = "")
    }
  }, ignoreInit = TRUE)

  observeEvent(input$country, {
    if (nzchar(input$country)) {
      if (!identical(input$country, rv$country)) select_country(input$country)
    } else {
      rv$country <- ""
    }
  }, ignoreInit = TRUE)

  observeEvent(input$back, {
    if (nzchar(rv$country)) {
      rv$country <- ""
      updateSelectInput(session, "country", selected = "")
    } else if (nzchar(rv$region)) {
      rv$region <- ""
      updateSelectInput(session, "region", selected = "")
    }
  })

  observeEvent(rv$region, {
    cs <- if (nzchar(rv$region)) {
      sort(names(region_of)[region_of == rv$region])
    } else {
      countries
    }
    updateSelectInput(session, "country",
                      choices  = c("(none)" = "", setNames(cs, cs)),
                      selected = isolate(rv$country))
  }, ignoreInit = TRUE)

  output$scope_label <- renderText({
    switch(scope(),
      world   = "World",
      region  = paste("World \u203a", rv$region),
      country = paste("World \u203a", rv$region, "\u203a", rv$country))
  })

  # ---- data ----
  year_data <- reactive({
    health |> filter(year == input$year) |> mutate(value = .data[[input$ind]])
  })

  # countries in the current scope
  context <- reactive({
    d <- year_data()
    if (nzchar(rv$region)) d <- filter(d, region == rv$region)
    d
  })

  # map_data() is the data for the map, which is either all countries in the current scope, or just the selected country (if any)
  map_data <- reactive({
    d <- context()
    if (nzchar(rv$country)) d <- filter(d, country == rv$country)
    d
  })

  # what every panel/view receives
  ctx <- list(
    year = reactive(input$year), ind = reactive(input$ind),
    scope = scope, region = reactive(rv$region), country = reactive(rv$country),
    year_data = year_data, context = context, map_data = map_data,
    select_country = select_country
  )

  for (p in all_panels())  p$server(p$id, ctx)
  for (v in get_views())   v$server(v$id, ctx)

  # tabs under the map: whichever panels are registered for the current level
  output$detail <- renderUI({
    sc <- scope()
    do.call(navset_card_tab,
            unname(lapply(get_panels(sc), function(p) nav_panel(by_scope(p$title, sc), p$ui(p$id)))))
  })

  # KPI cards: aggregate the indicator for the current scope, weighted by population
  output$kpi_le <- renderText({
    d <- map_data()
    kpi_fmt(agg(d$life_expectancy, d$population, "life_expectancy"),
            scales::label_number(accuracy = 0.1, suffix = " years"))
  })
  output$kpi_pop <- renderText({
    d <- map_data()
    kpi_fmt(agg(d$population, d$population, "population"),
            scales::label_number(accuracy = 0.1, scale_cut = scales::cut_short_scale()))
  })
  output$kpi_gdp <- renderText({
    d <- map_data()
    kpi_fmt(agg(d$gdp_per_capita_usd, d$population, "gdp_per_capita_usd"),
            scales::label_dollar(accuracy = 1))
  })
  output$kpi_spend_pct <- renderText({
    d <- map_data()
    kpi_fmt(agg(d$health_expenditure_pct_gdp, d$population, "health_expenditure_pct_gdp"),
            scales::label_number(accuracy = 0.1, suffix = " %"))
  })
  output$kpi_spend <- renderText({
    d <- map_data()
    kpi_fmt(agg(d$health_expenditure_per_capita_usd, d$population,
                "health_expenditure_per_capita_usd"),
            scales::label_dollar(accuracy = 1))
  })

  output$coverage <- renderText({
    d <- context()
    sprintf("%d of %d countries in view have data for this indicator in %d.",
            sum(!is.na(d$value)), nrow(d), input$year)
  })

  # ---- MAP ----
  output$map <- renderPlotly({
    d <- map_data()
    validate(need(nrow(d) > 0, "No data for this selection."))
    # the range of the indicator, for the color scale
    rng <- range(health[[input$ind]], na.rm = TRUE)
    if (!all(is.finite(rng))) rng <- c(0, 1)

    # build hover text for each country
    d <- d |>
      mutate(hover = paste0(country, ": ",
                            ifelse(is.na(value), "no data",
                                   prettyNum(round(value, 2), big.mark = ","))))

    # the map projection and bounds
    geo <- list(showframe = FALSE, showcoastlines = TRUE, showcountries = TRUE,
                countrycolor = "#c9c9c9", showland = TRUE, landcolor = "#f1f1f1",
                showocean = TRUE, oceancolor = "#eaf3f9", showlakes = FALSE,
                bgcolor = "rgba(0,0,0,0)",
                projection = list(type = "natural earth"))
    if (scope() != "world") geo$fitbounds <- "locations"

    # key = country code: a click returns it, so the clicked country is identified by
    # its code and not by row position
    plot_ly(d, type = "choropleth", source = "map",
            locations = ~country_code, z = ~value, key = ~country_code,
            text = ~hover, hoverinfo = "text",
            zmin = rng[1], zmax = rng[2],
            colorscale = list(c(0, "#efedf5"),
                              c(0.5, "#bcbddc"),
                              c(1, "#756bb1")),
            marker = list(line = list(color = "white", width = 0.4)),
            colorbar = list(title = ind_label(input$ind), len = 0.8, thickness = 14)) |>
      layout(geo = geo) |>
      event_register("plotly_click") |>
      style_plot()
  })

  # priority = "event": clicking the same place twice still fires
  map_click <- reactive(event_data("plotly_click", source = "map", priority = "event"))

  observeEvent(map_click(), {
    code <- map_click()$key                      # code of the clicked country
    req(length(code) == 1, !is.na(code))
    ctry <- map_data()$country[match(code, map_data()$country_code)]
    req(length(ctry) == 1, !is.na(ctry))
    select_country(ctry)
  })

  # download buttons for PDFs (when they exist in www/)
  output$document_downloads <- renderUI({
    buttons <- list()

    if (file.exists("www/manual.pdf")) {
      buttons <- c(buttons, list(downloadButton(
        "manual", "Download manual (PDF)", class = "btn-primary w-100"
      ), tags$div(class = "mb-2")))
    }

    if (file.exists("www/report.pdf")) {
      buttons <- c(buttons, list(downloadButton(
        "report", "Download report (PDF)", class = "btn-primary w-100"
      )))
    }

    if (length(buttons) == 0) {
      tags$small(class = "text-muted",
                 "TODO: add manual.pdf and/or report.pdf to www/ to enable download buttons")
    } else {
      tagList(buttons)
    }
  })

  output$manual <- downloadHandler(
    filename = "dashboard_manual_group10.pdf",
    content  = function(file) file.copy("www/manual.pdf", file)
  )

  output$report <- downloadHandler(
    filename = "report-group10.pdf",
    content  = function(file) file.copy("www/report.pdf", file)
  )
}

shinyApp(ui, server)
