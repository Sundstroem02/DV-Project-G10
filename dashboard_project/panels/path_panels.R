# ============================================================
# panels/path_panels.R  -  tab "Path over time" (world, region and country level)
#
# A connected scatter plot: each line follows one entity year by year through
# "health spending per capita" (horizontal, log scale) and "life expectancy"
# (vertical). What is drawn depends on the selection:
#   world   -> one path per World Bank region (population-weighted averages)
#   region  -> the region average + its 8 most populous countries
#   country -> the country, its region's average and the world average
# ============================================================

# builds the paths for the current selection
# returns list(data = rows (entity, year, spend, le), style = per-entity look, primary = entity to annotate)
build_paths <- function(sc, reg, ctry) {
  # only years where a country has both values, so the averages use the same countries
  base <- health |>
    filter(!is.na(health_expenditure_per_capita_usd),
           health_expenditure_per_capita_usd > 0,
           !is.na(life_expectancy))

  # population-weighted average per year of a set of countries
  one <- function(d, label) {
    d |>
      group_by(year) |>
      summarise(spend = weighted.mean(health_expenditure_per_capita_usd, population),
                le    = weighted.mean(life_expectancy, population), .groups = "drop") |>
      mutate(entity = label)
  }
  sty <- function(col, width, dash = "solid") list(col = col, width = width, dash = dash)

  if (sc == "world") {
    ents  <- lapply(regions, function(r) one(filter(base, region == r), r))
    names(ents) <- regions
    style <- lapply(regions, function(r) sty(region_cols[[r]], 2.5))
    names(style) <- regions
    primary <- NULL

  } else if (sc == "region") {
    br  <- filter(base, region == reg)
    top <- br |>
      group_by(country) |>
      summarise(pop = max(population), n = n(), .groups = "drop") |>
      filter(n >= 3) |>
      slice_max(pop, n = 8, with_ties = FALSE) |>
      pull(country)
    reg_name <- paste(reg, "average")
    pal <- c("#E69F00", "#009E73", "#CC79A7", "#56B4E9", "#999999", "#8C6D1F", "#000000", "#D55E00")
    ents  <- c(list(one(br, reg_name)), lapply(top, function(cn) one(filter(br, country == cn), cn)))
    style <- c(list(sty(col_region, 4, "dash")), lapply(seq_along(top), function(i) sty(pal[i], 2)))
    names(ents) <- names(style) <- c(reg_name, top)
    primary <- reg_name

  } else {
    br <- filter(base, region == reg)
    reg_name <- paste(reg, "average")
    ents  <- list(one(base, "World average"), one(br, reg_name), one(filter(base, country == ctry), ctry))
    style <- list(sty(col_world, 2.5, "dot"), sty(col_region, 2.5, "dash"), sty(col_country, 4))
    names(ents) <- names(style) <- c("World average", reg_name, ctry)
    primary <- ctry
  }

  list(data = bind_rows(ents), style = style, primary = primary)
}

register_plot_panel(
  id = "path", title = "Path over time",
  scope = c("world", "region", "country"),
  order = c(world = 5, region = 5, country = 3),
  height = "500px",

  render = function(ctx) {
    tr <- build_paths(ctx$scope(), ctx$region(), ctx$country())
    d  <- tr$data
    validate(need(nrow(d) > 0, "No spending and life expectancy data for this selection."))

    p <- plot_ly()
    for (nm in unique(d$entity)) {
      de <- d |> filter(entity == nm) |> arrange(year)
      if (nrow(de) < 2) next
      st <- tr$style[[nm]]
      n  <- nrow(de)
      hover <- paste0("<b>", nm, "</b> (", de$year, ")",
                      "<br>Spending: $", prettyNum(round(de$spend), big.mark = ","),
                      "<br>Life expectancy: ", round(de$le, 1), " years")
      p <- p |>
        # the path itself, one point per year
        add_trace(x = de$spend, y = de$le, type = "scatter", mode = "lines+markers",
                  line = list(color = st$col, width = st$width, dash = st$dash),
                  marker = list(color = st$col, size = 5),
                  text = hover, hoverinfo = "text", showlegend = FALSE) |>
        # hollow circle = first year
        add_trace(x = de$spend[1], y = de$le[1], type = "scatter", mode = "markers",
                  marker = list(symbol = "circle-open", size = 11, color = st$col,
                                line = list(color = st$col, width = 2)),
                  hoverinfo = "none", showlegend = FALSE) |>
        # diamond + name = latest year (direct label, so colour is not the only cue)
        add_trace(x = de$spend[n], y = de$le[n], type = "scatter", mode = "markers+text",
                  marker = list(symbol = "diamond", size = 11, color = st$col,
                                line = list(color = "white", width = 1)),
                  text = nm, textposition = "middle right",
                  textfont = list(color = st$col, size = 12),
                  hoverinfo = "none", showlegend = FALSE)
    }

    # year labels along the main path (country, or region average)
    if (!is.null(tr$primary)) {
      dp  <- d |> filter(entity == tr$primary) |> arrange(year)
      lab <- dp |> filter(year %in% unique(c(min(year), 2010, 2020, max(year))))
      p <- add_trace(p, x = lab$spend, y = lab$le, type = "scatter", mode = "text",
                     text = lab$year, textposition = "top center",
                     textfont = list(size = 11, color = "#444444"),
                     hoverinfo = "none", showlegend = FALSE)
    }

    rx <- log10(range(d$spend))
    p |>
      layout(xaxis = list(type = "log", title = "Health spending per capita (US$, log scale)",
                          range = c(rx[1] - 0.05, rx[2] + 0.30)),   # room on the right for the labels
             yaxis = list(title = "Life expectancy (years)",
                          range = range(d$le) + c(-0.8, 0.8)),
             showlegend = FALSE) |>
      style_plot()
  },

  note = function(ctx) {
    sc <- ctx$scope()
    tr <- build_paths(sc, ctx$region(), ctx$country())
    d  <- tr$data
    req(nrow(d) > 0)

    shown <- switch(sc,
      world   = "each World Bank region (population-weighted averages)",
      region  = paste0("the average of ", ctx$region(), " and its 8 most populous countries"),
      country = paste0(ctx$country(), ", the average of its region (", ctx$region(), ") and the world average"))

    # data check: biggest drop in life expectancy from 2019 to the lowest point in 2020-22
    res <- Filter(Negate(is.null), lapply(split(d, d$entity), function(x) covid_dip(x$year, x$le)))
    dip <- NULL
    if (length(res)) {
      ch  <- vapply(res, function(r) r$change, numeric(1))
      neg <- sort(ch[ch < 0])
      dip <- if (length(neg)) {
        neg <- neg[seq_len(min(2, length(neg)))]
        p(tags$strong("Data check. "),
          "From 2019 to the lowest point in 2020\u201322, life expectancy fell most for ",
          paste0(names(neg), " (", sprintf("%+.1f", neg), " years)", collapse = " and "), ".")
      } else {
        p(tags$strong("Data check. "),
          "None of the paths shown lost life expectancy between 2019 and 2020\u201322.")
      }
    }

    graph_note(
      what = paste0("How ", shown, " moved through health spending per capita (horizontal, logarithmic) and life expectancy ",
                    "(vertical) from ", min(d$year), " to ", max(d$year), "."),
      how  = paste("Each line follows one entity year by year: the hollow circle is the first year and the diamond with the name is the latest.",
                   "Up and to the right means longer lives with more spending; a line bending downward means life expectancy fell;",
                   "moving left means spending per person fell. Hover over a point for the exact values."),
      look = paste("Steep versus flattening paths (big gains at low spending, smaller gains at high spending),",
                   "downward steps around 2020\u201321 (COVID-19), and whether entities move closer together or further apart."),
      extra = tagList(
        dip,
        p(class = "mb-0", tags$strong("Note. "),
          "Averages are population-weighted and use only countries with both values in a given year, so an average can jump when coverage changes. ",
          "Spending is in current US dollars (not adjusted for inflation).")
      )
    )
  }
)
