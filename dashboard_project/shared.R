# ============================================================
# shared.R  -  sourced by the first line of app.R
#
# Everything shared between app.R and the files in panels/:
#   data, indicators, colour palette, event markers, helpers,
#   and the registry that lets a graph be added by dropping one
#   file into panels/.
# ============================================================

library(shiny); library(bslib); library(plotly)
library(dplyr); library(tidyr); library(readr); library(tibble)

# ---------------- DATA + SAFETY CHECKS ----------------
data_file <- "data/health_clean.csv"
stopifnot("Cannot find data/health_clean.csv - run 01_cleaning_and_graphs.R first" =
            file.exists(data_file))

health <- read_csv(data_file, show_col_types = FALSE) |>
  mutate(region = replace_na(region, "Unclassified"))

indicators <- c("Life expectancy (years)"          = "life_expectancy",
                "Infant mortality (per 1,000)"      = "infant_mortality_per_1000",
                "Health spending per capita (US$)"  = "health_expenditure_per_capita_usd",
                "Health spending (% of GDP)"        = "health_expenditure_pct_gdp",
                "Out-of-pocket (% of health spending)" = "out_of_pocket_pct",
                "GDP per capita (US$)"              = "gdp_per_capita_usd",
                "Population"                        = "population",
                "Population aged 65+ (%)"           = "population_65_plus_pct",
                "Physicians per 1,000"              = "physicians_per_1000",
                "Hospital beds per 1,000"           = "hospital_beds_per_1000")

needed      <- c("country", "country_code", "year", "region", unname(indicators))
absent_cols <- setdiff(needed, names(health))
if (length(absent_cols)) stop("Missing columns in the data: ", paste(absent_cols, collapse = ", "))

regions    <- sort(unique(health$region))
countries  <- sort(unique(health$country))
by_country <- split(health, health$country)
region_of  <- health |> distinct(country, region) |> deframe()   # country -> region
yr_min     <- min(health$year)
yr_max     <- max(health$year)

# ---------------- COLOURS (colour-blind safe) ----------------
# Okabe-Ito palette. The maps use Viridis, which is also colour-blind safe.
# Lines also differ in line type (solid / dashed / dotted), so colour is never the only cue.
okabe_ito   <- c("#0072B2", "#E69F00", "#009E73", "#D55E00", "#CC79A7",
                 "#56B4E9", "#999999", "#000000", "#F0E442")
region_cols <- setNames(rep_len(okabe_ito, length(regions)), regions)

col_country <- "#D55E00"   # vermillion: the selected country
col_region  <- "#0072B2"   # blue: region (average)
col_world   <- "#4D4D4D"   # dark grey: world (average)
col_bar     <- "#0072B2"   # single-colour bars and histograms

# ---------------- EVENTS (milestones shown on time-series graphs) ----------------
# countries = NA  -> shown everywhere; otherwise only when one of these countries is selected.
# Names must match the `country` column of the data.
events <- tibble::tribble(
  ~start, ~end, ~label,                       ~detail,                                                                                                                              ~countries,
  2008,   2009, "Global financial crisis",    "Banking crisis and recession. GDP fell in many countries, which can raise health spending as a share of GDP.",                         NA_character_,
  2020,   2021, "COVID-19 pandemic",          "WHO declared a pandemic on 11 March 2020. Excess deaths lowered life expectancy in many countries in 2020\u201321.",                    NA_character_,
  2010,   2010, "Haiti earthquake",           "Magnitude 7.0 earthquake on 12 January 2010.",                                                                                       "Haiti",
  2011,   2011, "Syrian conflict begins",     "The civil war began in 2011.",                                                                                                       "Syrian Arab Republic",
  2014,   2015, "Ebola epidemic",             "Epidemic in West Africa (2014\u201316), with most cases in Guinea, Liberia and Sierra Leone.",                                        "Guinea;Liberia;Sierra Leone",
  2022,   2022, "Invasion of Ukraine",        "Full-scale invasion began on 24 February 2022.",                                                                                     "Ukraine;Russian Federation",
  2004,   2004, "Indian Ocean tsunami",        "Magnitude 9.1 earthquake on 26 December 2004.",                                                                                      "Indonesia;Sri Lanka;Thailand",
  2005,   2005, "Kashmir earthquake",         "Magnitude 7.6 earthquake on 8 October 2005.",                                                                                         "Pakistan"
)

events_for <- function(selected = character()) {
  keep <- vapply(seq_len(nrow(events)), function(i) {
    cs <- events$countries[i]
    is.na(cs) || any(selected %in% strsplit(cs, ";")[[1]])
  }, logical(1))
  events[keep, ]
}

# shaded bands + labels to add to a time-series plot: layout(shapes = el$shapes, annotations = el$annotations)
event_layers <- function(selected = character()) {
  ev <- events_for(selected)
  if (!nrow(ev)) return(list(shapes = list(), annotations = list()))

  shapes <- lapply(seq_len(nrow(ev)), function(i) {
    list(type = "rect", xref = "x", yref = "paper",
         x0 = ev$start[i] - 0.5, x1 = ev$end[i] + 0.5, y0 = 0, y1 = 1,
         fillcolor = "rgba(120,120,120,0.13)", line = list(width = 0), layer = "below")
  })

  annotations <- lapply(seq_len(nrow(ev)), function(i) {
    late <- ev$start[i] >= 2015                      # late events: label grows leftwards
    list(x = if (late) ev$end[i] + 0.5 else ev$start[i] - 0.5,
         y = 1 - 0.07 * ((i - 1) %% 3),              # stagger so nearby labels do not overlap
         xref = "x", yref = "paper", xanchor = if (late) "right" else "left", yanchor = "top",
         text = ev$label[i], hovertext = ev$detail[i], showarrow = FALSE,
         font = list(size = 11, color = "#444444"),
         bgcolor = "rgba(255,255,255,0.75)", borderpad = 2)
  })
  list(shapes = shapes, annotations = annotations)
}

# list of the marked events with their explanation, for the text under a graph
event_legend <- function(selected = character()) {
  ev <- events_for(selected)
  if (!nrow(ev)) return(NULL)
  tagList(
    tags$strong("Marked events"),
    tags$ul(lapply(seq_len(nrow(ev)), function(i) {
      yrs <- if (ev$start[i] == ev$end[i]) ev$start[i] else paste0(ev$start[i], "\u2013", ev$end[i])
      tags$li(tags$em(paste0(ev$label[i], " (", yrs, "): ")), ev$detail[i])
    }))
  )
}

# Looks at a time series around COVID-19: value in 2019 vs the lowest value in 2020-2022.
# Returns NULL when there is not enough data.
covid_dip <- function(years, values) {
  v19 <- values[years == 2019]
  win <- years %in% 2020:2022
  if (length(v19) != 1 || is.na(v19) || !any(!is.na(values[win]))) return(NULL)
  w_years <- years[win]; w_vals <- values[win]
  i <- which.min(w_vals)
  list(v19 = v19, low = w_vals[i], low_year = w_years[i], change = w_vals[i] - v19)
}

# ---------------- HELPERS ----------------
ind_label <- function(ind) names(indicators)[indicators == ind]

# sum for population, population-weighted mean for everything else
agg <- function(x, w, ind) {
  out <- if (ind == "population") sum(x, na.rm = TRUE) else weighted.mean(x, w, na.rm = TRUE)
  if (is.nan(out)) NA_real_ else out
}

kpi_fmt <- function(val, fmt) if (is.na(val)) "n/a" else fmt(val)

# common look for all plotly charts
style_plot <- function(p) {
  p |>
    layout(font = list(family = "system-ui, sans-serif", size = 13),
           margin = list(l = 55, r = 20, t = 20, b = 45),
           paper_bgcolor = "rgba(0,0,0,0)", plot_bgcolor = "rgba(0,0,0,0)") |>
    config(displaylogo = FALSE, modeBarButtonsToRemove = c("lasso2d", "select2d"))
}

# Consistent description block under a graph.
# what / how / look are short sentences; extra can hold dynamic text or the event list.
graph_note <- function(what, how = NULL, look = NULL, extra = NULL) {
  div(class = "graph-note",
      p(tags$strong("What it shows. "), what),
      if (!is.null(how))  p(tags$strong("How to read it. "), how),
      if (!is.null(look)) p(tags$strong("What to look for. "), look),
      if (!is.null(extra)) div(class = "graph-note-extra", extra))
}

# ---------------- REGISTRY ----------------
# PANELS = tabs under the map. Each has a scope: "world", "region", "country"
#          (one or several). A panel is a Shiny module: ui(id) + server(id, ctx).
# VIEWS  = alternatives to the map in the big main area (e.g. the bubble chart).
#
# title and order may be named vectors to differ per scope, e.g.
#   title = c(world = "Top 15", region = "Ranking"), order = c(world = 3, region = 2)

panel_registry <- new.env()
view_registry  <- new.env()

register_panel <- function(id, title, scope, ui, server, order = 100) {
  assign(id, list(id = id, title = title, scope = scope, ui = ui,
                  server = server, order = order), envir = panel_registry)
}

register_view <- function(id, title, ui, server, order = 100) {
  assign(id, list(id = id, title = title, ui = ui,
                  server = server, order = order), envir = view_registry)
}

# pick the value for a scope from a possibly-named vector
by_scope <- function(x, scope) {
  if (!is.null(names(x)) && scope %in% names(x)) x[[scope]] else x[[1]]
}

all_panels <- function() mget(ls(panel_registry), envir = panel_registry)

get_panels <- function(scope) {
  ps <- Filter(function(p) scope %in% p$scope, all_panels())
  ps[order(vapply(ps, function(p) by_scope(p$order, scope), numeric(1)))]
}

get_views <- function() {
  vs <- mget(ls(view_registry), envir = view_registry)
  vs[order(vapply(vs, function(v) v$order, numeric(1)))]
}

# Shortcut for a panel that is ONE plotly chart plus a description under it.
#   render = function(ctx) returning a plotly object
#   note   = NULL, a UI element, or function(ctx) returning a UI element (use graph_note())
register_plot_panel <- function(id, title, scope, render, height = "400px",
                                order = 100, note = NULL) {
  force(render); force(height); force(note)
  register_panel(
    id = id, title = title, scope = scope, order = order,
    ui = function(id) tagList(plotlyOutput(NS(id, "plot"), height = height),
                              uiOutput(NS(id, "note"))),
    server = function(id, ctx) {
      moduleServer(id, function(input, output, session) {
        output$plot <- renderPlotly(render(ctx))
        output$note <- renderUI(if (is.function(note)) note(ctx) else note)
      })
    }
  )
}