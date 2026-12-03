# ============================================================
# panels/relationship_panels.R  -  a VIEW: shown in the big main area, as its own
# pill next to "Map" and "Animated bubble chart" (the tabs under the map are
# hidden while a view is selected).
#
# "Spending vs. life expectancy": each point is one year of one country.
# Thin coloured lines (with 95% bands) are trends fitted per country; the black
# dashed line is one trend fitted to all selected countries together.
# Pick up to 6 countries in the view; a country selected on the map or in the
# sidebar is added automatically and drawn in vermillion.
# ============================================================

# "#0072B2" -> "rgba(0,114,178,0.15)"
hex_alpha <- function(hex, alpha) {
  m <- grDevices::col2rgb(hex)
  sprintf("rgba(%d,%d,%d,%.2f)", m[1, 1], m[2, 1], m[3, 1], alpha)
}

# straight-line fit of y on x with a 95% confidence band; NULL if too little data
fit_line <- function(df) {
  if (nrow(df) < 3 || length(unique(df$x)) < 2) return(NULL)
  m  <- lm(y ~ x, data = df)
  xs <- seq(min(df$x), max(df$x), length.out = 40)
  pr <- predict(m, newdata = data.frame(x = xs), interval = "confidence")
  data.frame(x = xs, fit = pr[, "fit"], lwr = pr[, "lwr"], upr = pr[, "upr"])
}

# slope of the fit: years of life expectancy per tenfold increase in spending (x is log10)
slope_of <- function(df) {
  if (nrow(df) < 3 || length(unique(df$x)) < 2) return(NA_real_)
  unname(coef(lm(y ~ x, data = df))[2])
}

register_view(
  id = "spend_le", title = "Spending vs. life expectancy", order = 2,

  ui = function(id) {
    ns <- NS(id)
    tagList(
      fluidRow(
        column(8, selectizeInput(
          ns("pick"), "Countries to compare (up to 6)",
          choices = countries, selected = intersect(c("Canada", "United States"), countries),
          multiple = TRUE, width = "100%",
          options = list(maxItems = 6, plugins = list("remove_button")))),
        column(4, div(style = "padding-top: 1.9rem;",
                      checkboxInput(ns("pooled"), "Show pooled trend (all selected)", value = TRUE)))
      ),
      plotlyOutput(ns("plot"), height = "520px"),
      uiOutput(ns("note"))
    )
  },

  server = function(id, ctx) {
    moduleServer(id, function(input, output, session) {

      # a country selected on the map / sidebar is added to the comparison
      observeEvent(ctx$country(), {
        sel <- ctx$country()
        if (nzchar(sel) && !(sel %in% input$pick)) {
          updateSelectizeInput(session, "pick", selected = tail(c(input$pick, sel), 6))
        }
      }, ignoreInit = TRUE)

      dat <- reactive({
        health |>
          filter(country %in% input$pick,
                 !is.na(health_expenditure_per_capita_usd),
                 health_expenditure_per_capita_usd > 0,
                 !is.na(life_expectancy)) |>
          mutate(x = log10(health_expenditure_per_capita_usd), y = life_expectancy)
      })

      output$plot <- renderPlotly({
        ps  <- input$pick
        sel <- ctx$country()
        validate(need(length(ps) >= 1, "Pick at least one country above."))
        d <- dat()
        validate(need(nrow(d) > 0, "No spending and life expectancy data for the selected countries."))

        # colours: the selected country is vermillion; the others use other colour-blind-safe colours
        others <- setdiff(ps, sel)
        cols <- setNames(rep_len(c("#0072B2", "#E69F00", "#009E73", "#CC79A7", "#56B4E9"),
                                 length(others)), others)
        if (sel %in% ps) cols[sel] <- col_country
        # marker shapes differ too, so colour is never the only cue
        shapes <- setNames(rep_len(c("circle", "square", "diamond", "triangle-up", "cross", "x"),
                                   length(ps)), ps)

        p <- plot_ly()

        # pooled band first (underneath everything else)
        pooled <- if (isTRUE(input$pooled)) fit_line(d) else NULL
        if (!is.null(pooled)) {
          p <- add_ribbons(p, x = 10^pooled$x, ymin = pooled$lwr, ymax = pooled$upr,
                           fillcolor = "rgba(0,0,0,0.10)", line = list(width = 0),
                           hoverinfo = "none", showlegend = FALSE)
        }

        for (cn in ps) {
          dc <- filter(d, country == cn)
          if (!nrow(dc)) next
          col <- cols[[cn]]
          fit <- fit_line(dc)
          if (!is.null(fit)) {
            p <- p |>
              add_ribbons(x = 10^fit$x, ymin = fit$lwr, ymax = fit$upr,
                          fillcolor = hex_alpha(col, 0.15), line = list(width = 0),
                          hoverinfo = "none", showlegend = FALSE, legendgroup = cn) |>
              add_lines(x = 10^fit$x, y = fit$fit, line = list(color = col, width = 2.5),
                        hoverinfo = "none", showlegend = FALSE, legendgroup = cn)
          }
          p <- add_markers(p, x = dc$health_expenditure_per_capita_usd, y = dc$y,
                           name = cn, legendgroup = cn,
                           marker = list(color = col, size = 9, symbol = shapes[[cn]],
                                         line = list(color = "white", width = 1)),
                           text = paste0("<b>", cn, "</b> (", dc$year, ")",
                                         "<br>Spending: $", prettyNum(round(dc$health_expenditure_per_capita_usd), big.mark = ","),
                                         "<br>Life expectancy: ", round(dc$y, 1), " years"),
                           hoverinfo = "text")
        }

        # pooled line last (on top)
        if (!is.null(pooled)) {
          p <- add_lines(p, x = 10^pooled$x, y = pooled$fit, name = "Pooled trend",
                         line = list(color = "#000000", width = 3, dash = "dash"),
                         hoverinfo = "none")
        }

        p |>
          layout(hovermode = "closest",
                 xaxis = list(type = "log", title = "Health spending per capita (US$, log scale)"),
                 yaxis = list(title = "Life expectancy (years)"),
                 legend = list(orientation = "h", x = 0, y = -0.2)) |>
          style_plot()
      })

      output$note <- renderUI({
        ps <- input$pick
        d  <- dat()
        req(length(ps) >= 1, nrow(d) > 0)

        sl     <- vapply(ps, function(cn) slope_of(filter(d, country == cn)), numeric(1))
        pooled <- slope_of(d)
        fmt    <- function(v) ifelse(is.na(v), "n/a (fewer than 3 years of data)", sprintf("%+.1f years", v))

        slopes <- tagList(
          tags$strong("Trend slopes: change in life expectancy per tenfold increase in spending"),
          tags$ul(
            lapply(ps, function(cn) tags$li(paste0(cn, ": ", fmt(sl[[cn]])))),
            if (length(ps) > 1) tags$li(paste0("Pooled (all selected): ", fmt(pooled)))
          )
        )

        known <- sl[!is.na(sl)]
        flag <- NULL
        if (length(ps) > 1 && !is.na(pooled) && length(known) >= 1 && any(sign(known) != sign(pooled))) {
          flag <- p(tags$strong("Opposite directions. "),
                    "The pooled line slopes the opposite way to at least one country's own line. ",
                    "Comparing different countries mixes differences between countries with change inside each country, ",
                    "so the two views can tell different stories (known as Simpson's paradox).")
        }

        graph_note(
          what = paste("Each point is one year (", yr_min, "\u2013", yr_max, ") of one country: health spending per capita",
                       "(logarithmic scale) against life expectancy. Coloured lines with shaded bands are linear trends fitted",
                       "separately for each country (95% confidence bands); the black dashed line is a single trend fitted to all selected countries together."),
          how  = paste("Pick up to 6 countries above; a country selected on the map or in the sidebar is added automatically and drawn in vermillion.",
                       "Hover over points for the year and values. Lines are straight because the horizontal axis is logarithmic."),
          look = paste("Whether each country's own trend slopes the same way as the pooled trend, how wide the bands are",
                       "(wide band = little data or scattered points), and countries with very different spending but similar life expectancy."),
          extra = tagList(
            slopes, flag,
            p(class = "mb-0", tags$strong("Caution. "),
              "These are associations, not proof of cause. Spending is in current US dollars (not adjusted for inflation), ",
              "so spending and life expectancy both rise with time, and countries differ in many other ways.")
          )
        )
      })
    })
  }
)