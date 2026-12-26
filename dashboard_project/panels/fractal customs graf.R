register_plot_panel(
  id = "fractal graf",
  title = "Fractal graf (custom graf)",
  scope = c("world", "region", "country"),
  order = 10,
  height = "550px",
  
  render = function(ctx) {
    
    ind <- ctx$ind()
    
    # Get the selected data
    if (ctx$scope() == "country") {
      d <- health |>
        filter(country == ctx$country()) |>
        transmute(
          label = paste(country, year, sep = " - "),
          value = .data[[ind]],
          region = region
        )
    } else {
      d <- ctx$context() |>
        transmute(label = country, value = value, region = region)
    }
    
    # Highest values get the longest branches
    d <- d |>
      filter(is.finite(value)) |>
      arrange(desc(value), label)
    
    n <- nrow(d)
    validate(need(n > 0, "No available data"))
    
    # Calculate opacity
    rng <- range(d$value)
    
    opacity <- if (diff(rng) == 0) {
      rep(1, n)
    } else {
      0.05 + 0.95 * (d$value - rng[1]) / diff(rng)
    }
    
    # Calculate branch positions
    x <- y <- x2 <- y2 <- angle <- len <- numeric(n)
    
    angle[1] <- pi / 2
    len[1] <- 1
    
    for (i in seq_len(n)) {
      
      if (i > 1) {
        parent <- i %/% 2
        
        x[i] <- x2[parent]
        y[i] <- y2[parent]
        
        len[i] <- len[parent] * 0.62
        
        angle[i] <- angle[parent] +
          ifelse(i %% 2 == 0, pi / 2, -pi / 2)
      }
      
      x2[i] <- x[i] + len[i] * cos(angle[i])
      y2[i] <- y[i] + len[i] * sin(angle[i])
    }
    
    # Create interactive Plotly graph
    p <- plot_ly()
    
    for (i in seq_len(n)) {
      
      rgb <- col2rgb(region_cols[[d$region[i]]])
      
      color <- sprintf(
        "rgba(%d,%d,%d,%.4f)",
        rgb[1], rgb[2], rgb[3], opacity[i]
      )
      
      # Hover points along the entire branch
      points <- max(2, ceiling(100 * len[i]))
      
      label <- paste0(
        "<b>", htmltools::htmlEscape(d$label[i]), "</b><br>",
        ind_label(ind), ": ",
        format(round(d$value[i], 2),
               big.mark = ",", trim = TRUE),
        "<extra></extra>"
      )
      
      p <- add_trace(
        p,
        x = seq(x[i], x2[i], length.out = points),
        y = seq(y[i], y2[i], length.out = points),
        type = "scatter",
        mode = "lines",
        line = list(color = color, width = 3),
        hovertemplate = label,
        inherit = FALSE,
        name = d$region[i],
        legendgroup = d$region[i],
        showlegend = !duplicated(d$region)[i]
      )
    }
    
    p |>
      style_plot() |>
      layout(
        hovermode = "closest",
        hoverdistance = 12,
        xaxis = list(visible = FALSE),
        yaxis = list(
          visible = FALSE,
          scaleanchor = "x",
          scaleratio = 1
        ),
        margin = list(l = 10, r = 10, t = 10, b = 10)
      )
  },
  
  note = function(ctx) {
    graph_note(
      what = if (ctx$scope() == "country")
        "Each branch represents one year." else
          "Each branch represents one country.",
      how = paste(
        "Higher values have longer, more opaque branches.",
        "Hover over a branch to see its name and value."
      )
    )
  }
)