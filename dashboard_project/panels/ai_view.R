# ============================================================
# panels/ai_view.R  -  a VIEW: the AI-generated graph, shown in the big main area
# as its own pill next to "Map", "Animated bubble chart" and "Spending vs. life expectancy".
# (The tabs under the map are hidden while a view is selected.)
#
# Put the image in www/ai_graph.png (the file name is set below).
# If you made an earlier tab version of this graph (panels/ai_panel.R), delete it,
# otherwise the graph appears twice.
# ============================================================

ai_img <- "ai_graph.jpeg"

register_view(
  id = "ai_graph", title = "AI-generated graph", order = 3,

  ui = function(id) {
    tagList(
      span(class = "badge bg-secondary mb-2", "AI-generated"),
      if (file.exists(file.path("www", ai_img))) {
        tags$img(src = ai_img, style = "max-width:85%; height:auto;",
                 alt = "AI-generated graph of health spending per person and life expectancy by region, 2000 and 2023")
      } else {
        div(class = "alert alert-warning",
            paste0("www/", ai_img, " not found. Add the AI-generated graph there and restart the app."))
      },
      graph_note(
        what = paste("An AI-generated graph that answers: how did health spending per person and life expectancy change",
                     "in each world region between 2000 and 2023? Left: life expectancy in 2000 and 2023 for each region.",
                     "Right: health spending per person in the same years."),
        how  = paste("Made with Google Gemini, Nano Banana 3, 16-12-2026 from a table of population-weighted regional averages computed from this dataset;",
                     "the prompts and our checks of the numbers are described in the report (Section 4.5). The graph is a static image,",
                     "so it does not react to the controls."),
        look = paste("Which regions gained the most life expectancy, how that compares with the growth in spending, and that the regions",
                     "with the highest spending gained the least years.",
                     "Spending is in current US dollars, so it also reflects price and exchange-rate changes.")
      )
    )
  },

  server = function(id, ctx) {
    moduleServer(id, function(input, output, session) {})   # static content, nothing to compute
  }
)