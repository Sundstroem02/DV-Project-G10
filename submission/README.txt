Global Health Explorer - Group 10, DV E26
Live dashboard: /home/kraz/Documents/GitHub/DV-Project-G10/submission/report.pdf

Run locally (R 4.x):
1. install.packages(c("shiny","bslib","plotly","tidyverse","countrycode"))
2. Open the src/ folder as the working directory.
3. shiny::runApp()

Cleaning: run 01_cleaning_and_graphs.R to recreate data/health_clean.csv from data/global_health.csv.
Structure: app.R (layout, map, selection), shared.R (data, helpers, registry), panels/ (one file per group of graphs).
