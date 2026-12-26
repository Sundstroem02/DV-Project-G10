library(dplyr); library(readr)
health <- read_csv("dashboard_project/data/health_clean.csv")

tab <- health |>
  filter(year %in% c(2000, 2023),
         !is.na(health_expenditure_per_capita_usd), !is.na(life_expectancy),
         !is.na(region)) |>
  group_by(region, year) |>
  summarise(spending_usd = weighted.mean(health_expenditure_per_capita_usd, population),
            life_expectancy = weighted.mean(life_expectancy, population),
            n_countries = n(), .groups = "drop") |>
  mutate(across(c(spending_usd, life_expectancy), ~ round(.x, 1)))

cat(format_csv(tab))
