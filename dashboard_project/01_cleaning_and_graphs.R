# install.packages(c("tidyverse", "countrycode", "gghighlight", "plotly"))
library(tidyverse)
library(countrycode)
library(gghighlight)
library(plotly)

# load data
raw <- read_csv("data/global_health.csv")

glimpse(raw)

# CLEANING
health <- raw |>
  # 2024 is almost empty for spending and healthcare resources
  filter(year < 2024) |>
  mutate(
    # the 2 rows flagged "review" -> NA (not deleted, so other columns stay)
    life_expectancy = if_else(life_expectancy_quality_flag == "review",
                              NA_real_, life_expectancy),

    # World Bank region for the hierarchy / colors / filters
    # Kosovo (XKX) and Channel Islands (CHI) are not matched automatically
    region = countrycode(country_code, origin = "iso3c", destination = "region",
                         custom_match = c(XKX = "Europe & Central Asia",
                                          CHI = "Europe & Central Asia")),

    # log versions for skewed variables (used in scatterplots)
    log_gdp    = log10(gdp_per_capita_usd),
    log_spend  = log10(health_expenditure_per_capita_usd),
    log_pop    = log10(population)
  )

# check: any countries without a region?
health |> filter(is.na(region)) |> distinct(country, country_code)

# cleaning log
cleaning_log <- tibble(
  step = c("Rows removed (year 2024)",
           "Life expectancy values set to NA (flag = review)",
           "Rows without a region"),
  rows_affected = c(nrow(raw) - nrow(health),
                    sum(raw$life_expectancy_quality_flag == "review"),
                    sum(is.na(health$region)))
)
print(cleaning_log)

# share of missing values per variable (after dropping 2024)
health |>
  summarise(across(everything(), ~ mean(is.na(.)))) |>
  pivot_longer(everything(), names_to = "variable", values_to = "share_missing") |>
  arrange(desc(share_missing)) |>
  print(n = Inf)

dir.create("data", showWarnings = FALSE)
write_csv(health, "data/health_clean.csv")