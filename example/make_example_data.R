# Generate a small synthetic GBD-shaped dataset for the worked example.
#
# This is fake data that matches the shape the utility functions expect:
# one row per (location, year, disease, measure) cell, with a point estimate,
# 95% UI bounds, population, and SDI metadata. Values are drawn from sensible
# ranges but have no real epidemiological meaning.
#
# Run from the repo root:  Rscript example/make_example_data.R

set.seed(42)

library(dplyr)
library(tidyr)
library(here)

# Force `here` to anchor on this repo, not any outer project that might be
# active in RStudio.
here::i_am("example/make_example_data.R")

locations <- tibble::tribble(
  ~location_std,   ~sdi_category,       ~base_pop,
  "Japan",         "High SDI",           125e6,
  "South Korea",   "High SDI",            52e6,
  "Australia",     "High SDI",            26e6,
  "China",         "High-middle SDI",   1410e6,
  "Thailand",      "High-middle SDI",     70e6,
  "Vietnam",       "Middle SDI",          98e6,
  "Philippines",   "Middle SDI",         115e6,
  "Indonesia",     "Low-middle SDI",     275e6,
  "Bangladesh",    "Low-middle SDI",     170e6,
  "Nepal",         "Low SDI",             30e6
)

diseases <- c("Ischemic heart disease", "Stroke",
              "Hypertensive heart disease", "Rheumatic heart disease")

measures <- tibble::tribble(
  ~measure,                 ~is_rate, ~base,
  "DALYs per 100,000",       TRUE,    3200,
  "Deaths per 100,000",      TRUE,     190,
  "DALYs",                   FALSE,  250000,
  "Deaths",                  FALSE,    9500
)

years <- c(1990, 2021)

grid <- expand_grid(
  locations,
  disease = diseases,
  measures,
  year    = years
)

# Disease-specific severity multipliers so totals look plausible.
disease_mult <- c(
  "Ischemic heart disease"     = 1.00,
  "Stroke"                     = 0.85,
  "Hypertensive heart disease" = 0.35,
  "Rheumatic heart disease"    = 0.20
)

# SDI-level multipliers: lower SDI -> higher CVD rates & counts.
sdi_mult <- c(
  "High SDI"        = 0.65,
  "High-middle SDI" = 1.00,
  "Middle SDI"      = 1.25,
  "Low-middle SDI"  = 1.40,
  "Low SDI"         = 1.55
)

# Secular trend: rates fall 1990->2021; counts rise (population growth).
year_rate_mult   <- c(`1990` = 1.35, `2021` = 1.00)
year_count_mult  <- c(`1990` = 0.70, `2021` = 1.00)
pop_growth       <- c(`1990` = 0.70, `2021` = 1.00)

data <- grid %>%
  mutate(
    pop_mult = pop_growth[as.character(year)],
    total_pop = round(base_pop * pop_mult),
    d_mult    = disease_mult[disease],
    s_mult    = sdi_mult[sdi_category],
    y_mult    = if_else(is_rate,
                        year_rate_mult[as.character(year)],
                        year_count_mult[as.character(year)]),
    mean_val  = base * d_mult * s_mult * y_mult,
    noise     = rnorm(n(), mean = 1, sd = 0.05),
    value     = mean_val * noise,
    ui_width_frac = runif(n(), 0.15, 0.35),
    lower     = pmax(value * (1 - ui_width_frac / 2), 0),
    upper     = value * (1 + ui_width_frac / 2)
  ) %>%
  mutate(
    age = "Age-standardized",
    sex = "Both"
  ) %>%
  select(location_std, sdi_category, year, disease, measure,
         age, sex, value, lower, upper, total_pop)

# Round nicely: integer counts, 1-dp rates.
data <- data %>%
  mutate(
    value = if_else(grepl("per 100,000", measure),
                    round(value, 1),
                    round(value)),
    lower = if_else(grepl("per 100,000", measure),
                    round(lower, 1),
                    round(lower)),
    upper = if_else(grepl("per 100,000", measure),
                    round(upper, 1),
                    round(upper))
  )

# Anchor the output path via here::here() so the script works from any
# launch context (RStudio, Rscript, sourced from a sub-directory).
out <- here::here("example", "example_data.csv")

write.csv(data, out, row.names = FALSE)
cat("Wrote", nrow(data), "rows to", out, "\n")
