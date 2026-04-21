# End-to-end worked example.
#
# Sources every function file, loads the synthetic example data, and walks
# through the three workflows the utilities support:
#   (A) Population-weighted aggregation of country rows into SDI groups and
#       an all-APAC total, for both rates and counts.
#   (B) Percent change 1990 -> 2021 for each SDI group, with 95% UI.
#   (C) Locale-name standardization and SDI quintile binning.
#
# Run from the repo root:  Rscript example/example_usage.R

  library(dplyr)
  library(tidyr)
  library(readr)
  library(here)

here::i_am("example/example_usage.R")

# Source in dependency order: constants first, then utilities.
r_files <- c(
  "R/constants.R",
  "R/standardize.R",
  "R/uncertainty.R",
  "R/aggregate.R",
  "R/pct_change.R",
  "R/format.R",
  "R/gbd_inputs.R"
)
for (f in r_files) source(here::here(f))

# Load the synthetic example.
data_path <- here::here("example", "example_data.csv")
data <- read_csv(data_path, show_col_types = FALSE)

cat("Loaded", nrow(data), "rows from", data_path, "\n")
cat("Locations:", n_distinct(data$location_std), "|",
    "Diseases:", n_distinct(data$disease), "|",
    "Measures:", n_distinct(data$measure), "|",
    "Years:", paste(sort(unique(data$year)), collapse = ", "), "\n\n")


# --- (A) Aggregation -------------------------------------------------------
cat("===== (A) Aggregation =====\n")

# Roll country-level rows up to the SDI-group level, using
# smart_aggregate() which picks the right rule per measure.
by_sdi <- smart_aggregate(
  data,
  year, disease, measure, sdi_category
)

cat("SDI-group aggregates (first 4 rows):\n")
by_sdi %>%
  arrange(sdi_category, disease, measure, year) %>%
  head(4) %>%
  print()

# Roll all countries up to a single APAC total.
by_apac <- smart_aggregate(
  data,
  year, disease, measure
) %>%
  mutate(location_std = "Asia-Pacific", .before = 1)

cat("\nAll-APAC aggregates (first 4 rows):\n")
by_apac %>%
  arrange(disease, measure, year) %>%
  head(4) %>%
  print()


# --- (B) Percent change with UI -------------------------------------------
cat("\n===== (B) Percent change 1990 -> 2021 =====\n")

# Compute percent change on the SDI-group aggregates.
pct_sdi <- pct_change_grouped(
  by_sdi,
  start_year = 1990,
  end_year   = 2021,
  group_cols = c("disease", "measure", "sdi_category")
)

cat("Percent change by SDI group (first 6 rows, formatted):\n")
pct_sdi %>%
  mutate(pct_fmt = fmt_pct_ci(pct_change, pct_lower, pct_upper)) %>%
  select(disease, measure, sdi_category, period, pct_fmt) %>%
  arrange(disease, measure, sdi_category) %>%
  head(6) %>%
  print()


# --- (C) Standardization and SDI binning ----------------------------------
cat("\n===== (C) Location and SDI helpers =====\n")

raw_names <- c(
  "Democratic Socialist Republic of Sri Lanka",
  "Socialist Republic of Viet Nam",
  "Japan",
  "High SDI"
)
cat("std_iso3():\n")
print(data.frame(raw = raw_names, iso3 = std_iso3(raw_names)))

cat("\nstd_loc():\n")
print(data.frame(raw = raw_names, loc = std_loc(raw_names)))

cat("\nsdi_bin() for sample SDI values:\n")
print(data.frame(
  sdi = c(0.30, 0.55, 0.68, 0.75, 0.90),
  bin = sdi_bin(c(0.30, 0.55, 0.68, 0.75, 0.90))
))

cat("\nDone.\n")

