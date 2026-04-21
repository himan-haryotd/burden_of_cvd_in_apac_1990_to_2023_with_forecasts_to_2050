# Load the two GBD-published input files used by the manuscript analysis:
#
#   1. IHME GBD 2021 SDI quintiles (XLSX, from GHDx).
#   2. IHME projected population 2017-2100 (CSV, from GHDx).
#
# Both files can be downloaded directly from GHDx by anyone and are cited
# in the manuscript. The loaders expect the published schemas unchanged;
# they standardize location names, drop subnational rows, bin SDI values
# into quintiles, and derive "Both" sex from Male + Female for population.
#
# Depends on: dplyr, tibble, readxl. Requires std_iso3(), std_loc(),
# sdi_bin(), sdi_breaks, sdi_labels from standardize.R.

library(dplyr)
library(tibble)
library(readxl)

# Subnational `location_id`s that GBD includes in both the SDI and
# population files but which cause duplicate joins at the country level.
# Extracted from update_masterdata.R.
.gbd_subnational_ids <- c(4741, 4742, 44850, 44851, 537)

# Regex used to drop subnational rows in the projected-population file
# that have no `location_id` to filter on.
.subnational_name_pattern <- paste(
  "Province", "Prefecture", "Inner Mongolia", "Hong Kong SAR", "Macao SAR",
  "Tibet", "Region", "District", "Territory", "State",
  sep = "|"
)

# Map from the IHME projected-population `age_group_name` vocabulary to
# the GBD masterdata `age` vocabulary.
.pop_age_lookup <- tribble(
  ~age_group_name,   ~age,
  "Early Neonatal",  "0-6 days",
  "Late Neonatal",   "7-27 days",
  "Post Neonatal",   "28-364 days",
  "1 to 4",          "1-4 years",
  "5 to 9",          "5-9 years",
  "10 to 14",        "10-14 years",
  "15 to 19",        "15-19 years",
  "20 to 24",        "20-24 years",
  "25 to 29",        "25-29 years",
  "30 to 34",        "30-34 years",
  "35 to 39",        "35-39 years",
  "40 to 44",        "40-44 years",
  "45 to 49",        "45-49 years",
  "50 to 54",        "50-54 years",
  "55 to 59",        "55-59 years",
  "60 to 64",        "60-64 years",
  "65 to 69",        "65-69 years",
  "70 to 74",        "70-74 years",
  "75 to 79",        "75-79 years",
  "80 to 84",        "80-84 years",
  "85 to 89",        "85-89 years",
  "90 to 94",        "90-94 years",
  "95 plus",         "95+ years",
  "All Ages",        "All ages"
)


# ---- SDI --------------------------------------------------------------------

# Load the GBD 2021 SDI quintiles XLSX, drop subnational rows, canonicalize
# location names, and bin numeric SDI into the five GBD quintile labels.
#
# Returns a data frame with columns:
#   location_std, sdi_mean_value, sdi_category
#
# Source file: IHME_GBD_SDI_2021_SDI_QUINTILES_Y2024M05D16.XLSX
# from GHDx.
load_gbd_sdi <- function(path) {
  raw <- readxl::read_xlsx(path)
  sdi <- raw %>%
    filter(!location_id %in% .gbd_subnational_ids) %>%
    mutate(
      iso3         = std_iso3(location),
      location_std = std_loc(location)
    ) %>%
    filter(!is.na(iso3)) %>%
    arrange(sdi_mean_value) %>%
    mutate(
      sdi_category = dplyr::case_when(
        location_std == "Global" ~ "Global",
        TRUE ~ as.character(sdi_bin(sdi_mean_value))
      )
    ) %>%
    select(location_std, sdi_mean_value, sdi_category)

  # Collapse duplicates that can arise when std_loc maps several raw
  # names to the same canonical one (rare, but observed in practice).
  dups <- sdi %>% group_by(location_std) %>% filter(n() > 1) %>% ungroup()
  if (nrow(dups) > 0) {
    sdi <- sdi %>%
      group_by(location_std) %>%
      summarise(
        sdi_mean_value = mean(sdi_mean_value, na.rm = TRUE),
        sdi_category   = first(sdi_category),
        .groups = "drop"
      )
  }
  sdi
}

# Attach SDI metadata to a data frame by location_std.
join_sdi <- function(df, sdi_lookup) {
  stopifnot("location_std" %in% names(df))
  left_join(df, sdi_lookup, by = "location_std")
}


# ---- Population -------------------------------------------------------------

# Internal: load and canonicalize the historical population extract. The
# GBD results export has columns (location, sex, age, year, val).
.load_pop_historical <- function(path) {
  read.csv(path) %>%
    mutate(
      iso3         = std_iso3(location),
      location_std = std_loc(location)
    ) %>%
    filter(!is.na(location_std)) %>%
    rename(total_pop = val) %>%
    select(location_std, iso3, sex, age, year, total_pop)
}

# Internal: load and canonicalize the projected-population file. Columns
# are (location_id, location_name, sex, age_group_name, year_id, val).
.load_pop_forecast <- function(path, year_from = 2024) {
  read.csv(path) %>%
    filter(year_id >= year_from) %>%
    filter(!location_id %in% .gbd_subnational_ids) %>%
    filter(!grepl(.subnational_name_pattern,
                  location_name, ignore.case = FALSE)) %>%
    mutate(
      iso3         = std_iso3(location_name),
      location_std = std_loc(location_name)
    ) %>%
    filter(!is.na(iso3)) %>%
    left_join(.pop_age_lookup, by = "age_group_name") %>%
    filter(!is.na(age)) %>%
    rename(
      year      = year_id,
      total_pop = val
    ) %>%
    select(location_std, iso3, sex, age, year, total_pop)
}

# Load the GBD projected-population file, optionally combined with an
# historical extract. Derives "Both" sex by summing Male + Female, and
# normalizes the "All Ages" label to "All ages".
#
# Arguments:
#   historical_path     Optional path to an IHME GBD results CSV with
#                       columns (location, sex, age, year, val). If NULL,
#                       only forecast data are returned.
#   forecast_path       Path to IHME_POP_2017_2100_POP_REFERENCE_*.csv.
#   forecast_year_from  First forecast year to keep. Default 2024 matches
#                       update_masterdata.R's 1990-2023 historical +
#                       2024-2100 forecast split.
#
# Returns a data frame with columns:
#   location_std, iso3, sex, age, year, total_pop
# for sex in {Male, Female, Both} and age in the GBD age vocabulary
# (including "All ages").
load_gbd_population <- function(forecast_path,
                                historical_path    = NULL,
                                forecast_year_from = 2024) {

  pop <- .load_pop_forecast(forecast_path, year_from = forecast_year_from)
  if (!is.null(historical_path)) {
    pop <- bind_rows(.load_pop_historical(historical_path), pop)
  }

  # Normalize the "All Ages" label from the forecast file.
  pop <- pop %>%
    mutate(age = if_else(age == "All Ages", "All ages", age))

  # Derive "Both" sex from Male + Female.
  pop_both <- pop %>%
    filter(sex %in% c("Male", "Female")) %>%
    group_by(location_std, iso3, age, year) %>%
    summarise(total_pop = sum(total_pop, na.rm = TRUE), .groups = "drop") %>%
    mutate(sex = "Both")

  pop <- bind_rows(pop, pop_both)

  # Defensive dedup: the upstream files occasionally carry near-duplicate
  # rows that differ only by floating-point precision. Collapse them.
  key <- c("location_std", "iso3", "age", "sex", "year")
  pop %>%
    group_by(across(all_of(key))) %>%
    summarise(total_pop = mean(total_pop, na.rm = TRUE), .groups = "drop")
}

# Attach population to a data frame. The input is expected to carry
# (location_std, sex, age, year); for rows marked "Age-standardized" the
# corresponding "All ages" population is used, matching the convention
# of the published analysis.
join_population <- function(df, pop_lookup) {
  stopifnot(all(c("location_std", "sex", "age", "year") %in% names(df)))

  df %>%
    mutate(age_for_pop = if_else(age == "Age-standardized", "All ages", age)) %>%
    left_join(
      pop_lookup %>% select(location_std, sex, age, year, total_pop),
      by = c("location_std", "sex", "age_for_pop" = "age", "year")
    ) %>%
    select(-age_for_pop)
}
