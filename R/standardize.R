# Location-name standardization and SDI-category binning.
#
# GBD input files use several naming conventions for the same entity
# (e.g. "Socialist Republic of Viet Nam" vs "Vietnam" vs "VNM"). Consistent
# keys are required for any subsequent population or SDI join to work, so
# these helpers run first in every pipeline.
#
# Depends on: countrycode, dplyr (for case_when).

library(countrycode)
library(dplyr)

# Recognised non-country aggregate labels that must pass through unchanged.
#
# Two kinds of SDI-stratified rows appear in the pipeline and must not be
# conflated, even though the raw GBD download labels them identically.
#
#   GBD-published SDI regions — point estimates downloaded directly from
#       GBD / GBD Foresight for IHME's own SDI quintile regions. They
#       arrive labelled as plain "High SDI", "High-middle SDI", ... (the
#       same strings used as quintile bin labels by sdi_bin()).
#
#   Asia-Pacific SDI aggregates — computed locally by grouping our
#       selected APAC countries by their GBD-2021 SDI quintile and rolling
#       them up with pop_weighted_aggregate() / sum_aggregate(). Labelled
#       "Asia–Pacific High SDI", ... to make them visually distinct.
#
# To keep the two from colliding in downstream joins, the pipeline
# renames the GBD-published rows "High SDI" -> "Global High SDI" (and so
# on) after they're loaded. `rename_global_sdi()` below does that rename;
# `.global_sdi_categories` is the post-rename vocabulary.

.sdi_categories <- c(
  "High SDI", "High-middle SDI", "Middle SDI",
  "Low-middle SDI", "Low SDI", "High-income"
)
.regional_categories <- c(
  "Global", "Asia-Pacific", "Asia–Pacific",
  "Australasia", "South Asia", "Central Asia",
  "East Asia", "Southeast Asia", "Oceania"
)
.global_sdi_categories <- c(
  "Global High SDI", "Global High-middle SDI", "Global Middle SDI",
  "Global Low-middle SDI", "Global Low SDI"
)
.apac_sdi_categories <- c(
  "Asia–Pacific High SDI", "Asia–Pacific High-middle SDI",
  "Asia–Pacific Middle SDI", "Asia–Pacific Low-middle SDI",
  "Asia–Pacific Low SDI"
)

.preprocess_names <- function(x) {
  case_when(
    x == "Democratic Socialist Republic of Sri Lanka" ~ "Sri Lanka",
    x == "Socialist Republic of Viet Nam"             ~ "Vietnam",
    x == "Brunei Darussalam"                          ~ "Brunei",
    x == "Lao People's Democratic Republic"           ~ "Laos",
    x == "Micronesia (Federated States of)"           ~ "Micronesia",
    x == "Myanmar (Burma)"                            ~ "Myanmar",
    x == "Republic of the Union of Myanmar"           ~ "Myanmar",
    TRUE                                              ~ x
  )
}

.is_aggregate <- function(x) {
  x %in% c(.sdi_categories, .regional_categories,
           .global_sdi_categories, .apac_sdi_categories)
}

# Disambiguate GBD-published SDI region rows from locally-aggregated APAC
# rows by prefixing the former with "Global ". Expects a vector of
# location labels; leaves anything that isn't one of the raw GBD SDI
# region strings untouched.
rename_global_sdi <- function(x) {
  mapping <- c(
    "High SDI"        = "Global High SDI",
    "High-middle SDI" = "Global High-middle SDI",
    "Middle SDI"      = "Global Middle SDI",
    "Low-middle SDI"  = "Global Low-middle SDI",
    "Low SDI"         = "Global Low SDI"
  )
  ifelse(x %in% names(mapping), mapping[x], x)
}

# Convert raw location names to ISO3 codes, passing aggregate labels through
# unchanged (SDI groups, HAQI deciles, regions do not have ISO3 codes).
std_iso3 <- function(x) {
  if (is.null(x) || length(x) == 0) {
    stop("Input 'x' cannot be NULL or empty")
  }
  x_pp <- .preprocess_names(x)
  ifelse(
    .is_aggregate(x_pp),
    x_pp,
    ifelse(
      x_pp == "Micronesia",
      "FSM",
      countrycode(x_pp, "country.name", "iso3c")
    )
  )
}

# Canonicalise location names to `countrycode`'s preferred English form.
# Aggregate labels pass through unchanged.
std_loc <- function(x) {
  if (is.null(x) || length(x) == 0) {
    stop("Input 'x' cannot be NULL or empty")
  }
  x_pp <- .preprocess_names(x)
  ifelse(
    .is_aggregate(x_pp),
    x_pp,
    ifelse(
      x_pp == "Micronesia",
      "Micronesia",
      countrycode(x_pp, "country.name", "country.name")
    )
  )
}

# GBD 2021 SDI quintile breaks and labels.
# Break points are the 2021 SDI quantile cut-offs published by IHME.
sdi_breaks <- c(
  0,
  0.46581580319161997,
  0.6188294452454329,
  0.7119746219361235,
  0.8102959891918925,
  1
)
sdi_labels <- c(
  "Low SDI", "Low-middle SDI", "Middle SDI",
  "High-middle SDI", "High SDI"
)

# Assign an SDI quintile label to a numeric SDI value in [0, 1].
sdi_bin <- function(sdi_value) {
  cut(
    sdi_value,
    breaks         = sdi_breaks,
    labels         = sdi_labels,
    include.lowest = TRUE,
    right          = FALSE
  )
}
