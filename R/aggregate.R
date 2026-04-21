# Population-weighted and count-based aggregation with UI propagation.
#
# GBD values come in two flavours that demand different aggregation rules:
#
#   - Counts (Deaths, DALYs): sum values, sum variances.
#   - Rates (per 100,000): population-weighted mean of values; the
#     corresponding variance for a weighted mean with fixed weights is
#     sum(w_i^2 * var_i) / (sum(w_i))^2, where w_i = total_pop_i.
#
# `smart_aggregate()` dispatches between the two based on the `measure`
# column, matching the `if_else(measure %in% c("Deaths","DALYs"), ...)`
# switch used in the source pipeline.
#
# Input data frame must contain: value, lower, upper, total_pop, measure.
# Grouping columns are passed in via ... (unquoted).
#
# Depends on: dplyr. Requires `z` from constants.R.

library(dplyr)

# Population-weighted mean of a rate, with variance propagated via
# var(weighted mean) = sum(w_i^2 * var_i) / (sum(w_i))^2, w_i = total_pop_i.
pop_weighted_aggregate <- function(df, ..., z = qnorm(0.975)) {
  df %>%
    group_by(...) %>%
    summarise(
      value    = weighted.mean(value, total_pop, na.rm = TRUE),
      var_mean = sum((total_pop^2) * ((upper - lower) / (2 * z))^2,
                     na.rm = TRUE) /
                 (sum(total_pop, na.rm = TRUE)^2),
      se_mean   = sqrt(var_mean),
      lower     = value - z * se_mean,
      upper     = value + z * se_mean,
      total_pop = sum(total_pop, na.rm = TRUE),
      .groups   = "drop"
    ) %>%
    select(-var_mean)
}

# Sum of counts, with variance propagated as sum of variances (groups
# treated as independent).
sum_aggregate <- function(df, ..., z = qnorm(0.975)) {
  df %>%
    group_by(...) %>%
    summarise(
      value    = sum(value, na.rm = TRUE),
      var_mean = sum(((upper - lower) / (2 * z))^2, na.rm = TRUE),
      se_mean   = sqrt(var_mean),
      lower     = value - z * se_mean,
      upper     = value + z * se_mean,
      total_pop = sum(total_pop, na.rm = TRUE),
      .groups   = "drop"
    ) %>%
    select(-var_mean)
}

# Dispatcher: pop-weighted mean for rates ("per 100,000" in measure name),
# sum for counts. Mixed inputs are split, aggregated separately, and stacked.
smart_aggregate <- function(df, ..., z = qnorm(0.975)) {
  rates  <- df %>% filter(grepl("per 100,000", measure))
  counts <- df %>% filter(!grepl("per 100,000", measure))

  bind_rows(
    if (nrow(rates)  > 0) pop_weighted_aggregate(rates,  ..., z = z) else NULL,
    if (nrow(counts) > 0) sum_aggregate(counts,          ..., z = z) else NULL
  )
}
