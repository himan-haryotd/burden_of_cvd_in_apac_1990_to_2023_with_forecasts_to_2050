# Percent-change calculator with delta-method uncertainty propagation.
#
# Expects ONE ROW per (group, year).
#
# Given pre-aggregated endpoints (x_start +/- SE_start, x_end +/- SE_end)
# treated as independent:
#     var_t      = ((upper_t - lower_t) / (2z))^2
#     delta      = end - start
#     SE(delta)  = sqrt(var_start + var_end)
#     pct_change = 100 * delta / start
#     SE(pct)    = 100 * SE(delta) / |start|
#     pct CI     = pct_change +/- z * SE(pct)
#
# Rows whose start-year value falls below a baseline threshold are dropped
# to avoid exploding percent changes off a near-zero denominator, matching
# the t_rate / t_count filters in the source.
#
# Depends on: dplyr, tidyr. Requires `z` from constants.R.

library(dplyr)
library(tidyr)

# Compute percent change between two years with uncertainty.
#
# Arguments:
#   df         Long-format data frame with columns:
#                year, value, lower, upper
#              plus whatever columns name the stratum (disease, sdi_category,
#              location_std, sex, measure, ...).
#              Must already be aggregated to one row per (group, year);
#              extra rows per group will cause pivot_wider to fail.
#   start_year Numeric, baseline year.
#   end_year   Numeric, comparison year.
#   group_cols Character vector of stratum columns, e.g.
#                c("disease", "measure", "sdi_category").
#   t_rate     Baseline threshold for rate measures (dropped if
#              start < t_rate). Default 0.1.
#   t_count    Baseline threshold for count measures. Default 10.
#   rate_pattern Regex identifying rate measures. Defaults to "per 100,000".
#   z          Normal quantile for the CI round-trip. Default 1.96.
#
# Returns a data frame with columns:
#   <group_cols>, period, pct_change, pct_lower, pct_upper
pct_change_grouped <- function(df,
                               start_year,
                               end_year,
                               group_cols,
                               t_rate       = 0.1,
                               t_count      = 10,
                               rate_pattern = "per 100,000",
                               z            = qnorm(0.975)) {

  stopifnot(is.character(group_cols), length(group_cols) >= 1)

  # 1. Two-year slice; 2. CI to variance; 3. pivot wide by year.
  df_wide <- df %>%
    filter(year %in% c(start_year, end_year)) %>%
    mutate(var_x = ((upper - lower) / (2 * z))^2) %>%
    select(all_of(c(group_cols, "year")), value, var_x) %>%
    pivot_wider(
      names_from  = year,
      values_from = c(value, var_x),
      names_glue  = "{.value}_{year}"
    )

  start_val <- paste0("value_", start_year)
  end_val   <- paste0("value_", end_year)
  start_var <- paste0("var_x_", start_year)
  end_var   <- paste0("var_x_", end_year)

  missing <- setdiff(c(start_val, end_val, start_var, end_var), names(df_wide))
  if (length(missing) > 0) {
    stop("pct_change_grouped: missing expected columns after pivot: ",
         paste(missing, collapse = ", "),
         ". Check that both years have exactly one row per group.")
  }

  # 4. Baseline threshold filter. If df has a `measure` column we use the
  #    rate_pattern regex to pick t_rate vs t_count per row; otherwise
  #    t_rate applies uniformly.
  if ("measure" %in% group_cols) {
    df_wide <- df_wide %>%
      mutate(
        threshold = if_else(grepl(rate_pattern, measure), t_rate, t_count)
      ) %>%
      filter(.data[[start_val]] >= threshold) %>%
      select(-threshold)
  } else {
    df_wide <- df_wide %>% filter(.data[[start_val]] >= t_rate)
  }

  # 5. Percent change plus delta-method uncertainty.
  df_wide %>%
    mutate(
      delta      = .data[[end_val]] - .data[[start_val]],
      se_delta   = sqrt(.data[[start_var]] + .data[[end_var]]),
      pct_change = delta / .data[[start_val]] * 100,
      se_pct     = se_delta / abs(.data[[start_val]]) * 100,
      pct_lower  = pct_change - z * se_pct,
      pct_upper  = pct_change + z * se_pct,
      period     = paste0(start_year, "-", end_year)
    ) %>%
    select(all_of(group_cols), period, pct_change, pct_lower, pct_upper)
}
