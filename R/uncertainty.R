# Uncertainty-interval primitives.
#
# GBD reports every quantity as a point estimate plus a 95% uncertainty
# interval (lower, upper). Propagating that uncertainty through aggregation
# or comparison requires first converting it to a standard error or
# variance, and eventually back to an interval. These helpers encode that
# round-trip under an indpendent and identical distribution assumption.
#
# Depends on: dplyr, rlang. Requires `z` from constants.R.

library(dplyr)
library(rlang)

# Convert a 95% CI half-width to a standard error.
# SE = (upper - lower) / (2 * z), with z = qnorm(0.975) = 1.96 by default.
se_from_ci <- function(lower, upper, z = qnorm(0.975)) {
  (upper - lower) / (2 * z)
}

# Aggregate point estimates and uncertainty by summing across groups and
# reconstructing a CI via sqrt-of-summed-variances. Appropriate for counts
# (e.g. Deaths, DALYs) where total = sum of group totals and the groups are
# treated as independent. For rates, use pop_weighted_aggregate() instead.
#
# Arguments:
#   df         A data frame with columns `value`, `lower`, `upper` and,
#              optionally, `total_pop`.
#   group_cols Character vector of grouping columns.
#   z          Normal quantile used for the CI round-trip. Default 1.96.
#
# Returns a data frame with one row per group and columns:
#   <group_cols>, value, se_total, lower, upper, total_pop (if present).
total_ci_delta <- function(df, group_cols, z = qnorm(0.975)) {
  has_pop <- "total_pop" %in% names(df)
  out <- df %>%
    mutate(var_x = ((upper - lower) / (2 * z))^2) %>%
    group_by(across(all_of(group_cols))) %>%
    summarise(
      value    = sum(value, na.rm = TRUE),
      se_total = sqrt(sum(var_x, na.rm = TRUE)),
      lower    = value - z * se_total,
      upper    = value + z * se_total,
      total_pop = if (has_pop) sum(total_pop, na.rm = TRUE) else NA_real_,
      .groups  = "drop"
    )
  if (!has_pop) out$total_pop <- NULL
  out
}
