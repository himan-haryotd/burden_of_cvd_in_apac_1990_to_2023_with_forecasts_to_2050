# Global constants used across the utility functions.
#
# `z` is the two-sided 95% normal quantile (~1.96) used to convert between
# confidence intervals and standard errors under a symmetric-CI assumption.
# GBD publishes 95% uncertainty intervals, so this is the default.

z <- qnorm(0.975)
