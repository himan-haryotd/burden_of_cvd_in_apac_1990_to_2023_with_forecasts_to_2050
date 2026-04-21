# Formatting helpers for values and percent changes with 95% UI.
#
# Match the strings used in the published supplementary tables.

fmt_rate <- function(x, digits = 1) {
  format(round(x, digits), big.mark = ",", nsmall = digits)
}

fmt_pct <- function(x, digits = 1) {
  sprintf(paste0("%.", digits, "f"), x)
}

# "123.4 (95% UI: 110.2 to 136.9)"
fmt_ci <- function(val, lo, hi, digits = 1) {
  paste0(
    fmt_rate(val, digits),
    " (95% UI: ", fmt_rate(lo, digits),
    " to ",        fmt_rate(hi, digits), ")"
  )
}

# "5.2% [95% UI: 3.1 to 7.3]"
fmt_pct_ci <- function(pct, lo, hi, digits = 1) {
  paste0(
    fmt_pct(pct, digits), "% [95% UI: ",
    fmt_pct(lo,  digits), " to ",
    fmt_pct(hi,  digits), "]"
  )
}

# Compact form used in supplementary_tables_2023.Rmd: "5.2 (3.1 to 7.3)".
format_pct_ci <- function(pct, lo, hi, digits = 1) {
  sprintf(
    paste0("%.", digits, "f (%.", digits, "f to %.", digits, "f)"),
    pct, lo, hi
  )
}
