# gbd-aggr-utils

Focused R utilities for aggregating Global Burden of Disease (GBD)
data and propagating 95% uncertainty intervals through those aggregates.
Extracted from the analysis code behind our APAC CVD manuscript.

The package covers the five core function families shared throughout the
analysis:

1. **Location-name standardization** — so country/region joins don't
   silently drop rows (`std_iso3`, `std_loc`, `sdi_bin`,
   `rename_global_sdi`).
2. **GBD input loaders and joins** — read the two published GHDx files
   (SDI quintiles + projected population), derive `Both` sex, join onto
   analysis data (`load_gbd_sdi`, `join_sdi`, `load_gbd_population`,
   `join_population`).
3. **CI to SE conversion** — the half-width-over-2z identity, once, in
   one place (`se_from_ci`).
4. **Population-weighted aggregation with UI propagation** — the
   rate-vs-count dispatch
   (`pop_weighted_aggregate`, `sum_aggregate`, `smart_aggregate`).
5. **Percent change with delta-method uncertainty**
   (`pct_change_grouped`, plus formatters).

Pipeline, plotting, and paper-specific table-building code is not included.


```r
r_files <- list.files("R", pattern = "\\.R$", full.names = TRUE)
invisible(lapply(r_files, source))
```

Run the worked example:

```bash
Rscript example/example_usage.R
```

### Dependencies
`dplyr`, `tidyr`, `readr`, `rlang`, `tibble`, `readxl`, `countrycode`,
`here`. All on CRAN.

### Project root
The repo ships both an `.Rproj` file and a `.here` sentinel.

Simplest workflow: open `gbd-aggr-utils.Rproj` directly in RStudio.

## The statistical approach

Every GBD row is a point estimate with a symmetric 95% uncertainty
interval. All the propagation below rests on four steps:

### 1. CI → variance
```
var_i = ((upper_i - lower_i) / (2 · z))²     where z = qnorm(0.975) ≈ 1.96
```

### 2. Aggregating counts (Deaths, DALYs)
Sum values, sum variances, rebuild the interval:
```
value   = Σ value_i
SE      = sqrt(Σ var_i)
CI      = value ± z · SE
```
Encoded in `sum_aggregate()`.

### 3. Aggregating rates (per 100,000)
Population-weighted mean; variance of a weighted mean with fixed weights
`w_i = total_pop_i`:
```
value   = (Σ w_i · value_i) / (Σ w_i)
var     = (Σ w_i² · var_i) / (Σ w_i)²
SE      = sqrt(var)
CI      = value ± z · SE
```
Encoded in `pop_weighted_aggregate()`. `smart_aggregate()` dispatches
between this and the count version based on the `measure` name (rates are
identified by the substring `per 100,000`).

### 4. Percent change with UI
Given a start-year aggregate `x₁ ± SE₁` and an end-year aggregate
`x₂ ± SE₂` treated as independent:
```
delta      = x₂ − x₁
SE(delta)  = sqrt(var₁ + var₂)
pct        = 100 · delta / x₁
SE(pct)    = 100 · SE(delta) / |x₁|
CI(pct)    = pct ± z · SE(pct)
```
Encoded in `pct_change_grouped()`. Before computing, rows whose
start-year value falls below a baseline threshold (`t_rate = 0.1` for
rates, `t_count = 10` for counts) are dropped to avoid the percent
change exploding off a near-zero denominator.

## Function reference

### `R/standardize.R`
- `std_iso3(x)` — country name → ISO3 code. Aggregate labels (SDI
  regions, APAC SDI aggregates, WHO regions) pass through unchanged.
- `std_loc(x)` — country name → canonical English form.
- `sdi_bin(sdi_value)` — numeric SDI ∈ [0, 1] → one of five GBD 2021
  quintile labels. Break points are exported as `sdi_breaks` /
  `sdi_labels` for custom use.
- `rename_global_sdi(x)` — prefix raw GBD SDI region labels ("High SDI",
  ...) with "Global " to disambiguate them from the locally-aggregated
  APAC SDI rows ("Asia–Pacific High SDI", ...).

### `R/gbd_inputs.R`
Loaders for the two input files cited in the manuscript. Both files are
downloadable from GHDx; the loaders expect the published schemas.

- `load_gbd_sdi(path)` — read `IHME_GBD_SDI_2021_SDI_QUINTILES_*.XLSX`
  and return `(location_std, sdi_mean_value, sdi_category)`.
- `load_gbd_population(forecast_path, historical_path = NULL,
  forecast_year_from = 2024)` — read
  `IHME_POP_2017_2100_POP_REFERENCE_*.csv` drop subnational rows, harmonise age labels,
  and derive `Both` sex from Male + Female. Returns
  `(location_std, iso3, sex, age, year, total_pop)`.
- `join_sdi(df, sdi_lookup)` — `left_join` by `location_std`.
- `join_population(df, pop_lookup)` — `left_join` by
  `(location_std, sex, age, year)`, mapping `Age-standardized` rows to
  the `All ages` population.

### `R/uncertainty.R`
- `se_from_ci(lower, upper, z = qnorm(0.975))` — one-liner bridge.
- `total_ci_delta(df, group_cols)` — aggregate a data frame of
  `(value, lower, upper)` rows into one row per group using the
  sum-of-variances rule. Returns `value, se_total, lower, upper`.

### `R/aggregate.R`
Expects input columns: `value, lower, upper, total_pop, measure`.
Grouping columns are passed as unquoted `...` args.
- `pop_weighted_aggregate(df, ...)` — for rates.
- `sum_aggregate(df, ...)` — for counts.
- `smart_aggregate(df, ...)` — dispatcher.

### `R/pct_change.R`
- `pct_change_grouped(df, start_year, end_year, group_cols, ...)` —
  returns one row per group with columns
  `period, pct_change, pct_lower, pct_upper`.

### `R/format.R`
- `fmt_ci(val, lo, hi)` → `"123.4 (95% UI: 110.2 to 136.9)"`
- `fmt_pct_ci(pct, lo, hi)` → `"5.2% [95% UI: 3.1 to 7.3]"`
- `format_pct_ci(pct, lo, hi)` → `"5.2 (3.1 to 7.3)"` (compact form used
  in the supplementary tables).

## What's *not* here, and why

- **No pipeline code.** Data source are various GBD results, SDI cutoff,
  projected population, and foresight downloads that all needs cleaning and
  joining using standard SQL practice in R using the tidyverse package


## License

MIT. See `LICENSE`.
