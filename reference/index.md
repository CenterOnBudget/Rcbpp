# Package index

## Weighted statistics

- [`wt_sum()`](https://centeronbudget.github.io/Rcbpp/reference/wt_stats.md)
  [`wt_mean()`](https://centeronbudget.github.io/Rcbpp/reference/wt_stats.md)
  [`wt_median()`](https://centeronbudget.github.io/Rcbpp/reference/wt_stats.md)
  [`wt_quantile()`](https://centeronbudget.github.io/Rcbpp/reference/wt_stats.md)
  [`wt_quantile_df()`](https://centeronbudget.github.io/Rcbpp/reference/wt_stats.md)
  : Compute weighted summary statistics
- [`wt_xtile()`](https://centeronbudget.github.io/Rcbpp/reference/wt_xtile.md)
  : Categorize a numeric vector according to its weighted sample
  quantiles

## Synced file paths

- [`sp_path()`](https://centeronbudget.github.io/Rcbpp/reference/sp_path.md)
  [`sp_data_path()`](https://centeronbudget.github.io/Rcbpp/reference/sp_path.md)
  [`od_path()`](https://centeronbudget.github.io/Rcbpp/reference/sp_path.md)
  : Create a path within synced SharePoint and OneDrive directories

## FIPS code helpers

- [`fct_statefips()`](https://centeronbudget.github.io/Rcbpp/reference/fct_statefips.md)
  : Convert state FIPS codes to a labeled factor
- [`state_fips`](https://centeronbudget.github.io/Rcbpp/reference/state_fips.md)
  : State FIPS codes

## Stata helpers

- [`do_stata()`](https://centeronbudget.github.io/Rcbpp/reference/do_stata.md)
  : Run a Stata .do file in batch mode
- [`zap_stata()`](https://centeronbudget.github.io/Rcbpp/reference/zap_stata.md)
  : Remove all Stata dataset attributes from a data frame

## ACS and CPS microdata utilities

- [`add_age_group_var()`](https://centeronbudget.github.io/Rcbpp/reference/add_age_group_var.md)
  : Add a categorical age group variable to ACS or CPS microdata
- [`add_race_eth_var()`](https://centeronbudget.github.io/Rcbpp/reference/add_race_eth_var.md)
  : Add a categorical race/ethnicity variable to ACS or CPS microdata

## Built-in datasets

- [`acs`](https://centeronbudget.github.io/Rcbpp/reference/acs.md) : Toy
  ACS microdata
- [`cpi_u_rs`](https://centeronbudget.github.io/Rcbpp/reference/cpi_u_rs.md)
  : CPI-U-RS
- [`cps`](https://centeronbudget.github.io/Rcbpp/reference/cps.md)
  [`cps_unzapped`](https://centeronbudget.github.io/Rcbpp/reference/cps.md)
  : Toy CPS ASEC microdata
- [`state_fips`](https://centeronbudget.github.io/Rcbpp/reference/state_fips.md)
  : State FIPS codes

## Deprecated functions

- [`make_age_group_var()`](https://centeronbudget.github.io/Rcbpp/reference/make_age_group_var.md)
  **\[deprecated\]** : Make an age group variable

- [`make_race_eth_var()`](https://centeronbudget.github.io/Rcbpp/reference/make_race_eth_var.md)
  **\[deprecated\]** : Make a race/ethnicity variable

- [`sp_acs()`](https://centeronbudget.github.io/Rcbpp/reference/sp_data.md)
  [`sp_cps_asec()`](https://centeronbudget.github.io/Rcbpp/reference/sp_data.md)
  [`sp_cps_basic()`](https://centeronbudget.github.io/Rcbpp/reference/sp_data.md)
  **\[deprecated\]** : Create paths to files in a synced datasets
  library

- [`stata_exe()`](https://centeronbudget.github.io/Rcbpp/reference/stata_exe.md)
  **\[deprecated\]** :

  Install the path to your Stata executable in your `.Renviron` file
