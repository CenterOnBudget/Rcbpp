# Make a race/ethnicity variable

**\[deprecated\]**

This function has been replaced by
[`add_race_eth_var()`](https://centeronbudget.github.io/Rcbpp/reference/add_race_eth_var.md),
a nearly-drop-in replacement, and no longer works.

## Usage

``` r
make_race_eth_var(df, dataset, name = "race_eth")
```

## Arguments

- df:

  Data frame to add race/ethnicity variable to.

- dataset:

  Dataset corresponding to `df`. One of `"acs"`, `"cps_asec"`, or
  `"cps_basic"`.

- name:

  Name to give race/ethnicity variable. Defaults to `"race_eth"`.

## Value

A data frame.

## See also

[`add_race_eth_var()`](https://centeronbudget.github.io/Rcbpp/reference/add_race_eth_var.md)
