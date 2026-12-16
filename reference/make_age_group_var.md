# Make an age group variable

**\[deprecated\]**

This function has been replaced by
[`add_age_group_var()`](https://centeronbudget.github.io/Rcbpp/reference/add_age_group_var.md),
a nearly-drop-in replacement, and no longer works.

## Usage

``` r
make_age_group_var(df, dataset, name = "age_group")
```

## Arguments

- df:

  Data frame to add age group variable to.

- dataset:

  Dataset corresponding to `df`. One of `"acs"`, `"cps_asec"`, or
  `"cps_basic"`.

- name:

  Name to give age group variable. Defaults to `"age_group"`.

## Value

A data frame.

## See also

[`add_age_group_var()`](https://centeronbudget.github.io/Rcbpp/reference/add_age_group_var.md)
