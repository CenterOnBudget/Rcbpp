# Create paths to files in a synced datasets library

**\[deprecated\]**

These functions have been deprecated and no longer work. Instead, please
use
[`sp_data_path()`](https://centeronbudget.github.io/Rcbpp/reference/sp_path.md)
to construct paths to datasets within the library.

## Usage

``` r
sp_acs(y, f)

sp_cps_asec(y, f)

sp_cps_basic(y, m, f)
```

## Arguments

- y:

  One or more years.

- f:

  Format of data. One of `"csv"`, `"dta"`, or `"parquet"`.

- m:

  One or more months (specified numerically).

## See also

[`sp_data_path()`](https://centeronbudget.github.io/Rcbpp/reference/sp_path.md)
