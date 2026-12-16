# Toy ACS microdata

A toy version of ACS microdata with 200 random person observations.

## Usage

``` r
acs
```

## Format

A data frame 200 rows and 9 columns:

- serialno:

  Household/GQ ID

- sporder:

  Person ID

- state:

  State FIPS code (character)

- agep:

  Age

- rac1p:

  Race recode

- hisp:

  Hispanic origin recode

- pincp:

  Total person's income; use `adjinc` to adjust to constant dollars

- adjinc:

  Adjustment factor for income dollar amounts; 6 implied decimal places

- pwgtp:

  Person weight

## Source

U.S. Census Bureau's 2024 American Community Survey 1-year PUMS, via
CBPP datasets library (parquet format)

## Examples

``` r
acs
#> # A tibble: 200 × 9
#>    serialno      sporder state  agep rac1p  hisp  pincp  adjinc pwgtp
#>    <chr>           <int> <chr> <int> <int> <int>  <int>   <int> <int>
#>  1 2024HU1452384       1 25       27     8    24  97000 1015250   299
#>  2 2024HU0295142       5 06        3     2     1     NA 1015250   226
#>  3 2024HU0413318       5 13       23     2     1  20000 1015250   142
#>  4 2024HU0210018       1 12       65     2     1 102800 1015250   110
#>  5 2024HU0716466       4 25       70     1     1      0 1015250    81
#>  6 2024HU1058416       1 49       53     1     1  13200 1015250   103
#>  7 2024HU0272874       8 06       11     8     2     NA 1015250    60
#>  8 2024HU1364395       2 06       22     9     2   4000 1015250   212
#>  9 2024HU1295336       4 24        0     1     1     NA 1015250   111
#> 10 2024HU0306117       2 04       56     9     1 300000 1015250    61
#> # ℹ 190 more rows
```
