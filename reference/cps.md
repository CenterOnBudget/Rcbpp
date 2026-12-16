# Toy CPS ASEC microdata

Two toy versions of CPS ASEC microdata with 200 random person
observations:

- In `cps_unzapped`, all variables are exactly as imported from a Stata
  DTA format file, with labels intact.

- In `cps`, all variables are numeric (a "zapped" version of
  `cps_unzapped`).

## Usage

``` r
cps

cps_unzapped
```

## Format

`cps` is a data frame with 200 rows and 8 columns, all numeric:

- h_seq:

  Household/GQ ID

- pppos:

  Person ID

- gestfips:

  State FIPS code

- a_age:

  Age

- prdtrace:

  Race recode

- pehspnon:

  Hispanic origin recode

- ptotval:

  Total person's income

- marsupwt:

  Person weight

`cps_unzapped` is a data frame with 200 rows and 8 columns, exactly as
imported by
[haven::read_dta](https://haven.tidyverse.org/reference/read_dta.html)
from CBPP's datasets library:

- h_seq:

  Household sequence number

- pppos:

  Person ID

- gestfips:

  State FIPS code (labeled)

- a_age:

  Age

- prdtrace:

  Race recode (labeled)

- pehspnon:

  Hispanic origin recode (labeled)

- ptotval:

  Total person's income

- marsupwt:

  Person weight

## Source

U.S. Census Bureau's March 2026 Current Population Survey Annual Social
and Economic Supplement microdata, via CBPP datasets library

## See also

[`zap_stata()`](https://centeronbudget.github.io/Rcbpp/reference/zap_stata.md)

## Examples

``` r
cps
#> # A tibble: 200 × 8
#>    h_seq pppos gestfips a_age prdtrace pehspnon ptotval marsupwt
#>    <dbl> <dbl>    <dbl> <dbl>    <dbl>    <dbl>   <dbl>    <dbl>
#>  1  3656    41       25    34        1        2  222601    4305.
#>  2 86675    42        2    33        4        2   45003     782.
#>  3 20427    42       26    40        1        2    4000    5279.
#>  4 14954    41       39    23        4        2  177054    4830.
#>  5 23610    43       27    30        2        1   30000    5035.
#>  6 35502    42       51     4        2        2       0    4801.
#>  7 69291    41        8    38        1        2  135279    6206.
#>  8 79639    41        6    72        1        1   20220    3603.
#>  9 39066    41       37    85        1        2   19304    4031.
#> 10 43708    43       12    27        1        2   40000    5769.
#> # ℹ 190 more rows

library(haven)
cps_unzapped
#> # A tibble: 200 × 8
#>    h_seq pppos gestfips  a_age prdtrace       pehspnon         ptotval marsupwt
#>    <dbl> <dbl> <dbl+lbl> <dbl> <dbl+lbl>      <dbl+lbl>          <dbl>    <dbl>
#>  1  3656    41 25 [MA]      34 1 [White Only] 2 [Non-Hispanic]  222601    4305.
#>  2 86675    42  2 [AK]      33 4 [Asian Only] 2 [Non-Hispanic]   45003     782.
#>  3 20427    42 26 [MI]      40 1 [White Only] 2 [Non-Hispanic]    4000    5279.
#>  4 14954    41 39 [OH]      23 4 [Asian Only] 2 [Non-Hispanic]  177054    4830.
#>  5 23610    43 27 [MN]      30 2 [Black Only] 1 [Hispanic]       30000    5035.
#>  6 35502    42 51 [VA]       4 2 [Black Only] 2 [Non-Hispanic]       0    4801.
#>  7 69291    41  8 [CO]      38 1 [White Only] 2 [Non-Hispanic]  135279    6206.
#>  8 79639    41  6 [CA]      72 1 [White Only] 1 [Hispanic]       20220    3603.
#>  9 39066    41 37 [NC]      85 1 [White Only] 2 [Non-Hispanic]   19304    4031.
#> 10 43708    43 12 [FL]      27 1 [White Only] 2 [Non-Hispanic]   40000    5769.
#> # ℹ 190 more rows
```
