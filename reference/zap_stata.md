# Remove all Stata dataset attributes from a data frame

`zap_stata()` removes all Stata attributes from a data frame returned by
[`haven::read_dta()`](https://haven.tidyverse.org/reference/read_dta.html).
Specifically, it:

- Removes variable labels, value labels, format attributes, and display
  width attributes from all variables

- Removes dataset label and notes

- Converts all tagged missing values to regular R `NA`

## Usage

``` r
zap_stata(data, df = deprecated())
```

## Arguments

- data:

  A data frame or data frame extension (e.g. a tibble).

- df:

  **\[deprecated\]** Use of `df` is now deprecated; please use `data`
  instead.

## Value

The input data frame sans Stata attributes.

## See also

[`haven::zap_meta()`](https://haven.tidyverse.org/reference/zap_meta.html),
[`haven::zap_label()`](https://haven.tidyverse.org/reference/zap_label.html)

## Examples

``` r
library(haven)

# The built-in dataset `cps_unzapped` has Stata attributes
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
attr(cps_unzapped, "label")
#> [1] "Dataset created 2026-10-05."

# Remove them all:
cps_zapped <- zap_stata(cps_unzapped)
cps_zapped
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
attr(cps_zapped, "label")
#> NULL
```
