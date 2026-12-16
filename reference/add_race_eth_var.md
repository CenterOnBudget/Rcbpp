# Add a categorical race/ethnicity variable to ACS or CPS microdata

`add_race_eth_var()` adds a 5-level race/ethnicity variable to a data
frame of ACS, CPS ASEC, or basic monthly CPS microdata. Levels are:

1.  White alone, not Latino

2.  Black alone, not Latino

3.  Latino (of any race)

4.  Asian alone, not Latino

5.  Multiracial or another race, not Latino

## Usage

``` r
add_race_eth_var(
  data,
  dataset = c("acs", "cps_asec", "cps_basic"),
  name = "race_eth"
)
```

## Arguments

- data:

  A data frame or data frame extension (e.g. a tibble).

- dataset:

  Name of dataset corresponding to `data`, either `"acs"`, `"cps_asec"`,
  or `"cps_basic"`.

- name:

  Name (quoted or unquoted) to give the race/ethnicity variable. Default
  is `"race_eth"`.

## Value

An object of the same type as `data`, with a new column for the
race/ethnicity variable.

## Details

For the ACS, years 2005 to present are supported and required variables
are `rac1p` and `hisp`. For the CPS ASEC and basic monthly CPS, survey
years 2003 to present are supported and required variables are
`prdtrace` and `pehspnon`.

## Examples

``` r
library(dplyr)

acs |>
  select(rac1p, hisp) |>
  add_race_eth_var(dataset = "acs")
#> # A tibble: 200 × 3
#>    rac1p  hisp race_eth                               
#>    <int> <int> <fct>                                  
#>  1     8    24 Latino (of any race)                   
#>  2     2     1 Black, not Latino                      
#>  3     2     1 Black, not Latino                      
#>  4     2     1 Black, not Latino                      
#>  5     1     1 White, not Latino                      
#>  6     1     1 White, not Latino                      
#>  7     8     2 Latino (of any race)                   
#>  8     9     2 Latino (of any race)                   
#>  9     1     1 White, not Latino                      
#> 10     9     1 Multiracial or another race, not Latino
#> # ℹ 190 more rows

cps |>
  select(prdtrace, pehspnon) |>
  add_race_eth_var(dataset = "cps_asec", name = race_category)
#> # A tibble: 200 × 3
#>    prdtrace pehspnon race_category       
#>       <dbl>    <dbl> <fct>               
#>  1        1        2 White, not Latino   
#>  2        4        2 Asian, not Latino   
#>  3        1        2 White, not Latino   
#>  4        4        2 Asian, not Latino   
#>  5        2        1 Latino (of any race)
#>  6        2        2 Black, not Latino   
#>  7        1        2 White, not Latino   
#>  8        1        1 Latino (of any race)
#>  9        1        2 White, not Latino   
#> 10        1        2 White, not Latino   
#> # ℹ 190 more rows
```
