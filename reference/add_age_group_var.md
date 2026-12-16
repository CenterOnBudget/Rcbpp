# Add a categorical age group variable to ACS or CPS microdata

`add_age_group_var()` adds a 3-level age group variable to a data frame
of ACS, CPS ASEC, or basic monthly CPS microdata. Levels are:

1.  Under 18

2.  18 to 64

3.  65 and over

## Usage

``` r
add_age_group_var(
  data,
  dataset = c("acs", "cps_asec", "cps_basic"),
  name = "age_group"
)
```

## Arguments

- data:

  A data frame or data frame extension (e.g. a tibble).

- dataset:

  Name of dataset corresponding to `data`, either `"acs"`, `"cps_asec"`,
  or `"cps_basic"`.

- name:

  Name (quoted or unquoted) to give age group variable. Default is
  `"age_group"`.

## Value

An object of the same type as `data`, with a new column for the
race/ethnicity variable.

## Details

For the ACS, years 2005 to present are supported and the required
variable is `agep`. For the CPS ASEC, survey years 1998 to present are
supported and the required variable is `a_age`. For the basic monthly
CPS, years 1998 to present are supported and the required variable is
`prtage`.

## Examples

``` r
library(dplyr)
#> 
#> Attaching package: ‘dplyr’
#> The following objects are masked from ‘package:stats’:
#> 
#>     filter, lag
#> The following objects are masked from ‘package:base’:
#> 
#>     intersect, setdiff, setequal, union

acs |>
  select(agep) |>
  add_age_group_var(dataset = "acs")
#> # A tibble: 200 × 2
#>     agep age_group  
#>    <int> <fct>      
#>  1    27 18 to 64   
#>  2     3 Under 18   
#>  3    23 18 to 64   
#>  4    65 65 and over
#>  5    70 65 and over
#>  6    53 18 to 64   
#>  7    11 Under 18   
#>  8    22 18 to 64   
#>  9     0 Under 18   
#> 10    56 18 to 64   
#> # ℹ 190 more rows

cps |>
  select(a_age) |>
  add_age_group_var(dataset = "cps_asec", name = agecat3)
#> # A tibble: 200 × 2
#>    a_age agecat3    
#>    <dbl> <fct>      
#>  1    34 18 to 64   
#>  2    33 18 to 64   
#>  3    40 18 to 64   
#>  4    23 18 to 64   
#>  5    30 18 to 64   
#>  6     4 Under 18   
#>  7    38 18 to 64   
#>  8    72 65 and over
#>  9    85 65 and over
#> 10    27 18 to 64   
#> # ℹ 190 more rows
```
