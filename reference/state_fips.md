# State FIPS codes

A dataset containing state FIPS codes along with corresponding state
names and postal abbreviations. State equivalents (U.S. territories,
outlying areas, and Freely Associated States) are included.

## Usage

``` r
state_fips
```

## Format

A data frame with 57 rows and 3 columns:

- state_fips:

  State FIPS code (numeric)

- state_abbrv:

  State postal abbreviation (factor)

- state_name:

  State name (factor)

## Source

<https://www.census.gov/library/reference/code-lists/ansi.html>

## Examples

``` r
state_fips
#> # A tibble: 57 × 3
#>    state_fips state_abbrv state_name          
#>         <dbl> <fct>       <fct>               
#>  1          1 AL          Alabama             
#>  2          2 AK          Alaska              
#>  3          4 AZ          Arizona             
#>  4          5 AR          Arkansas            
#>  5          6 CA          California          
#>  6          8 CO          Colorado            
#>  7          9 CT          Connecticut         
#>  8         10 DE          Delaware            
#>  9         11 DC          District of Columbia
#> 10         12 FL          Florida             
#> # ℹ 47 more rows
```
