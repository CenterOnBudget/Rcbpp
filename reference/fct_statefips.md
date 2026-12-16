# Convert state FIPS codes to a labeled factor

Convert a vector of state FIPS codes into a factor labeled by state name
or postal abbreviation.

## Usage

``` r
fct_statefips(x, labels = c("name", "abbrv"), drop_unused_levels = FALSE)
```

## Arguments

- x:

  A numeric or character vector of state FIPS codes.

- labels:

  Either `"name"`, to use state names for the factor levels (the
  default), or `"abbrv"`, to use state postal abbreviations.

- drop_unused_levels:

  Whether to drop unused levels. If `FALSE`, the default, the levels of
  the resulting factor will include every state and state equivalent.

## Value

A factor.

## See also

[state_fips](https://centeronbudget.github.io/Rcbpp/reference/state_fips.md)
for a dataset containing state FIPS codes, state names, and postal
abbreviations.

## Examples

``` r
fips <- c(1, 6, 11, 48)
fct_statefips(fips)
#> [1] Alabama              California           District of Columbia
#> [4] Texas               
#> 57 Levels: Alabama Alaska Arizona Arkansas California Colorado ... U.S. Virgin Islands

# Drop unused factor levels from the output:
fct_statefips(fips, drop_unused_levels = TRUE)
#> [1] Alabama              California           District of Columbia
#> [4] Texas               
#> Levels: Alabama California District of Columbia Texas

# Character vector elements that can't be coerced to integer will be `NA`.
fips_chr <- c("01", "06", "11", "48", "XYZ")
fct_statefips(fips_chr)
#> Warning: NAs introduced by coercion
#> [1] Alabama              California           District of Columbia
#> [4] Texas                <NA>                
#> 57 Levels: Alabama Alaska Arizona Arkansas California Colorado ... U.S. Virgin Islands
```
