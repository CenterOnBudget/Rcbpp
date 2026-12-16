# Categorize a numeric vector according to its weighted sample quantiles

`wt_xtile()` categorizes an input vector by its weighted sample
quantiles. It divides the range of `x` into quantile groups and codes
the values in `x` according to which quantile they fall.

## Usage

``` r
wt_xtile(x, wt, n, probs, na.rm = FALSE, right = TRUE, labels = TRUE)
```

## Arguments

- x:

  A logical or numeric vector.

- wt:

  A numeric vector of frequency weights the same length as `x`. Negative
  weights are not permitted.

- n, probs:

  Either of two arguments may be used to specify the quantiles to be
  produced:

  - `n`: A single integer giving the number of quantiles.

  - `probs`: A numeric vector of probabilities with values greater than
    0 and less than 1.

- na.rm:

  Should cases with `NA` values in `x` or `wt` be removed?

- right:

  Should the quantile groups be closed on the right (and open on the
  left)? If `FALSE`, vice versa.

- labels:

  Either `TRUE`, `FALSE`, or a character vector of labels for the
  resulting factor levels. If `TRUE`, the labels will be of the form
  "(a, b\]" (or "\[a, b)" if `right = FALSE`) where a and b are
  percentile values in the same form as the names attribute returned by
  [`stats::quantile()`](https://rdrr.io/r/stats/quantile.html).

## Value

A factor, unless `labels = FALSE` which results in an integer vector.

## Details

Quantile values are computed by
[`wt_quantile()`](https://centeronbudget.github.io/Rcbpp/reference/wt_stats.md).

`wt_xtile()` with `right = TRUE` produces the categories

\$\$(−∞, x\_{\[p_1\]}\], (x\_{\[p_1\]}, x\_{\[p_2\]}\], ...,
(x\_{\[p\_{m-2}\]}, x\_{\[p\_{m-1}\]}\], (x\_{\[p\_{m-1}\]}, +∞\]\$\$

where \\m\\ is the number of quantiles given by the \\p\\th percentiles.

Quantiles are not always unique. When two (or more) percentiles are the
same, they are given the lower category number. This matches the
behavior of Stata's `xtile` (StataCorp 2025).

## References

StataCorp (2025) pctile — Create variable containing percentiles, Stata
18 Base Reference Manual, College Station, TX: Stata Press.

## See also

[`wt_quantile()`](https://centeronbudget.github.io/Rcbpp/reference/wt_stats.md)

## Examples

``` r
library(dplyr)

cps |>
  mutate(
    ptotval_quantile = wt_xtile(
      ptotval,
      w = marsupwt,
      probs = seq(0.1, 0.9, 0.1)
    )
  ) |>
  select(ptotval, ptotval_quantile)
#> # A tibble: 200 × 2
#>    ptotval ptotval_quantile
#>      <dbl> <fct>           
#>  1  222601 (90%, 100%]     
#>  2   45003 (60%, 70%]      
#>  3    4000 (20%, 30%]      
#>  4  177054 (90%, 100%]     
#>  5   30000 (40%, 50%]      
#>  6       0 (0%, 10%]       
#>  7  135279 (90%, 100%]     
#>  8   20220 (30%, 40%]      
#>  9   19304 (30%, 40%]      
#> 10   40000 (50%, 60%]      
#> # ℹ 190 more rows

# Provide your own labels
cps |>
  mutate(
    ptotval_quantile = wt_xtile(
      ptotval,
      w = marsupwt,
      probs = c(0.2, 0.8),
      labels = c("Bottom 20%", "Middle 60%", "Top 20%")
    )
  ) |>
  select(ptotval, ptotval_quantile)
#> # A tibble: 200 × 2
#>    ptotval ptotval_quantile
#>      <dbl> <fct>           
#>  1  222601 Top 20%         
#>  2   45003 Middle 60%      
#>  3    4000 Middle 60%      
#>  4  177054 Top 20%         
#>  5   30000 Middle 60%      
#>  6       0 Bottom 20%      
#>  7  135279 Top 20%         
#>  8   20220 Middle 60%      
#>  9   19304 Middle 60%      
#> 10   40000 Middle 60%      
#> # ℹ 190 more rows
```
