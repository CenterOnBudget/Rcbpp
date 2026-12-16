# Compute weighted summary statistics

- `wt_mean()` produces the weighted arithmetic mean.

- `wt_sum()` produces the weighted sum.

- `wt_median()` is a simple wrapper around `wt_quantile()` that produces
  the median.

- `wt_quantile()` and `wt_quantiles_df()` produce weighted sample
  quantiles corresponding to the given probabilities or, alternatively,
  number of quantiles.

## Usage

``` r
wt_sum(x, wt, na.rm = FALSE)

wt_mean(x, wt, na.rm = FALSE)

wt_median(x, wt, na.rm = FALSE)

wt_quantile(x, wt, n, probs, na.rm = FALSE, names = TRUE)

wt_quantile_df(x, wt, n, probs, na.rm = FALSE, names = TRUE)
```

## Arguments

- x:

  A logical or numeric vector.

- wt:

  A numeric vector of frequency weights the same length as `x`. Negative
  weights are not permitted.

- na.rm:

  Should cases with `NA` values in `x` or `wt` be removed?

- n, probs:

  Either of two arguments may be used to specify the quantiles to be
  produced:

  - `n`: A single integer giving the number of quantiles.

  - `probs`: A numeric vector of probabilities with values greater than
    0 and less than 1.

- names:

  Either `TRUE`, `FALSE`, or a function or formula to transform the
  probabilities into a vector of names. If `TRUE`, the result will have
  names of same form as the names attribute returned by
  [`stats::quantile()`](https://rdrr.io/r/stats/quantile.html).

## Value

- `wt_sum()`, `wt_mean()`, and `wt_median()`: A numeric vector of length
  one.

- `wt_quantile()`: When the `n` argument is used, a numeric vector of
  length `n - 1`. When the `probs` argument is used, a numeric vector of
  length `length(probs)`.

- `wt_quantile_df()`: A tibble with two columns: `prob` for the
  probability and `val` for the sample quantile of `x` corresponding to
  `prob`.

## Details

With `na.rm = TRUE`, only complete cases of `x` and `wt` are included in
the calculation. This matches the behavior of
collapse::fast-statistical-functions and `collapse::fquantile()`, and
deviates from the behavior of
[`stats::weighted.mean()`](https://rdrr.io/r/stats/weighted.mean.html)
which always produces `NA` if there are any missing weights.

Quantiles are computed using the type 2 quantile algorithm described in
Hyndman and Fan (1996), which is Stata's default formula for
percentiles.

## References

Hyndman, R. J. and Fan, Y. (1996) Sample quantiles in statistical
packages, American Statistician 50, 361–365. doi:10.2307/2684934.

StataCorp (2025) pctile — Create variable containing percentiles, Stata
18 Base Reference Manual, College Station, TX: Stata Press.

## Examples

``` r
library(dplyr)

cps |>
  summarize(
    mean = wt_mean(ptotval, wt = marsupwt),
    median = wt_median(ptotval, wt = marsupwt),
    p75 = wt_quantile(ptotval, wt = marsupwt, probs = 0.75)
  )
#> # A tibble: 1 × 3
#>     mean median   p75
#>    <dbl>  <dbl> <dbl>
#> 1 65649.  35000 70000

# `wt_quantiles_df()` is designed for use with `dplyr::reframe()`
acs |>
  reframe(
    wt_quantile_df(agep, wt = pwgtp, n = 4)
  )
#> # A tibble: 3 × 2
#>   prob  value
#>   <chr> <dbl>
#> 1 25%      18
#> 2 50%      38
#> 3 75%      55
```
