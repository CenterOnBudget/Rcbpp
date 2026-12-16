#' Categorize a numeric vector according to its weighted sample quantiles
#'
#' @description
#' `wt_xtile()` categorizes an input vector by its weighted sample quantiles. It
#' divides the range of `x` into quantile groups and codes the values in `x`
#' according to which quantile they fall.
#'
#' @inherit wt_quantile params
#' @param right Should the quantile groups be closed on the right (and open on
#'   the left)? If `FALSE`, vice versa.
#' @param labels Either `TRUE`, `FALSE`, or a character vector of labels for the
#'   resulting factor levels. If `TRUE`, the labels will be of the form "(a, b]"
#'   (or "[a, b)" if `right = FALSE`) where a and b are percentile values in
#'   the same form as the names attribute returned by [stats::quantile()].
#'
#' @returns A factor, unless `labels = FALSE` which results in an integer vector.
#'
#' @details
#' Quantile values are computed by [wt_quantile()].
#'
#' `wt_xtile()` with `right = TRUE` produces the categories
#'
#' \deqn{(−∞, x_{[p_1]}], (x_{[p_1]}, x_{[p_2]}], ..., (x_{[p_{m-2}]}, x_{[p_{m-1}]}], (x_{[p_{m-1}]}, +∞]}
#'
#' where \eqn{m} is the number of quantiles given by the \eqn{p}th percentiles.
#'
#' Quantiles are not always unique. When two (or more) percentiles are the
#' same, they are given the lower category number. This matches the behavior of
#' Stata's `xtile` (StataCorp 2025).
#'
#' @references
#' StataCorp (2025) pctile — Create variable containing percentiles, Stata 18
#' Base Reference Manual, College Station, TX: Stata Press.
#'
#' @seealso [wt_quantile()]
#'
#' @examples
#' library(dplyr)
#'
#' cps |>
#'   mutate(
#'     ptotval_quantile = wt_xtile(
#'       ptotval,
#'       w = marsupwt,
#'       probs = seq(0.1, 0.9, 0.1)
#'     )
#'   ) |>
#'   select(ptotval, ptotval_quantile)
#'
#' # Provide your own labels
#' cps |>
#'   mutate(
#'     ptotval_quantile = wt_xtile(
#'       ptotval,
#'       w = marsupwt,
#'       probs = c(0.2, 0.8),
#'       labels = c("Bottom 20%", "Middle 60%", "Top 20%")
#'     )
#'   ) |>
#'   select(ptotval, ptotval_quantile)
#'
#' @export

wt_xtile <- function(
  x,
  wt,
  n,
  probs,
  na.rm = FALSE,
  right = TRUE,
  labels = TRUE
) {
  rlang::check_bool(right)

  user_supplied_labels <- rlang::is_character(labels)

  if (!(rlang::is_bool(labels) | user_supplied_labels)) {
    rlang::stop_input_type(
      labels,
      "`TRUE`, `FALSE`, or a character vector",
      show_value = FALSE
    )
  }

  # `.bincode()` requires breaks to be sorted
  if (!rlang::is_missing(probs)) {
    probs <- sort(probs)
  }

  quantiles <- wt_quantile(
    x = x,
    wt = wt,
    n = n,
    probs = probs,
    na.rm = na.rm,
    names = FALSE
  )

  any_missing <- anyNA(quantiles)

  if (any_missing) {
    binned <- vector(mode = "numeric", length = length(x))
    binned[] <- NA
  }

  if (!any_missing) {
    binned <- .bincode(x, breaks = c(-Inf, quantiles, Inf), right = right)
  }

  if (!rlang::is_false(labels)) {
    if (!rlang::is_missing(n)) {
      probs <- seq_len(n - 1) / n
    }

    if (user_supplied_labels) {
      if (length(labels) != (length(probs) + 1)) {
        cli::cli_abort(
          "Length of {.arg labels} should be {length(probs)} (the number of breaks plus one), not {length(labels)}"
        )
      }
    }

    if (!user_supplied_labels) {
      nms <- format_probs(c(0, probs, 1))
      u <- nms[-1]
      l <- rev(rev(nms)[-1])
      labels <- paste0(
        ifelse(right, "(", "["),
        l,
        ", ",
        u,
        ifelse(right, "]", ")")
      )
    }

    binned <- factor(binned, levels = seq_along(labels), labels = labels)
  }

  binned
}
