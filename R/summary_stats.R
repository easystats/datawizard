#' Population variance and standard deviation
#'
#' Compute the variance and standard deviation of a population. These
#' functions divide by `n`, whereas [stats::var()] and [stats::sd()] divide by
#' `n - 1` (sample estimates).
#'
#' @param x A numeric vector.
#' @param remove_na Logical, if `TRUE` (default), removes missing (`NA`)
#' values from `x`.
#'
#' @return A single numeric value.
#'
#' @seealso [weighted_sd()] for weighted sample estimates.
#'
#' @examples
#' x <- c(2, 4, 4, 4, 5, 5, 7, 9)
#' var_pop(x)
#' sd_pop(x)
#' var(x)
#' @export
var_pop <- function(x, remove_na = TRUE) {
  x <- .summary_stats_clean(x, remove_na)
  if (length(x) == 0L || anyNA(x)) {
    return(NA_real_)
  }
  mean((x - mean(x))^2)
}

#' @rdname var_pop
#' @export
sd_pop <- function(x, remove_na = TRUE) {
  sqrt(var_pop(x, remove_na = remove_na))
}


#' Gini's mean difference
#'
#' Compute Gini's mean difference, the mean absolute difference between all
#' pairs of distinct observations of `x`. It is a measure of dispersion that
#' is less sensitive to outliers than the standard deviation.
#'
#' @inheritParams var_pop
#'
#' @return A single numeric value.
#'
#' @references
#' David, H. A. (1968). Gini's mean difference rediscovered. Biometrika, 55(3),
#' 573-575.
#'
#' @examples
#' gmd(c(1, 2, 4, 8))
#' gmd(mtcars$mpg)
#' @export
gmd <- function(x, remove_na = TRUE) {
  x <- .summary_stats_clean(x, remove_na)
  n <- length(x)
  if (n < 2L || anyNA(x)) {
    return(NA_real_)
  }
  x <- sort(x)
  # sum of |x_i - x_j| over all pairs i < j, from the sorted values
  pair_sum <- sum((2 * seq_len(n) - n - 1) * x)
  2 * pair_sum / (n * (n - 1))
}


#' Weighted standard error of the mean
#'
#' Compute the standard error of the weighted mean, as the weighted standard
#' deviation ([weighted_sd()]) divided by the square root of the effective
#' sample size \eqn{(\sum w)^2 / \sum w^2}. Without weights, the result is
#' `sd(x) / sqrt(length(x))`.
#'
#' @inheritParams weighted_mean
#'
#' @return A single numeric value.
#'
#' @examples
#' x <- c(3.7, 3.3, 3.5, 2.8)
#' wt <- c(5, 5, 4, 1) / 15
#' weighted_se(x, wt)
#' weighted_se(x)
#' @export
weighted_se <- function(x, weights = NULL, remove_na = TRUE, verbose = TRUE, ...) {
  if (!.are_weights(weights) || !.validate_weights(weights, verbose)) {
    x <- .summary_stats_clean(x, remove_na)
    return(stats::sd(x) / sqrt(length(x)))
  }
  complete <- .clean_missings(x, weights, remove_na)
  n_eff <- sum(complete$weights)^2 / sum(complete$weights^2)
  weighted_sd(complete$x, complete$weights, remove_na = remove_na, verbose = FALSE) /
    sqrt(n_eff)
}


.summary_stats_clean <- function(x, remove_na = TRUE) {
  if (!is.numeric(x)) {
    insight::format_error("`x` must be a numeric vector.")
  }
  if (isTRUE(remove_na)) {
    x <- x[!is.na(x)]
  }
  x
}
