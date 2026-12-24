#' Utility Function for Safe Prediction with `categorize()`
#'
#' This function allows the use of [categorize()] inside a model formula. The
#' breaks computed on the data used to fit the model are stored and applied to
#' new data in `predict()`. Without it, `predict()` would compute new breaks,
#' such as the median, from the new data. See [makepredictcall.dw_transformer()]
#' for the other `datawizard` transformers.
#'
#' @details
#' New values outside the range of the original data fall into the first or last
#' group. A group that has no observation in the original data (possible with
#' `split = "equal_length"` or numeric `split`) is dropped by [categorize()],
#' and new observations in that group become `NA`. Only numeric results are
#' supported, i.e. `labels` must be `NULL`. With `labels`, `categorize()` returns
#' a factor and `predict()` applies the breaks of the new data.
#'
#' The stored breaks are only used if `categorize()` is the outermost call of a
#' term in the formula. If it is wrapped in another call, such as
#' `I(categorize(x))` or `log(categorize(x))`, `predict()` computes new breaks
#' from the new data.
#'
#' @inheritParams stats::makepredictcall
#'
#' @inherit stats::makepredictcall return
#' @importFrom stats makepredictcall
#'
#' @seealso [stats::makepredictcall()], [categorize()]
#' @family datawizard-transformers
#'
#' @examples
#' train <- mtcars[1:30, ]
#' test <- mtcars[31:32, ]
#'
#' m <- lm(mpg ~ categorize(hp, split = "quantile", n_groups = 3), data = train)
#'
#' # The new data is categorized with the breaks of the training data
#' predict(m, newdata = test)
#'
#' @export
makepredictcall.dw_categorize <- function(var, call) {
  info <- attr(var, "predict_info", exact = TRUE)
  # `var` can also reach other calls, e.g. a column that was categorized in the
  # `data` argument, or `I(categorize(x))`. These must stay unchanged
  categorize_calls <- list(
    quote(categorize),
    quote(datawizard::categorize),
    quote(datawizard:::categorize)
  )
  is_categorize <- is.call(call) &&
    any(vapply(categorize_calls, identical, logical(1), call[[1L]]))
  if (is.null(info) || !is_categorize) {
    return(call)
  }
  call$.predict_info <- info
  call$verbose <- FALSE
  call
}
