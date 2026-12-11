#' Impute missing values
#'
#' Replaces missing values (`NA`) in a vector or in the columns of a data frame
#' with a single imputed value per column (`"mean"`, `"median"`, `"mode"`), or
#' with values drawn at random from the observed values of the column
#' (`"random"`, a simple hot-deck imputation).
#'
#' @param x A vector or a data frame.
#' @param method Imputation method. `"mean"` and `"median"` apply to numeric
#'   columns. `"mode"` uses the most frequent observed value and applies to all
#'   column types. `"random"` draws, with replacement, from the observed values.
#'   For non-numeric columns, `"mean"` and `"median"` fall back to `"mode"`.
#'   For ties, `"mode"` returns the first value in the sort order of the
#'   observed values.
#' @param ... Currently not used.
#' @inheritParams extract_column_names
#'
#' @details
#' This function performs single imputation. It does not reflect the
#' uncertainty about the imputed values. For analyses that need valid standard
#' errors, use multiple imputation, for example with the *mice* package. Columns
#' without any observed value are returned unchanged. Use [set.seed()] to make
#' `method = "random"` reproducible.
#'
#' @inheritSection center Selection of variables - the `select` argument
#'
#' @return `x`, with missing values replaced.
#'
#' @seealso [convert_na_to()] to replace missing values with a fixed value.
#'
#' @examples
#' data_impute(c(1, 2, NA, 5), method = "median")
#'
#' d <- data.frame(x = c(1, 2, NA, 5), g = c("a", "b", "b", NA))
#' data_impute(d)
#' data_impute(d, select = "x", method = "median")
#'
#' set.seed(1)
#' data_impute(d, method = "random")
#' @export
data_impute <- function(x, ...) {
  UseMethod("data_impute")
}

#' @rdname data_impute
#' @export
data_impute.default <- function(
  x,
  method = c("mean", "median", "mode", "random"),
  ...
) {
  method <- match.arg(method)
  missing_values <- is.na(x)
  observed <- x[!missing_values]
  if (!any(missing_values) || length(observed) == 0L) {
    return(x)
  }
  if (method %in% c("mean", "median") && !is.numeric(x)) {
    method <- "mode"
  }
  n_missing <- sum(missing_values)
  x[missing_values] <- switch(
    method,
    mean = mean(observed),
    median = stats::median(observed),
    mode = {
      counts <- table(observed)
      observed[match(names(counts)[which.max(counts)], as.character(observed))]
    },
    random = observed[sample.int(length(observed), n_missing, replace = TRUE)]
  )
  x
}

#' @rdname data_impute
#' @export
data_impute.data.frame <- function(
  x,
  select = NULL,
  exclude = NULL,
  method = c("mean", "median", "mode", "random"),
  ignore_case = FALSE,
  regex = FALSE,
  verbose = TRUE,
  ...
) {
  method <- match.arg(method)
  select <- .select_nse(
    select,
    data = x,
    exclude = exclude,
    ignore_case = ignore_case,
    regex = regex,
    verbose = verbose
  )
  for (i in select) {
    x[[i]] <- data_impute(x[[i]], method = method)
  }
  x
}
