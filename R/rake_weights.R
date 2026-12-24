#' @title Create raking weights
#' @name rake_weights
#'
#' @description Computes weights so that the weighted marginal distributions of
#' categorical variables in `data` match known population margins. The function
#' uses iterative proportional fitting (raking). Use it to adjust a sample for
#' differences between sample and population in, for example, age group or
#' gender.
#'
#' @param data A data frame.
#' @param targets A named list. Each element is named after a column of `data`
#'   and holds the population margin of that column as a named numeric vector.
#'   The names must match the levels of the column. Values are proportions or
#'   counts. They are rescaled to proportions, so they must sum to a positive
#'   number.
#' @param weights Optional starting weights, either a numeric vector of length
#'   `nrow(data)` or the name of a column in `data`. If `NULL` (default), all
#'   cases start with weight 1.
#' @param max_iterations Maximum number of raking cycles.
#' @param tolerance The algorithm stops when the largest absolute difference
#'   between the weighted and the target proportions is below this value.
#' @param verbose Toggle warnings.
#'
#' @return A numeric vector of weights with length `nrow(data)`. The weights
#' have mean 1 across complete rows. A row receives `NA` if a raking variable
#' or its starting weight is missing.
#'
#' @details Each cycle scales the weights within the levels of one variable so
#' that the weighted proportions of that variable equal the target proportions,
#' and then moves to the next variable. Each level with a positive target
#' needs at least one complete case with a positive starting weight. The
#' function raises an error if this condition fails. It warns if the
#' algorithm does not converge.
#'
#' @references
#' Deming, W. E., & Stephan, F. F. (1940). On a least squares adjustment of a
#' sampled frequency table when the expected marginal totals are known.
#' *The Annals of Mathematical Statistics*, 11(4), 427-444.
#'
#' @examples
#' d <- data.frame(
#'   gender = c("f", "f", "f", "m", "m", "f", "m", "f"),
#'   age = c("young", "old", "old", "young", "old", "young", "old", "old")
#' )
#' w <- rake_weights(
#'   d,
#'   targets = list(
#'     gender = c(f = 0.5, m = 0.5),
#'     age = c(young = 0.4, old = 0.6)
#'   )
#' )
#' w
#' tapply(w, d$gender, sum) / sum(w)
#' tapply(w, d$age, sum) / sum(w)
#'
#' @export
rake_weights <- function(
  data,
  targets,
  weights = NULL,
  max_iterations = 100,
  tolerance = 1e-6,
  verbose = TRUE
) {
  if (!is.data.frame(data)) {
    insight::format_error("`data` must be a data frame.")
  }
  if (!is.list(targets) || is.null(names(targets)) || !all(nzchar(names(targets)))) {
    insight::format_error("`targets` must be a named list, with one element per variable.")
  }
  duplicate_variables <- unique(names(targets)[duplicated(names(targets))])
  if (length(duplicate_variables) > 0L) {
    insight::format_error(
      "Each variable must appear only once in `targets`.",
      paste0("Repeated variables: ", toString(duplicate_variables), ".")
    )
  }
  missing_vars <- setdiff(names(targets), names(data))
  if (length(missing_vars) > 0L) {
    insight::format_error(paste0(
      "Can't find these variables in `data`: ",
      toString(missing_vars),
      "."
    ))
  }

  w <- .rake_start_weights(data, weights)

  checked <- .rake_check(data, targets, w)
  vars <- checked$vars
  margins <- checked$margins
  complete <- checked$complete

  w[!complete] <- NA_real_
  converged <- FALSE
  for (i in seq_len(max_iterations)) {
    max_diff <- 0
    for (v in names(targets)) {
      x <- vars[[v]]
      current <- tapply(w[complete], x[complete], sum)
      current <- current / sum(current)
      target <- margins[[v]][names(current)]
      factor_v <- target / current
      factor_v[!is.finite(factor_v)] <- 0
      w[complete] <- w[complete] * factor_v[x[complete]]
    }
    for (v in names(targets)) {
      x <- vars[[v]]
      current <- tapply(w[complete], x[complete], sum) / sum(w[complete])
      max_diff <- max(max_diff, abs(current - margins[[v]][names(current)]))
    }
    if (max_diff < tolerance) {
      converged <- TRUE
      break
    }
  }

  if (!converged && verbose) {
    insight::format_warning(
      "Raking did not converge. The targets may be inconsistent with the data.",
      "Increase `max_iterations` or check the margins."
    )
  }

  w * sum(complete) / sum(w[complete])
}


#' @keywords internal
.rake_check <- function(data, targets, w) {
  # variables as character, margins as proportions
  vars <- lapply(names(targets), function(v) as.character(data[[v]]))
  names(vars) <- names(targets)
  margins <- lapply(names(targets), function(v) {
    m <- targets[[v]]
    if (!is.numeric(m) || is.null(names(m)) || anyNA(m) || any(m < 0) || sum(m) <= 0) {
      insight::format_error(paste0(
        "The target for `", v, "` must be a named, non-negative numeric vector with a positive sum."
      ))
    }
    m / sum(m)
  })
  names(margins) <- names(targets)

  complete <- stats::complete.cases(as.data.frame(vars)) & !is.na(w)
  for (v in names(targets)) {
    observed <- unique(vars[[v]][complete])
    unknown <- setdiff(observed, names(margins[[v]]))
    if (length(unknown) > 0L) {
      insight::format_error(paste0(
        "`data$", v, "` has values without a target: ", toString(unknown), "."
      ))
    }
    supported <- unique(vars[[v]][complete & w > 0])
    empty <- setdiff(names(margins[[v]])[margins[[v]] > 0], supported)
    if (length(empty) > 0L) {
      insight::format_error(paste0(
        "`data$", v, "` has no cases with positive starting weight for the levels ", toString(empty),
        ", which have a positive target."
      ))
    }
  }

  list(vars = vars, margins = margins, complete = complete)
}


#' @keywords internal
.rake_start_weights <- function(data, weights) {
  n <- nrow(data)
  if (is.null(weights)) {
    w <- rep(1, n)
  } else {
    if (is.character(weights) && length(weights) == 1L) {
      if (!weights %in% names(data)) {
        insight::format_error("Can't find `weights` in `data`.")
      }
      weights <- data[[weights]]
    }
    if (!is.numeric(weights) || length(weights) != n || any(weights < 0, na.rm = TRUE)) {
      insight::format_error(
        "`weights` must be a non-negative numeric vector with one value per row."
      )
    }
    w <- weights
  }

  w
}
