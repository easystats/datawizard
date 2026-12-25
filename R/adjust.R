#' Adjust data for the effect of other variable(s)
#'
#' This function can be used to adjust the data for the effect of other
#' variables present in the dataset. It is based on an underlying fitting of
#' regressions models, allowing for quite some flexibility, such as including
#' factors as random effects in mixed models (multilevel partialization),
#' continuous variables as smooth terms in general additive models (non-linear
#' partialization) and/or fitting these models under a Bayesian framework. The
#' values returned by this function are the residuals of the regression models.
#' In an unweighted linear model without `design`, the correlation between
#' two adjusted variables equals their partial correlation when both fits use
#' the same predictors and observations.
#'
#' @param data A data frame.
#' @param effect Character vector of column names to be adjusted for (regressed
#'   out). If `NULL` (the default), all variables will be selected.
#' @param design Character vector (or formula) of column names that are included
#'   in the model, but whose effect is not removed from the adjusted variables.
#'   The model is fitted with `effect` and `design`, then the contribution of
#'   the `design` terms is added back to the residuals. Numeric predictors are
#'   centered on the rows used by the fit, and categorical predictors use sum
#'   contrasts by default in linear models. You can override the contrast for
#'   a predictor by naming it in the `contrasts` list. This gives the same result
#'   as setting the coefficients of the `design` terms to zero in that
#'   parameterization.
#'   `design` is not supported with
#'   `additive = TRUE` or `bayesian = TRUE`, and with `multilevel = TRUE`
#'   it must contain numeric columns only.
#' @param multilevel If `TRUE`, the factors are included as random factors.
#'   Else, if `FALSE` (default), they are included as fixed effects in the
#'   simple regression model.
#' @param additive If `TRUE`, continuous variables as included as smooth terms
#'   in additive models. The goal is to regress-out potential non-linear
#'   effects.
#' @param bayesian If `TRUE`, the models are fitted under the Bayesian framework
#'   using `rstanarm`.
#' @param keep_intercept If `TRUE`, the intercept of the model is
#'   re-added. This avoids the centering around 0 that happens by default
#'   when regressing out another variable (see the examples below for a
#'   visual representation of this).
#' @param ... Arguments passed to the function that fits the model:
#'   [stats::lm()], [lme4::lmer()], [gamm4::gamm4()], [rstanarm::stan_glm()],
#'   [rstanarm::stan_glmer()], or [rstanarm::stan_gamm4()]. Rows that the model
#'   drops, for example for a missing value in `weights`, are `NA` in the
#'   adjusted variables.
#' @inheritParams extract_column_names
#' @inheritParams standardize
#'
#' @return A data frame comparable to `data`, with adjusted variables.
#'
#' @section Published support for `design`:
#' With `design`, the adjusted values are the residuals of the model plus the
#' centered contribution of the `design` terms.
#'
#' - One numeric `design` column in a linear model: the adjusted values are the
#'   partial residuals of this column plus a constant (Fox and Weisberg, 2018).
#' - Categorical `effect` and `design` columns in a linear model: Nygaard et al.
#'   (2016) describe and evaluate this adjustment for batch effects. It keeps the
#'   differences between groups. Later tests on the adjusted values ignore the
#'   uncertainty of the removed effects. If the groups are not balanced across
#'   the levels of `effect`, these tests are overconfident.
#' - `multilevel = TRUE`: the adjusted values are the partial residuals of the
#'   `design` columns, given the predicted random effects, plus a constant.
#'   Breheny and Burchett (2017) show them for a fixed effect of a mixed model.
#'
#' The first and the last source describe partial residuals as a tool for plots
#' and model diagnostics. For estimates and tests, include all predictors in one
#' model.
#'
#' @references
#' - Breheny, P., and Burchett, W. (2017). Visualization of regression models
#'   using visreg. The R Journal, 9(2), 56-71. \doi{10.32614/RJ-2017-046}
#' - Fox, J., and Weisberg, S. (2018). Visualizing fit and lack of fit in complex
#'   regression models with predictor effect plots and partial residuals. Journal
#'   of Statistical Software, 87(9), 1-27. \doi{10.18637/jss.v087.i09}
#' - Nygaard, V., Rødland, E. A., and Hovig, E. (2016). Methods that remove batch
#'   effects while retaining group differences may lead to exaggerated confidence
#'   in downstream analyses. Biostatistics, 17(1), 29-39.
#'   \doi{10.1093/biostatistics/kxv027}
#'
#' @seealso `limma::removeBatchEffect()` also uses a
#'   [design matrix to retain effects](https://bioc.r-universe.dev/limma/doc/manual.html#removeBatchEffect)
#'   during adjustment.
#'
#' @examplesIf all(insight::check_if_installed(c("bayestestR", "rstanarm", "gamm4"), quietly = TRUE))
#' adjusted_all <- adjust(attitude)
#' head(adjusted_all)
#' adjusted_one <- adjust(attitude, effect = "complaints", select = "rating")
#' head(adjusted_one)
#' \donttest{
#' adjust(attitude, effect = "complaints", select = "rating", bayesian = TRUE)
#' adjust(attitude, effect = "complaints", select = "rating", additive = TRUE)
#' attitude$complaints_LMH <- cut(attitude$complaints, 3)
#' adjust(attitude, effect = "complaints_LMH", select = "rating", multilevel = TRUE)
#' }
#'
#' # Generate data
#' data <- bayestestR::simulate_correlation(n = 100, r = 0.7)
#' data$V2 <- (5 * data$V2) + 20 # Add intercept
#'
#' # Adjust
#' adjusted <- adjust(data, effect = "V1", select = "V2")
#' adjusted_icpt <- adjust(data, effect = "V1", select = "V2", keep_intercept = TRUE)
#'
#' # Visualize
#' plot(
#'   data$V1, data$V2,
#'   pch = 19, col = "blue",
#'   ylim = c(min(adjusted$V2), max(data$V2)),
#'   main = "Original (blue), adjusted (green), and adjusted - intercept kept (red) data"
#' )
#' abline(lm(V2 ~ V1, data = data), col = "blue")
#' points(adjusted$V1, adjusted$V2, pch = 19, col = "green")
#' abline(lm(V2 ~ V1, data = adjusted), col = "green")
#' points(adjusted_icpt$V1, adjusted_icpt$V2, pch = 19, col = "red")
#' abline(lm(V2 ~ V1, data = adjusted_icpt), col = "red")
#'
#' @export
adjust <- function(
  data,
  effect = NULL,
  select = is.numeric,
  exclude = NULL,
  design = NULL,
  multilevel = FALSE,
  additive = FALSE,
  bayesian = FALSE,
  keep_intercept = FALSE,
  ignore_case = FALSE,
  regex = FALSE,
  verbose = FALSE,
  ...
) {
  # make sure column names are syntactically valid
  .check_dataframe_names(data, action = "error")

  # check for formula notation, convert to character vector
  if (inherits(effect, "formula")) {
    effect <- all.vars(effect)
  }

  if (inherits(design, "formula")) {
    design <- all.vars(design)
  }

  # Find predictors
  if (is.null(effect)) {
    effect <- names(data)
  }

  if (!is.null(design)) {
    if (additive || bayesian) {
      insight::format_error(
        "`design` is not supported with `additive = TRUE` or `bayesian = TRUE`."
      )
    }
    if (!all(design %in% names(data))) {
      insight::format_error(
        paste0(
          "Can't find the `design` columns in `data`: ",
          toString(setdiff(design, names(data))),
          "."
        )
      )
    }
    if (multilevel && !all(vapply(data[design], is.numeric, logical(1L)))) {
      insight::format_error(
        "With `multilevel = TRUE`, `design` must contain numeric columns only."
      )
    }
    effect <- unique(c(effect, design))
  }

  if (is.null(select)) {
    select <- is.numeric
  }

  select <- .select_nse(
    select,
    data,
    exclude,
    ignore_case,
    regex = regex,
    verbose = verbose
  )

  # Factors
  formula_random <- NULL
  facs <- names(data[effect][!vapply(data[effect], is.numeric, logical(1L))])
  if (length(facs) >= 1 && multilevel) {
    if (additive) {
      formula_random <- stats::as.formula(paste(
        "~",
        paste(paste0("(1|", facs, ")"), collapse = " + ")
      ))
    } else {
      formula_random <- paste(
        "+",
        paste(paste0("(1|", facs, ")"), collapse = " + ")
      )
    }
    effect <- effect[!effect %in% facs]
  }

  # Fit models
  out <- data.frame(.ID = seq_len(nrow(data)))
  for (var in select) {
    predictors <- effect[effect != var]
    design_var <- setdiff(design, var)
    if (additive) {
      predictors_num <- names(data[predictors][vapply(
        data[predictors],
        is.numeric,
        logical(1L)
      )])
      predictors[predictors %in% predictors_num] <- paste0(
        "s(",
        predictors_num,
        ")"
      )
    }
    formula_predictors <- paste(c("1", predictors), collapse = " + ")
    model_formula <- paste(var, "~", formula_predictors)

    x <- .model_adjust_for(
      data = data[unique(c(var, effect, facs))],
      model_formula = model_formula,
      multilevel = multilevel,
      additive = additive,
      bayesian = bayesian,
      formula_random = formula_random,
      keep_intercept = keep_intercept,
      design = design_var,
      ...
    )
    out[var] <- x
  }
  out[names(data)[!names(data) %in% names(out)]] <- data[names(data)[
    !names(data) %in% names(out)
  ]]
  out[names(data)]
}

#' @rdname adjust
#' @export
data_adjust <- adjust


#' @keywords internal
.model_adjust_for <- function(
  data,
  model_formula,
  multilevel = FALSE,
  additive = FALSE,
  bayesian = FALSE,
  formula_random = NULL,
  keep_intercept = FALSE,
  design = NULL,
  ...,
  refresh = 0L
) {
  # `refresh` is an argument here, so it is not passed twice to rstanarm

  # Additive -----------------------
  if (additive) {
    # Bayesian
    if (bayesian) {
      insight::check_if_installed("rstanarm")
      model <- rstanarm::stan_gamm4(
        stats::as.formula(model_formula),
        random = formula_random,
        data = data,
        refresh = refresh,
        ...
      )
      # Frequentist
    } else {
      insight::check_if_installed("gamm4")
      model <- gamm4::gamm4(
        stats::as.formula(model_formula),
        random = formula_random,
        data = data,
        ...
      )
    }

    # Linear -------------------------
  } else if (bayesian) {
    # Bayesian
    insight::check_if_installed("rstanarm")
    if (multilevel) {
      # stan_lmer() fails when rstanarm is not attached
      model <- rstanarm::stan_glmer(
        paste(model_formula, formula_random),
        data = data,
        refresh = refresh,
        ...
      )
    } else {
      model <- rstanarm::stan_glm(
        model_formula,
        data = data,
        refresh = refresh,
        ...
      )
    }
  } else if (multilevel) {
    # Frequentist
    insight::check_if_installed("lme4")
    model <- lme4::lmer(
      paste(model_formula, formula_random),
      data = data,
      ...
    )
  } else if (length(design) > 0L) {
    fit <- function(..., contrasts = NULL) {
      # Evaluate model-frame arguments in the same dots frame passed to lm().
      design_formula <- stats::as.formula(model_formula, env = environment())
      defaults <- .adjust_sum_contrasts(design_formula, data)
      contrasts <- utils::modifyList(defaults, contrasts %||% list())
      stats::lm(design_formula, data = data, ..., contrasts = contrasts)
    }
    model <- fit(...)
  } else {
    model <- stats::lm(model_formula, data = data, ...)
  }

  adjusted <- insight::get_residuals(model)

  design_terms <- NULL
  if (length(design) > 0L) {
    design_terms <- .adjust_design_terms(model, data, design)
  }

  # Re-add intercept if need be
  if (keep_intercept) {
    intercept <- insight::get_intercept(model)
    if (length(intercept) > 1) {
      intercept <- stats::median(intercept)
    } # For bayesian model
    if (is.na(intercept)) {
      intercept <- 0
    }
    adjusted <- adjusted + intercept
    if (!is.null(design_terms)) {
      adjusted <- adjusted + design_terms$intercept_shift
    }
  }

  # Deal with missing data, and with rows the model drops because of `...`
  rows <- stats::complete.cases(data)
  if (!is.null(names(adjusted))) {
    rows <- match(names(adjusted), rownames(data))
  } else if (sum(rows) != length(adjusted)) {
    insight::format_error(
      "Can't tell which rows the model used, because its residuals have no names.",
      "Remove the arguments in `...` that make the model drop rows."
    )
  }
  out <- rep(NA, nrow(data))
  out[rows] <- as.vector(adjusted)
  if (!is.null(design_terms)) {
    fit_rows <- match(names(design_terms$contribution), rownames(data))
    out[fit_rows] <- out[fit_rows] + design_terms$contribution
  }

  out
}


.adjust_sum_contrasts <- function(model_formula, data) {
  predictors <- all.vars(model_formula)[-1L]
  categorical <- vapply(data[predictors], function(x) {
    is.factor(x) || is.character(x) || is.logical(x)
  }, logical(1L))
  factors <- predictors[categorical]
  stats::setNames(rep(list("contr.sum"), length(factors)), factors)
}


.adjust_design_terms <- function(model, data, design) {
  model_matrix <- stats::model.matrix(model)
  model_terms <- c("(Intercept)", attr(stats::terms(model), "term.labels"))
  term_names <- model_terms[attr(model_matrix, "assign") + 1L]
  estimates <- if (inherits(model, "merMod")) lme4::fixef(model) else stats::coef(model)
  estimates <- estimates[colnames(model_matrix)]
  estimates[is.na(estimates)] <- 0

  # Re-express numeric predictors and the intercept in centered coordinates.
  numeric_cols <- term_names %in% names(data)[vapply(data, is.numeric, logical(1L))]
  centers <- numeric(ncol(model_matrix))
  centers[numeric_cols] <- colMeans(model_matrix[, numeric_cols, drop = FALSE])

  keep <- term_names %in% design
  contribution <- as.vector(model_matrix[, keep, drop = FALSE] %*% estimates[keep]) -
    sum(centers[keep] * estimates[keep])
  list(
    contribution = stats::setNames(contribution, rownames(model_matrix)),
    intercept_shift = sum(centers * estimates)
  )
}
