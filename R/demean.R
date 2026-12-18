#' Compute group-meaned and de-meaned variables
#'
#' @description
#'
#' `demean()` computes group- and de-meaned versions of a variable that can be
#' used in regression analysis to model the between- and within-subject effect
#' (person-mean centering or centering within clusters). `degroup()` is more
#' generic in terms of the centering-operation. While `demean()` always uses
#' mean-centering, `degroup()` can also use the mode, the median, or a function
#' for centering.
#'
#' @param x A data frame.
#' @param select Character vector (or formula) with names of variables to select
#'   that should be group- and de-meaned.
#' @param by Character vector (or formula) with the name of the variable that
#'   indicates the group- or cluster-ID. For cross-classified or nested designs,
#'   `by` can also identify two or more variables as group- or cluster-IDs. If
#'   the data is nested and should be treated as such, set `nested = TRUE`. Else,
#'   if `by` defines two or more variables and `nested = FALSE`, a cross-classified
#'   design is assumed. For designs that mix nested and cross-classified
#'   grouping, use a formula such as `~ C + A/B`, a string such as `"C + A/B"`,
#'   or a character vector such as `c("C", "A/B")`, unless the element with `/`
#'   is the name of a column. Here, `C` is crossed with the nested chain `A/B`
#'   (`A` is the higher level). `nested` is ignored in this case. For a formula,
#'   only the right-hand side is read.
#'
#'   For nested designs, `by` can be:
#'   - a character vector with the name of the variable that indicates the
#'     levels, ordered from *highest* level to *lowest* (e.g.
#'     `by = c("L4", "L3", "L2")`.
#'   - a character vector with variable names in the format `by = "L4/L3/L2"`,
#'     where the levels are separated by `/`.
#'   - a formula in which the levels are separated by `/`, such as
#'     `by = ~ L4/L3/L2`. This formula gives the same result as
#'     `by = "L4/L3/L2"`, and it sets `nested = TRUE`.
#'
#'   For cross-classified designs, `by` can be a character vector such as
#'   `by = c("A", "B")`, or a formula in which the variables are separated by
#'   `+`, such as `by = ~ A + B`.
#'
#'   See also section _Checks of the grouping structure_ below.
#'
#'   See also section _De-meaning for cross-classified designs_ and
#'   _De-meaning for nested designs_ below.
#' @param nested Logical, if `TRUE`, the data is treated as nested. If `FALSE`,
#'   the data is treated as cross-classified. Only applies if `by` contains more
#'   than one variable. A `by` with `/`, such as `by = "L3/L2"` or
#'   `by = ~ L3/L2`, sets `nested = TRUE`.
#' @param center Method for centering. `demean()` always performs
#'   mean-centering, while `degroup()` can use `center = "median"` or
#'   `center = "mode"` for median- or mode-centering, and also `"min"`
#'   or `"max"`. `degroup()` also accepts a function, such as
#'   `center = function(x) mean(x, trim = 0.2)`, which is applied to the
#'   non-missing values of each group (a vector of length 0 for groups with
#'   only missing values) and must return a single number or `NA`.
#' @param suffix_demean,suffix_groupmean String value, will be appended to the
#'   names of the group-meaned and de-meaned variables of `x`. By default,
#'   de-meaned variables will be suffixed with `"_within"` and
#'   grouped-meaned variables with `"_between"`.
#' @param append Logical, if `TRUE` (default), the group- and de-meaned
#'   variables will be appended (column bind) to the original data `x`,
#'   thus returning both the original and the de-/group-meaned variables.
#' @param add_attributes Logical, if `TRUE`, the returned variables gain
#'   attributes to indicate the within- and between-effects. This is only
#'   relevant when printing `model_parameters()` - in such cases, the
#'   within- and between-effects are printed in separated blocks.
#' @param grand_center Logical or character vector. If `TRUE`, the group-meaned
#'   and de-meaned variables are grand-mean centered. A character vector names
#'   the variables to center: `"within"` for the de-meaned variables, or the
#'   name of a `by` variable for its group-meaned variables. Default is `FALSE`.
#'   See section _Grand-mean centering of the components_.
#' @inheritParams center
#'
#' @return
#' A data frame with the group-/de-meaned variables, which get the suffix
#' `"_between"` (for the group-meaned variable) and `"_within"` (for the
#' de-meaned variable) by default. For cross-classified or nested designs,
#' the name pattern of the group-meaned variables is the name of the centered
#' variable followed by the name of the variable that indicates the related
#' grouping level, e.g. `predictor_L3_between` and `predictor_L2_between`.
#'
#' @seealso If grand-mean centering (instead of centering within-clusters)
#'   is required, see [`center()`] or argument `grand_center`. See
#'   [`performance::check_group_variation()`] to check for heterogeneity bias.
#'
#' @section Heterogeneity Bias:
#'
#' Mixed models include different levels of sources of variability, i.e.
#' error terms at each level. When macro-indicators (or level-2 predictors,
#' or higher-level units, or more general: *group-level predictors that
#' **vary** within and across groups*) are included as fixed effects (i.e.
#' treated as covariate at level-1), the variance that is left unaccounted for
#' this covariate will be absorbed into the error terms of level-1 and level-2
#' (_Bafumi and Gelman 2006; Gelman and Hill 2007, Chapter 12.6._):
#' "Such covariates contain two parts: one that is specific to the higher-level
#' entity that does not vary between occasions, and one that represents the
#' difference between occasions, within higher-level entities" (_Bell et al. 2015_).
#' Hence, the error terms will be correlated with the covariate, which violates
#' one of the assumptions of mixed models (iid, independent and identically
#' distributed error terms). This bias is also called the *heterogeneity bias*
#' (_Bell et al. 2015_). To resolve this problem, level-2 predictors used as
#' (level-1) covariates should be separated into their "within" and "between"
#' effects by "de-meaning" and "group-meaning": After demeaning time-varying
#' predictors, "at the higher level, the mean term is no longer constrained by
#' Level 1 effects, so it is free to account for all the higher-level variance
#' associated with that variable" (_Bell et al. 2015_).
#'
#' @section Panel data and correlating fixed and group effects:
#'
#' `demean()` is intended to create group- and de-meaned variables for panel
#' regression models (fixed effects models), or for complex
#' random-effect-within-between models (see _Bell et al. 2015, 2018_), where
#' group-effects (random effects) and fixed effects correlate (see
#' _Bafumi and Gelman 2006_). This can happen, for instance, when analyzing
#' panel data, which can lead to *Heterogeneity Bias*. To control for correlating
#' predictors and group effects, it is recommended to include the group-meaned
#' and de-meaned version of *time-varying covariates* (and group-meaned version
#' of *time-invariant covariates* that are on a higher level, e.g. level-2
#' predictors) in the model. By this, one can fit complex multilevel models for
#' panel data, including time-varying predictors, time-invariant predictors and
#' random effects.
#'
#' @section Why mixed models are preferred over fixed effects models:
#'
#' A mixed models approach can model the causes of endogeneity explicitly
#' by including the (separated) within- and between-effects of time-varying
#' fixed effects and including time-constant fixed effects. Furthermore,
#' mixed models also include random effects, thus a mixed models approach
#' is superior to classic fixed-effects models, which lack information of
#' variation in the group-effects or between-subject effects. Furthermore,
#' fixed effects regression cannot include random slopes, which means that
#' fixed effects regressions are neglecting "cross-cluster differences in the
#' effects of lower-level controls (which) reduces the precision of estimated
#' context effects, resulting in unnecessarily wide confidence intervals and
#' low statistical power" (_Heisig et al. 2017_).
#'
#' @section Terminology:
#'
#' The group-meaned variable is simply the mean of an independent variable
#' within each group (or id-level or cluster) represented by `by`. It represents
#' the cluster-mean of an independent variable. The regression coefficient of a
#' group-meaned variable is the *between-subject-effect*. The de-meaned variable
#' is then the centered version of the group-meaned variable. De-meaning is
#' sometimes also called person-mean centering or centering within clusters.
#' The regression coefficient of a de-meaned variable represents the
#' *within-subject-effect*.
#'
#' @section De-meaning with continuous predictors:
#'
#' For continuous time-varying predictors, the recommendation is to include
#' both their de-meaned and group-meaned versions as fixed effects, but not
#' the raw (untransformed) time-varying predictors themselves. The de-meaned
#' predictor should also be included as random effect (random slope). In
#' regression models, the coefficient of the de-meaned predictors indicates
#' the within-subject effect, while the coefficient of the group-meaned
#' predictor indicates the between-subject effect.
#'
#' @section De-meaning with binary predictors:
#'
#' For binary time-varying predictors, there are two recommendations. First
#' is to include the raw (untransformed) binary predictor as fixed effect
#' only and the *de-meaned* variable as random effect (random slope).
#' The alternative would be to add the de-meaned version(s) of binary
#' time-varying covariates as additional fixed effect as well (instead of
#' adding it as random slope). Centering time-varying binary variables to
#' obtain within-effects (level 1) isn't necessary. They have a sensible
#' interpretation when left in the typical 0/1 format (_Hoffmann 2015,
#' chapter 8-2.I_). `demean()` will thus coerce categorical time-varying
#' predictors to numeric to compute the de- and group-meaned versions for
#' these variables, where the raw (untransformed) binary predictor and the
#' de-meaned version should be added to the model.
#'
#' @section De-meaning of factors with more than 2 levels:
#'
#' Factors with more than two levels are demeaned in two ways: first, these
#' are also converted to numeric and de-meaned; second, dummy variables
#' are created (binary, with 0/1 coding for each level) and these binary
#' dummy-variables are de-meaned in the same way (as described above).
#' Packages like **panelr** internally convert factors to dummies before
#' demeaning, so this behaviour can be mimicked here.
#'
#' @section De-meaning interaction terms:
#'
#' There are multiple ways to deal with interaction terms of within- and
#' between-effects.
#'
#' - A classical approach is to simply use the product term of the de-meaned
#'   variables (i.e. introducing the de-meaned variables as interaction term
#'   in the model formula, e.g. `y ~ x_within * time_within`). This approach,
#'   however, might be subject to bias (see _Giesselmann & Schmidt-Catran 2020_).
#'
#' - Another option is to first calculate the product term and then apply the
#'   de-meaning to it. This approach produces an estimator "that reflects
#'   unit-level differences of interacted variables whose moderators vary
#'   within units", which is desirable if *no* within interaction of
#'   two time-dependent variables is required. This is what `demean()` does
#'   internally when `select` contains interaction terms.
#'
#' - A third option, when the interaction should result in a genuine within
#'   estimator, is to "double de-mean" the interaction terms
#'   (_Giesselmann & Schmidt-Catran 2018_), however, this is currently
#'   not supported by `demean()`. If this is required, the `wmb()`
#'   function from the **panelr** package should be used.
#'
#' To de-mean interaction terms for within-between models, simply specify
#' the term as interaction for the `select`-argument, e.g. `select = "a*b"`
#' (see 'Examples').
#'
#' @section De-meaning for cross-classified designs:
#'
#' `demean()` can handle cross-classified designs, where the data has two or
#' more groups at the higher (i.e. second) level. In such cases, the
#' `by`-argument can identify two or more variables that represent the
#'  cross-classified group- or cluster-IDs. The de-meaned variables for
#' cross-classified designs are simply subtracting all group means from each
#' individual value, i.e. _fully cluster-mean-centering_ (see _Guo et al. 2024_
#' for details). Note that de-meaning for cross-classified designs is *not*
#' equivalent to de-meaning of nested data structures from models with three or
#' more levels. Set `nested = TRUE` to explicitly assume a nested design. For
#' cross-classified designs, de-meaning is supposed to work for models like
#' `y ~ x + (1|level3) + (1|level2)`, but *not* for models like
#' `y ~ x + (1|level3/level2)`.
#'
#' Designs that mix nested and cross-classified grouping, such as
#' `y ~ x + (1|C) + (1|A/B)`, are de-meaned with `by = ~ C + A/B`. Each term
#' in `by` is a group of one or more nested levels. For a nested term, each
#' between component is the mean in its level minus the mean in the level
#' above, as in nested designs. The within component is the value minus the
#' mean in the lowest level of each term. With only crossed variables, or with
#' one nested term, this gives the results described here and in the section
#' on nested designs.
#'
#' For two crossed variables, J and K, `demean()` returns the three components
#' of the fully cluster-mean-centered model in _Guo et al. (2024)_, equation 4:
#' the mean of the variable in its J cluster, the mean in its K cluster, and
#' the within component, which is the value minus both means. Each mean is
#' taken over the rows of the cluster where the variable is not missing, not
#' over cell means, so combinations of J and K with more rows weigh more. The
#' components also apply to unbalanced data, with different numbers of rows
#' per combination of J and K. For each row where the variable is not
#' missing, the components sum to the value, unless `grand_center` is used.
#' For a row with a missing value in a `by` variable, the mean for that
#' variable is the row's own value.
#' _Guo et al. (2024)_ also cover three or more crossed variables: footnote 6
#' and the R function in their Appendix C subtract the mean of each crossed
#' variable, and `demean()` does the same. With `degroup()` and a `center`
#' other than `"mean"`, the cluster statistic replaces the mean.
#' _Guo et al. (2024)_ define the components with means.
#'
#' @section Checks of the grouping structure:
#'
#' With two or more variables in `by` and `verbose = TRUE`, `demean()` and
#' `degroup()` check whether the data match `by`. A check uses only the rows
#' where both variables of a pair are not missing, and it ignores unused factor
#' levels.
#'
#' - With `nested = FALSE`, the check gives a warning when each value of one
#'   `by` variable occurs with only one value of another `by` variable. Such
#'   data look nested, so the warning names each such pair and suggests
#'   `nested = TRUE`. Crossed data with this pattern, for example a variable
#'   with a single value, also give the warning. Nested data whose lower-level
#'   IDs repeat across clusters (e.g. class `"1"` in each school) look crossed,
#'   so this check does not find them.
#' - With `nested = TRUE`, the check gives a warning for each adjacent pair
#'   in `by` when each value of the first variable occurs with only one value
#'   of the second, and some value of the second occurs with two or more
#'   values of the first. The warning says that `by` lists the levels from
#'   highest to lowest, and it names both variables. Nested data with a single
#'   lower-level cluster in each higher-level cluster and lower-level IDs that
#'   repeat (e.g. class `"1"` alone in each school) also give the warning,
#'   although the order is correct. A wrong order is not found when the
#'   lower-level IDs repeat across clusters.
#'
#' The warnings do not change the returned values. Set `verbose = FALSE` to
#' turn the checks off.
#'
#' @section De-meaning for nested designs:
#'
#' _Brincks et al. (2017)_ have suggested an algorithm to center variables for
#' nested designs, which is implemented in `demean()`. For nested designs, set
#' `nested = TRUE` *and* specify the variables that indicate the different
#' levels in descending order in the `by` argument. E.g.,
#' `by = c("level4", "level3", "level2")` assumes a model like
#' `y ~ x + (1|level4/level3/level2)`. An alternative notation for the
#' `by`-argument would be `by = "level4/level3/level2"`, similar to the
#' formula notation, or the formula `by = ~ level4/level3/level2`.
#'
#' Any number of levels is possible. The group-meaned variable of the highest
#' level is the mean within each of its groups. The group-meaned variable of
#' each lower level is the mean within each of its groups minus the mean of
#' the level above. The de-meaned variable is the value minus the mean of the
#' lowest level. For `by = "level4/level3/level2"`, the variables are thus the
#' `level4` mean, the `level3` mean minus the `level4` mean, the `level2` mean
#' minus the `level3` mean, and the value minus the `level2` mean. Together,
#' they sum to the original value. A group is defined by its level and all
#' levels above it, so IDs of lower levels can repeat across groups of higher
#' levels. Means are computed over all non-missing observations of a group, so
#' larger groups weigh more (as in _Brincks et al. 2017_). For `degroup()`, the
#' variables are defined the same way with the statistic selected by `center`
#' in place of the mean, and they still sum to the original value, unless
#' `grand_center` is used.
#'
#' @section Grand-mean centering of the components:
#'
#' In cross-classified designs, or when `center` is not the mean, the
#' de-meaned variables usually do not have a mean of 0. `grand_center`
#' subtracts the mean from the group-meaned and de-meaned variables, using the
#' rows where the original variable is not missing. The mean is used whatever
#' `center` is, and the centered variables no longer sum to the original
#' value. For cross-classified designs, _Guo et al. (2024)_ note that each
#' component can be grand-mean centered, which only changes the intercept of
#' the model. A character vector in `grand_center` cannot be used when a `by`
#' variable is named `"within"`.
#'
#' @section Analysing panel data with mixed models using lme4:
#'
#' A description of how to translate the formulas described in *Bell et al. 2018*
#' into R using `lmer()` from **lme4** can be found in
#' [this vignette](https://easystats.github.io/parameters/articles/demean.html).
#'
#' @references
#'
#'   - Bafumi J, Gelman A. 2006. Fitting Multilevel Models When Predictors
#'     and Group Effects Correlate. In. Philadelphia, PA: Annual meeting of the
#'     American Political Science Association.
#'
#'   - Bell A, Fairbrother M, Jones K. 2019. Fixed and Random Effects
#'     Models: Making an Informed Choice. Quality & Quantity (53); 1051-1074
#'
#'   - Bell A, Jones K. 2015. Explaining Fixed Effects: Random Effects
#'     Modeling of Time-Series Cross-Sectional and Panel Data. Political Science
#'     Research and Methods, 3(1), 133–153.
#'
#'   - Brincks, A. M., Enders, C. K., Llabre, M. M., Bulotsky-Shearer, R. J.,
#'     Prado, G., and Feaster, D. J. (2017). Centering Predictor Variables in
#'     Three-Level Contextual Models. Multivariate Behavioral Research, 52(2),
#'     149–163. https://doi.org/10.1080/00273171.2016.1256753
#'
#'   - Gelman A, Hill J. 2007. Data Analysis Using Regression and
#'     Multilevel/Hierarchical Models. Analytical Methods for Social Research.
#'     Cambridge, New York: Cambridge University Press
#'
#'   - Giesselmann M, Schmidt-Catran, AW. 2020. Interactions in fixed
#'     effects regression models. Sociological Methods & Research, 1–28.
#'     https://doi.org/10.1177/0049124120914934
#'
#'   - Guo Y, Dhaliwal J, Rights JD. 2024. Disaggregating level-specific effects
#'     in cross-classified multilevel models. Behavior Research Methods, 56(4),
#'     3023–3057.
#'
#'   - Heisig JP, Schaeffer M, Giesecke J. 2017. The Costs of Simplicity:
#'     Why Multilevel Models May Benefit from Accounting for Cross-Cluster
#'     Differences in the Effects of Controls. American Sociological Review 82
#'     (4): 796–827.
#'
#'   - Hoffman L. 2015. Longitudinal analysis: modeling within-person
#'     fluctuation and change. New York: Routledge
#'
#' @examples
#'
#' data(iris)
#' iris$ID <- sample(1:4, nrow(iris), replace = TRUE) # fake-ID
#' iris$binary <- as.factor(rbinom(150, 1, 0.35)) # binary variable
#'
#' x <- demean(iris, select = c("Sepal.Length", "Petal.Length"), by = "ID")
#' head(x)
#'
#' x <- demean(iris, select = c("Sepal.Length", "binary", "Species"), by = "ID")
#' head(x)
#'
#'
#' # demean interaction term x*y
#' dat <- data.frame(
#'   a = c(1, 2, 3, 4, 1, 2, 3, 4),
#'   x = c(4, 3, 3, 4, 1, 2, 1, 2),
#'   y = c(1, 2, 1, 2, 4, 3, 2, 1),
#'   ID = c(1, 2, 3, 1, 2, 3, 1, 2)
#' )
#' demean(dat, select = c("a", "x*y"), by = "ID")
#'
#' # or in formula-notation
#' demean(dat, select = ~ a + x * y, by = ~ID)
#'
#' @export
demean <- function(
  x,
  select,
  by,
  nested = FALSE,
  suffix_demean = "_within",
  suffix_groupmean = "_between",
  append = TRUE,
  add_attributes = TRUE,
  verbose = TRUE,
  grand_center = FALSE
) {
  degroup(
    x = x,
    select = select,
    by = by,
    nested = nested,
    center = "mean",
    suffix_demean = suffix_demean,
    suffix_groupmean = suffix_groupmean,
    append = append,
    add_attributes = add_attributes,
    verbose = verbose,
    grand_center = grand_center
  )
}


#' @rdname demean
#' @export
degroup <- function(
  x,
  select,
  by,
  nested = FALSE,
  center = "mean",
  suffix_demean = "_within",
  suffix_groupmean = "_between",
  append = TRUE,
  add_attributes = TRUE,
  verbose = TRUE,
  grand_center = FALSE
) {
  # ugly tibbles again... but save original data frame
  original_data <- x
  x <- .coerce_to_dataframe(x)

  if (!is.function(center)) {
    center <- match.arg(
      tolower(center),
      choices = c("mean", "median", "mode", "min", "max")
    )
  }

  if (inherits(select, "formula")) {
    # formula to character, remove "~", split at "+". We don't use `all.vars()`
    # here because we want to keep the interaction terms as they are
    select <- trimws(unlist(
      strsplit(
        gsub("~", "", insight::safe_deparse(select), fixed = TRUE),
        "+",
        fixed = TRUE
      ),
      use.names = FALSE
    ))
  }

  # handle different "by" options
  by_parsed <- .parse_by(by, nested, colnames(x))
  by <- by_parsed$by
  nested <- by_parsed$nested
  chains <- by_parsed$chains

  # identify interaction terms
  interactions_no <- select[!grepl("(\\*|\\:)", select)]
  interactions_yes <- select[grepl("(\\*|\\:)", select)]

  # if we have interaction terms that should be de-meaned, calculate the product
  # of the terms first, then demean the product
  if (length(interactions_yes)) {
    interaction_terms <- lapply(
      strsplit(interactions_yes, "*", fixed = TRUE),
      trimws
    )
    product <- lapply(interaction_terms, function(i) do.call(`*`, x[, i]))
    new_dat <- as.data.frame(stats::setNames(
      product,
      gsub("\\s", "", gsub("*", "_", interactions_yes, fixed = TRUE))
    ))
    x <- cbind(x, new_dat)
    select <- c(interactions_no, colnames(new_dat))
  }

  # check if all variables are present
  not_found <- setdiff(c(select, by), colnames(x))

  if (length(not_found)) {
    insight::format_error(
      paste0(
        "Variable",
        ifelse(length(not_found) > 1, "s ", " "),
        text_concatenate(not_found, enclose = "\""),
        ifelse(length(not_found) > 1, " were", " was"),
        " not found in the dataset."
      ),
      .misspelled_string(
        colnames(x),
        not_found,
        "Possibly misspelled or not yet defined?"
      )
    )
  }

  # names of the components to grand-center
  grand_center <- .check_grand_center(grand_center, by)

  # warn if the data suggest that `by` does not match the design
  if (isTRUE(verbose) && length(by) > 1 && is.null(chains)) {
    .check_grouping_structure(x, by, nested)
  }

  # get data to demean...
  dat <- x[, c(select, by)]

  # find categorical predictors that are coded as factors
  categorical_predictors <- vapply(
    dat[select],
    is.factor,
    FUN.VALUE = logical(1L)
  )

  # convert binary predictors to numeric
  if (any(categorical_predictors)) {
    # convert categorical to numeric, and then demean
    dat[select[categorical_predictors]] <- lapply(
      dat[select[categorical_predictors]],
      function(i) as.numeric(i) - 1
    )
    # convert categorical to dummy, and demean each binary dummy
    for (i in select[categorical_predictors]) {
      if (nlevels(x[[i]]) > 2) {
        for (j in levels(x[[i]])) {
          # create vector with zeros
          f <- rep(0, nrow(x))
          # for each matching level, set dummy to 1
          f[x[[i]] == j] <- 1
          dummy <- data.frame(f)
          # colnames = variable name + factor level
          # also add new dummy variables to "select"
          colnames(dummy) <- sprintf("%s_%s", i, j)
          select <- c(select, sprintf("%s_%s", i, j))
          # add to data
          dat <- cbind(dat, dummy)
        }
      }
    }
    # tell user...
    if (isTRUE(verbose)) {
      insight::format_alert(
        paste0(
          "Categorical predictors (",
          toString(names(categorical_predictors)[categorical_predictors]),
          ") have been coerced to numeric values to compute de- and group-meaned variables.\n"
        )
      )
    }
  }

  # group variables, then calculate the mean-value
  # for variables within each group (the group means). assign
  # mean values to a vector of same length as the data

  gm_fun <- if (is.function(center)) {
    .center_function(center)
  } else {
    switch(
      center,
      mode = function(.gm) {
        distribution_mode(stats::na.omit(.gm), verbose = verbose)
      },
      median = function(.gm) stats::median(.gm, na.rm = TRUE),
      min = function(.gm) min(.gm, na.rm = TRUE),
      max = function(.gm) max(.gm, na.rm = TRUE),
      function(.gm) mean(.gm, na.rm = TRUE)
    )
  }

  # we allow disaggregating level-specific effects for cross-classified multilevel
  # models (see Guo et al. 2024). Eq. 4 defines the components for two crossed
  # variables; footnote 6 and the cc.gmc() function in Appendix C subtract the
  # mean of each crossed variable for three or more

  if (!is.null(chains)) {
    # nested and crossed terms: each term is a chain of nested levels, from the
    # highest to the lowest. The between components of a chain are as in nested
    # designs, and the within component is the value minus the mean in the
    # lowest level of each chain
    if (anyDuplicated(unlist(chains))) {
      insight::format_error("A variable can appear only once in `by`.")
    }
    group_means_list <- list()
    chain_means <- list()
    for (chain in chains) {
      out <- lapply(select, function(i) {
        res <- lapply(seq_along(chain), function(k) {
          stats::ave(dat[[i]], dat[, chain[1:k], drop = FALSE], FUN = gm_fun)
        })
        chain_means[[length(chain_means) + 1L]] <<- res[[length(chain)]]
        if (length(chain) > 1) {
          for (j in length(chain):2) {
            res[[j]] <- res[[j]] - res[[j - 1]]
          }
        }
        res
      })
      for (k in seq_along(chain)) {
        for (m in seq_along(select)) {
          group_means_list[[paste0(select[m], "_", chain[k])]] <- out[[m]][[k]]
        }
      }
    }
    group_means_source <- rep(select, times = length(by))
    group_means_by <- rep(by, each = length(select))
    person_means_list <- lapply(select, function(i) {
      idx <- seq(which(select == i), length(chain_means), by = length(select))
      dat[[i]] - Reduce("+", chain_means[idx])
    })
  } else if (length(by) == 1) {
    # simple case: one level
    group_means_list <- lapply(select, function(i) {
      stats::ave(dat[[i]], dat[[by]], FUN = gm_fun)
    })
    names(group_means_list) <- select
    # the selected variable and the `by` variable of each group-meaned column
    group_means_source <- select
    group_means_by <- rep(by, length(select))
    # create de-meaned variables by subtracting the group mean from each individual value
    person_means_list <- lapply(select, function(i) {
      dat[[i]] - group_means_list[[i]]
    })
  } else if (nested) {
    # nested design: by > 1, nested is explicitly set to TRUE
    # We want:
    # L3_between = xbar(k)
    # L2_between = xbar(j,k) - xbar(k)
    # L1_within = x(ijk) - xbar(jk)
    # , where
    # x(ijk) is the individual value / variable that is measured on level 1
    # xbar(k) <- ave(x_ijk, L3, FUN = mean), the group mean of the variable at highest level
    # xbar(jk) <- ave(x_ijk, L3, L2, FUN = mean), the group mean of the variable at second level
    # With more levels, each level's component is its group mean minus the
    # group mean of the level above it.
    group_means_list <- lapply(select, function(i) {
      out <- lapply(seq_along(by), function(k) {
        stats::ave(dat[[i]], dat[, by[1:k], drop = FALSE], FUN = gm_fun)
      })
      # subtract mean of higher level from lower level. Loop from the lowest
      # level up, so that the subtracted mean is not yet modified
      for (j in length(by):2) {
        out[[j]] <- out[[j]] - out[[j - 1]]
      }
      names(out) <- paste0(i, "_", by)
      out
    })
    group_means_source <- rep(select, each = length(by))
    group_means_by <- rep(by, times = length(select))
    # create de-meaned variables by subtracting the group mean from each individual value
    person_means_list <- lapply(
      # seq_along(select),
      # function(i) dat[[select[i]]] - group_means_list[[i]][[length(by)]]
      select,
      function(i) {
        dat[[i]] - stats::ave(dat[[i]], dat[, by, drop = FALSE], FUN = gm_fun)
      }
    )
  } else {
    # cross-classified design: by > 1
    group_means_list <- lapply(by, function(j) {
      out <- lapply(select, function(i) {
        stats::ave(dat[[i]], dat[[j]], FUN = gm_fun)
      })
      names(out) <- paste0(select, "_", j)
      out
    })
    group_means_list <- unlist(group_means_list, recursive = FALSE)
    group_means_source <- rep(select, times = length(by))
    group_means_by <- rep(by, each = length(select))

    # de-meaned variables for cross-classified design is simply subtracting
    # all group means from each individual value
    person_means_list <- lapply(select, function(i) {
      sum_group_means <- Reduce("+", group_means_list[paste0(i, "_", by)])
      dat[[i]] - sum_group_means
    })
  }

  # preserve names
  names(person_means_list) <- select

  # convert to data frame and add suffix to column names

  group_means <- as.data.frame(group_means_list)
  person_means <- as.data.frame(person_means_list)

  # grand-center the chosen components. Columns are chosen from the recorded
  # `by` variables, not from their names, which `as.data.frame()` can change
  for (k in which(group_means_by %in% grand_center)) {
    group_means[[k]] <- .grand_center_column(
      group_means[[k]],
      dat[[group_means_source[k]]]
    )
  }
  if ("within" %in% grand_center) {
    for (k in seq_along(select)) {
      person_means[[k]] <- .grand_center_column(
        person_means[[k]],
        dat[[select[k]]]
      )
    }
  }

  colnames(person_means) <- sprintf(
    "%s%s",
    colnames(person_means),
    suffix_demean
  )
  colnames(group_means) <- sprintf(
    "%s%s",
    colnames(group_means),
    suffix_groupmean
  )

  if (isTRUE(add_attributes)) {
    person_means[] <- lapply(person_means, function(i) {
      attr(i, "within-effect") <- TRUE
      i
    })
    group_means[] <- lapply(group_means, function(i) {
      attr(i, "between-effect") <- TRUE
      i
    })
  }

  # between and within effects
  out <- cbind(group_means, person_means)

  # append to original data?
  if (isTRUE(append)) {
    # check for unique column names
    duplicated_columns <- intersect(colnames(out), colnames(original_data))
    if (length(duplicated_columns)) {
      insight::format_error(paste0(
        "One or more of the centered variables already exist in the orignal data frame: ", # nolint
        text_concatenate(duplicated_columns, enclose = "`"),
        ". Please rename the affected variable(s) in the original data, or use the arguments `suffix_demean` and `suffix_groupmean` to rename the centered variables." # nolint
      ))
    }
    out <- cbind(original_data, out)
  }

  out
}


#' @rdname demean
#' @export
detrend <- degroup


# helper -----------------------------------------------------------------------

# Returns the names of the components to grand-center: "within" for the
# de-meaned variables and the names of `by` variables for the group-meaned ones.
.check_grand_center <- function(grand_center, by) {
  if (isFALSE(grand_center)) {
    return(character(0))
  }
  if (isTRUE(grand_center)) {
    return(c("within", by))
  }
  if (!is.character(grand_center)) {
    insight::format_error(
      "`grand_center` must be `TRUE`, `FALSE`, or a character vector of component names." # nolint
    )
  }
  if (length(grand_center) && "within" %in% by) {
    insight::format_error(
      "A `by` variable is named \"within\", so `grand_center` cannot name components. Rename that variable, or use `grand_center = TRUE`." # nolint
    )
  }
  allowed <- c("within", by)
  if (anyNA(grand_center) || !all(grand_center %in% allowed)) {
    insight::format_error(paste0(
      "`grand_center` can only name these components: ",
      text_concatenate(allowed, enclose = "\""),
      "."
    ))
  }
  grand_center
}


# Subtracts from a component its mean over the rows where the variable it
# comes from is not missing.
.grand_center_column <- function(component, origin) {
  component - mean(component[!is.na(origin)], na.rm = TRUE)
}


# Wraps a function given in `center`: it gets the non-missing values of a
# group and must return a single number (or `NA`).
.center_function <- function(center) {
  function(.gm) {
    out <- center(.gm[!is.na(.gm)])
    single_number <- is.numeric(out) || (is.logical(out) && is.na(out))
    if (length(out) != 1L || !single_number) {
      insight::format_error(
        "A function in `center` must return a single number for each group."
      )
    }
    out
  }
}

# Returns the variable names in `by` and whether the design is nested.
# `columns` are the column names of the data.
.parse_by <- function(by, nested, columns) {
  # A formula with only "/" (e.g. ~ L4/L3/L2) is nested, like the string
  # "L4/L3/L2". A formula with only "+" keeps the value of `nested`. Only the
  # right-hand side of the formula is read. Operators are read from the calls
  # in the formula, so a backticked column name such as `A/B` is not split.
  if (inherits(by, "formula")) {
    by_rhs <- by[[length(by)]]
    by_operators <- all.names(by_rhs, functions = TRUE)
    by_operators <- setdiff(by_operators, all.vars(by_rhs))
    by_nested <- "/" %in% by_operators
    if (by_nested && "+" %in% by_operators) {
      return(list(
        by = all.vars(by_rhs),
        nested = FALSE,
        chains = lapply(.flatten_call(by_rhs, "+"), .flatten_call, op = "/")
      ))
    }
    if (by_nested) {
      nested <- TRUE
    }
    return(list(by = all.vars(by_rhs), nested = nested))
  }

  # a character vector such as c("L4", "L3/L2") mixes crossed and nested,
  # unless the element with "/" is a column name
  if (length(by) > 1 && any(grepl("/", setdiff(by, columns), fixed = TRUE))) {
    chains <- lapply(by, function(i) {
      if (i %in% columns) i else insight::trim_ws(strsplit(i, "/", fixed = TRUE)[[1]])
    })
    return(list(by = unique(unlist(chains)), nested = FALSE, chains = chains))
  }

  # we also allow lme4-syntax here: if by = "L4/L3/L2", we assume a nested design
  if (length(by) == 1 && grepl("/", by, fixed = TRUE)) {
    # a string such as "C + A/B" mixes crossed and nested
    if (grepl("+", by, fixed = TRUE)) {
      chains <- lapply(
        insight::trim_ws(strsplit(by, "+", fixed = TRUE)[[1]]),
        function(i) insight::trim_ws(strsplit(i, "/", fixed = TRUE)[[1]])
      )
      return(list(by = unique(unlist(chains)), nested = FALSE, chains = chains))
    }
    by <- insight::trim_ws(unlist(
      strsplit(by, "/", fixed = TRUE),
      use.names = FALSE
    ))
    nested <- TRUE
  }

  list(by = by, nested = nested)
}


# Splits a call such as `A + B + C` (for `op = "+"`) into its operands. An
# operand that is not a call of `op` is returned as a character string.
.flatten_call <- function(expr, op) {
  if (is.call(expr) && identical(expr[[1]], as.name(op))) {
    return(c(
      .flatten_call(expr[[2]], op),
      .flatten_call(expr[[3]], op)
    ))
  }
  if (identical(op, "+")) {
    return(list(expr))
  }
  if (is.name(expr)) as.character(expr) else insight::safe_deparse(expr)
}


# For a pair of grouping variables, `p_in_q` is TRUE if each observed value of
# `p` occurs with exactly one value of `q`, and `q_in_p` the reverse. Only
# rows where neither is missing count, and unused factor levels are ignored.
# Both are FALSE if no such row exists.
.nesting_of_pair <- function(p, q) {
  keep <- !is.na(p) & !is.na(q)
  if (!any(keep)) {
    return(c(p_in_q = FALSE, q_in_p = FALSE))
  }
  p <- p[keep]
  q <- q[keep]
  # integer codes, and one row for each observed combination of p and q
  p_id <- match(p, unique(p))
  q_id <- match(q, unique(q))
  first <- !duplicated((q_id - 1) * max(p_id) + p_id)
  c(
    p_in_q = !anyDuplicated(p_id[first]),
    q_in_p = !anyDuplicated(q_id[first])
  )
}


# Warn when the observed values suggest that `by` does not match the design:
# for crossed designs, when one variable is nested in another; for nested
# designs, when an adjacent pair is listed from lower to higher level.
.check_grouping_structure <- function(x, by, nested) {
  if (nested) {
    for (i in seq_len(length(by) - 1)) {
      higher <- by[i]
      lower <- by[i + 1]
      nesting <- .nesting_of_pair(x[[higher]], x[[lower]])
      if (nesting[["p_in_q"]] && !nesting[["q_in_p"]]) {
        insight::format_warning(paste0(
          "`by` lists levels from highest to lowest, but `",
          higher,
          "` is nested in `",
          lower,
          "` in these data: each value of `",
          higher,
          "` occurs with only one value of `",
          lower,
          "`. List `",
          lower,
          "` before `",
          higher,
          "` in `by`."
        ))
      }
    }
  } else {
    # one entry for each pair in which one variable is nested in the other;
    # a one-to-one pair is reported once
    reported <- character(0)
    for (pair in utils::combn(by, 2, simplify = FALSE)) {
      nesting <- .nesting_of_pair(x[[pair[1]]], x[[pair[2]]])
      if (nesting[["p_in_q"]]) {
        lower <- pair[1]
        higher <- pair[2]
      } else if (nesting[["q_in_p"]]) {
        lower <- pair[2]
        higher <- pair[1]
      } else {
        next
      }
      reported <- c(
        reported,
        paste0("`", lower, "` is nested in `", higher, "`")
      )
    }
    if (length(reported)) {
      insight::format_warning(paste0(
        "In these data, ",
        toString(reported),
        ": each value of the first variable occurs with only one value of the second.", # nolint
        " For a nested design, set `nested = TRUE` and list the levels from highest to lowest in `by`. For a crossed design, set `verbose = FALSE` to silence this warning." # nolint
      ))
    }
  }
  invisible(NULL)
}
