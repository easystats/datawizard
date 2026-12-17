#' Deviation Contrast Matrix
#'
#' Build a deviation contrast matrix, a type of _effects contrast_ matrix.
#'
#' @param n A vector of levels for a factor, or the number of levels.
#' @param base An integer specifying which group is considered the
#'  baseline group. Ignored if `contrasts` is `FALSE`.
#' @param contrasts A logical indicating whether contrasts should be computed.
#' @param sparse Logical indicating if the result should be sparse
#' (of class [Matrix::dgCMatrix-class]).
#'
#' @details
#' In effects coding, unlike treatment/dummy coding
#' ([stats::contr.treatment()]), each contrast sums to 0. In regressions models,
#' this results in an intercept that represents the (unweighted) average of the
#' group means. In ANOVA settings, this also guarantees that lower order effects
#' represent _main_ effects (and not _simple_ or _conditional_ effects, as is
#' the case when using R's default [stats::contr.treatment()]).
#' \cr\cr
#' Deviation coding (`contr.deviation`) is a type of effects coding. With
#' deviation coding, the coefficients for factor variables are interpreted as
#' the difference of each factor level from the base level (this is the same
#' interpretation as with treatment/dummy coding). For example, for a factor
#' `group` with levels "A", "B", and "C", with `contr.devation`, the intercept
#' represents the overall mean (average of the group means for the 3 groups),
#' and the coefficients `groupB` and `groupC` represent the differences between
#' the A group mean and the B and C group means, respectively.
#' \cr\cr
#' Sum coding ([stats::contr.sum()]) is another type of effects coding. With sum
#' coding, the coefficients for factor variables are interpreted as the
#' difference of each factor level from **the grand (across-groups) mean**. For
#' example, for a factor `group` with levels "A", "B", and "C", with
#' `contr.sum`, the intercept represents the overall mean (average of the group
#' means for the 3 groups), and the coefficients `group1` and `group2` represent
#' the differences the
#' **A** and **B** group means from the overall mean, respectively.
#'
#' @seealso [stats::contr.sum()]
#'
#' @examplesIf !identical(Sys.getenv("IN_PKGDOWN"), "true")
#' \donttest{
#' data("mtcars")
#'
#' mtcars <- data_modify(mtcars, cyl = factor(cyl))
#'
#' c.treatment <- cbind(Intercept = 1, contrasts(mtcars$cyl))
#' solve(c.treatment)
#' #>            4 6 8
#' #> Intercept  1 0 0  # mean of the 1st level
#' #> 6         -1 1 0  # 2nd level - 1st level
#' #> 8         -1 0 1  # 3rd level - 1st level
#'
#' contrasts(mtcars$cyl) <- contr.sum
#' c.sum <- cbind(Intercept = 1, contrasts(mtcars$cyl))
#' solve(c.sum)
#' #>                4      6      8
#' #> Intercept  0.333  0.333  0.333   # overall mean
#' #>            0.667 -0.333 -0.333   # deviation of 1st from overall mean
#' #>           -0.333  0.667 -0.333   # deviation of 2nd from overall mean
#'
#'
#' contrasts(mtcars$cyl) <- contr.deviation
#' c.deviation <- cbind(Intercept = 1, contrasts(mtcars$cyl))
#' solve(c.deviation)
#' #>                4     6     8
#' #> Intercept  0.333 0.333 0.333   # overall mean
#' #> 6         -1.000 1.000 0.000   # 2nd level - 1st level
#' #> 8         -1.000 0.000 1.000   # 3rd level - 1st level
#'
#' ## With Interactions -----------------------------------------
#' mtcars <- data_modify(mtcars, am = C(am, contr = contr.deviation))
#' mtcars <- data_arrange(mtcars, select = c("cyl", "am"))
#'
#' mm <- unique(model.matrix(~ cyl * am, data = mtcars))
#' rownames(mm) <- c(
#'   "cyl4.am0", "cyl4.am1", "cyl6.am0",
#'   "cyl6.am1", "cyl8.am0", "cyl8.am1"
#' )
#'
#' solve(mm)
#' #>             cyl4.am0 cyl4.am1 cyl6.am0 cyl6.am1 cyl8.am0 cyl8.am1
#' #> (Intercept)    0.167    0.167    0.167    0.167    0.167    0.167  # overall mean
#' #> cyl6          -0.500   -0.500    0.500    0.500    0.000    0.000  # cyl MAIN eff: 2nd - 1st
#' #> cyl8          -0.500   -0.500    0.000    0.000    0.500    0.500  # cyl MAIN eff: 2nd - 1st
#' #> am1           -0.333    0.333   -0.333    0.333   -0.333    0.333  # am MAIN eff
#' #> cyl6:am1       1.000   -1.000   -1.000    1.000    0.000    0.000
#' #> cyl8:am1       1.000   -1.000    0.000    0.000   -1.000    1.000
#' }
#'
#' @export
contr.deviation <- function(n, base = 1, contrasts = TRUE, sparse = FALSE) {
  cont <- stats::contr.treatment(
    n,
    base = base,
    contrasts = contrasts,
    sparse = sparse
  )
  if (contrasts) {
    n <- nrow(cont)
    cont <- cont - 1 / n
  }
  cont
}

#' Weighted Effect Coding Contrast Matrix
#'
#' Build a weighted effect coding contrast matrix from the observed group
#' sizes of a factor.
#'
#' @param x A factor, or a vector that is coerced to a factor. At least one
#' level must have multiple observations. `NA` values do not count toward
#' group sizes.
#' @param ref The reference level, given as a level name. The reference level
#' has no column in the contrast matrix. By default, the last level.
#' @param ... A `contrasts` argument gives an error. R passes only the
#' levels to contrast functions supplied by name or as a function, for example
#' with `contrasts = list(g = "contr.wsum")` or
#' `contrasts = list(g = contr.wsum)` in a model. Assign the contrast matrix
#' directly with `contrasts(x) <- contr.wsum(x)`.
#'
#' @details
#' In effect coding (also known as deviation or ANOVA coding, see
#' [contr.deviation()] and [stats::contr.sum()]), the parameters represent the
#' deviation of each category from the grand mean across all categories, which
#' is the unweighted average of the group means. The sum of all parameters is
#' constrained to 0. This ignores the different numbers of observations in the
#' categories.
#' \cr\cr
#' In weighted effect coding, the parameters represent the deviation of each
#' category from the sample mean. The weighted sum of all parameters is
#' constrained to 0, with the number of observations per category as weights.
#' In a regression model without other predictors, the intercept equals the
#' sample mean of the outcome. The contrasts depend on the data, and have to be
#' recomputed if the data changes. Thus, assign the matrix to the factor with
#' `contrasts(x) <- contr.wsum(x)`. The function returns the same matrix as
#' `wec::contr.wec()`, see Nieuwenhuis et al. (2017).
#'
#' Select complete cases for the outcome and all predictors in the model
#' before building the contrast matrix. Otherwise, `lm()` can drop rows after
#' the matrix is computed, and the intercept may differ from the mean of
#' the outcomes used in the model.
#'
#' @return A contrast matrix with one row per level of `x`, in the order of the
#' levels, and one column per level except `ref`.
#'
#' @references
#' Nieuwenhuis, R., Te Grotenhuis, M., and Pelzer, B. (2017). Weighted Effect
#' Coding for Observational Data with wec. The R Journal, 9(1), 477-485.
#'
#' @seealso [contr.deviation()], [stats::contr.sum()]
#'
#' @examples
#' mtcars$cyl_f <- factor(mtcars$cyl)
#' contr.wsum(mtcars$cyl_f)
#'
#' contrasts(mtcars$cyl_f) <- contr.wsum(mtcars$cyl_f)
#' m <- lm(mpg ~ cyl_f, data = mtcars)
#' # the intercept is the sample mean
#' coef(m)[1]
#' mean(mtcars$mpg)
#'
#' @export
contr.wsum <- function(x, ref = NULL, ...) {
  x <- as.factor(x)
  lvls <- levels(x)
  n <- length(lvls)

  if (n < 2L) {
    insight::format_error("`x` must have at least two levels.")
  }
  if (is.null(ref)) {
    ref <- lvls[n]
  } else if (length(ref) != 1L || !ref %in% lvls) {
    insight::format_error(
      "`ref` must be a single level of `x`.",
      paste0("Available levels: ", toString(lvls), ".")
    )
  }
  ref_idx <- match(ref, lvls)

  tab <- table(x)
  if (any(tab == 0L)) {
    insight::format_error("Each level of `x` needs at least one observation.")
  }
  # Indirect contrast calls receive only the levels of the factor.
  if ("contrasts" %in% names(list(...)) || all(tab == 1L)) {
    insight::format_error(
      "`contr.wsum()` needs the full factor data with at least one repeated level.",
      "Assign the contrast matrix directly with `contrasts(x) <- contr.wsum(x)`."
    )
  }
  prop <- proportions(tab)

  # rows stay in the order of the levels, because `contrasts<-` matches rows
  # to levels by position
  out <- diag(n)[, -ref_idx, drop = FALSE]
  dimnames(out) <- list(lvls, lvls[-ref_idx])
  out[ref_idx, ] <- -unname(prop[-ref_idx] / prop[ref_idx])
  out
}
