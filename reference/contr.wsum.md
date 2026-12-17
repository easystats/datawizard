# Weighted Effect Coding Contrast Matrix

Build a weighted effect coding contrast matrix from the observed group
sizes of a factor.

## Usage

``` r
contr.wsum(x, ref = NULL, ...)
```

## Arguments

- x:

  A factor, or a vector that is coerced to a factor. At least one level
  must have multiple observations. `NA` values do not count toward group
  sizes.

- ref:

  The reference level, given as a level name. The reference level has no
  column in the contrast matrix. By default, the last level.

- ...:

  A `contrasts` argument gives an error. R passes only the levels to
  contrast functions supplied by name or as a function, for example with
  `contrasts = list(g = "contr.wsum")` or
  `contrasts = list(g = contr.wsum)` in a model. Assign the contrast
  matrix directly with `contrasts(x) <- contr.wsum(x)`.

## Value

A contrast matrix with one row per level of `x`, in the order of the
levels, and one column per level except `ref`.

## Details

In effect coding (also known as deviation or ANOVA coding, see
[`contr.deviation()`](https://easystats.github.io/datawizard/reference/contr.deviation.md)
and [`stats::contr.sum()`](https://rdrr.io/r/stats/contrast.html)), the
parameters represent the deviation of each category from the grand mean
across all categories, which is the unweighted average of the group
means. The sum of all parameters is constrained to 0. This ignores the
different numbers of observations in the categories.\
\
In weighted effect coding, the parameters represent the deviation of
each category from the sample mean. The weighted sum of all parameters
is constrained to 0, with the number of observations per category as
weights. In a regression model without other predictors, the intercept
equals the sample mean of the outcome. The contrasts depend on the data,
and have to be recomputed if the data changes. Thus, assign the matrix
to the factor with `contrasts(x) <- contr.wsum(x)`. The function returns
the same matrix as `wec::contr.wec()`, see Nieuwenhuis et al. (2017).

Select complete cases for the outcome and all predictors in the model
before building the contrast matrix. Otherwise,
[`lm()`](https://rdrr.io/r/stats/lm.html) can drop rows after the matrix
is computed, and the intercept may differ from the mean of the outcomes
used in the model.

## References

Nieuwenhuis, R., Te Grotenhuis, M., and Pelzer, B. (2017). Weighted
Effect Coding for Observational Data with wec. The R Journal, 9(1),
477-485.

## See also

[`contr.deviation()`](https://easystats.github.io/datawizard/reference/contr.deviation.md),
[`stats::contr.sum()`](https://rdrr.io/r/stats/contrast.html)

## Examples

``` r
mtcars$cyl_f <- factor(mtcars$cyl)
contr.wsum(mtcars$cyl_f)
#>            4    6
#> 4  1.0000000  0.0
#> 6  0.0000000  1.0
#> 8 -0.7857143 -0.5

contrasts(mtcars$cyl_f) <- contr.wsum(mtcars$cyl_f)
m <- lm(mpg ~ cyl_f, data = mtcars)
# the intercept is the sample mean
coef(m)[1]
#> (Intercept) 
#>    20.09062 
mean(mtcars$mpg)
#> [1] 20.09062
```
