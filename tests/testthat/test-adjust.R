test_that("adjust multilevel", {
  skip_if_not_installed("lme4")
  adj <- adjust(
    iris[c("Sepal.Length", "Species")],
    multilevel = TRUE,
    bayesian = FALSE
  )
  # High tolerance to avoid issues on some R CMD check specification, see #592
  expect_equal(
    head(adj$Sepal.Length),
    c(0.08698, -0.11302, -0.31302, -0.41302, -0.01302, 0.38698),
    tolerance = 1e-1
  )
})

test_that("adjust", {
  adj <- adjust(
    iris[c("Sepal.Length", "Species")],
    multilevel = FALSE,
    bayesian = FALSE
  )
  expect_equal(
    head(adj$Sepal.Length),
    c(0.094, -0.106, -0.306, -0.406, -0.006, 0.394),
    tolerance = 1e-3
  )
})

# select helpers ------------------------------
test_that("adjust regex", {
  expect_identical(
    adjust(mtcars, select = "pg", regex = TRUE),
    adjust(mtcars, select = "mpg")
  )
  expect_identical(
    adjust(mtcars, select = "pg$", regex = TRUE),
    adjust(mtcars, select = "mpg")
  )
})

# select helpers ------------------------------
test_that("adjust, invalid column names", {
  data(iris)
  colnames(iris)[1] <- "I am"
  expect_error(
    adjust(iris[c("I am", "Species")], multilevel = FALSE, bayesian = FALSE),
    regex = "Bad column names"
  )
})

test_that("adjust additive, factor before numeric effects", {
  skip_if_not_installed("gamm4")
  d <- iris[c("Sepal.Length", "Species", "Sepal.Width", "Petal.Length")]
  adj <- adjust(d, select = "Sepal.Length", additive = TRUE)
  m <- gamm4::gamm4(
    Sepal.Length ~ Species + s(Sepal.Width) + s(Petal.Length),
    data = d
  )
  expect_equal(
    adj$Sepal.Length,
    unname(insight::get_residuals(m)),
    tolerance = 1e-6
  )
})

# passing arguments to the model-fitting function ------------------------------
test_that("adjust passes ... to lm()", {
  d <- iris[c("Sepal.Length", "Species")]
  w <- seq_len(nrow(d)) / nrow(d)
  adj <- adjust(d, weights = w)
  m <- stats::lm(Sepal.Length ~ Species, data = d, weights = w)
  expect_equal(
    adj$Sepal.Length,
    unname(stats::residuals(m)),
    tolerance = 1e-6
  )
})

test_that("adjust passes ... to lme4::lmer()", {
  skip_if_not_installed("lme4")
  d <- iris[c("Sepal.Length", "Species")]
  adj <- adjust(d, multilevel = TRUE, REML = FALSE)
  m <- lme4::lmer(Sepal.Length ~ (1 | Species), data = d, REML = FALSE)
  expect_equal(
    adj$Sepal.Length,
    unname(stats::residuals(m)),
    tolerance = 1e-6
  )
})

test_that("adjust passes ... to gamm4::gamm4()", {
  skip_if_not_installed("gamm4")
  d <- iris[c("Sepal.Length", "Sepal.Width")]
  adj <- adjust(
    d,
    effect = "Sepal.Width",
    select = "Sepal.Length",
    additive = TRUE,
    REML = FALSE
  )
  m <- gamm4::gamm4(Sepal.Length ~ s(Sepal.Width), data = d, REML = FALSE)
  expect_equal(
    adj$Sepal.Length,
    unname(insight::get_residuals(m)),
    tolerance = 1e-6
  )
})

test_that("adjust passes ... to rstanarm::stan_glm()", {
  skip_on_cran()
  skip_if_not_installed("rstanarm")
  d <- iris[c("Sepal.Length", "Sepal.Width")]
  # `refresh` replaces the default of 0
  progress <- utils::capture.output({
    adj <- suppressWarnings(adjust(
      d,
      effect = "Sepal.Width",
      select = "Sepal.Length",
      bayesian = TRUE,
      chains = 1L,
      iter = 200L,
      seed = 1L,
      refresh = 50L
    ))
  })
  expect_true(any(grepl("Iteration", progress, fixed = TRUE)))
  m <- suppressWarnings(rstanarm::stan_glm(
    Sepal.Length ~ Sepal.Width,
    data = d,
    refresh = 0L,
    chains = 1L,
    iter = 200L,
    seed = 1L
  ))
  expect_equal(
    adj$Sepal.Length,
    unname(insight::get_residuals(m)),
    tolerance = 1e-6
  )
})

test_that("adjust passes ... to rstanarm::stan_glmer()", {
  skip_on_cran()
  skip_if_not_installed("rstanarm")
  # should work without attaching rstanarm
  expect_false("package:rstanarm" %in% search())
  d <- iris[c("Sepal.Length", "Species")]
  adj <- suppressWarnings(adjust(
    d,
    multilevel = TRUE,
    bayesian = TRUE,
    chains = 1L,
    iter = 200L,
    seed = 1L
  ))
  m <- suppressWarnings(rstanarm::stan_glmer(
    Sepal.Length ~ (1 | Species),
    data = d,
    family = "gaussian",
    refresh = 0L,
    chains = 1L,
    iter = 200L,
    seed = 1L
  ))
  expect_equal(
    adj$Sepal.Length,
    unname(insight::get_residuals(m)),
    tolerance = 1e-6
  )
})

test_that("adjust passes ... to rstanarm::stan_gamm4()", {
  skip_on_cran()
  skip_if_not_installed("rstanarm")
  skip_if_not_installed("mgcv")
  d <- iris[c("Sepal.Length", "Sepal.Width")]
  adj <- suppressWarnings(adjust(
    d,
    effect = "Sepal.Width",
    select = "Sepal.Length",
    additive = TRUE,
    bayesian = TRUE,
    chains = 1L,
    iter = 200L,
    seed = 1L
  ))
  m <- suppressWarnings(rstanarm::stan_gamm4(
    Sepal.Length ~ s(Sepal.Width),
    data = d,
    refresh = 0L,
    chains = 1L,
    iter = 200L,
    seed = 1L
  ))
  expect_equal(
    adj$Sepal.Length,
    unname(insight::get_residuals(m)),
    tolerance = 1e-6
  )
})

test_that("adjust keeps values on their rows when the model drops rows", {
  d <- mtcars[c("mpg", "wt")]
  w <- c(NA, rep(1, 31))
  # oracle: the residuals of the same fit, with NA on the row it drops
  m <- stats::lm(mpg ~ 1 + wt, data = d, weights = w)
  adj <- adjust(d, effect = "wt", select = "mpg", weights = w)
  expect_equal(adj$mpg, c(NA, unname(stats::residuals(m))), tolerance = 1e-6)

  # oracle: na.exclude already returns one residual per row, with NA on row 3
  d$mpg[3] <- NA
  m <- stats::lm(mpg ~ 1 + wt, data = d, na.action = na.exclude)
  adj <- adjust(d, effect = "wt", select = "mpg", na.action = na.exclude)
  expect_equal(adj$mpg, unname(stats::residuals(m)), tolerance = 1e-6)
})

test_that("adjust with design keeps the effect of the design columns", {
  d <- mtcars[c("mpg", "wt", "hp")]
  # oracle: the residuals of the full model plus the contribution of `hp`
  m <- stats::lm(mpg ~ 1 + wt + hp, data = d)
  b <- stats::coef(m)
  adj <- adjust(d, effect = "wt", design = "hp", select = "mpg")
  expect_equal(adj$mpg, unname(stats::residuals(m) + b["hp"] * (d$hp - mean(d$hp))), tolerance = 1e-6)
  expect_equal(mean(adj$mpg), 0, tolerance = 1e-6)
  expect_identical(adj$wt, d$wt)

  # formula input, and `keep_intercept`
  adj2 <- adjust(d, effect = ~wt, design = ~hp, select = "mpg", keep_intercept = TRUE)
  expect_equal(adj2$mpg, unname(d$mpg - b["wt"] * (d$wt - mean(d$wt))), tolerance = 1e-6)

  # without `design`, the result is unchanged
  expect_equal(
    adjust(d, effect = c("wt", "hp"), select = "mpg")$mpg,
    unname(stats::residuals(m)),
    tolerance = 1e-6
  )
})

test_that("adjust with design uses sum coding and drops unused factor levels", {
  d <- mtcars[c("mpg", "wt")]
  d$cyl <- factor(mtcars$cyl, levels = c("2", "4", "6", "8"))
  model <- stats::lm(mpg ~ wt + cyl, d, contrasts = list(cyl = "contr.sum"))
  b <- stats::coef(model)
  expected <- unname(d$mpg - b["(Intercept)"] - b["wt"] * d$wt)
  expect_equal(adjust(d, effect = "wt", design = "cyl", select = "mpg")$mpg, expected, tolerance = 1e-6)

  d$cyl <- stats::relevel(d$cyl, "8")
  expect_equal(adjust(d, effect = "wt", design = "cyl", select = "mpg")$mpg, expected, tolerance = 1e-6)
  explicit <- adjust(d, effect = "wt", design = "cyl", select = "mpg", contrasts = list(cyl = "contr.helmert"))
  expect_equal(explicit$mpg, expected, tolerance = 1e-6)

  factor_only <- adjust(d, effect = character(), design = "cyl", select = "mpg")
  group_mean <- mean(tapply(d$mpg, droplevels(d$cyl), mean))
  expect_equal(factor_only$mpg, d$mpg - group_mean, tolerance = 1e-6)
})

test_that("adjust uses sum coding for logical design variables", {
  d <- mtcars[c("mpg", "wt")]
  d$vs <- mtcars$vs == 1
  original <- adjust(d, effect = "wt", design = "vs", select = "mpg")$mpg
  d$vs <- !d$vs
  recoded <- adjust(d, effect = "wt", design = "vs", select = "mpg")$mpg
  expect_equal(recoded, original, tolerance = 1e-6)
})

test_that("adjust overrides only the specified contrasts", {
  d <- mtcars[c("mpg", "gear", "cyl")]
  d$gear <- factor(d$gear)
  d$cyl <- factor(d$cyl)
  overrides <- list(gear = "contr.helmert")
  model <- stats::lm(mpg ~ gear + cyl, d, contrasts = c(overrides, list(cyl = "contr.sum")))
  keep <- attr(stats::model.matrix(model), "assign") == 2L
  expected <- stats::residuals(model) + stats::model.matrix(model)[, keep] %*% stats::coef(model)[keep]

  original <- adjust(d, effect = "gear", design = "cyl", select = "mpg", contrasts = overrides)$mpg
  expect_equal(original, as.vector(expected), tolerance = 1e-6)
  d$cyl <- stats::relevel(d$cyl, "8")
  releveled <- adjust(d, effect = "gear", design = "cyl", select = "mpg", contrasts = overrides)$mpg
  expect_equal(releveled, original, tolerance = 1e-6)
})

test_that("adjust forwards weights and subset after a contrast override", {
  d <- mtcars[c("mpg", "gear", "cyl")]
  d$gear <- factor(d$gear)
  d$cyl <- factor(d$cyl)
  overrides <- list(gear = "contr.helmert", cyl = "contr.sum")
  w <- seq_len(nrow(d)) / nrow(d)
  retain <- seq_len(nrow(d)) %% 3L != 0L

  model <- stats::lm(mpg ~ gear + cyl, d, contrasts = overrides, weights = w, subset = retain)
  matrix <- stats::model.matrix(model)
  keep <- attr(matrix, "assign") == 2L
  expected <- rep(NA_real_, nrow(d))
  expected[retain] <- stats::residuals(model) + matrix[, keep] %*% stats::coef(model)[keep]

  out <- adjust(d, effect = "gear", design = "cyl", select = "mpg", contrasts = overrides, weights = w, subset = retain)
  expect_equal(out$mpg, expected, tolerance = 1e-6)
})

test_that("adjust restores centered design terms on fitted rows", {
  d <- mtcars[c("mpg", "wt", "hp")]
  d$mpg[3] <- NA_real_
  weights <- c(NA, rep(1, nrow(d) - 1L))
  model <- stats::lm(mpg ~ wt + hp, d, na.action = stats::na.exclude, weights = weights)
  used <- !is.na(stats::residuals(model))
  expected <- unname(stats::residuals(model))
  expected[used] <- expected[used] + stats::coef(model)["hp"] * (d$hp[used] - mean(d$hp[used]))
  out <- adjust(d, effect = "wt", design = "hp", select = "mpg", na.action = stats::na.exclude, weights = weights)
  expect_equal(out$mpg, expected, tolerance = 1e-6)
})

test_that("adjust with design, multilevel", {
  skip_if_not_installed("lme4")
  d <- mtcars[c("mpg", "wt", "hp")]
  d$cyl <- factor(mtcars$cyl)
  m <- lme4::lmer(mpg ~ 1 + wt + hp + (1 | cyl), data = d)
  adj <- adjust(d, effect = c("wt", "cyl"), design = "hp", select = "mpg", multilevel = TRUE)
  expect_equal(
    adj$mpg,
    unname(stats::residuals(m) + lme4::fixef(m)["hp"] * (d$hp - mean(d$hp))),
    tolerance = 1e-4
  )
})

test_that("adjust with design returns partial residuals plus a constant", {
  # partial residuals: residuals of the model plus the fitted design terms
  model <- lm(mpg ~ cyl + hp + wt, data = mtcars)
  partial <- residuals(model) + coef(model)["hp"] * mtcars$hp + coef(model)["wt"] * mtcars$wt
  adj <- adjust(mtcars, effect = "cyl", design = c("hp", "wt"), select = "mpg")
  expect_equal(adj$mpg - mean(adj$mpg), partial - mean(partial), ignore_attr = TRUE)

  skip_if_not_installed("lme4")
  d <- mtcars
  d$cyl <- factor(d$cyl)
  model <- lme4::lmer(mpg ~ hp + wt + (1 | cyl), data = d)
  b <- lme4::fixef(model)
  partial <- residuals(model) + b["hp"] * d$hp + b["wt"] * d$wt
  adj <- adjust(
    d,
    effect = "cyl",
    design = c("hp", "wt"),
    select = "mpg",
    multilevel = TRUE
  )
  expect_equal(
    adj$mpg - mean(adj$mpg),
    partial - mean(partial),
    tolerance = 1e-5,
    ignore_attr = TRUE
  )
})

test_that("adjust with design, errors", {
  expect_error(adjust(mtcars, design = "hp", additive = TRUE), regex = "not supported")
  expect_error(adjust(mtcars, design = "hp", bayesian = TRUE), regex = "not supported")
  expect_error(adjust(mtcars, design = "nope"), regex = "Can't find")
})
