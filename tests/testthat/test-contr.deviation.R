test_that("contr.deviation", {
  c.treatment <- solve(cbind(Intercept = 1, contr.treatment(3)))
  c.sum <- solve(cbind(Intercept = 1, contr.sum(3)))
  c.deviation <- solve(cbind(Intercept = 1, contr.deviation(3)))

  expect_equal(c.deviation[1, ], c.sum[1, ], tolerance = 1e-8)
  expect_equal(c.deviation[-1, ], c.treatment[-1, ], tolerance = 1e-8)
})

test_that("contr.deviation | snapshot", {
  skip_if_not_installed("base", "4.3")
  # IF THIS TESTS FAILS, UPDATE THE EXAMPLE

  data("mtcars")
  mtcars <- data_modify(mtcars, cyl = factor(cyl))
  mtcars <- data_modify(mtcars, am = factor(am))
  mtcars <- data_arrange(mtcars, select = c("cyl", "am"))

  contrasts(mtcars$cyl) <- contr.deviation
  c.deviation <- cbind(Intercept = 1, contrasts(mtcars$cyl))
  expect_snapshot(solve(c.deviation))

  mm <- unique(model.matrix(~ cyl * am, data = mtcars))
  rownames(mm) <- c(
    "cyl4.am0",
    "cyl4.am1",
    "cyl6.am0",
    "cyl6.am1",
    "cyl8.am0",
    "cyl8.am1"
  )

  expect_snapshot(solve(mm))
})

test_that("contr.wsum", {
  x <- factor(mtcars$cyl)
  cm <- contr.wsum(x)
  expect_true(is.matrix(cm))
  expect_identical(rownames(cm), c("4", "6", "8"))
  expect_identical(colnames(cm), c("4", "6"))
  expect_equal(unname(cm["8", ]), c(-0.7857143, -0.5), tolerance = 1e-6)
  # weighted sum of each column is 0
  expect_equal(as.vector(table(x) %*% cm), c(0, 0), tolerance = 1e-8)

  # intercept is the sample mean
  d <- data.frame(y = mtcars$mpg, g = x)
  contrasts(d$g) <- contr.wsum(d$g)
  expect_equal(unname(coef(lm(y ~ g, data = d))[1]), mean(d$y), tolerance = 1e-8)

  # reference level: rows keep the order of the levels
  cm2 <- contr.wsum(x, ref = "4")
  expect_identical(rownames(cm2), c("4", "6", "8"))
  expect_identical(colnames(cm2), c("6", "8"))
  expect_equal(as.vector(table(x) %*% cm2), c(0, 0), tolerance = 1e-8)
  contrasts(d$g) <- cm2
  m <- lm(y ~ g, data = d)
  expect_equal(unname(coef(m)[1]), mean(d$y), tolerance = 1e-8)
  # coefficients are deviations of the group means from the sample mean
  expect_equal(
    unname(coef(m)[-1]),
    as.vector(tapply(d$y, d$g, mean)[c("6", "8")] - mean(d$y)),
    tolerance = 1e-8
  )

  expect_error(contr.wsum(x, ref = "5"), "single level")
  expect_error(contr.wsum(factor("a")), "two levels")
  with_unused_level <- factor(x, levels = c(levels(x), "unused"))
  expect_error(contr.wsum(with_unused_level), "at least one observation")
  expect_error(contr.wsum(c("a", "b", NA, NA)), "full factor data")
  d <- data.frame(y = mtcars$mpg, g = x)
  expect_error(
    lm(y ~ g, data = d, contrasts = list(g = "contr.wsum")),
    "full factor data"
  )
  expect_error(
    {
      contrasts(x) <- contr.wsum
    },
    "full factor data"
  )
  expect_error(
    lm(y ~ g, data = d, contrasts = list(g = contr.wsum)),
    "full factor data"
  )
})
