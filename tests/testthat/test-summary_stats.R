test_that("var_pop and sd_pop divide by n", {
  x <- c(2, 4, 4, 4, 5, 5, 7, 9)
  expect_equal(var_pop(x), 4, tolerance = 1e-8)
  expect_equal(sd_pop(x), 2, tolerance = 1e-8)
  expect_equal(var_pop(c(x, NA)), 4, tolerance = 1e-8)
  expect_true(is.na(var_pop(c(x, NA), remove_na = FALSE)))
  expect_equal(var_pop(mtcars$mpg), var(mtcars$mpg) * 31 / 32, tolerance = 1e-8)
  expect_error(var_pop("a"), regex = "numeric")
})

test_that("gmd matches the pairwise definition", {
  x <- c(1, 2, 4, 8)
  d <- as.matrix(dist(x))
  expect_equal(gmd(x), sum(d) / (4 * 3), tolerance = 1e-8)
  set.seed(1)
  y <- rnorm(50)
  expect_equal(gmd(y), mean(as.matrix(dist(y))[upper.tri(diag(50))]), tolerance = 1e-8)
  expect_equal(gmd(c(y, NA)), gmd(y), tolerance = 1e-8)
  expect_true(is.na(gmd(1)))
})

test_that("weighted_se", {
  x <- c(3.7, 3.3, 3.5, 2.8)
  w <- c(5, 5, 4, 1) / 15
  expect_equal(weighted_se(x, w), weighted_sd(x, w) / sqrt(sum(w)^2 / sum(w^2)), tolerance = 1e-8)
  expect_equal(weighted_se(x), sd(x) / 2, tolerance = 1e-8)
  expect_equal(weighted_se(x, rep(2, 4)), sd(x) / 2, tolerance = 1e-8)
  expect_equal(weighted_se(c(x, NA), c(w, 1)), weighted_se(x, w), tolerance = 1e-8)
})
