d <- data.frame(
  gender = c("f", "f", "f", "m", "m", "f", "m", "f", "f", "m"),
  age = c("young", "old", "old", "young", "old", "young", "old", "old", "young", "old")
)
targets <- list(gender = c(f = 0.5, m = 0.5), age = c(young = 0.4, old = 0.6))

test_that("rake_weights matches the target margins", {
  w <- rake_weights(d, targets)
  expect_length(w, nrow(d))
  expect_equal(mean(w), 1)
  expect_equal(as.vector(tapply(w, d$gender, sum) / sum(w)), c(0.5, 0.5), tolerance = 1e-5)
  expect_equal(as.vector(tapply(w, d$age, sum) / sum(w)), c(0.6, 0.4), tolerance = 1e-5)
})

test_that("rake_weights agrees with survey::rake", {
  skip_if_not_installed("survey")
  des <- survey::svydesign(ids = ~1, data = d, weights = ~1)
  raked <- survey::rake(
    des,
    list(~gender, ~age),
    list(
      data.frame(gender = c("f", "m"), Freq = c(5, 5)),
      data.frame(age = c("young", "old"), Freq = c(4, 6))
    ),
    control = list(maxit = 1000, epsilon = 1e-10, verbose = FALSE)
  )
  ref <- as.vector(stats::weights(raked))
  expect_equal(rake_weights(d, targets), ref * length(ref) / sum(ref), tolerance = 1e-4)
})

test_that("rake_weights accepts counts, factors, starting weights, and missing values", {
  expect_equal(
    rake_weights(d, list(gender = c(f = 50, m = 50), age = c(young = 4, old = 6))),
    rake_weights(d, targets)
  )
  d2 <- d
  d2$gender <- factor(d2$gender)
  expect_equal(rake_weights(d2, targets), rake_weights(d, targets))

  d3 <- d
  d3$start <- seq_len(nrow(d3))
  w <- rake_weights(d3, targets, weights = "start")
  expect_equal(as.vector(tapply(w, d3$age, sum) / sum(w)), c(0.6, 0.4), tolerance = 1e-5)

  d4 <- d
  d4$age[2] <- NA
  w <- rake_weights(d4, targets)
  expect_true(is.na(w[2]))
  expect_equal(mean(w, na.rm = TRUE), 1)
})

test_that("rake_weights errors and warns", {
  expect_error(rake_weights(d, list(nope = c(a = 1))), regex = "Can't find")
  expect_error(rake_weights(d, list(1)), regex = "named list")
  expect_error(
    rake_weights(d, list(gender = c(f = 0.5, m = 0.3, x = 0.2))),
    regex = "no cases"
  )
  expect_error(rake_weights(d, list(gender = c(f = 1))), regex = "without a target")
  # inconsistent margins: no common solution
  d5 <- data.frame(a = c("x", "x", "y", "y"), b = c("u", "v", "u", "v"))
  d5 <- d5[c(1, 2, 3), ]
  expect_warning(
    rake_weights(d5, list(a = c(x = 0.1, y = 0.9), b = c(u = 0.1, v = 0.9)), max_iterations = 20),
    regex = "converge"
  )
})
