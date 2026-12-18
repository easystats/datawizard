test_that("makepredictcall, categorize: median split", {
  train <- mtcars[1:30, ]
  # new data that would get a different median than the training data
  nd <- data.frame(hp = c(125, 130, 135, 140, 145))

  m <- lm(mpg ~ categorize(hp), data = train)
  # reference: base R with the median of the training data
  med <- median(train$hp)
  ref_x <- as.integer(nd$hp >= med) + 1
  ref <- lm(mpg ~ x, data = data.frame(mpg = train$mpg, x = as.integer(train$hp >= med) + 1))
  expect_equal(
    unname(predict(m, nd)),
    unname(predict(ref, data.frame(x = ref_x)))
  )
})

test_that("makepredictcall, categorize: quantile and numeric splits, inclusive breaks", {
  train <- mtcars[1:30, ]
  nd <- data.frame(hp = c(50, 110, 123, 180, 335, 500))

  reference <- function(model, breaks, right, lowest = 1) {
    cuts <- function(v) {
      b <- breaks
      b[1] <- -Inf
      b[length(b)] <- Inf
      as.integer(cut(v, b, include.lowest = TRUE, right = right)) + lowest - 1
    }
    ref <- lm(mpg ~ x, data = data.frame(mpg = train$mpg, x = cuts(train$hp)))
    unname(predict(ref, data.frame(x = cuts(nd$hp))))
  }

  m1 <- lm(mpg ~ categorize(hp, split = "quantile", n_groups = 3), data = train)
  q <- quantile(train$hp, probs = c(1, 2, 3) / 3)
  expect_equal(
    unname(predict(m1, nd)),
    reference(m1, c(min(train$hp), q), right = FALSE)
  )

  m2 <- lm(mpg ~ categorize(hp, split = c(100, 200), breaks = "inclusive"), data = train)
  expect_equal(
    unname(predict(m2, nd)),
    reference(m2, c(min(train$hp), 100, 200, max(train$hp)), right = TRUE)
  )

  m3 <- lm(mpg ~ categorize(hp, split = "equal_length", n_groups = 3), data = train)
  rx <- range(train$hp)
  b <- seq(rx[1], rx[2], length.out = 4)
  b[c(1, 4)] <- c(rx[1] - diff(rx) / 1000, rx[2] + diff(rx) / 1000)
  expect_equal(unname(predict(m3, nd)), reference(m3, b, right = FALSE))
})

test_that("makepredictcall, categorize: lowest, NA for dropped groups, no labels", {
  x <- c(1, 2, 3, 20, 21, 22)
  # inside a model formula, the information is stored
  mf <- model.frame(~ categorize(x, split = c(10, 15, 18), lowest = 0))
  info <- attr(mf[[1]], "predict_info")
  # the groups [10, 15) and [15, 18) are empty in the training data and dropped
  expect_identical(info$kept, c(1L, 4L))
  expect_equal(
    .categorize_predict(c(5, 12, 16, 30), info),
    c(0, NA, NA, 1)
  )
  # `lowest = NULL` numbers the groups from 1
  mf <- model.frame(~ categorize(x, split = 10, lowest = NULL))
  expect_equal(.categorize_predict(c(0, 50), attr(mf[[1]], "predict_info")), c(1, 2))

  # outside of a model formula, the output is a plain numeric vector
  expect_identical(categorize(x, split = 10), c(1, 1, 1, 2, 2, 2))

  # factors from `labels` are unchanged: no attribute, no class
  out <- categorize(x, split = 10, labels = c("a", "b"))
  expect_s3_class(out, "factor", exact = TRUE)
  expect_null(attr(out, "predict_info"))
})

test_that("categorize output unchanged for data frames", {
  expect_false(inherits(categorize(mtcars[1:3])$mpg, "dw_categorize"))
  expect_false(inherits(categorize(mtcars$mpg), "dw_categorize"))
  expect_false(inherits(categorize(factor(c("a", "b", "c"))), "dw_categorize"))
})
