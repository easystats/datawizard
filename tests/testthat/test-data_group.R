data(efc)

test_that("data_group attributes", {
  x <- data_group(efc, "c172code")
  expect_identical(
    attributes(x)$groups,
    structure(
      list(
        c172code = c(1, 2, 3, NA),
        .rows = list(
          c(3L, 14L, 30L, 32L, 36L, 77L, 91L, 99L),
          c(
            1L,
            2L,
            4L,
            5L,
            6L,
            7L,
            8L,
            10L,
            11L,
            12L,
            16L,
            17L,
            18L,
            21L,
            22L,
            23L,
            24L,
            25L,
            26L,
            28L,
            29L,
            31L,
            33L,
            34L,
            35L,
            37L,
            38L,
            39L,
            40L,
            42L,
            44L,
            45L,
            46L,
            47L,
            50L,
            51L,
            52L,
            53L,
            54L,
            56L,
            57L,
            59L,
            60L,
            62L,
            65L,
            68L,
            69L,
            71L,
            72L,
            73L,
            76L,
            78L,
            80L,
            81L,
            82L,
            83L,
            84L,
            85L,
            86L,
            87L,
            88L,
            90L,
            92L,
            93L,
            96L,
            100L
          ),
          c(
            13L,
            15L,
            19L,
            20L,
            27L,
            41L,
            43L,
            55L,
            58L,
            64L,
            66L,
            67L,
            74L,
            75L,
            79L,
            89L
          ),
          c(9L, 48L, 49L, 61L, 63L, 70L, 94L, 95L, 97L, 98L)
        )
      ),
      row.names = c(2L, 1L, 4L, 3L),
      class = "data.frame",
      .drop = TRUE
    )
  )
  expect_s3_class(x, "grouped_df")
})


test_that("data_group attributes", {
  skip_if_not_installed("poorman")
  x <- data_group(efc, "c172code")
  out <- poorman::summarise(x, mw = mean(c12hour, na.rm = TRUE))
  expect_equal(
    out$mw[!is.na(out$c172code)],
    c(87.125, 94.046875, 75),
    tolerance = 1e-3
  )
})

# select helpers ------------------------------
test_that("data_group regex", {
  expect_identical(
    attributes(data_group(mtcars, select = "yl", regex = TRUE))$groups[[1]],
    sort(unique(mtcars$cyl))
  )
})


test_that("data_ungroup works", {
  x <- data_group(efc, "c172code")
  attr(x, "foo") <- TRUE

  ungrouped <- data_ungroup(x)
  expect_false(inherits(ungrouped, "grouped_df"))
  expect_true(attributes(x)$foo)
})


# results of groups -------------------------------------------------------

test_that("grouped data can change the type of variables", {
  d <- data.frame(
    g = c("b", "a", "b", "a", "a", "b", "b", "a"),
    x = c(8, 1, 7, 2, 6, 3, 5, 4),
    f = factor(c("lo", "mid", "hi", "hi", "lo", "lo", "mid", "hi")),
    s = c("1", "2", "3", "4", "5", "6", "7", "9"),
    day = as.Date("2024-01-01") + c(1, 3, 4, 8, 9, 10, 2, 5),
    stringsAsFactors = FALSE
  )
  attr(d$f, "label") <- "Level"
  dg <- data_group(d, "g")
  # results of each group in the original order
  by_group <- function(fun, ...) {
    out <- lapply(split(d, d$g), fun, ...)
    out <- do.call(rbind, unname(out))
    out[order(as.numeric(row.names(out))), ]
  }

  for (v in c("f", "s", "day")) {
    for (fun in list(standardize, center)) {
      # center() has no method for dates
      if (v == "day" && identical(fun, center)) {
        next
      }
      out <- fun(dg, select = v, force = TRUE)
      expected <- by_group(fun, select = v, force = TRUE)
      expect_type(out[[v]], "double")
      expect_equal(
        out[[v]],
        expected[[v]],
        ignore_attr = TRUE,
        tolerance = 1e-10
      )
    }
  }
  expect_identical(attr(standardize(dg, "f", force = TRUE)$f, "label"), "Level")

  # categorize() returns factors
  out <- categorize(dg, select = "x", labels = c("low", "high"))
  expected <- factor(
    c("high", "low", "high", "low", "high", "low", "low", "high"),
    levels = c("low", "high")
  )
  expect_identical(out$x, expected)
  out <- categorize(dg, select = "x", labels = c("low", "high"), append = TRUE)
  expect_identical(out$x, d$x)
  expect_identical(out$x_r, expected)
  # labels differ between groups
  out <- categorize(dg, select = "x", labels = "mean")
  expected <- by_group(categorize, select = "x", labels = "mean")
  expect_identical(as.character(out$x), as.character(expected$x))
  # factor
  out <- categorize(dg, select = "f")
  expected <- by_group(categorize, select = "f")
  expect_identical(as.character(out$f), as.character(expected$f))
})

test_that("categorize() returns factors if a group has only missing values", {
  d <- data.frame(
    g = c("a", "a", "b", "b", "b"),
    x = c(NA, NA, 3, 1, 2),
    stringsAsFactors = FALSE
  )
  out <- categorize(
    data_group(d, "g"),
    select = "x",
    labels = c("low", "high"),
    verbose = FALSE
  )
  expect_identical(
    out$x,
    factor(c(NA, NA, "high", "low", "high"), levels = c("low", "high"))
  )
})

test_that("remove_na does not repeat or move rows of grouped data", {
  d <- data.frame(
    g = rep(c("a", "b"), each = 4),
    x = c(1, 2, NA, NA, 5:8),
    stringsAsFactors = FALSE
  )
  dg <- data_group(d, "g")
  for (fun in list(standardize, center)) {
    expect_error(
      fun(dg, select = "x", remove_na = "selected"),
      regex = "cannot remove rows"
    )
    # no missing values in the selected columns
    out <- fun(dg, select = "g", force = TRUE, remove_na = "selected")
    expect_identical(out$x, d$x)
  }
  dg <- data_group(d[5:8, ], "g")
  expect_identical(
    center(dg, select = "x", remove_na = "all")$x,
    c(-1.5, -0.5, 0.5, 1.5)
  )
})

test_that("grouped data keep labels and variables that are not transformed", {
  data(efc)
  dg <- data_group(efc, "c172code")
  for (fun in list(standardize, center, normalize, rescale, ranktransform)) {
    out <- fun(dg, select = "c12hour")
    expect_identical(attr(out$c12hour, "label"), attr(efc$c12hour, "label"))
    expect_identical(out$e42dep, efc$e42dep)
    expect_false(identical(as.vector(out$c12hour), as.vector(efc$c12hour)))
  }
})
