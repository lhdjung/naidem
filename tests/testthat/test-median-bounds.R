# Example vectors ---------------------------------------------------------

x12 <- c(7, 7, 7, 8, 9, 9, NA, NA)
x13 <- c(7, 7, 7, 8, NA, NA)
x14 <- c(7, 7, 8, 9, NA)
x15 <- c(6, 7, 9, 9, NA)
x16 <- c(1, 2, 3, 3, 5, 9)
x17 <- c(1, 1, 2, NA, NA, NA)


# Testing -----------------------------------------------------------------

test_that("`median_bounds()` works correctly with `x12`", {
  expect_equal(median_bounds(x12), c(7, 8.5))
  expect_equal(median_bounds(c(x12, NA)), c(7, 9))
  expect_equal(median_bounds(c(x12, rep(NA, 2))), c(7, 9))
  expect_equal(median_bounds(c(x12, rep(NA, 3))), c(7, 9))
  expect_equal(median_bounds(c(x12, rep(NA, 4))), c(NA_real_, NA_real_))
  expect_equal(median_bounds(c(x12, rep(NA, 5))), c(NA_real_, NA_real_))
})

test_that("`median_bounds()` works correctly with `x13`", {
  expect_equal(median_bounds(x13), c(7, 7.5))
  expect_equal(median_bounds(c(x13, NA)), c(7, 8))
  expect_equal(median_bounds(c(x13, rep(NA, 2))), c(NA_real_, NA_real_))
  expect_equal(median_bounds(c(x13, rep(NA, 3))), c(NA_real_, NA_real_))
})

test_that("`median_bounds()` works correctly with `x14`", {
  expect_equal(median_bounds(x14), c(7, 8))
  expect_equal(median_bounds(c(x14, NA)), c(7, 8.5))
  expect_equal(median_bounds(c(x14, rep(NA, 2))), c(7, 9))
  expect_equal(median_bounds(c(x14, rep(NA, 3))), c(NA_real_, NA_real_))
})

test_that("`median_bounds()` works correctly with `x15`", {
  expect_equal(median_bounds(x15), c(7, 9))
  expect_equal(median_bounds(c(x15, NA)), c(6.5, 9))
  expect_equal(median_bounds(c(x15, rep(NA, 2))), c(6, 9))
  expect_equal(median_bounds(c(x15, rep(NA, 3))), c(NA_real_, NA_real_))
  expect_equal(median_bounds(c(x15, rep(NA, 4))), c(NA_real_, NA_real_))
  expect_equal(median_bounds(c(x15, 5)), c(6.5, 8))
  expect_equal(median_bounds(c(x15, 5), even = "low"), c(6, 7))
  expect_equal(median_bounds(c(x15, 5), even = "high"), c(7, 9))
})

test_that("`median_bounds()` works correctly with `x16`", {
  expect_equal(median_bounds(x16), c(3, 3))
  expect_equal(median_bounds(c(x16, NA)), c(3, 3))
  expect_equal(median_bounds(c(x16, rep(NA, 2))), c(2.5, 4))
  expect_equal(median_bounds(c(x16, rep(NA, 3))), c(2, 5))
  expect_equal(median_bounds(c(x16, rep(NA, 4))), c(1.5, 7))
  expect_equal(median_bounds(c(x16, rep(NA, 5))), c(1, 9))
  expect_equal(median_bounds(c(x16, rep(NA, 6))), c(NA_real_, NA_real_))
  expect_equal(median_bounds(c(x16, rep(NA, 7))), c(NA_real_, NA_real_))
})

test_that("`median_bounds()` works correctly with `x17`", {
  expect_equal(median_bounds(x17), c(NA_real_, NA_real_))
  expect_equal(median_bounds(c(x17, NA)), c(NA_real_, NA_real_))
})

test_that("the return type is double for non-`NA` vectors", {
  expect_equal(typeof(median_bounds(x1)), "double")
  expect_equal(typeof(median_bounds(x2)), "double")
  expect_equal(typeof(median_bounds(x4)), "double")
  expect_equal(typeof(median_bounds(x5)), "double")
  expect_equal(typeof(median_bounds(x6)), "double")
  expect_equal(typeof(median_bounds(x8)), "double")

  expect_equal(typeof(median_bounds(as.integer(x1))), "double")
  expect_equal(typeof(median_bounds(as.integer(x2))), "double")
  expect_equal(typeof(median_bounds(as.integer(x4))), "double")
})

test_that("non-numeric input is an error by default", {
  expect_error(median_bounds(letters))
  expect_error(median_bounds(ordered(1:5)))
  expect_error(median_bounds(as.Date("2010-01-01")))
})

test_that("non-numeric input is not an error with non-default `even`", {
  expect_no_error(median_bounds(letters, even = "low"))
  expect_no_error(median_bounds(ordered(1:5), even = "high"))
  expect_no_error(median_bounds(as.Date("2010-01-01"), even = "low"))
})

test_that("`median_bounds()` works correctly with non-numeric input with `NA`s", {
  expect_equal(
    median_bounds(c("a", "b", "c", rep(NA, 2)), even = "low"),
    c("a", "c")
  )
  # Note: `c(ordered(1:5), NA)` would be an integer vector, not a factor.
  expect_equal(
    median_bounds(ordered(c(1:5, NA)), even = "low"),
    ordered(c(2, 3), levels = 1:5)
  )
  expect_equal(
    median_bounds(ordered(c(1:5, NA)), even = "high"),
    ordered(c(3, 4), levels = 1:5)
  )
  expect_equal(
    median_bounds(as.Date(c("2010-01-01", "2010-01-02", NA)), even = "low"),
    c(as.Date("2010-01-01"), as.Date("2010-01-02"))
  )
})


# `na.rm.amount` used to be passed on to `median2()` only after every missing
# value had already been removed from the vector, so it had no effect at all.
test_that("`median_bounds()` narrows the bounds by `na.rm.amount`", {
  expect_equal(median_bounds(c(1, 2, 3, NA, NA)), c(1, 3))
  expect_equal(median_bounds(c(1, 2, 3, NA, NA), na.rm.amount = 1), c(1.5, 2.5))
  expect_equal(median_bounds(c(1, 2, 3, NA, NA), na.rm.amount = 2), c(2, 2))
  # More than there are missing values: the same as removing all of them.
  expect_equal(median_bounds(c(1, 2, 3, NA, NA), na.rm.amount = 5), c(2, 2))
  expect_equal(median_bounds(c(1, 2, 3, NA), na.rm.amount = 1), c(2, 2))
  expect_error(median_bounds(c(1, 2, 3, NA), na.rm.amount = -1))
})

# `median_bounds()` has to agree with `median2()` about which distributions have
# a determinate median, or `median_table()` could report a certain estimate
# together with an interval around it.
test_that("`median_bounds()` returns two equal values iff `median2()` is sure", {
  e <- 6 * .Machine$double.eps
  x_list <- list(
    c(1, 1, 1, NA),
    c(1, 2, 3, NA),
    c(7, 7, 8, 9, NA),
    c(0, 1, 1, 1, NA),
    c(Inf, Inf, Inf, NA),
    c(1, 1 + e, 1 + 2 * e, NA),
    c(3, 4, 4, 5, NA, NA)
  )
  for (x in x_list) {
    bounds <- median_bounds(x)
    expect_equal(bounds[1L] == bounds[2L], !is.na(median2(x)))
  }
})
