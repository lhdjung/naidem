test_that("the default method returns non-`NA` values when it should", {
  expect_equal(median2(x1), 1)
  expect_equal(median2(x2), 1)
  expect_equal(median2(x4), 0)
  expect_equal(median2(x5), 1)
  expect_equal(median2(x6), 1)
  expect_equal(median2(x8), 5.8)
})

test_that("the default method returns `NA` when it should", {
  expect_equal(median2(x3), NA_real_)
  expect_equal(median2(x7), NA_real_)
  expect_equal(median2(x9), NA_real_)
  expect_equal(median2(x10), NA_real_)
  expect_equal(median2(x11), NA_real_)
})

test_that("the return type is double for non-`NA` vectors", {
  expect_equal(typeof(median2(x1)), "double")
  expect_equal(typeof(median2(x2)), "double")
  expect_equal(typeof(median2(x4)), "double")
  expect_equal(typeof(median2(x5)), "double")
  expect_equal(typeof(median2(x6)), "double")
  expect_equal(typeof(median2(x8)), "double")

  expect_equal(typeof(median2(as.integer(x1))), "double")
  expect_equal(typeof(median2(as.integer(x2))), "double")
  expect_equal(typeof(median2(as.integer(x4))), "double")
})

test_that("`na.rm.amount` can make the default method return non-`NA` values", {
  expect_equal(median2(x3, na.rm.amount = 1), 1.5)
  expect_equal(median2(x7, na.rm.amount = 1), 1)
  expect_equal(median2(x9, na.rm.amount = 1), 6.1)
  expect_equal(median2(x10, na.rm.amount = 4), 6.3)
  expect_equal(median2(x11, na.rm.amount = 1), 7)
})

test_that("`na.rm.amount` doesn't necessarily make the default method
          return non-`NA` values", {
  expect_equal(median2(x10, na.rm.amount = 3), NA_real_)
  expect_equal(median2(x10, na.rm.amount = 2), NA_real_)
  expect_equal(median2(x10, na.rm.amount = 1), NA_real_)
  expect_equal(median2(x10, na.rm.amount = 0), NA_real_)
})

test_that("specifying both `na.rm = TRUE` and `na.rm.amount` is an error
          (but `na.rm = FALSE` with `na.rm.amount` specified is not)", {
  expect_error(median2(x1, na.rm = TRUE, na.rm.amount = 5))
  expect_no_error(median2(x1, na.rm = FALSE, na.rm.amount = 5))
})

test_that("non-numeric input is an error by default", {
  expect_error(median2(letters))
  expect_error(median2(ordered(1:5)))
  expect_error(median2(as.Date("2010-01-01")))
})

test_that("non-numeric input is not an error with non-default `even`", {
  expect_no_error(median2(letters, even = "low"))
  expect_no_error(median2(ordered(1:5), even = "high"))
  expect_no_error(median2(as.Date("2010-01-01"), even = "low"))
})

test_that("non-numeric input leads to correct output", {
  expect_equal(median2(letters, even = "low"), "m")
  expect_equal(median2(letters, even = "high"), "n")
  expect_equal(median2(ordered(1:5), even = "high"), ordered(3, levels = 1:5))
  expect_equal(
    median2(as.Date(c("2010-01-01", "2010-01-02", "2010-01-05")), even = "low"),
    as.Date("2010-01-02")
  )
})


# Infinities are values like any other as far as the median is concerned. They
# used to make `median2()` return `NA` because the comparison went through `Inf
# - Inf`, which is `NaN`.
test_that("`median2()` determines the median of infinite values", {
  expect_equal(median2(c(Inf, Inf, Inf, NA)), Inf)
  expect_equal(median2(c(Inf, Inf, NA)), Inf)
  expect_equal(median2(c(-Inf, -Inf, -Inf, NA)), -Inf)
  expect_equal(median2(c(1, Inf, Inf, Inf, NA)), Inf)
  expect_equal(median2(c(Inf, Inf, Inf, Inf)), Inf)
  # Still unknown, as it should be:
  expect_equal(median2(c(-Inf, Inf, NA)), NA_real_)
  expect_equal(median2(c(1, 2, Inf, NA)), NA_real_)
})

# A fixed absolute tolerance stops catching representation error somewhere above
# 1e8, so mathematically equal values of a large magnitude looked unequal.
test_that("`median2()` compares large values with a scaled tolerance", {
  expect_equal(median2(c(1e12 * (0.1 + 0.2), 1e12 * 0.3, 1e12 * 0.3, NA)), 3e11)
  expect_equal(median2(c(1e9 * (0.1 + 0.2), 1e9 * 0.3, 1e9 * 0.3, NA)), 3e8)
  # Values that really do differ are still kept apart:
  expect_equal(median2(c(1e12, 1e12 + 1000, 1e12 + 2000, NA)), NA_real_)
  expect_equal(median2(c(1e9, 1e9 + 1, 1e9 + 2, NA)), NA_real_)
  # Distinct integers stored as doubles are exact, so they are never artifacts:
  expect_equal(median2(c(1e14, 1e14 + 1, 1e14 + 2, NA)), NA_real_)
  expect_equal(median2(1.7e15 + c(0, 40, 80, NA)), NA_real_)
})

test_that("`na.rm.amount` is validated before it is used", {
  msg <- "single whole, non-negative number"
  expect_error(median2(c(1, NA), na.rm.amount = c(1, 2)), msg)
  expect_error(median2(c(1, NA), na.rm.amount = NA), msg)
  expect_error(median2(c(1, NA), na.rm.amount = "1"), msg)
  expect_error(median2(c(1, NA), na.rm.amount = 1.5), msg)
  expect_error(median2(c(1, NA), na.rm.amount = -1), msg)
  expect_error(median_bounds(c(1, NA), na.rm.amount = c(1, 2)), msg)
  expect_error(median_bounds(c(1, NA), na.rm.amount = NA), msg)
})


test_that("`median2()` keeps small values that genuinely differ apart", {
  expect_equal(median2(c(1e-9, 2e-9, NA)), NA_real_)
  expect_equal(median2(c(1e-9, 1e-9, 1e-9, 2e-9, NA)), 1e-9)
  expect_equal(median2(1e-12 * c(0.1 + 0.2, 0.3, 0.3, NA)), 3e-13)
})

test_that("unordered factors are an error, ordered ones are not", {
  msg <- "unordered factor"
  expect_error(median2(factor(1:5), even = "low"), msg)
  expect_error(median_bounds(factor(c(1:5, NA)), even = "low"), msg)
  expect_error(median_count_tolerable(factor(c(1, 1, NA))), msg)
  expect_error(median_table(list(factor(1:3)), even = "low"), msg)
  expect_equal(
    median2(ordered(c(1, 2, 2, 2, NA)), even = "low"),
    ordered(2, levels = 1:2)
  )
})

# Vectors of only `NA`s are logical by default, but they have no known values
# to average, so `even = "mean"` must not be an error for them.
test_that("logical vectors of only `NA`s have an unknown median", {
  expect_identical(median2(NA), NA)
  expect_identical(median2(c(NA, NA)), NA)
  expect_identical(median2(logical(0)), NA)
  expect_identical(median_bounds(c(NA, NA)), c(NA, NA))
  # Known logical values still require `even = "low"` or `even = "high"`:
  expect_error(median2(c(TRUE, NA)), "even")
})
