# `near_or_equal()` ------------------------------------------------------

test_that("`near_or_equal()` disregards floating-point artifacts", {
  expect_true(near_or_equal(0.1 + 0.2, 0.3))
  expect_true(near_or_equal(1 / 3 * 3, 1))
  expect_true(all(near_or_equal(c(0.1 + 0.2, 0.7 + 0.1), c(0.3, 0.8))))
})

test_that("`near_or_equal()` still tells genuinely different values apart", {
  expect_false(near_or_equal(1, 2))
  expect_false(near_or_equal(0.3, 0.3001))
  expect_false(near_or_equal(1e9, 1e9 + 1))
  expect_false(near_or_equal(1e12, 1e12 + 1000))
})

# Without a magnitude-proportional component, the representation error of large
# numbers exceeds a fixed absolute tolerance, and mathematically equal values
# would be reported as unequal.
test_that("`near_or_equal()` scales its tolerance with the magnitude", {
  expect_true(near_or_equal(1e9 * (0.1 + 0.2), 1e9 * 0.3))
  expect_true(near_or_equal(1e12 * (0.1 + 0.2), 1e12 * 0.3))
  expect_true(near_or_equal(1e15 * (0.1 + 0.2), 1e15 * 0.3))
})

# `Inf - Inf` is `NaN`, so a purely difference-based comparison would return
# `NA` here and make a determinate median look uncertain.
test_that("`near_or_equal()` handles infinities without returning `NA`", {
  expect_true(near_or_equal(Inf, Inf))
  expect_true(near_or_equal(-Inf, -Inf))
  expect_false(near_or_equal(Inf, -Inf))
  expect_false(near_or_equal(Inf, 1))
  expect_false(near_or_equal(1, -Inf))
  expect_false(anyNA(near_or_equal(c(Inf, -Inf, 1), c(Inf, -Inf, 1))))
})

test_that("`near_or_equal()` compares non-numeric data with `==`", {
  expect_true(near_or_equal("a", "a"))
  expect_false(near_or_equal("a", "b"))
  expect_true(near_or_equal(TRUE, TRUE))
})


# `as_factor_sequence()` -------------------------------------------------

test_that("`as_factor_sequence()` keeps order and tolerates duplicated names", {
  expect_equal(levels(as_factor_sequence(c("b", "a"))), c("b", "a"))
  expect_equal(levels(as_factor_sequence(c("", "a", ""))), c("1", "a", "3"))
  expect_no_error(as_factor_sequence(c("a", "a")))
  # An index number filled in for an empty name may collide with a real name:
  expect_no_error(as_factor_sequence(c("2", "")))
  expect_no_error(median_plot_errorbar(median_table(list(a = 1:2, a = 3:4))))
})


# `combine_median_column()` ----------------------------------------------

test_that("`combine_median_column()` preserves classes", {
  dates <- as.Date(c("2020-01-01", "2020-01-05"))
  expect_s3_class(combine_median_column(list(dates[1], dates[2])), "Date")
  expect_s3_class(
    combine_median_column(list(factor("a"), factor("b"))),
    "factor"
  )
  expect_type(combine_median_column(list(1, 2)), "double")
  expect_type(combine_median_column(list("a", "b")), "character")
})

test_that("`combine_median_column()` returns a zero-length vector for no input", {
  expect_length(combine_median_column(list()), 0L)
})


# The tolerance is purely relative, so small values that genuinely differ are
# kept apart, while artifacts are still caught at a small scale.
test_that("`near_or_equal()` has no absolute floor", {
  expect_false(near_or_equal(1e-9, 2e-9))
  expect_false(near_or_equal(1e-300, 2e-300))
  expect_true(near_or_equal(1e-20 * (0.1 + 0.2), 1e-20 * 0.3))
  # The documented cost: rounding error around zero is not zero.
  expect_false(near_or_equal(0.1 + 0.2 - 0.3, 0))
})
