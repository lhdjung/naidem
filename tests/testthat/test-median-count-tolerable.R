test_that("`median_count_tolerable()` returns correct values for odd length", {
  expect_equal(median_count_tolerable(1), 0L)
  expect_equal(median_count_tolerable(c(1, 1, NA)), 1L)
  expect_equal(median_count_tolerable(c(1, 2, NA)), 0L)
  expect_equal(median_count_tolerable(c(1, 2, 7, NA, NA)), 0L)
  expect_equal(median_count_tolerable(c(8, 8, NA, NA, NA)), 1L)
})

test_that("`median_count_tolerable()` returns correct values for even length", {
  expect_equal(median_count_tolerable(c(1, 1)), 1L)
  expect_equal(median_count_tolerable(c(1, NA)), 0L)
  expect_equal(median_count_tolerable(c(1, 1, NA, NA)), 1L)
  expect_equal(median_count_tolerable(c(1, 2, NA, NA)), 0L)
  expect_equal(median_count_tolerable(c(1, 1, 2, NA)), 0L)
  expect_equal(median_count_tolerable(c(1, 2, 2, NA)), 0L)
})

# The count must be exactly the threshold below which `median2()` determines
# the median, even where the floating-point tolerance is not transitive.
test_that("`median_count_tolerable()` agrees with `median2()` under tolerance", {
  e <- 6 * .Machine$double.eps
  x_list <- list(
    c(1, 1 + e, 1 + 2 * e),
    c(1, 1 + e, 1 + 2 * e, 1 + 3 * e),
    c(0.1 + 0.2, 0.3, 0.3, 0.3 + e),
    c(1e15, 1e15 + 1, 1e15 + 2)
  )
  for (x in x_list) {
    tolerable <- median_count_tolerable(x)
    for (k in 0:6) {
      expect_equal(k <= tolerable, !is.na(median2(c(x, rep(NA, k)))))
    }
  }
  expect_equal(median_count_tolerable(c(1, 1 + e, 1 + 2 * e, NA, NA)), 1L)
})

test_that("`median_count_tolerable()` handles non-numeric data correctly", {
  expect_equal(median_count_tolerable(c("a", "b", "b", "b")), 1L)
  expect_equal(median_count_tolerable(c("a", "b", "b")), 0L)
})

test_that("`median_count_tolerable()` handles long runs of ties", {
  expect_equal(median_count_tolerable(rep(1, 1000)), 999L)
  expect_equal(median_count_tolerable(c(rep(1, 10), rep(2, 10))), 0L)
  expect_equal(median_count_tolerable(c(1, rep(2, 10), 3)), 9L)
})
