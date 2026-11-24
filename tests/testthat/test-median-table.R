# Example vectors ---------------------------------------------------------

vec1 <- list(
  a = 1:15,
  b = c(1, 1, NA),
  c = c(4, 4, NA, NA, NA, NA),
  d = c(96, 24, 3, NA)
)

vec2 <- iris[1:4]

vec3 <- rep(NA_real_, 10)


# Expected results --------------------------------------------------------

vec1_exp <- structure(
  tibble::tibble(
    term = c("a", "b", "c", "d"),
    estimate = c(8, 1, 4, 24),
    certainty = rep(c(TRUE, FALSE), each = 2L),
    lower = c(8, 1, NA_real_, 13.5),
    upper = c(8, 1, NA_real_, 60),
    na_ignored = c(0L, 0L, 3L, 1L),
    na_total = c(0L, 1L, 4L, 1L),
    rate_ignored_na = c(0, 0, 0.75, 1),
    sum_total = c(15L, 3L, 6L, 4L),
    rate_ignored_sum = c(0, 0, 0.5, 0.25),
  ),
  class = c("median_table", "tbl_df", "tbl", "data.frame")
)

vec2_exp <- structure(
  tibble::tibble(
    term = c("Sepal.Length", "Sepal.Width", "Petal.Length", "Petal.Width"),
    estimate = c(5.8, 3, 4.35, 1.3),
    certainty = TRUE,
    lower = c(5.8, 3, 4.35, 1.3),
    upper = c(5.8, 3, 4.35, 1.3),
    na_ignored = 0L,
    na_total = 0L,
    rate_ignored_na = numeric(4),
    sum_total = 150L,
    rate_ignored_sum = 0,
  ),
  class = c("median_table", "tbl_df", "tbl", "data.frame")
)

vec3_exp <- structure(
  tibble::tibble(
    term = "",
    estimate = NA_real_,
    certainty = FALSE,
    lower = NA_real_,
    upper = NA_real_,
    na_ignored = 10L,
    na_total = 10L,
    rate_ignored_na = 1,
    sum_total = 10L,
    rate_ignored_sum = 1,
  ),
  class = c("median_table", "tbl_df", "tbl", "data.frame")
)


# Testing -----------------------------------------------------------------

test_that("`median_table()` works correctly", {
  expect_equal(median_table(vec1), vec1_exp)
  expect_equal(median_table(vec2), vec2_exp)
  expect_equal(median_table(vec3), vec3_exp)
})


# Assigning into a pre-allocated atomic vector used to strip these classes and
# leave the raw integer codes behind.
test_that("`median_table()` preserves the class of its estimates and bounds", {
  dates <- as.Date(c("2020-01-01", "2020-01-05", "2020-01-09", NA))
  out_dates <- median_table(list(d = dates), even = "low")
  expect_s3_class(out_dates$estimate, "Date")
  expect_s3_class(out_dates$lower, "Date")
  expect_s3_class(out_dates$upper, "Date")
  expect_equal(out_dates$estimate, as.Date("2020-01-05"))

  fct <- ordered(c("a", "b", "c", NA), levels = c("a", "b", "c"))
  out_fct <- median_table(list(f = fct), even = "low")
  expect_s3_class(out_fct$estimate, "factor")
  expect_equal(as.character(out_fct$estimate), "b")

  out_chr <- median_table(list(ch = c("a", "b", "c", NA)), even = "low")
  expect_type(out_chr$estimate, "character")
})

test_that("`median_table()` handles empty and `NULL` elements", {
  out_empty <- median_table(numeric(0))
  expect_true(is.na(out_empty$estimate))
  # An empty vector has nothing to ignore, but no median either, so it must not
  # be counted as certain.
  expect_false(out_empty$certainty)
  expect_equal(out_empty$rate_ignored_sum, 0)

  expect_no_error(median_table(list(a = NULL)))
  expect_no_error(median_table(list()))

  # A `NULL` element next to typed ones counts as empty, and it does not strip
  # the class of the column even when it comes first:
  dates <- as.Date(c("2020-01-01", "2020-01-05", "2020-01-09"))
  out_null <- median_table(list(a = NULL, b = dates), even = "low")
  expect_s3_class(out_null$estimate, "Date")
  expect_equal(out_null$estimate, as.Date(c(NA, "2020-01-05")))
  expect_equal(out_null$certainty, c(FALSE, TRUE))
  expect_equal(median_table(list(a = NULL, b = c(1, 2, 3)))$estimate, c(NA, 2))

  out_mixed <- median_table(list(a = numeric(0), b = c(1, 2, 3)))
  expect_equal(out_mixed$certainty, c(FALSE, TRUE))
  expect_equal(out_mixed$estimate, c(NA, 2))
})

# `certainty` and the two bounds are computed by different code paths, so they
# are checked against each other here.
test_that("`median_table()` is internally consistent", {
  e <- 6 * .Machine$double.eps
  x_list <- list(
    a = c(1, 1, 1, NA),
    b = c(1, 2, 3, NA),
    c = c(7, 7, 8, 9, NA),
    d = c(3, 4, 4, 5, NA, NA),
    e = c(Inf, Inf, Inf, NA),
    f = c(1, 1, NA, NA, NA),
    # The floating-point tolerance is not transitive: each neighbor is within
    # tolerance of the center, but the two outer values are not within
    # tolerance of each other. `median2()` returns `NA` here, and so
    # `certainty` must be `FALSE`.
    g = c(1, 1 + e, 1 + 2 * e, NA, NA),
    h = c(1, 1 + e, 1 + 2 * e, 1 + 3 * e, NA, NA, NA)
  )
  out <- median_table(x_list)
  certain <- out$certainty
  expect_equal(out$lower[certain], out$upper[certain])
  expect_equal(certain, unname(!is.na(vapply(x_list, median2, numeric(1)))))
  expect_equal(certain, out$na_ignored == 0L)
})


# Consistency under the tolerance -----------------------------------------

# The two known values differ by less than the tolerance, so the median counts
# as determined. The estimate must then be the same value as the bounds, not
# the mean of the known values.
test_that("a certain estimate equals its bounds", {
  out <- median_table(c(1, 1 + 4 * .Machine$double.eps, NA))
  expect_true(all(out$certainty))
  expect_equal(out$estimate, out$lower, tolerance = 0)
  expect_equal(out$estimate, out$upper, tolerance = 0)
})

test_that("`median_table()` rejects missing-value arguments in `...`", {
  expect_error(median_table(c(1, 2, NA), na.rm.amount = 1), "na.rm.amount")
  expect_error(median_table(c(1, 2, NA), na.rm = TRUE), "na.rm")
  expect_no_error(median_table(c(1, 2, NA), even = "low"))
})

# An empty column read by `read.csv()` is logical, which used to count as
# mixing numeric and non-numeric data.
test_that("`median_table()` accepts vectors of only `NA`s next to typed ones", {
  out_df <- median_table(data.frame(a = c(1, 2, 3), b = c(NA, NA, NA)))
  expect_type(out_df$estimate, "double")
  expect_equal(out_df$estimate, c(2, NA))
  expect_equal(out_df$na_total, c(0L, 3L))
  expect_equal(out_df$sum_total, c(3L, 3L))
  expect_equal(out_df$certainty, c(TRUE, FALSE))

  dates <- as.Date(c("2020-01-01", "2020-01-05", "2020-01-09"))
  out_dates <- median_table(list(a = c(NA, NA), b = dates), even = "low")
  expect_s3_class(out_dates$estimate, "Date")
  expect_equal(out_dates$estimate, as.Date(c(NA, "2020-01-05")))

  expect_no_error(median_table(list(c(NA, NA), NA)))
})

# Dates and date-times are both stored as doubles, so `c()` used to silently
# convert the date-time medians into dates, shifted by the time zone.
test_that("`median_table()` rejects non-numeric vectors of different classes", {
  dates <- as.Date("2020-01-01") + 0:2
  times <- as.POSIXct("2020-01-01", tz = "UTC") + 0:2
  expect_error(median_table(list(dates, times), even = "low"), "classes")
  expect_error(
    median_table(list(letters, ordered(letters)), even = "low"),
    "classes"
  )
  expect_error(median_table(list(1:3, dates), even = "low"), "numeric")
  expect_no_error(median_table(list(times, times + 10), even = "low"))
})

test_that("missing-value arguments can't reach `median2()` in other ways", {
  # By partial matching:
  expect_error(median_table(c(1, 2, NA), na.rm.amoun = 1), "na.rm.amoun")
  # By position:
  expect_error(median_table(c(1, 2, NA), "mean", TRUE), "named")
})
