data_num <- median_table(list(x1, x2, x3, x4, a = x5, x6, x7, x8, x9, x10, x11))

test_that("all plot functions build without warnings", {
  for (plot_fun in list(
    median_plot_errorbar,
    median_plot_pointrange,
    median_plot_col
  )) {
    p <- plot_fun(data_num)
    expect_s3_class(p, "ggplot")
    expect_no_warning(ggplot2::ggplot_build(p))
  }
})

test_that("unbounded medians extend to infinity", {
  built <- ggplot2::ggplot_build(median_plot_errorbar(data_num))
  expect_true(any(is.infinite(built$data[[1]]$ymin)))
})

test_that("estimate plots work with dates", {
  day <- as.Date("2020-01-01")
  data_date <- median_table(
    list(day + c(0, 5, NA, NA, NA), day + c(1, 1, NA)),
    even = "low"
  )
  expect_no_warning(ggplot2::ggplot_build(median_plot_errorbar(data_date)))
  expect_no_warning(ggplot2::ggplot_build(median_plot_pointrange(data_date)))
})

test_that("estimate plots reject discrete data", {
  data_chr <- median_table(list(c("a", "b", NA, NA, NA)), even = "low")
  data_fct <- median_table(list(ordered(c("a", "b", NA, NA, NA))), even = "low")
  expect_error(median_plot_errorbar(data_chr), "discrete")
  expect_error(median_plot_pointrange(data_fct), "discrete")
  expect_no_error(ggplot2::ggplot_build(median_plot_col(data_chr)))
})

test_that("plot functions require `median_table()` output", {
  expect_error(median_plot_errorbar(data.frame(a = 1)), "median_table")
  expect_error(median_plot_col(data.frame(a = 1)), "median_table")
})
