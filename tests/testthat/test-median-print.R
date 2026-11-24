test_that("`median_print()` shows the two extreme arrangements of `NA`s", {
  expect_snapshot({
    # Known median:
    median_print(c(0, 1, 1, 1, NA))
    # Unknown but bounded:
    median_print(c(7, 7, 8, 9, NA, NA))
    # Not even bounded:
    median_print(c(1, 1, 1, 1, NA, NA, NA, NA))
    # Long vectors are cut down to the center:
    median_print(c(iris$Sepal.Length, NA, NA, NA))
    # Non-numeric data:
    median_print(c("apple", "kiwi", "kiwi", NA), even = "low")
    # Degenerate cases:
    median_print(c(NA, NA))
    median_print(numeric(0))
  })
})

test_that("`median_print()` shades the values that could become central", {
  x <- c(2, 3, 3, 3, 4, NA, NA)
  testthat::local_reproducible_output(crayon = TRUE)
  output <- x |> median_print() |> capture.output()

  # Each of the two rows has the three 3s shaded, and only those. A shaded cell
  # is the text right before the code that resets the foreground color:
  shaded <- output |>
    regmatches(gregexpr("[^m\033]+(?=\033\\[39m)", output, perl = TRUE))
  shaded <- shaded |> unlist() |> cli::ansi_strip() |> trimws()
  expect_equal(shaded, rep("3", 6))

  # Without color support, there is no shading, but the output is the same:
  testthat::local_reproducible_output(crayon = FALSE)
  output_plain <- x |> median_print() |> capture.output()
  expect_equal(output_plain, cli::ansi_strip(output))
})
