#' How many `NA`s can be tolerated for a median estimate?
#'
#' @description `median_count_tolerable()` returns the number of missing values
#'   that can be preserved while determining the median. The point is to retain
#'   as many data points as possible, instead of simply ignoring all `NA`s.
#'
#'   This is only based on the number of known values, not any `NA`s there might
#'   be.
#'
#'   It is used within [`median_table()`] to determine how many missing values
#'   need to be ignored.
#'
#' @param x A numeric vector or similar.
#'
#' @return Integer (length 1). Never `NA`, never negative.
#'
#' @export
#'
#' @examples
#' # With two or fewer `NA`s, the median can only be `8`,
#' # so these `NA`s are tolerated:
#' median_count_tolerable(c(8, 8, 8, NA, NA))
#'
#' # When adding a third `NA`, the median will be unknown.
#' # Compare using naidem's correct median function:
#' median2(c(8, 8, 8, NA, NA))
#' median2(c(8, 8, 8, NA, NA, NA))
#'
#' # No `NA`s are tolerable here because
#' # a single one could change the median:
#' median_count_tolerable(c(8, 9, 9, NA, NA, NA))
#'
#' # Here too, the median depends on the value behind `NA`,
#' # so the `NA` cannot be tolerated:
#' median_count_tolerable(c(8, 9, NA))

median_count_tolerable <- function(x) {
  error_unordered_factor(x)
  median_count_tolerable_impl(sort(x[!is.na(x)]))
}


# Internal workhorse of `median_count_tolerable()`, also called by
# `median_table()`, which has already removed the `NA`s from `x` and sorted it.
# This is required but not checked.
median_count_tolerable_impl <- function(x) {
  n_known <- length(x)
  # In case all values are missing, none of them are tolerable. This is
  # recursive: remove one, and the median is still unknown.
  if (n_known == 0L) {
    return(0L)
  }
  # Count upward from zero: `k + 1` missing values are tolerable if `median2()`
  # would still determine the median with that many of them present. The test
  # below is exactly the one in `median2()` -- the guard against too many
  # missing values, then the offset comparison of the central value(s). Reusing
  # it, instead of a shortcut such as counting equal neighbors outward from the
  # center, is what guarantees that this function and `median2()` agree about
  # every input: the tolerance in `near_or_equal()` is not transitive, so two
  # values each within tolerance of the center may not be within tolerance of
  # each other, and a shortcut would count them where `median2()` does not.
  #
  # Every `k` below the value returned is tolerable as well, so the return value
  # is a threshold and not just a maximum. This is what allows `median_table()`
  # to subtract it from the number of missing values.
  k <- 0L
  repeat {
    n <- n_known + k + 1L
    half <- if (n %% 2L == 1L) {
      (n + 1L) %/% 2L
    } else {
      (n + 1L:2L) %/% 2L
    }
    determinate <- !any(k + 1L >= half) &&
      isTRUE(all(near_or_equal(x[half - (k + 1L)], x[half])))
    if (!determinate) {
      return(k)
    }
    k <- k + 1L
  }
}
