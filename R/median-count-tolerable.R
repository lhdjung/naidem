#' How many `NA`s can be tolerated for a median estimate?
#'
#' @description `median_count_tolerable()` returns the number of missing values
#'   that can be preserved while determining the median. The point is to retain
#'   as many data points as possible, instead of simply ignoring all `NA`s.
#'
#'   The result only depends on the known values themselves (in particular, on
#'   how many of them tie at the center), not on how many `NA`s there are.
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

  # With fewer than two known values, even a single `NA` makes the median
  # unknown. (If all values are missing, none of them are tolerable.)
  if (n_known < 2L) {
    return(0L)
  }

  # For every candidate number of missing values, check whether `median2()`
  # would still determine the median with that many of them present. The test
  # is exactly the one in `median2()` -- the guard against too many missing
  # values, then the offset comparison of the central value(s). Reusing it,
  # instead of a shortcut such as counting equal neighbors outward from the
  # center, is what guarantees that this function and `median2()` agree about
  # every input: the tolerance in `near_or_equal()` is not transitive, so two
  # values each within tolerance of the center may not be within tolerance of
  # each other, and a shortcut would count them where `median2()` does not.
  #
  # The guard fails from `n_known` missing values on, so only fewer than that
  # are candidates. Below that, every central index minus the number of missing
  # values is at least 1, so all indices below are valid.
  nna_candidates <- seq_len(n_known - 1L)
  n_total <- n_known + nna_candidates

  # Lower and upper central index; they are the same if `n_total` is odd:
  index_central_low <- (n_total + 1L) %/% 2L
  index_central_high <- (n_total + 2L) %/% 2L
  is_determinate <-
    near_or_equal(x[index_central_low - nna_candidates], x[index_central_low]) &
    near_or_equal(x[index_central_high - nna_candidates], x[index_central_high])

  # The return value is the number of candidates that pass before the first one
  # fails, so every count below it is tolerable as well: it is a threshold and
  # not just a maximum. This is what allows `median_table()` to subtract it
  # from the number of missing values.
  first_failure <- match(FALSE, is_determinate)
  if (is.na(first_failure)) {
    return(n_known - 1L)
  }

  first_failure - 1L
}
