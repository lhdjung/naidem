#' Bounds on an unknown median
#'
#' @description `median_bounds()` computes the minimal and maximal possible
#'   median values. This is helpful if [`median2()`] returns `NA`: the median
#'   can't be determined, but at least it might have lower and upper bounds.
#'
#'   It is used within [`median_table()`] to compute the `lower` and `upper`
#'   columns.
#'
#' @param x Vector that can be ordered using [`sort()`]. It will be searched for
#'   its possible medians.
#' @param na.rm.amount Numeric. Number of missing values to ignore before the
#'   bounds are computed, as in [`median2()`]. Default is `0`. Note that this is
#'   applied to `x` itself, so it narrows the bounds; it is not merely passed
#'   through.
#' @param even Passed on to [`median2()`].
#' @param ... Optional further arguments for methods. Not used in the default
#'   method.
#'
#' @details Two edge cases may occur:
#'
#'   - If the median can be precisely determined, `median_bounds()` returns two
#'   identical values. This is the same case in which [`median2()`] would return
#'   a non-`NA` value, and [`median_plot_errorbar()`] would show a "ring of
#'   certainty".
#'   - If the number of missing values is so high that a continuous array of
#'   them could extend from the start or end of `x` into the median position,
#'   the data do not constrict the median to fall in between any finite bounds.
#'   The function will then return `c(NA, NA)` (of the appropriate type) because
#'   such an array of `NA`s would act as a tunnel to negative or positive
#'   infinity, enabling the median to assume indefinitely low or high values.
#'
#'   In the second case, `c(NA, NA)` means there are no bounds, not that
#'   existing bounds are unknown. This is unfortunate but necessary: although
#'   `c(-Inf, Inf)` would be more appropriate conceptually, it is always of type
#'   double, so it would lead to coercion bugs when combined with non-numeric
#'   data, which is possible in [`median_table()`]. To illustrate, try `c("abc",
#'   Inf)`.
#'
#'   Like [`median2()`], this function is generic, so methods can be defined for
#'   other classes. This documentation describes the default method.
#'
#' @return Vector of length 2. Its type is double if `x` is numeric (double or
#'   integer). Otherwise, it has the same type as `x`.
#'
#' @name median-bounds
#'
#' @export
#'
#' @author Lukas Jung, R Core Team
#'
#' @examples
#' # Lower and upper bounds can be found,
#' # even though the precise median is unknown:
#' median_bounds(c(7, 7, 8, 9, NA))
#' median_bounds(c(7, 7, 7, 8, 9, 9, NA, NA))
#'
#' # Too many missing values, so there is no finite range:
#' median_bounds(c(7, 7, 8, 9, NA, NA, NA, NA))

median_bounds <- function(
  x,
  na.rm.amount = 0,
  even = c("mean", "low", "high"),
  ...
) {
  UseMethod("median_bounds")
}


#' @name median-bounds
#' @export

median_bounds.default <- function(
  x,
  na.rm.amount = 0,
  even = c("mean", "low", "high"),
  ...
) {
  # As in `median2.default()`:
  even <- rlang::arg_match(even)
  error_unordered_factor(x)
  # This is also checked in `median2()`. It is only needed because one early
  # return in `median_bounds_impl()` would otherwise make it possible that a
  # call with wrong arguments would silently pass through without reaching a
  # `median2()` call.
  if (!is.numeric(x) && even == "mean") {
    error_non_numeric_mean(x)
  }
  # The user may choose to ignore any number of missing values, as in
  # `median2()`. This has to happen before the `NA`s are counted, or else the
  # argument would not narrow the bounds at all.
  check_na_rm_amount(na.rm.amount)
  if (na.rm.amount != 0) {
    x <- decrease_na_amount(x, na.rm = FALSE, na.rm.amount = na.rm.amount)
  }
  n <- length(x)
  x <- sort(x[!is.na(x)])
  median_bounds_impl(x, nna = n - length(x), even = even)
}


# Internal workhorse of `median_bounds()`, also called by `median_table()`,
# which has already removed the `NA`s from `x` and sorted it. Requirements, which
# are not checked:
# -- `x` has no `NA`s and is sorted.
# -- `nna` is the number of `NA`s that were removed from `x`.
# -- `even` is a single string, as resolved by `rlang::arg_match()`.
median_bounds_impl <- function(x, nna, even) {
  x_is_numeric <- is.numeric(x)
  n <- length(x) + nna
  # As in `median2()`:
  half <- if (n %% 2L == 1L) {
    (n + 1L) %/% 2L
  } else {
    (n + 1L:2L) %/% 2L
  }
  # Special rules apply to extremely low or high numbers of missing values:
  # -- If no values are missing, there is only one possible median, and it can
  # be determined by `median2()`.
  # -- If the number of missing values is so high that the `NA`s would extend
  # into the median position if all of them were either at the start or the end,
  # the data do not constrict the bounds to any finite values. For type safety,
  # however, `NA`s need to be returned instead of `Inf`s. See details.
  if (nna == 0L) {
    return(rep(median2(x, even = even), times = 2L))
  } else if (any(nna >= half)) {
    if (x_is_numeric) {
      return(c(NA_real_, NA_real_))
    }
    return(rep(x[NA_integer_], 2))
  }
  # If the median can be determined despite the missing values, it has no range:
  # both bounds are equal to it. In exact arithmetic, the two `median2()` calls
  # below would return that same value anyway, but they compare the *bounds*
  # while `median2()` compares the central values. Where those two comparisons
  # disagree -- which the tolerance in `near_or_equal()` makes possible -- this
  # function has to follow `median2()`, or else `median_table()` could report a
  # certain median together with an interval around it.
  if (isTRUE(all(near_or_equal(x[half - nna], x[half])))) {
    out <- x[half[1L]]
    if (x_is_numeric) {
      out <- as.numeric(out)
    }
    return(rep(out, times = 2L))
  }
  # Compute the bounds by checking what the median would be if all `NA`s were
  # positioned at the start or the end of `x`:
  bound_lower <- median2(
    x = c(rep(x[[1L]], times = nna), x),
    na.rm = FALSE,
    even = even
  )
  bound_upper <- median2(
    x = c(x, rep(x[[length(x)]], times = nna)),
    na.rm = FALSE,
    even = even
  )
  # Return the bounds:
  c(bound_lower, bound_upper)
}
