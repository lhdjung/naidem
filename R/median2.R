#' Drop-in replacement for `median()`
#'
#' @description `median2()` computes the sample median. By default, it works
#'   like [`median()`] from base R, with these exceptions:
#'   - If one or more values are missing, `median2()` checks if the median can
#'   be determined nevertheless. `median()` always returns `NA` in this case,
#'   but `median2()` only returns `NA` if the median is genuinely unknown.
#'   - Unordered factors are an error because their levels have no meaningful
#'   order. `median()` rejects all factors, but ordered ones are allowed here.
#'   - Non-numeric data, including dates and ordered factors, require one of
#'   `even = "low"` and `even = "high"`. This option doesn't exist in
#'   `median()`. It avoids "computing the mean" of the two central values of
#'   sorted vectors with an even length when no such operation is possible,
#'   e.g., with strings. Logical vectors of only `NA`s are exempt: they have no
#'   known values to average, so the result is simply `NA`, as in `median()`.
#'   - The return type is always double if the input vector is numeric (i.e.,
#'   double or integer). This is consistent and predictable, regardless of the
#'   length being even or odd.
#'
#' @param x Vector that can be ordered using [`sort()`]. It will be searched for
#'   its median.
#' @param na.rm Logical. If set to `TRUE`, missing values are removed before
#'   computation proceeds. Default is `FALSE`.
#' @param na.rm.amount Numeric. Alternative to `na.rm` that only removes a
#'   specified number of missing values. Default is `0`.
#' @param na.rm.from String. If `na.rm.amount` is used, from which position in
#'   `x` should missing values be removed? Options are `"first"` and `"last"`.
#'   Default is `"first"`. Note that this cannot change the value
#'   `median2()` returns, because the median only depends on how many values
#'   are missing, not on where they are. The argument exists for consistency
#'   with the interface of the sibling package moder.
#' @param even String. What to return if `x` has an even length and contains no
#'   missing values (or they were removed). The default, `"mean"`, averages the
#'   two central values of the sorted vector, `"low"` returns the lower central
#'   value, and `"high"` returns the higher one. Note that `"mean"` is only
#'   allowed if `x` is numeric. If `x` does contain missing values, this
#'   argument makes no difference: see details.
#' @param ... Optional further arguments for methods. Not used in the default
#'   method.
#'
#' @details `median2()` is a generic function, so new methods can be defined for
#'   it. As with [`stats::median()`] from base R, the default method described
#'   here should work for most classes for which a median is a reasonable
#'   concept (e.g., "[`Date`]").
#'
#'   If a new method is necessary, please make sure it deals with missing values
#'   like the default method does. See
#'   \href{https://lhdjung.github.io/naidem/articles/algorithm.html}{*Implementing
#'   the algorithm*} for further details.
#'
#'   ## Missing-value case
#'
#'   - `even` makes no difference there. Whenever the median of a vector with
#'   missing values can be determined at all, the two central values of the
#'   sorted vector are equal, so averaging them, taking the lower one, and
#'   taking the higher one all give the same result. The flip side is that
#'   `median2()` is conservative under `even = "low"` and `even = "high"`: it
#'   asks whether the median proper is determined, so it may return `NA` where
#'   the requested central value alone is in fact determined, as in
#'   `median2(c(1, 1, 2, NA), even = "low")`. This choice never makes it return
#'   a wrong value.
#'   - Numeric values are compared with a tolerance relative to their
#'   magnitude, 8 times the machine epsilon, so that artifacts of
#'   floating-point arithmetic, such as `0.1 + 0.2 != 0.3`, do not make a
#'   determinate median look uncertain. Only values that agree in all but their
#'   last few binary digits count as equal, so this works the same at every
#'   scale. However, a value that should be zero but carries rounding error,
#'   such as `0.1 + 0.2 - 0.3`, is not treated as zero. See the vignette linked
#'   above for details.

#' @return Length-1 vector of type double if the input is numeric, and the same
#'   type as `x` otherwise. This is tested by [`is.numeric()`], so ordered factors
#'   and dates do not count as numeric.
#'
#' @export
#'
#' @author Lukas Jung, R Core Team
#'
#' @examples
#' # If no values are missing,
#' # it works mostly like `median()`:
#' median(1:4)
#' median2(1:4)
#'
#' median(c(1:3, 100, 1000))
#' median2(c(1:3, 100, 1000))
#'
#' # With some `NA`s, the median can
#' # sometimes still be determined...
#' median2(c(0, 1, 1, 1, NA))
#' median2(c(0, 0, NA, 0, 0, NA, NA))
#'
#' # ...unless there are too many `NA`s...
#' median2(c(0, 1, 1, 1, NA, NA))
#'
#' # ...or too many unique values:
#' median2(c(0, 1, 2, 3, NA))

median2 <- function(
  x,
  na.rm = FALSE,
  na.rm.amount = 0,
  na.rm.from = c("first", "last"),
  even = c("mean", "low", "high"),
  ...
) {
  UseMethod("median2")
}


# Some of this code is copied from `stats::median.default()`.

#' @name median2
#' @export

median2.default <- function(
  x,
  na.rm = FALSE,
  na.rm.amount = 0,
  na.rm.from = c("first", "last"),
  even = c("mean", "low", "high"),
  ...
) {
  na.rm.from <- rlang::arg_match(na.rm.from)
  even <- rlang::arg_match(even)
  x_is_numeric <- is.numeric(x)
  if (is.data.frame(x)) {
    stop("need numeric data or similar")
  }
  error_unordered_factor(x)
  # Prevent even-length problems
  if (!x_is_numeric && even == "mean") {
    error_non_numeric_mean(x)
  }
  # The user may choose to ignore any number of missing values (see the utils.R
  # file for the `decrease_na_amount()` helper function):
  check_na_rm_amount(na.rm.amount)
  if (na.rm.amount != 0) {
    x <- decrease_na_amount(x, na.rm, na.rm.amount, na.rm.from)
  }
  if (length(names(x))) {
    names(x) <- NULL
  }
  if (na.rm) {
    x <- x[!is.na(x)]
  } else if (anyNA(x)) {
    ### START of key part
    # Using an `n` variable for consistency with the older code at the bottom:
    n <- length(x)
    x <- sort(x[!is.na(x)])
    nna <- n - length(x)
    # Central index or indices in `x`; length 1 if the length of `x` is odd,
    # length 2 if it is even:
    half <- if (n %% 2L == 1L) {
      (n + 1L) %/% 2L
    } else {
      (n + 1L:2L) %/% 2L
    }
    # Check for non-positive indices. If `nna` is too high, return a missing
    # value. It has type double if the input is numeric, and the type of `x`
    # otherwise. This logic is repeated at all points in the function where a
    # value may be returned.
    if (any(nna >= half)) {
      if (x_is_numeric) {
        return(NA_real_)
      }
      return(x[NA_integer_])
    }
    # Check for equality with offset value(s); see
    # https://lhdjung.github.io/naidem/articles/algorithm.html for details.
    # Also, note that `near_or_equal()` is a variant of `dplyr::near()` that
    # compares non-numeric data using `==`.
    out <- if (isTRUE(all(near_or_equal(x[half - nna], x[half])))) {
      x[half[1L]]
    } else {
      x[NA_integer_]
    }
    if (x_is_numeric) {
      return(as.numeric(out))
    }
    return(out)
  }
  ### END of key part
  n <- length(x)
  if (n == 0L) {
    if (x_is_numeric) {
      return(NA_real_)
    }
    return(x[NA_integer_])
  }
  half <- (n + 1L) %/% 2L
  out <- if (n %% 2L == 1L) {
    sort(x, partial = half)[half]
  } else {
    # In keeping with the original base R code, `x` is reduced
    # to its values at the two central indices here:
    x <- sort(x, partial = half + 0L:1L)[half + 0L:1L]
    switch(
      even,
      "mean" = mean(x),
      "low" = x[1L],
      "high" = x[2L]
    )
  }
  if (x_is_numeric) {
    as.numeric(out)
  } else {
    out
  }
}
