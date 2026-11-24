#' Tabulate median estimates with the certainty about them
#'
#' @description `median_table()` computes the sample median. If the median is
#'   unknown due to missing values, it only ignores as many of them as
#'   necessary. In this way, a true median estimate of the remaining known and
#'   unknown values can be found, preserving as much data as possible.
#'
#'   Estimates are presented along with lower and upper bounds, the number of
#'   missing values that had to be ignored, etc.
#'
#'   The function can also take a data frame (or another list) of numeric
#'   vectors. It will then compute the median of each element.
#'
#' @param x Vector or list of vectors. Each vector needs to be numeric or
#'   similar. Note that data frames are lists, so `x` can be a data frame. All
#'   non-numeric vectors must have the same class. Vectors of only `NA`s, such
#'   as empty columns, are treated as missing values of the same class as the
#'   other vectors.
#' @param even Passed on to [`median2()`].
#' @param ... Optional further arguments for [`median2()`] methods. Not used in
#'   its default method. The missing-value arguments of [`median2()`] are not
#'   allowed because `median_table()` decides how many `NA`s to ignore.
#'
#' @seealso
#'   - [`median_count_tolerable()`] for the logic of preserving as many `NA`s
#' as possible.
#'   - [`median_bounds()`] for the `lower` and `upper` columns; the bounds of an
#' uncertain median.
#'   - [`median_plot_errorbar()`] and [`median_plot_col()`] for follow-up
#' visualizations.
#'
#' @return Data frame with these columns:
#'   - `term`: the names of `x` elements.
#'   - `estimate`: the medians of `x` elements, ignoring as many `NA`s as
#'   necessary.
#'   - `certainty`: `TRUE` if the corresponding estimate is certain to be the
#'   true median, and `FALSE` if this is unclear due to missing values. It is
#'   also `FALSE` for an empty `x` element, which has no median at all.
#'   - `lower`, `upper`: Bounds of the median. Equal if `certainty` is `TRUE`
#'   because in that case, the precise value is known. `NA` if the missing
#'   values are too numerous for the data to confine the median to any range;
#'   see [`median_bounds()`].
#'   - `na_ignored`: the number of missing values that had to be ignored to
#'   arrive at the estimate.
#'   - `na_total`: the total number of missing values.
#'   - `rate_ignored_na`: the proportion of missing values that had to be
#'   ignored from among all missing values.
#'   - `sum_total`: the total number of values, missing or not.
#'   - `rate_ignored_sum`: the proportion of missing values that had to be
#'   ignored from among all values, missing or not.
#'
#' @export
#'
#' @examples
#' median_table(c(5, 23, 5, NA, 5, NA))
#'
#' # Use a list of numeric vectors:
#' my_list <- list(
#'   a = 1:15,
#'   b = c(1, 1, NA),
#'   c = c(4, 4, NA, NA, NA, NA),
#'   d = c(96, 24, 3, NA)
#' )
#'
#' median_table(my_list)
#'
#' # Data frames are allowed:
#' median_table(iris[1:4])

median_table <- function(x, even = c("mean", "low", "high"), ...) {
  even <- rlang::arg_match(even)

  # `median_table()` decides itself how many `NA`s to ignore, and the bounds and
  # the tolerable count never see `...`, so these arguments would be silently
  # ignored or, at best, inconsistently applied. An unnamed argument could
  # reach them by position, and an abbreviated name by partial matching, so
  # both are caught here as well.
  # (`names2()` returns `""` for unnamed arguments, never `NULL`.)
  dots_names <- rlang::names2(list(...))
  if (any(dots_names == "")) {
    cli::cli_abort(c(
      "Arguments in `...` must be named.",
      "i" = "They are passed on to `median2()`."
    ))
  }

  na_arg_names <- c("na.rm", "na.rm.amount", "na.rm.from")
  dots_na_matches <- dots_names |>
    pmatch(na_arg_names, duplicates.ok = TRUE)
  dots_na <- dots_names[!is.na(dots_na_matches)]
  if (length(dots_na)) {
    cli::cli_abort(c(
      "{.arg {dots_na}} can't be used in `median_table()`.",
      "i" = "It determines by itself how many missing values to ignore."
    ))
  }

  # Check that `x` is a list, because the point of this function is to find
  # estimates for the median of each element of `x`:
  if (!is.list(x)) {
    x <- list(x)
  }

  # A `NULL` element has no type of its own, and neither does a logical vector
  # of only `NA`s, such as an empty column read by `read.csv()`: its type is
  # just R's default for `NA`. Convert such elements to `NA`s of the same class
  # as the other elements, keeping their length, so that they pass the type
  # check below and their missing estimates have the right class. (Lists made
  # up entirely of such elements need no help.)
  is_untyped <- x |>
    vapply(
      \(element) is.null(element) || is_logical_na_only(element),
      logical(1)
    )
  if (any(is_untyped) && !all(is_untyped)) {
    index_typed <- match(FALSE, is_untyped)
    na_typed <- x[[index_typed]][NA_integer_]
    x[is_untyped] <- x[is_untyped] |>
      lapply(\(element) rep(na_typed, length(element)))
  }

  # Error if `x` contains both numeric and non-numeric vectors:
  check_types_consistent(x)

  # Initialize the output vectors. They will be columns of the output data
  # frame. The three that hold median values are lists rather than atomic
  # vectors: assigning a "Date" or a factor into a pre-allocated atomic vector
  # would silently strip its class and leave the raw integer codes behind, so
  # the values are collected first and combined by `combine_median_column()`
  # afterwards.
  nx <- length(x)
  estimate <- vector("list", nx)
  lower <- estimate
  upper <- estimate

  # These are plain counts, so they can be integer vectors from the start:
  na_ignored <- integer(nx)
  na_total <- integer(nx)
  sum_total <- integer(nx)

  # Loop through the `x` elements, estimating the median of each and checking
  # how many `NA`s need to be ignored to do so:
  for (i in seq_len(nx)) {
    n_current <- length(x[[i]])
    x_known_current <- sort(x[[i]], na.last = NA) # equivalent to indexing `[!is.na(x[[i]])]`
    nna_current <- n_current - length(x_known_current)
    sum_total[[i]] <- n_current

    # An empty element has no median at all. Record a missing value for it
    # instead of failing, which is what `median2()` on a zero-length vector
    # would otherwise lead to here. `NULL` cannot be subset for a typed `NA`, so
    # it gets a bare one.
    if (n_current == 0L) {
      na_current <- if (is.null(x[[i]])) NA else x[[i]][NA_integer_]
      estimate[[i]] <- na_current
      lower[[i]] <- na_current
      upper[[i]] <- na_current
      next
    }

    nna_tolerable <- median_count_tolerable_impl(x_known_current)

    na_ignored[[i]] <- max(0L, nna_current - nna_tolerable)
    na_total[[i]] <- nna_current

    # The estimate is the median of the known values plus the `NA`s that did not
    # need to be ignored. In exact arithmetic, this is the same as the median of
    # the known values alone, but the tolerance in `near_or_equal()` can make
    # them differ slightly. Keeping the `NA`s makes `median2()` return the same
    # central value that `median_bounds()` reports below.
    nna_kept <- nna_current - na_ignored[[i]]
    estimate[[i]] <- median2(
      x = c(x_known_current, rep(x_known_current[NA_integer_], nna_kept)),
      even = even,
      ...
    )

    range_current <- median_bounds_impl(
      x = x_known_current,
      nna = nna_current,
      even = even
    )

    lower[[i]] <- range_current[1L]
    upper[[i]] <- range_current[2L]
  }

  # Combine the collected values into atomic columns, preserving their class:
  estimate <- combine_median_column(estimate)
  lower <- combine_median_column(lower)
  upper <- combine_median_column(upper)

  # `certainty` marks those cases where no `NA`s needed to be ignored to compute
  # an estimate; and thus, where there is a known and determinate median. This
  # is a mechanical consequence of `na_ignored`, except that an empty `x`
  # element has nothing to ignore and yet no median either -- it must not be
  # counted as certain.
  certainty <- na_ignored == 0L & !is.na(estimate)

  # Compute the rates of ignored `NA`s from all `NA`s and from all values:
  rate_ignored_na <- na_ignored / na_total
  rate_ignored_sum <- na_ignored / sum_total

  # Either of these can turn up as `NaN` because of division by zero -- no
  # missing values at all, or no values at all -- but that still means no `NA`s
  # had to be ignored.
  rate_ignored_na[is.nan(rate_ignored_na)] <- 0
  rate_ignored_sum[is.nan(rate_ignored_sum)] <- 0

  # Record any names of `x` elements. If there are none, just empty strings.
  term <- names(x)

  if (is.null(term)) {
    term <- rep("", times = nx)
  }

  # Collect the length-`x` vectors in a data frame. This uses a low-level tibble
  # constructor for performance and for adding an S3 class.
  tibble::new_tibble(
    x = list(
      term = term,
      estimate = estimate,
      certainty = certainty,
      lower = lower,
      upper = upper,
      na_ignored = na_ignored,
      na_total = na_total,
      rate_ignored_na = rate_ignored_na,
      sum_total = sum_total,
      rate_ignored_sum = rate_ignored_sum
    ),
    nrow = nx,
    class = "median_table"
  )
}
