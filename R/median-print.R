#' Visualize how missing values could shift the median
#'
#' @description `median_print()` shows in the console why the median of a
#'   vector with missing values is known or unknown. It prints the sorted vector
#'   twice, aligned by position:
#'
#'   - `NAs lowest`: all missing values at the start, as if they were lower
#'   than all known values.
#'   - `NAs highest`: all missing values at the end, as if they were higher
#'   than all known values.
#'
#'   These are the two most extreme ways in which the true values behind the
#'   `NA`s could be ordered, so every other way lies in between. A summary of
#'   the median and the number of missing values follows.
#'
#' @param x Vector that can be ordered using [`sort()`], as in [`median2()`].
#' @param even Passed on to [`median2()`] and [`median_bounds()`]. It only
#'   affects the summary below the visualization.
#'
#' @section The box: A box encloses the central position(s) in both rows, i.e.,
#'   the median of each extreme arrangement. If the length of `x` is even, the
#'   box spans the two central values.
#'
#'   - If the values in the box are the same in both rows, no way of ordering
#'   the missing values can change the median, so it is known. This is the case
#'   in which [`median2()`] returns a value rather than `NA`.
#'   - Otherwise, the values in the box are the lower and upper bounds of the
#'   median, as in [`median_bounds()`].
#'   - An `NA` in the box means that there are so many missing values that the
#'   median is unbounded: it could be indefinitely low or high.
#'
#' @section Shading: The box only shows the two extreme cases. Shading adds
#'   everything in between: it marks every known value that the missing values
#'   could shift into the central position(s), depending on how many of them are
#'   lower or higher than the known values. In other words, the shaded values
#'   are all the known values that might be at the center of the complete data.
#'   If all of them are equal, the median is known; if not, it is unknown. This
#'   is the comparison that [`median2()`] makes. The shading shows the
#'   reasoning behind it, which also explains the bounds:
#'
#'   - The more missing values there are, the more values are shaded, because
#'   each `NA` widens the range of positions that could end up at the center.
#'   - A median is known if the shaded values fall within a run of equal
#'   values. The longer that run, the more `NA`s it can absorb; see
#'   [`median_count_tolerable()`].
#'   - In the `NAs lowest` row, the shaded values are shifted to the right by
#'   the number of `NA`s. If the median is bounded, the shading therefore
#'   begins at the box in that row and ends at the box in the other row.
#'
#'   Shading requires a console that supports colors. Otherwise, it is left
#'   out, and the box conveys the result on its own. To turn shading off, set
#'   `options(cli.num_colors = 1)`.
#'
#' @details Long vectors are cut down to the columns around the center that fit
#'   into the console. Cut-off columns are marked by `...`.
#'
#'   Box-drawing characters are used if the console supports UTF-8, and plain
#'   ASCII characters otherwise.
#'
#' @return `x`, invisibly. The function is called for its side effect of
#'   printing to the console.
#'
#' @seealso
#' - [`median2()`] for the median itself.
#' - [`median_bounds()`] for the bounds shown in the box.
#' - [`median_count_tolerable()`] for the number of tolerable `NA`s.
#' - [`median_table()`] and [`median_plot_errorbar()`] to compare several
#' vectors.
#'
#' @export
#'
#' @examples
#' # The median is known: both rows have a 3 in the box,
#' # and all shaded values are 3:
#' median_print(c(2, 3, 3, 3, 4, NA, NA))
#'
#' # The median is unknown, but it must be between 7 and 8.5:
#' median_print(c(7, 7, 8, 9, NA, NA))
#'
#' # Too many missing values: the median is unbounded.
#' median_print(c(1, 1, 1, 1, NA, NA, NA, NA))
#'
#' # Long vectors are cut down to the center:
#' median_print(c(iris$Sepal.Length, NA, NA, NA))
#'
#' # Non-numeric data require `even = "low"` or `"high"`:
#' median_print(c("apple", "kiwi", "kiwi", NA), even = "low")

median_print <- function(x, even = c("mean", "low", "high")) {
  even <- rlang::arg_match(even)

  n <- length(x)
  if (n == 0L) {
    cat("Empty vector: there is no median.\n")
    return(invisible(x))
  }

  # `sort()` removes missing values by default:
  x_known <- sort(x)
  nna <- n - length(x_known)

  # Central index or indices of `x`, as in `median2()`:
  index_central <- if (n %% 2L == 1L) {
    (n + 1L) %/% 2L
  } else {
    (n + 1L:2L) %/% 2L
  }

  # All cells have the same width, at least that of "NA". `format()` also gives
  # all known values the same width and all numbers the same number of decimal
  # places.
  cells_known <- format(x_known, justify = "right")
  width_known <- if (length(cells_known) > 0L) {
    nchar(cells_known[1L], type = "width")
  } else {
    2L
  }

  width_cell <- max(width_known, 2L)
  cells_na <- rep("NA", nna)

  row_na_lowest <- format(
    c(cells_na, cells_known),
    width = width_cell,
    justify = "right"
  )

  row_na_highest <- format(
    c(cells_known, cells_na),
    width = width_cell,
    justify = "right"
  )

  # Shade the known values that the `NA`s could shift into the central
  # position(s): those between the central index minus the number of `NA`s and
  # the central index itself, as in the offset comparison of `median2()`.
  # Because the values are sorted, the median is known if and only if all of
  # them are equal. In the row with the `NA`s first, they are shifted to the
  # right by the number of `NA`s. `cli` only adds the shading if the console
  # supports it; the box below conveys the result either way.
  #
  # The shading is a light background with dark text, so it is readable in
  # light and dark themes alike. Inverting the colors would be simpler, but
  # some consoles that support colors ignore inversion, such as Positron's.
  # Only the value itself is shaded, not the padding to its left.
  index_region_first <- max(1L, min(index_central) - nna)
  index_region_last <- min(length(x_known), max(index_central))
  index_region <- if (length(x_known) > 0L) {
    seq(index_region_first, index_region_last)
  } else {
    integer(0)
  }

  shade <- cli::combine_ansi_styles(
    cli::make_ansi_style("#FFE08A", bg = TRUE),
    cli::make_ansi_style("#000000")
  )

  shade_values <- function(cells) {
    values <- trimws(cells, which = "left")
    width_padding <-
      nchar(cells, type = "width") -
      nchar(values, type = "width")
    paste0(strrep(" ", width_padding), shade(values))
  }

  row_na_lowest[index_region + nna] <-
    shade_values(row_na_lowest[index_region + nna])

  row_na_highest[index_region] <-
    shade_values(row_na_highest[index_region])

  label_na_lowest <- "NAs lowest:  "
  label_na_highest <- "NAs highest: "
  label_blank <- strrep(" ", nchar(label_na_highest))

  # Only show as many columns around the center as fit into the console. Each
  # column takes its cell and one separating space; 16 characters are reserved
  # for the `...` markers and the sides of the box.
  width_available <- getOption("width") - nchar(label_blank) - 16L
  n_columns_fitting <- max(
    width_available %/% (width_cell + 1L),
    length(index_central)
  )

  n_columns_per_side <- (n_columns_fitting - length(index_central)) %/% 2L

  column_first <- max(1L, min(index_central) - n_columns_per_side)
  column_last <- min(n, max(index_central) + n_columns_per_side)

  columns_shown <- column_first:column_last

  is_cut_left <- column_first > 1L
  is_cut_right <- column_last < n

  # Box-drawing characters if the console supports them, ASCII otherwise:
  box <- if (cli::is_utf8_output()) {
    c("\u2500", "\u2502", "\u250c", "\u2510", "\u2514", "\u2518")
  } else {
    c("-", "|", "+", "+", "+", "+")
  }

  box <- box |>
    rlang::set_names(c(
      "horizontal",
      "vertical",
      "top_left",
      "top_right",
      "bottom_left",
      "bottom_right"
    ))

  # Each line alternates between gaps and cells, starting and ending with a
  # gap. The gaps at the two edges are empty, those between cells are a single
  # space -- except for the gaps on both sides of the box, which hold its
  # vertical lines. In every gap and cell, all four lines have the same width,
  # so the columns stay aligned.
  is_central <- columns_shown %in% index_central
  n_shown <- length(columns_shown)
  is_box_left <- c(is_central, FALSE) & !c(FALSE, is_central)
  is_box_right <- c(FALSE, is_central) & !c(is_central, FALSE)
  is_box_inner <- c(FALSE, is_central) & c(is_central, FALSE)
  is_edge <- seq_len(n_shown + 1L) %in% c(1L, n_shown + 1L)
  gaps_plain <- ifelse(is_edge, "", " ")

  gaps_with_box <- function(left, right, inner) {
    gaps_plain |>
      replace(is_box_left, left) |>
      replace(is_box_right, right) |>
      replace(is_box_inner, inner)
  }

  # Cells are padded on the left to the width of "NA", so known values narrower
  # than that would sit to the right of the center of the box. The right side
  # of the box gets the same padding to keep them centered.
  width_right <- 1L + width_cell - width_known
  padding_right <- strrep(" ", width_right)
  horizontal_right <- strrep(box[["horizontal"]], width_right)

  gaps_row <- gaps_with_box(
    left = paste0(" ", box[["vertical"]], " "),
    right = paste0(padding_right, box[["vertical"]], " "),
    inner = " "
  )

  gaps_top <- gaps_with_box(
    left = paste0(" ", box[["top_left"]], box[["horizontal"]]),
    right = paste0(horizontal_right, box[["top_right"]], " "),
    inner = box[["horizontal"]]
  )

  gaps_bottom <- gaps_with_box(
    left = paste0(" ", box[["bottom_left"]], box[["horizontal"]]),
    right = paste0(horizontal_right, box[["bottom_right"]], " "),
    inner = box[["horizontal"]]
  )

  cells_border <- ifelse(
    is_central,
    strrep(box[["horizontal"]], width_cell),
    strrep(" ", width_cell)
  )

  # Interleave gaps and cells into one line, adding a label and marking any
  # columns cut off at either side:
  render_line <- function(gaps, cells, label, cut_marker) {
    body <- gaps[-length(gaps)] |>
      rbind(cells) |>
      c(gaps[length(gaps)]) |>
      paste(collapse = "")
    cut_left <- if (is_cut_left) paste0(cut_marker, " ") else ""
    cut_right <- if (is_cut_right) paste0(" ", cut_marker) else ""

    label |>
      paste0(cut_left, body, cut_right) |>
      trimws(which = "right")
  }

  cells_lowest <- row_na_lowest[columns_shown]
  cells_highest <- row_na_highest[columns_shown]

  lines_box <- c(
    render_line(gaps_top, cells_border, label_blank, "   "),
    render_line(gaps_row, cells_lowest, label_na_lowest, "..."),
    render_line(gaps_row, cells_highest, label_na_highest, "..."),
    render_line(gaps_bottom, cells_border, label_blank, "   ")
  )

  # Summarize what the box shows:
  median_value <- median2(x, even = even)
  bounds <- median_bounds(x, even = even)

  verdict <- if (!is.na(median_value)) {
    paste("Median:", format(median_value))
  } else if (anyNA(bounds)) {
    "Median: unknown and unbounded"
  } else if (bounds[1L] == bounds[2L]) {
    # Only possible with `even = "low"` or `"high"`; see `?median2`.
    paste0(
      "Median: unknown, but the ",
      even,
      " central value is ",
      format(bounds[1L])
    )
  } else {
    paste(
      "Median: unknown, between",
      format(bounds[1L]),
      "and",
      format(bounds[2L])
    )
  }

  n_tolerable <- median_count_tolerable(x)
  tolerance <- paste0("Missing values: ", nna, " (", n_tolerable, " tolerable)")

  writeLines(c(lines_box, verdict, tolerance))
  invisible(x)
}
