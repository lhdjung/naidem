# Visualize how missing values could shift the median

`median_print()` shows in the console why the median of a vector with
missing values is known or unknown. It prints the sorted vector twice,
aligned by position:

- `NAs lowest`: all missing values at the start, as if they were lower
  than all known values.

- `NAs highest`: all missing values at the end, as if they were higher
  than all known values.

These are the two most extreme ways in which the true values behind the
`NA`s could be ordered, so every other way lies in between. A summary of
the median and the number of missing values follows.

## Usage

``` r
median_print(x, even = c("mean", "low", "high"))
```

## Arguments

- x:

  Vector that can be ordered using
  [`sort()`](https://rdrr.io/r/base/sort.html), as in
  [`median2()`](https://lhdjung.github.io/naidem/reference/median2.md).

- even:

  Passed on to
  [`median2()`](https://lhdjung.github.io/naidem/reference/median2.md)
  and
  [`median_bounds()`](https://lhdjung.github.io/naidem/reference/median-bounds.md).
  It only affects the summary below the visualization.

## Value

`x`, invisibly. The function is called for its side effect of printing
to the console.

## Details

Long vectors are cut down to the columns around the center that fit into
the console. Cut-off columns are marked by `...`.

Box-drawing characters are used if the console supports UTF-8, and plain
ASCII characters otherwise.

## The box

A box encloses the central position(s) in both rows, i.e., the median of
each extreme arrangement. If the length of `x` is even, the box spans
the two central values.

- If the values in the box are the same in both rows, no way of ordering
  the missing values can change the median, so it is known. This is the
  case in which
  [`median2()`](https://lhdjung.github.io/naidem/reference/median2.md)
  returns a value rather than `NA`.

- Otherwise, the values in the box are the lower and upper bounds of the
  median, as in
  [`median_bounds()`](https://lhdjung.github.io/naidem/reference/median-bounds.md).

- An `NA` in the box means that there are so many missing values that
  the median is unbounded: it could be indefinitely low or high.

## Shading

The box only shows the two extreme cases. Shading adds everything in
between: it marks every known value that the missing values could shift
into the central position(s), depending on how many of them are lower or
higher than the known values. In other words, the shaded values are all
the known values that might be at the center of the complete data. If
all of them are equal, the median is known; if not, it is unknown. This
is the comparison that
[`median2()`](https://lhdjung.github.io/naidem/reference/median2.md)
makes. The shading shows the reasoning behind it, which also explains
the bounds:

- The more missing values there are, the more values are shaded, because
  each `NA` widens the range of positions that could end up at the
  center.

- A median is known if the shaded values fall within a run of equal
  values. The longer that run, the more `NA`s it can absorb; see
  [`median_count_tolerable()`](https://lhdjung.github.io/naidem/reference/median_count_tolerable.md).

- In the `NAs lowest` row, the shaded values are shifted to the right by
  the number of `NA`s. If the median is bounded, the shading therefore
  begins at the box in that row and ends at the box in the other row.

Shading requires a console that supports colors. Otherwise, it is left
out, and the box conveys the result on its own. To turn shading off, set
`options(cli.num_colors = 1)`.

## See also

- [`median2()`](https://lhdjung.github.io/naidem/reference/median2.md)
  for the median itself.

- [`median_bounds()`](https://lhdjung.github.io/naidem/reference/median-bounds.md)
  for the bounds shown in the box.

- [`median_count_tolerable()`](https://lhdjung.github.io/naidem/reference/median_count_tolerable.md)
  for the number of tolerable `NA`s.

- [`median_table()`](https://lhdjung.github.io/naidem/reference/median_table.md)
  and
  [`median_plot_errorbar()`](https://lhdjung.github.io/naidem/reference/median-plot-estimate.md)
  to compare several vectors.

## Examples

``` r
# The median is known: both rows have a 3 in the box,
# and all shaded values are 3:
median_print(c(2, 3, 3, 3, 4, NA, NA))
#>                       ┌─────┐
#> NAs lowest:  NA NA  2 │  3  │  3  3  4
#> NAs highest:  2  3  3 │  3  │  4 NA NA
#>                       └─────┘
#> Median: 3
#> Missing values: 2 (2 tolerable)

# The median is unknown, but it must be between 7 and 8.5:
median_print(c(7, 7, 8, 9, NA, NA))
#>                    ┌────────┐
#> NAs lowest:  NA NA │  7  7  │  8  9
#> NAs highest:  7  7 │  8  9  │ NA NA
#>                    └────────┘
#> Median: unknown, between 7 and 8.5
#> Missing values: 2 (0 tolerable)

# Too many missing values: the median is unbounded.
median_print(c(1, 1, 1, 1, NA, NA, NA, NA))
#>                       ┌────────┐
#> NAs lowest:  NA NA NA │ NA  1  │  1  1  1
#> NAs highest:  1  1  1 │  1 NA  │ NA NA NA
#>                       └────────┘
#> Median: unknown and unbounded
#> Missing values: 4 (3 tolerable)

# Long vectors are cut down to the center:
median_print(c(iris$Sepal.Length, NA, NA, NA))
#>                                      ┌─────┐
#> NAs lowest:  ... 5.7 5.7 5.7 5.7 5.7 │ 5.8 │ 5.8 5.8 5.8 5.8 5.8 ...
#> NAs highest: ... 5.7 5.7 5.8 5.8 5.8 │ 5.8 │ 5.8 5.8 5.8 5.9 5.9 ...
#>                                      └─────┘
#> Median: 5.8
#> Missing values: 3 (3 tolerable)

# Non-numeric data require `even = "low"` or `"high"`:
median_print(c("apple", "kiwi", "kiwi", NA), even = "low")
#>                    ┌─────────────┐
#> NAs lowest:     NA │ apple  kiwi │  kiwi
#> NAs highest: apple │  kiwi  kiwi │    NA
#>                    └─────────────┘
#> Median: unknown, between apple and kiwi
#> Missing values: 1 (0 tolerable)
```
