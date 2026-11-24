# Bounds on an unknown median

`median_bounds()` computes the minimal and maximal possible median
values. This is helpful if
[`median2()`](https://lhdjung.github.io/naidem/reference/median2.md)
returns `NA`: the median can't be determined, but at least it might have
lower and upper bounds.

It is used within
[`median_table()`](https://lhdjung.github.io/naidem/reference/median_table.md)
to compute the `lower` and `upper` columns.

## Usage

``` r
median_bounds(x, na.rm.amount = 0, even = c("mean", "low", "high"), ...)

# Default S3 method
median_bounds(x, na.rm.amount = 0, even = c("mean", "low", "high"), ...)
```

## Arguments

- x:

  Vector that can be ordered using
  [`sort()`](https://rdrr.io/r/base/sort.html). It will be searched for
  its possible medians.

- na.rm.amount:

  Numeric. Number of missing values to ignore before the bounds are
  computed, as in
  [`median2()`](https://lhdjung.github.io/naidem/reference/median2.md).
  Default is `0`. Note that this is applied to `x` itself, so it narrows
  the bounds; it is not merely passed through.

- even:

  Passed on to
  [`median2()`](https://lhdjung.github.io/naidem/reference/median2.md).

- ...:

  Optional further arguments for methods. Not used in the default
  method.

## Value

Vector of length 2. Its type is double if `x` is numeric (double or
integer). Otherwise, it has the same type as `x`.

## Details

Two edge cases may occur:

- If the median can be precisely determined, `median_bounds()` returns
  two identical values. This is the same case in which
  [`median2()`](https://lhdjung.github.io/naidem/reference/median2.md)
  would return a non-`NA` value, and
  [`median_plot_errorbar()`](https://lhdjung.github.io/naidem/reference/median-plot-estimate.md)
  would show a "ring of certainty".

- If the number of missing values is so high that a continuous array of
  them could extend from the start or end of `x` into the median
  position, the data do not constrict the median to fall in between any
  finite bounds. The function will then return `c(NA, NA)` (of the
  appropriate type) because such an array of `NA`s would act as a tunnel
  to negative or positive infinity, enabling the median to assume
  indefinitely low or high values.

In the second case, `c(NA, NA)` means there are no bounds, not that
existing bounds are unknown. This is unfortunate but necessary: although
`c(-Inf, Inf)` would be more appropriate conceptually, it is always of
type double, so it would lead to coercion bugs when combined with
non-numeric data, which is possible in
[`median_table()`](https://lhdjung.github.io/naidem/reference/median_table.md).
To illustrate, try `c("abc", Inf)`.

Like
[`median2()`](https://lhdjung.github.io/naidem/reference/median2.md),
this function is generic, so methods can be defined for other classes.
This documentation describes the default method.

## Author

Lukas Jung, R Core Team

## Examples

``` r
# Lower and upper bounds can be found,
# even though the precise median is unknown:
median_bounds(c(7, 7, 8, 9, NA))
#> [1] 7 8
median_bounds(c(7, 7, 7, 8, 9, 9, NA, NA))
#> [1] 7.0 8.5

# Too many missing values, so there is no finite range:
median_bounds(c(7, 7, 8, 9, NA, NA, NA, NA))
#> [1] NA NA
```
