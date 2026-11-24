# How many `NA`s can be tolerated for a median estimate?

`median_count_tolerable()` returns the number of missing values that can
be preserved while determining the median. The point is to retain as
many data points as possible, instead of simply ignoring all `NA`s.

The result only depends on the known values themselves (in particular,
on how many of them tie at the center), not on how many `NA`s there are.

It is used within
[`median_table()`](https://lhdjung.github.io/naidem/reference/median_table.md)
to determine how many missing values need to be ignored.

## Usage

``` r
median_count_tolerable(x)
```

## Arguments

- x:

  A numeric vector or similar.

## Value

Integer (length 1). Never `NA`, never negative.

## Examples

``` r
# With two or fewer `NA`s, the median can only be `8`,
# so these `NA`s are tolerated:
median_count_tolerable(c(8, 8, 8, NA, NA))
#> [1] 2

# When adding a third `NA`, the median will be unknown.
# Compare using naidem's correct median function:
median2(c(8, 8, 8, NA, NA))
#> [1] 8
median2(c(8, 8, 8, NA, NA, NA))
#> [1] NA

# No `NA`s are tolerable here because
# a single one could change the median:
median_count_tolerable(c(8, 9, 9, NA, NA, NA))
#> [1] 0

# Here too, the median depends on the value behind `NA`,
# so the `NA` cannot be tolerated:
median_count_tolerable(c(8, 9, NA))
#> [1] 0
```
