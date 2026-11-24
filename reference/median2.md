# Drop-in replacement for `median()`

`median2()` computes the sample median. By default, it works like
[`median()`](https://rdrr.io/r/stats/median.html) from base R, with
these exceptions:

- If one or more values are missing, `median2()` checks if the median
  can be determined nevertheless.
  [`median()`](https://rdrr.io/r/stats/median.html) always returns `NA`
  in this case, but `median2()` only returns `NA` if the median is
  genuinely unknown.

- Unordered factors are an error because their levels have no meaningful
  order. [`median()`](https://rdrr.io/r/stats/median.html) rejects all
  factors, but ordered ones are allowed here.

- Non-numeric data, including dates and ordered factors, require one of
  `even = "low"` and `even = "high"`. This option doesn't exist in
  [`median()`](https://rdrr.io/r/stats/median.html). It avoids
  "computing the mean" of the two central values of sorted vectors with
  an even length when no such operation is possible, e.g., with strings.
  Logical vectors of only `NA`s are exempt: they have no known values to
  average, so the result is simply `NA`, as in
  [`median()`](https://rdrr.io/r/stats/median.html).

- The return type is always double if the input vector is numeric (i.e.,
  double or integer). This is consistent and predictable, regardless of
  the length being even or odd.

## Usage

``` r
median2(
  x,
  na.rm = FALSE,
  na.rm.amount = 0,
  na.rm.from = c("first", "last"),
  even = c("mean", "low", "high"),
  ...
)

# Default S3 method
median2(
  x,
  na.rm = FALSE,
  na.rm.amount = 0,
  na.rm.from = c("first", "last"),
  even = c("mean", "low", "high"),
  ...
)
```

## Arguments

- x:

  Vector that can be ordered using
  [`sort()`](https://rdrr.io/r/base/sort.html). It will be searched for
  its median.

- na.rm:

  Logical. If set to `TRUE`, missing values are removed before
  computation proceeds. Default is `FALSE`.

- na.rm.amount:

  Numeric. Alternative to `na.rm` that only removes a specified number
  of missing values. Default is `0`.

- na.rm.from:

  String. If `na.rm.amount` is used, from which position in `x` should
  missing values be removed? Options are `"first"` and `"last"`. Default
  is `"first"`. Note that this cannot change the value `median2()`
  returns, because the median only depends on how many values are
  missing, not on where they are. The argument exists for consistency
  with the interface of the sibling package moder.

- even:

  String. What to return if `x` has an even length and contains no
  missing values (or they were removed). The default, `"mean"`, averages
  the two central values of the sorted vector, `"low"` returns the lower
  central value, and `"high"` returns the higher one. Note that `"mean"`
  is only allowed if `x` is numeric. If `x` does contain missing values,
  this argument makes no difference: see details.

- ...:

  Optional further arguments for methods. Not used in the default
  method.

## Value

Length-1 vector of type double if the input is numeric, and the same
type as `x` otherwise. This is tested by
[`is.numeric()`](https://rdrr.io/r/base/numeric.html), so ordered
factors and dates do not count as numeric.

## Details

`median2()` is a generic function, so new methods can be defined for it.
As with [`stats::median()`](https://rdrr.io/r/stats/median.html) from
base R, the default method described here should work for most classes
for which a median is a reasonable concept (e.g.,
"[`Date`](https://rdrr.io/r/base/Dates.html)").

If a new method is necessary, please make sure it deals with missing
values like the default method does. See [*Implementing the
algorithm*](https://lhdjung.github.io/naidem/articles/algorithm.html)
for further details.

### Missing-value case

- `even` makes no difference there. Whenever the median of a vector with
  missing values can be determined at all, the two central values of the
  sorted vector are equal, so averaging them, taking the lower one, and
  taking the higher one all give the same result. The flip side is that
  `median2()` is conservative under `even = "low"` and `even = "high"`:
  it asks whether the median proper is determined, so it may return `NA`
  where the requested central value alone is in fact determined, as in
  `median2(c(1, 1, 2, NA), even = "low")`. This choice never makes it
  return a wrong value.

- Numeric values are compared with a tolerance relative to their
  magnitude, 8 times the machine epsilon, so that artifacts of
  floating-point arithmetic, such as `0.1 + 0.2 != 0.3`, do not make a
  determinate median look uncertain. Only values that agree in all but
  their last few binary digits count as equal, so this works the same at
  every scale. However, a value that should be zero but carries rounding
  error, such as `0.1 + 0.2 - 0.3`, is not treated as zero. See the
  vignette linked above for details.

## Author

Lukas Jung, R Core Team

## Examples

``` r
# If no values are missing,
# it works mostly like `median()`:
median(1:4)
#> [1] 2.5
median2(1:4)
#> [1] 2.5

median(c(1:3, 100, 1000))
#> [1] 3
median2(c(1:3, 100, 1000))
#> [1] 3

# With some `NA`s, the median can
# sometimes still be determined...
median2(c(0, 1, 1, 1, NA))
#> [1] 1
median2(c(0, 0, NA, 0, 0, NA, NA))
#> [1] 0

# ...unless there are too many `NA`s...
median2(c(0, 1, 1, 1, NA, NA))
#> [1] NA

# ...or too many unique values:
median2(c(0, 1, 2, 3, NA))
#> [1] NA
```
