# Changelog

## naidem 0.1.0.9000

- Currently under development.

### New features

- New
  [`median_print()`](https://lhdjung.github.io/naidem/reference/median_print.md)
  shows in the console why the median of a vector with missing values is
  known or unknown. It prints the sorted vector with all `NA`s at the
  start and at the end, the two most extreme cases, and draws a box
  around the central values. If color is available, it also shades every
  known value that the missing values could shift into the center.

### Breaking changes

- naidem now requires R 4.1.0 or later:
  [`c()`](https://rdrr.io/r/base/c.html) on factors, which
  [`median_bounds()`](https://lhdjung.github.io/naidem/reference/median-bounds.md)
  and
  [`median_table()`](https://lhdjung.github.io/naidem/reference/median_table.md)
  rely on to keep factor levels, returned integer codes in earlier
  versions.

- naidem now requires ggplot2 3.4.0 or later, which introduced the
  `linewidth` aesthetic. This removes a compatibility shim that modified
  ggplot2 layers in place.

- [`median_table()`](https://lhdjung.github.io/naidem/reference/median_table.md)
  now throws an error if `na.rm`, `na.rm.amount`, or `na.rm.from` are
  passed through `...`. They were silently ignored or applied to the
  estimate but not to the bounds.

- [`median2()`](https://lhdjung.github.io/naidem/reference/median2.md),
  [`median_bounds()`](https://lhdjung.github.io/naidem/reference/median-bounds.md),
  [`median_count_tolerable()`](https://lhdjung.github.io/naidem/reference/median_count_tolerable.md),
  and
  [`median_table()`](https://lhdjung.github.io/naidem/reference/median_table.md)
  now throw an error for unordered factors. Their levels have no
  meaningful order, so the median was arbitrary. Ordered factors work as
  before; convert with
  [`as.ordered()`](https://rdrr.io/r/base/factor.html) if the order of
  the levels is meaningful.

- [`median_bounds()`](https://lhdjung.github.io/naidem/reference/median-bounds.md)
  now takes `...` like
  [`median2()`](https://lhdjung.github.io/naidem/reference/median2.md),
  so methods for other classes can accept further arguments.

- [`median_bounds()`](https://lhdjung.github.io/naidem/reference/median-bounds.md)
  no longer has an `nna` argument, and
  [`median_count_tolerable()`](https://lhdjung.github.io/naidem/reference/median_count_tolerable.md)
  no longer has a `needs_prep` argument. Both were internal shortcuts
  for
  [`median_table()`](https://lhdjung.github.io/naidem/reference/median_table.md)
  that skipped input checks. They now live in internal functions.

- [`median2()`](https://lhdjung.github.io/naidem/reference/median2.md)
  no longer accepts `na.rm.from = "random"`. It changed the state of the
  random number generator but could never change the result, because the
  median only depends on how many values are missing, not on where they
  are.

- [`median_table()`](https://lhdjung.github.io/naidem/reference/median_table.md)
  now throws an error if an argument in `...` is unnamed, or if its name
  is an abbreviation of `na.rm`, `na.rm.amount`, or `na.rm.from`. Such
  arguments reached
  [`median2()`](https://lhdjung.github.io/naidem/reference/median2.md)
  by position or by partial matching, which applied them to the estimate
  but not to the bounds.

- [`median_table()`](https://lhdjung.github.io/naidem/reference/median_table.md)
  now throws an error if non-numeric vectors in `x` have different
  classes, such as dates and date-times. It previously only compared
  their types, so [`c()`](https://rdrr.io/r/base/c.html) silently
  converted date-time medians into dates, which could also shift them by
  a day.

### Bug fixes

- [`median2()`](https://lhdjung.github.io/naidem/reference/median2.md)
  and
  [`median_bounds()`](https://lhdjung.github.io/naidem/reference/median-bounds.md)
  no longer throw an error for logical vectors of only `NA`s under the
  default `even = "mean"`. They now return `NA`, as
  [`median()`](https://rdrr.io/r/stats/median.html) does. Likewise,
  [`median_table()`](https://lhdjung.github.io/naidem/reference/median_table.md)
  no longer fails on data frames with an empty column, which
  [`read.csv()`](https://rdrr.io/r/utils/read.table.html) reads as
  logical; such vectors are treated as missing values of the same class
  as the other elements.

- [`median_count_tolerable()`](https://lhdjung.github.io/naidem/reference/median_count_tolerable.md)
  and
  [`median_table()`](https://lhdjung.github.io/naidem/reference/median_table.md)
  are much faster for data with many tied values around the median, such
  as Likert-scale responses. The count is now computed in a single
  vectorized step instead of a loop.

- [`median2()`](https://lhdjung.github.io/naidem/reference/median2.md)
  no longer returns `NA` for distributions of infinite values with a
  determinate median, such as `c(Inf, Inf, Inf, NA)`. The comparison
  behind the algorithm went through `Inf - Inf`, which is `NaN`. This
  also fixes an error in
  [`median_count_tolerable()`](https://lhdjung.github.io/naidem/reference/median_count_tolerable.md)
  and
  [`median_table()`](https://lhdjung.github.io/naidem/reference/median_table.md)
  for an even number of infinite values.

- Numeric values are now compared with a tolerance relative to their
  magnitude, 8 double epsilons, instead of the fixed absolute tolerance
  of about `1.5e-8`. The absolute tolerance treated small values that
  genuinely differ as equal, so `median2(c(1e-9, 2e-9, NA))` returned
  `2e-9` although the median is unknown; it now returns `NA`. It also
  stopped catching floating-point representation error somewhere above
  `1e8`, so mathematically equal values of a large magnitude were
  treated as different. The relative tolerance catches such artifacts at
  every scale while still telling apart distinct integers stored as
  doubles up to a magnitude of about `5e14`. A value that should be zero
  but carries rounding error, such as `0.1 + 0.2 - 0.3`, is no longer
  treated as zero.

- [`median_count_tolerable()`](https://lhdjung.github.io/naidem/reference/median_count_tolerable.md)
  now applies the same test as
  [`median2()`](https://lhdjung.github.io/naidem/reference/median2.md)
  to the same pairs of values. It previously counted equal neighbors
  outward from the center, and because the floating-point tolerance is
  not transitive, it could count a missing value as tolerable where
  [`median2()`](https://lhdjung.github.io/naidem/reference/median2.md)
  returned `NA`. In that case,
  [`median_table()`](https://lhdjung.github.io/naidem/reference/median_table.md)
  reported `certainty = TRUE` together with bounds that differed from
  each other and from the estimate.

- [`median_bounds()`](https://lhdjung.github.io/naidem/reference/median-bounds.md)
  now applies `na.rm.amount` to its input, which narrows the bounds. The
  argument was previously passed on to
  [`median2()`](https://lhdjung.github.io/naidem/reference/median2.md)
  only after all missing values had been removed from the vector, so it
  had no effect at all.

- [`median_bounds()`](https://lhdjung.github.io/naidem/reference/median-bounds.md)
  now agrees with
  [`median2()`](https://lhdjung.github.io/naidem/reference/median2.md)
  about which distributions have a determinate median in all cases. As a
  result,
  [`median_table()`](https://lhdjung.github.io/naidem/reference/median_table.md)
  can no longer report `certainty = TRUE` alongside a `lower` value that
  differs from `upper`.

- [`median_table()`](https://lhdjung.github.io/naidem/reference/median_table.md)
  no longer strips the class of its `estimate`, `lower`, and `upper`
  columns. Dates and factors came out as the raw integers underneath
  them.

- [`median_table()`](https://lhdjung.github.io/naidem/reference/median_table.md)
  no longer reports `certainty = TRUE` for an empty element, which has
  no median at all, and no longer fails on `NULL` elements, which are
  treated as empty vectors of the same type as the other elements. Its
  `rate_ignored_sum` column is `0` instead of `NaN` for empty elements.

- [`median_plot_errorbar()`](https://lhdjung.github.io/naidem/reference/median-plot-estimate.md)
  and the other plot functions no longer fail on duplicated element
  names, or on an unnamed element whose position number coincides with
  another element’s name. Such names now get a suffix to make them
  unique, as from
  [`make.unique()`](https://rdrr.io/r/base/make.unique.html), so two
  elements named `a` appear as `a` and `a.1`.

- [`median2()`](https://lhdjung.github.io/naidem/reference/median2.md)
  and
  [`median_bounds()`](https://lhdjung.github.io/naidem/reference/median-bounds.md)
  now reject a `na.rm.amount` that is not a single whole, non-negative
  number with a clear message in all cases. A vector or `NA` previously
  failed with an opaque error before the check was reached.

- [`median_table()`](https://lhdjung.github.io/naidem/reference/median_table.md)
  no longer reports an `estimate` that differs from `lower` and `upper`
  when `certainty` is `TRUE`. The estimate was the median of the known
  values alone, which the floating-point tolerance can set apart from
  the central value that determines the bounds, as in
  `c(1, 1 + 4 * .Machine$double.eps, NA)`. It is now the median of the
  known values together with the missing values that did not need to be
  ignored.

- [`median_plot_errorbar()`](https://lhdjung.github.io/naidem/reference/median-plot-estimate.md)
  and
  [`median_plot_pointrange()`](https://lhdjung.github.io/naidem/reference/median-plot-estimate.md)
  now throw an error for medians of strings, factors, or logicals.
  Unbounded medians are drawn up to `-Inf` and `Inf`, which only exist
  on a continuous scale, so factors produced a warning and `NA`s, and
  strings silently became the categories `"-Inf"` and `"Inf"`. Numbers
  and dates work as before.

- [`median_plot_pointrange()`](https://lhdjung.github.io/naidem/reference/median-plot-estimate.md)
  no longer uses the `fatten` argument of `geom_pointrange()`, which is
  deprecated as of ggplot2 4.0.0. The plot looks the same.

### Documentation

- The *Proving the algorithm* vignette had two errors, both in steps
  whose conclusions still hold: the even-length step 4 stated that the
  missing values outnumber the known ones, where they can also be equal
  in number, and the median of the known values was defined by the
  odd-length index formula alone, although that vector can have an even
  length. The proof that the two central values are equal in step 6 was
  also replaced by a shorter and more direct one.

- The *Implementing the algorithm* vignette has a new *Floating-point
  comparison* section. It documents what the tolerance can and cannot
  do, and corrects the claim that integers were compared with `==`.

- [`?median2`](https://lhdjung.github.io/naidem/reference/median2.md)
  now states that `even` is conservative when values are missing: it
  asks whether the median proper is determined, so `even = "low"` and
  `even = "high"` may return `NA` where the requested central value
  alone is determined. It also notes that `na.rm.from` cannot change the
  result, because the median depends on how many values are missing and
  not on where they are.

- [`?median2`](https://lhdjung.github.io/naidem/reference/median2.md)
  and the *Implementing the algorithm* vignette no longer claim that
  [`median2()`](https://lhdjung.github.io/naidem/reference/median2.md)
  never returns a wrong value. That holds for the `even` argument, but
  not for values closer together than the floating-point tolerance.

- Step 5 of the *Proving the algorithm* vignette now states that the
  missing values are at least as numerous as the known ones, not more
  numerous: they can be equal in number if the length is even.

- [`?median_plot_col`](https://lhdjung.github.io/naidem/reference/median_plot_col.md)
  now gives the correct default of `bar_alpha`, `0.8`.
