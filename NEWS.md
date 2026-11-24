# naidem 0.1.0.9000

* Currently under development.

## Breaking changes

* naidem now requires R 4.1.0 or later: `c()` on factors, which `median_bounds()`
and `median_table()` rely on to keep factor levels, returned integer codes in
earlier versions.

## Bug fixes

* `median2()` no longer returns `NA` for distributions of infinite values with a
determinate median, such as `c(Inf, Inf, Inf, NA)`. The comparison behind the
algorithm went through `Inf - Inf`, which is `NaN`. This also fixes an error in
`median_count_tolerable()` and `median_table()` for an even number of infinite
values.

* Numeric values are now compared with a tolerance that grows with their
magnitude. A fixed absolute tolerance stopped catching floating-point
representation error somewhere above `1e8`, so mathematically equal values of a
large magnitude were treated as different. The relative part is 8 double
epsilons, which covers such artifacts while still telling apart distinct
integers stored as doubles up to a magnitude of about `5e14`.

* `median_count_tolerable()` now applies the same test as `median2()` to the
same pairs of values. It previously counted equal neighbors outward from the
center, and because the floating-point tolerance is not transitive, it could
count a missing value as tolerable where `median2()` returned `NA`. In that
case, `median_table()` reported `certainty = TRUE` together with bounds that
differed from each other and from the estimate, as for
`c(1, 1 + 1e-8, 1 + 2e-8, NA, NA)`.

* `median_bounds()` now applies `na.rm.amount` to its input, which narrows the
bounds. The argument was previously passed on to `median2()` only after all
missing values had been removed from the vector, so it had no effect at all.

* `median_bounds()` now agrees with `median2()` about which distributions have a
determinate median in all cases. As a result, `median_table()` can no longer
report `certainty = TRUE` alongside a `lower` value that differs from `upper`.

* `median_table()` no longer strips the class of its `estimate`, `lower`, and
`upper` columns. Dates and factors came out as the raw integers underneath them.

* `median_table()` no longer reports `certainty = TRUE` for an empty element,
which has no median at all, and no longer fails on `NULL` elements, which are
treated as empty vectors of the same type as the other elements. Its
`rate_ignored_sum` column is `0` instead of `NaN` for empty elements.

* `median_plot_errorbar()` and the other plot functions no longer fail on
duplicated element names, or on an unnamed element whose position number
coincides with another element's name. Such names now get a suffix to make
them unique, as from `make.unique()`, so two elements named `a` appear as `a`
and `a.1`.

* `median2()` and `median_bounds()` now reject a `na.rm.amount` that is not a
single whole, non-negative number with a clear message in all cases. A vector
or `NA` previously failed with an opaque error before the check was reached.

## Documentation

* The *Proving the algorithm* vignette had two errors, both in steps whose
conclusions still hold: the even-length step 4 stated that the missing values
outnumber the known ones, where they can also be equal in number, and the median
of the known values was defined by the odd-length index formula alone, although
that vector can have an even length. The proof that the two central values are
equal in step 6 was also replaced by a shorter and more direct one.

* The *Implementing the algorithm* vignette has a new *Floating-point
comparison* section. It documents what the tolerance can and cannot do, and
corrects the claim that integers were compared with `==`.

* `?median2` now states that `even` is conservative when values are missing: it
asks whether the median proper is determined, so `even = "low"` and
`even = "high"` may return `NA` where the requested central value alone is
determined. It also notes that `na.rm.from` cannot change the result, because
the median depends on how many values are missing and not on where they are.
