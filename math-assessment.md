# Mathematical assessment of naidem

Assessment date: 2026-08-12 Version assessed: 0.1.0.9000 (branch
`devel`, at commit `d00ff22`) Scope: `R/*.R`, `vignettes/algorithm.Rmd`,
`vignettes/proof.Rmd`, `README.md` / `README.Rmd`

**Status: remediated.** Seven of the eight findings below are fixed in
the working tree. The eighth (F3) was resolved as a documentation change
rather than a behavior change; the reasoning is recorded under that
finding. `R CMD check` passes with no errors, warnings, or notes, and
the test suite has grown from 108 to 169 assertions.

------------------------------------------------------------------------

## Verdict

**The core mathematics is correct.** The central claim of the package —
that
[`median2()`](https://lhdjung.github.io/naidem/reference/median2.md)
returns a non-`NA` value exactly when the median is invariant across all
possible values of the missing entries — holds.
[`median_bounds()`](https://lhdjung.github.io/naidem/reference/median-bounds.md)
returns the tight, attainable minimum and maximum of the set of possible
medians, and
[`median_count_tolerable()`](https://lhdjung.github.io/naidem/reference/median_count_tolerable.md)
returns exactly the largest number of `NA`s a given set of known values
can absorb. All three were verified against an exhaustive brute-force
oracle (see *Method*) with **zero mismatches**, both before and after
the changes described here.

The defects found were not in the core derivation. They were in
**edge-case handling** (infinities, floating-point tolerance), in **one
deliberate scope restriction that was documented as a mathematical fact
when it is not** (`even = "low"` / `"high"`), in **one argument that
silently did nothing** (`median_bounds(na.rm.amount = )`), and in
**several inaccurate statements in the two vignettes**. Two of these
produced outright contradictions between
[`median2()`](https://lhdjung.github.io/naidem/reference/median2.md) and
[`median_table()`](https://lhdjung.github.io/naidem/reference/median_table.md)
on the same input, and one produced a *false claim of certainty*, which
is the failure mode the package exists to prevent.

| \# | Finding | Kind | Severity | Status |
|----|----|----|----|----|
| F1 | `Inf` / `-Inf` break the equality test | Correctness | High | Fixed |
| F2 | Absolute floating-point tolerance yields false certainty | Correctness | High | Fixed in part; residual limitation documented |
| F3 | `even = "low"`/`"high"` ignored in the `NA` branch | Incompleteness | Medium | Documented, behavior deliberately unchanged |
| F4 | `median_bounds(na.rm.amount = )` is a no-op | Correctness | Medium | Fixed |
| F5 | [`median_table()`](https://lhdjung.github.io/naidem/reference/median_table.md) strips `Date`/`factor` class | Correctness | Medium | Fixed |
| F6 | Degenerate inputs (empty, `NULL`) | Robustness | Low | Fixed |
| F7 | Errors and stale claims in vignettes / docs | Documentation | Low–Medium | Fixed |
| F8 | `na.rm.from` has no observable effect | Documentation | Low | Documented |

------------------------------------------------------------------------

## Method

Correctness was established two ways.

**1. Analytic re-derivation.** Each algorithm was re-derived from
scratch (reproduced in *Why the core math is right*, below) and compared
to the implementation.

**2. Exhaustive brute-force verification.** An independent oracle was
built that does not share any code with naidem. For a vector with `k`
missing values, it enumerates every way of filling those `k` slots from
a candidate set consisting of every distinct known value, every midpoint
between adjacent known values, and one value far below / far above all
of them. That candidate set is sufficient because the median depends
only on the *order type* of the completed vector, and these candidates
realise every possible order type. The oracle then computes the plain
median of each completion and collects the distinct results:

- the median is *determined* iff exactly one distinct result exists;
- the *bounds* are the min and max of that set;
- unboundedness is detected by re-running with candidates at `±1e12`
  instead of `±1e6` and checking whether the extremes move.

Coverage:

- **495** distinct multisets of known values (all non-decreasing
  sequences of length 0–8 over the alphabet `{1,2,3,4}`), each crossed
  with `k = 0…6` missing values → ~3,400 vectors, plus a sweep of 1,325
  vectors over length 0–9.
- All three `even` settings (`"mean"`, `"low"`, `"high"`).
- All-equal known values checked out to `k = 14` separately.
- 5,000 random vectors for
  [`median2()`](https://lhdjung.github.io/naidem/reference/median2.md) ↔︎
  [`median_table()`](https://lhdjung.github.io/naidem/reference/median_table.md)
  cross-consistency.

Results, **identical before and after the fixes**:
[`median2()`](https://lhdjung.github.io/naidem/reference/median2.md) 0
mismatches,
[`median_bounds()`](https://lhdjung.github.io/naidem/reference/median-bounds.md)
0 mismatches,
[`median_count_tolerable()`](https://lhdjung.github.io/naidem/reference/median_count_tolerable.md)
0 mismatches (and its tolerance set is monotone — every `k` below the
returned maximum is also tolerable, so “maximum” and “all below”
coincide),
[`median_table()`](https://lhdjung.github.io/naidem/reference/median_table.md)
internally consistent.

------------------------------------------------------------------------

## Why the core math is right

Notation: `x` is the sorted vector of the `m` known values, `nna` the
number of missing values, `n = m + nna`. Indices below are 1-based,
matching the R code.

### `median2()`

Adding `nna` unknown values to a sorted list of knowns shifts each known
element’s rank by somewhere between `0` (all unknowns land above it) and
`nna` (all land below). So for the central index `half` of the full
vector, the value sitting there ranges over `x[half - nna] … x[half]`,
and every intermediate index is attainable. Since `x` is sorted, the
median is invariant iff

    x[half - nna] == x[half]

which is exactly the test in
[`median2.default()`](https://lhdjung.github.io/naidem/reference/median2.md).
The guard `any(nna >= half)` covers the case where `half - nna` would be
non-positive, i.e. where a run of missing values could occupy the median
position itself; there the median is genuinely unbounded. Both branches
match the brute-force oracle exactly.

For even lengths, `half` is the length-2 vector `c(n/2, n/2 + 1)` and
both comparisons must hold. The vignette’s claim that this forces
`x[half[1]] == x[half[2]]` — so that returning `x[half[1]]` rather than
the mean is valid — is **true**, though the proof originally given for
it was roundabout. The one-line argument, which now replaces it in
`proof.Rmd`: `half[2] - nna = half[1] - nna + 1`, which lies inside the
already-established constant block `[half[1] - nna, half[1]]` whenever
`nna ≥ 1`; therefore `x[half[2]] = x[half[2] - nna] = x[half[1]]`.

### `median_bounds()`

The lower bound is obtained by prepending `nna` copies of `x[1]` and
taking the median; the upper bound by appending `nna` copies of
`x[length(x)]`. This is correct: because `nna < half` is already
guaranteed, the median index of the padded vector always falls on a
*known* element, so the padding values only matter through their rank,
and `x[1]` / `x[m]` produce the same rank shift that `-Inf` / `+Inf`
would. The bounds are attained exactly (set every `NA` below the
minimum, resp. above the maximum), so they are tight, not merely valid.

Returning `c(NA, NA)` instead of `c(-Inf, Inf)` when `nna >= half` is a
deliberate type-safety trade-off and is documented as such. It is
defensible, but it does mean `is.na(lower)` is overloaded: it means “no
bounds exist”, not “bounds unknown”. The plotting code relies on that
reading, which is consistent.

### `median_count_tolerable()`

Let `L` and `R` be the run lengths of values equal to the central
value(s) extending left and right (`steps_left`, `steps_right`), and
`t = min(L, R)`. Working through the four parity combinations of `m`
(known count) and `k` (added `NA`s):

- **`m` odd**, centre index `c`:
  - `k = 2j` (total length odd): needs `j ≤ L` and `j ≤ R` → `k ≤ 2t`.
  - `k = 2j+1` (total even): needs `j+1 ≤ t` → `k ≤ 2t - 1`.
  - Maximum: **`2t`** ✓ matches the implementation.
- **`m` even**, centre indices `c1, c2` (equal, else the function
  returns `0`):
  - `k = 2j+1` (total odd): needs `j ≤ t` → `k ≤ 2t + 1`.
  - `k = 2j` (total even): needs `j ≤ t` → `k ≤ 2t`.
  - Maximum: **`2t + 1`** ✓ matches the implementation.

The “NEW CONJECTURE” comment block in the source speculated about the
even case. That speculation is resolved: **the code as written is
correct**, `min(steps_left, steps_right) * 2L + 1L` is right. (The
alternative floated there, “length of the stable region minus 1”, gives
the same answer only when the stable region is centred; e.g. for
`1,1,1,1,2,2` the stable region has length 4 → 3, but `t = min(3,0) = 0`
→ 1, and 1 is the correct answer.) The tolerable set is also
downward-closed, so the returned number is both the maximum and a
threshold. The comment has been replaced by the derivation above.

### `median_table()`

`estimate` is computed as the median of *all* known values, while
`na_ignored` claims only `nna - tolerable` values were dropped. These
agree: if `k ≤ tolerable` `NA`s are retained, the determined median is
`x[half']` for a shifted `half'` that still lies inside the constant
central block, hence equals the median of the knowns. Verified
exhaustively — `estimate`, `certainty`, `lower`, `upper` and
`na_ignored` (including its *minimality*) are all mutually consistent,
and `certainty` agrees with `!is.na(median2(x))` on 5,000 random
vectors.

------------------------------------------------------------------------

## Findings

### F1 — `Inf` / `-Inf` break the equality test (High) — **Fixed**

`near_or_equal()` implemented equality as `abs(x - y) < tol`. For
infinities `abs(Inf - Inf)` is `NaN`, so the comparison returned `NA`
rather than `TRUE`.

Consequences before the fix:

``` r

median2(c(Inf, Inf, Inf, NA))
#> [1] NA          # wrong: the median is Inf for every possible value of the NA
median_bounds(c(Inf, Inf, Inf, NA))
#> [1] Inf Inf     # correct -- and directly contradicted median2()
median_table(c(Inf, Inf, Inf, NA))$certainty
#> [1] TRUE        # estimate = Inf, lower = upper = Inf -- contradicted median2()
median_count_tolerable(c(Inf, Inf, Inf, Inf))
#> Error: missing value where TRUE/FALSE needed
median_table(c(Inf, Inf, Inf, Inf, NA))
#> Error (same)
```

Since `median(c(Inf, Inf, Inf, Inf))` in base R returns `Inf`, this was
also a regression relative to the function
[`median2()`](https://lhdjung.github.io/naidem/reference/median2.md)
claims to replace.

**Fix:** `near_or_equal()` now tests exact equality *first* and only
falls back to the difference-based test for pairs where both values are
finite. Exact equality fully covers the non-finite cases — `Inf` equals
`Inf` and nothing else — and costs nothing for finite values, which pass
either test when they are equal. The function can no longer return `NA`
for non-missing input.

``` r

median2(c(Inf, Inf, Inf, NA))        #> [1] Inf
median2(c(-Inf, -Inf, -Inf, NA))     #> [1] -Inf
median2(c(-Inf, Inf, NA))            #> [1] NA    (correctly still unknown)
median_count_tolerable(c(Inf, Inf, Inf, Inf))  #> [1] 3
```

Regression tests: `test-utils.R` (“handles infinities without returning
`NA`”), `test-median2.R` (“determines the median of infinite values”).

### F2 — Absolute tolerance produced false certainty (High) — **Fixed in part**

`near_or_equal()` used a fixed *absolute* tolerance of
`.Machine$double.eps^0.5` ≈ `1.49e-8`, with no relative component. This
was scale-dependent in both directions. The finding had three distinct
symptoms; two are fixed and one is inherent to the approach.

**(a) Internal contradiction — fixed.** Before:

``` r

z <- c(1, 1 + 1e-9, 1 + 2e-9, NA)
median2(z)                    #> 1.000000001   (claims determinacy)
median_bounds(z)              #> 1.0000000005 1.0000000015  (says otherwise)
median_table(list(z = z))     #> certainty = TRUE, lower != upper
```

[`median_table()`](https://lhdjung.github.io/naidem/reference/median_table.md)
reported `certainty = TRUE` **while its own `lower` and `upper` columns
disagreed**, violating the documented invariant *“`lower`, `upper`:
Equal if `certainty` is `TRUE`”*. The cause:
[`median2()`](https://lhdjung.github.io/naidem/reference/median2.md)
compares the two *central values*, while
[`median_bounds()`](https://lhdjung.github.io/naidem/reference/median-bounds.md)
compared the two computed *bounds*, and the tolerance made those two
comparisons capable of disagreeing.

[`median_bounds()`](https://lhdjung.github.io/naidem/reference/median-bounds.md)
now performs the same test as
[`median2()`](https://lhdjung.github.io/naidem/reference/median2.md), on
the same indices, and short-circuits to `rep(x[half[1L]], 2)` when it
succeeds. The two functions can no longer disagree about which
distributions have a determinate median, for any tolerance. Verified by
a new test that asserts `bounds[1] == bounds[2]` ⟺ `!is.na(median2(x))`.

**(b) Too tight for large-magnitude data — fixed.** Floating-point
representation error grows with magnitude, so above roughly `1e8` a
fixed absolute threshold stops catching the artifacts it exists to
catch:

``` r

1e12 * (0.1 + 0.2) - 1e12 * 0.3
#> [1] 6.103516e-05                        # pure representation error
median2(c(1e12 * (0.1 + 0.2), 1e12 * 0.3, 1e12 * 0.3, NA))
#> before: NA        after: 3e+11
```

The tolerance is now
`max(sqrt(.Machine$double.eps), 128 * .Machine$double.eps * max(|x|, |y|))`.
The absolute floor is unchanged, so behavior below a magnitude of
roughly `5e5` is exactly as before; above that the tolerance scales. It
remains tight enough to keep genuinely distinct values apart —
`median2(c(1e12, 1e12 + 1000, 1e12 + 2000, NA))` is still `NA`.

**(c) Too loose for small-magnitude data — inherent, now documented.**
No tolerance can distinguish a difference that is a floating-point
artifact from one that is real but smaller than the tolerance.
`median2(c(1, 1 + 1e-9, 1 + 2e-9, NA))` still returns a value where,
strictly, the median is not determined. Eliminating this would mean
using exact `==`, which reintroduces the `0.1 + 0.2 != 0.3` problem the
tolerance exists to solve — a far more common situation in practice.

What changed is that the package is now honest and self-consistent about
it: the result is no longer contradicted by
[`median_bounds()`](https://lhdjung.github.io/naidem/reference/median-bounds.md)
or by the `lower`/`upper` columns, and the limitation is spelled out in
a new *Floating-point comparison* section of the algorithm vignette and
in [`?median2`](https://lhdjung.github.io/naidem/reference/median2.md).

**Remaining option, not taken:** exposing `tolerance` as an argument on
[`median2()`](https://lhdjung.github.io/naidem/reference/median2.md),
[`median_bounds()`](https://lhdjung.github.io/naidem/reference/median-bounds.md),
[`median_count_tolerable()`](https://lhdjung.github.io/naidem/reference/median_count_tolerable.md)
and
[`median_table()`](https://lhdjung.github.io/naidem/reference/median_table.md)
would let users set it to `0` for exact comparison or to their data’s
actual precision. That is a public API change to four exported
functions, including a generic, so it is left as your call rather than
made unilaterally. Say the word and it is a small change — the internal
plumbing already threads a `tolerance` parameter through
`near_or_equal()`.

### F3 — `even = "low"` / `"high"` in the missing-value branch (Medium) — **Documented, behavior unchanged**

When `x` contains `NA`s, the key branch always requires *both* central
values to be pinned down, regardless of `even`. That is the right
condition for `even = "mean"`, but stricter than necessary for `"low"`
and `"high"`, whose estimands are single order statistics:

``` r

median2(c(1, 1, 2, NA), even = "low")
#> [1] NA        # the lower central value is 1 for every possible NA
median2(c(1, 2, 2, NA), even = "high")
#> [1] NA        # the higher central value is 2 for every possible NA
```

Measured over the 1,325-vector sweep: **76 cases each for `"low"` and
`"high"`** where the requested statistic is determined but `NA` is
returned. **Zero cases return a wrong non-`NA` value** — the behaviour
is conservative, so this is incompleteness, not unsoundness.

**Why this was not changed.** The fix to
[`median2()`](https://lhdjung.github.io/naidem/reference/median2.md)
alone is about five lines and provably correct (restrict `half` to
`half[1]` for `"low"` and `half[2]` for `"high"` before the comparison;
the existing `any(nna >= half)` guard turns out to be exactly right for
all three settings already). The problem is everything downstream.
[`median_count_tolerable()`](https://lhdjung.github.io/naidem/reference/median_count_tolerable.md)
would then need an `even` argument, and its closed form does not survive
the change. The current formula depends on `L` and `R` only through
`t = min(L, R)`; under `"low"` that symmetry breaks, and the answer
splits on whether `L > R`. For an odd number of known values it becomes
`2t + 1` when `L > R` and `2t` otherwise; for an even number, `2t + 2`
when `L > R` and `2t + 1` otherwise. `"high"` is the mirror image. So
the derivation, and the matching proof in the vignette, would have to be
redone across twice as many cases. Without that,
`median_table(x, even = "low")$certainty` could read `FALSE` while
`median2(x, even = "low")` returns a value: exactly the cross-function
contradiction that F1 and F2 were about. It is all-or-nothing.

Weighed against a ~6% completeness gain on two non-default settings,
that is a poor trade against the risk of destabilising code that is
currently verified correct. Note also that the `@param even`
documentation already scoped the argument to the no-missing-values case,
so the implementation matched its own contract; only the vignette
overreached, claiming as a theorem what is a design choice:

> “This has no effect if `x` contains any missing values: if the median
> can be determined in this case, it is equal to both values around it.”

That is circular — true only because the implementation demands both
values be equal. It has been replaced in `algorithm.Rmd` with an
explicit statement that the restriction is deliberate, worked through
with the `c(1, 1, 2, NA)` example, and
[`?median2`](https://lhdjung.github.io/naidem/reference/median2.md) now
carries the same note. **This remains a genuine enhancement
opportunity**, and the analysis above is the starting point if you want
it.

### F4 — `median_bounds(na.rm.amount = )` silently did nothing (Medium) — **Fixed**

`na.rm.amount` was documented as *“Passed on to
[`median2()`](https://lhdjung.github.io/naidem/reference/median2.md)”*.
It was passed on — but only to the two internal
[`median2()`](https://lhdjung.github.io/naidem/reference/median2.md)
calls on vectors that had already had every `NA` stripped and replaced
by padding. `nna` was computed *before* and never reduced, so the
argument had no effect whatsoever:

``` r

median_bounds(c(1, 2, 3, NA, NA), na.rm.amount = 2)
#> before: 1 3      after: 2 2
median_bounds(c(1, 2, 3, NA), na.rm.amount = 1)
#> before: 1.5 2.5  after: 2 2
```

**Fix:** `decrease_na_amount()` is now applied to `x` at the top of
[`median_bounds.default()`](https://lhdjung.github.io/naidem/reference/median-bounds.md),
before `nna` is derived, and the redundant pass-through to the two inner
[`median2()`](https://lhdjung.github.io/naidem/reference/median2.md)
calls has been removed so the amount cannot be applied twice. The
internal `nna` argument path decrements the count directly and still
runs `decrease_na_amount()` for its input validation, so
`na.rm.amount = -1` and similar still error. The `@param` entry, which
also had a duplicated `@param x` above it, has been rewritten.

### F5 — `median_table()` stripped `Date` and `factor` classes (Medium) — **Fixed**

`estimate`, `lower` and `upper` were pre-allocated as `integer(nx)` and
filled by `[[<-`. Character values coerced the vector cleanly, but
classed integer/double vectors lost their class:

``` r

d <- as.Date(c("2020-01-01", "2020-01-05", "2020-01-09", NA))
median_table(list(d = d), even = "low")[c("estimate", "lower", "upper")]
#> before:  18266  18262  18266                      # raw day counts
#> after:   2020-01-05  2020-01-01  2020-01-05       # Dates

f <- factor(c("a", "b", "c", NA), levels = c("a", "b", "c"))
#> before:  2  1  2         # raw level codes
#> after:   b  a  b         # factor
```

[`median2()`](https://lhdjung.github.io/naidem/reference/median2.md) and
[`median_bounds()`](https://lhdjung.github.io/naidem/reference/median-bounds.md)
both handled these types correctly on their own, so this was a
[`median_table()`](https://lhdjung.github.io/naidem/reference/median_table.md)-only
defect — and one that mattered, since both of those functions advertise
class preservation.

**Fix:** the three columns are collected as lists and combined by a new
`combine_median_column()` helper, which uses `do.call(c, ...)` rather
than [`unlist()`](https://rdrr.io/r/base/unlist.html).
[`c()`](https://rdrr.io/r/base/c.html) dispatches on the class of its
arguments and so preserves `Date`, `factor`, character, logical and
numeric alike; [`unlist()`](https://rdrr.io/r/base/unlist.html) would
drop the attributes. Verified for all five types.

### F6 — Degenerate inputs (Low) — **Fixed**

``` r

median_table(numeric(0))
#> before: estimate = NA, certainty = TRUE, rate_ignored_sum = NaN
#> after:  estimate = NA, certainty = FALSE, rate_ignored_sum = 0
```

An empty vector was reported as a **certain** median of `NA` — the only
route by which `certainty = TRUE` coexisted with `estimate = NA`. It
arose because `certainty` was defined purely as `na_ignored == 0` and an
empty vector has nothing to ignore. It is now
`na_ignored == 0L & !is.na(estimate)`. `rate_ignored_sum` now gets the
same `NaN`-to-`0` treatment that `rate_ignored_na` always had.

``` r

median_table(list(a = NULL))
#> before: Error in estimate[[i]] <- median2(...) : replacement has length zero
#> after:  a single row of NAs
```

Zero-length elements are now detected before
[`median2()`](https://lhdjung.github.io/naidem/reference/median2.md) is
called and recorded as a typed `NA` (`x[[i]][NA_integer_]`, or a bare
`NA` for `NULL`, which cannot be subset for a prototype).
`median_table(list())` also works.

For all-`NA` input the output was already honest (`estimate = NA`,
`certainty = FALSE`), but note that “ignoring” all of them leaves an
empty vector, which still has no median — so `na_ignored` is not
literally “the number that had to be ignored to arrive at the estimate”
in that one case.

### F7 — Errors and stale claims in the vignettes and docs (Low–Medium) — **Fixed**

**`proof.Rmd`, even-length step 4 — was wrong.** From `nna > half_1`
(i.e. `nna >= n/2`) the proof concluded
`length(sorted_na) > length(sorted_known)`, but at `nna = n/2` exactly
the two are *equal*. The relation is `>=`, not `>`. The prose above it
(“If more than half of the `x` values are missing”) had the same
off-by-one. Both are corrected, with a note explaining why this step
differs from the odd-length one, where `>` genuinely does hold. The
conclusion of the step was and remains correct.

**`proof.Rmd:96` — was ill-formed.**
`sorted_known_median := sorted_known[length(sorted_known) / 2 - 0.5]` is
the *odd-length* index formula, but `length(sorted_known) = n - nna`
need not be odd; for `n = 5, nna = 1` it asked for index `1.5`. Now
split into the two parity cases. The surrounding bracketing claim is
true either way (the offset works out to `nna/2 ≥ 0`), and that is now
derivable from the definition as written.

**`proof.Rmd`, step 6 — proof replaced.** The original argument for
`sorted_known[half_1] == sorted_known[half_2]` was correct in conclusion
but proceeded by an under-explained contradiction. It is replaced by the
direct adjacency argument given under *Why the core math is right*
above.

**`algorithm.Rmd:107` — was stale.** It claimed `==` is used when
comparing integers.
[`median2()`](https://lhdjung.github.io/naidem/reference/median2.md)
uses only `near_or_equal()`, which dispatches on
[`is.numeric()`](https://rdrr.io/r/base/numeric.html) — `TRUE` for
integer vectors — so integers went through the tolerance path.
Corrected, and the surrounding text now points at the new
*Floating-point comparison* section, which documents the tolerance’s
absolute floor, its magnitude scaling, and what it fundamentally cannot
do.

**`algorithm.Rmd:93` — was garbled.** “only `half_1` needs to be tested
because it is less than `half_2`, so it is less than `nna` whenever
`half_2` is” now reads as intended: `nna` exceeds `half_1` whenever it
exceeds `half_2`.

**`README` — overstated.** “It returns `NA` if and only if the median
can’t be determined from the data” fails in the “only if” direction
under F3, and would have failed in the “if” direction under F2(c). Now:
“It only returns `NA` if the median can’t be determined from the data,
rather than whenever a value is missing.” `README.md` regenerated from
`README.Rmd`.

**`R/median-bounds.R` had a duplicated `@param x`** — two consecutive
entries with different text, one of which roxygen2 silently dropped.
Resolved into one.

### F8 — `na.rm.from` has no observable effect on the median (Low) — **Documented**

`decrease_na_amount()` selects *which* `NA`s to drop by position
(`"first"` / `"last"` / `"random"`), but missing values are
interchangeable as far as the median is concerned — only how many are
dropped matters. So `na.rm.from` cannot change any result
[`median2()`](https://lhdjung.github.io/naidem/reference/median2.md)
returns, and `"random"` introduces RNG dependence without any
corresponding behavioural difference. This is reasonable as interface
symmetry with the sibling moder package, so the argument is kept and
[`?median2`](https://lhdjung.github.io/naidem/reference/median2.md) now
says so explicitly.

------------------------------------------------------------------------

## Changes made

Source:

- `R/utils.R` — `near_or_equal()` rewritten (F1, F2); new
  `combine_median_column()` helper (F5).
- `R/median-bounds.R` — `na.rm.amount` applied to `x` before `nna` is
  derived and no longer passed through twice (F4); short-circuit to a
  single value when the median is determinate, using
  [`median2()`](https://lhdjung.github.io/naidem/reference/median2.md)’s
  own test (F2a); `@param` block de-duplicated (F7).
- `R/median-table.R` — median columns collected as lists and combined
  with class preserved (F5); zero-length and `NULL` elements handled
  (F6); `certainty` guards against `NA` estimates (F6);
  `rate_ignored_sum` `NaN` patched (F6); `@return` entries for
  `certainty` and `lower`/`upper` clarified.
- `R/median2.R` — documentation only: `even` and `na.rm.from` `@param`
  entries and a new `@details` block (F3, F8, F2c).
- `R/median-count-tolerable.R` — the “NEW CONJECTURE” comment block
  replaced by the derivation that settles it.

Documentation:

- `vignettes/proof.Rmd` — two errors fixed, step-6 proof replaced (F7).
- `vignettes/algorithm.Rmd` — new *Floating-point comparison* section;
  `even`, `==`-for-integers, and `half_1`/`half_2` claims corrected
  (F2c, F3, F7).
- `README.Rmd` / `README.md` — “if and only if” softened (F7).
- `NEWS.md` — entries for all of the above.
- `.Rbuildignore` — excludes this file.

Tests (108 → 169 assertions, all passing):

- `tests/testthat/test-utils.R` — new file, covering `near_or_equal()`
  (artifacts, genuine differences, magnitude scaling, infinities,
  non-numeric) and `combine_median_column()`.
- `test-median2.R` — infinities; large-magnitude tolerance.
- `test-median-bounds.R` — `na.rm.amount` narrowing;
  bounds-vs-[`median2()`](https://lhdjung.github.io/naidem/reference/median2.md)
  agreement.
- `test-median-table.R` — class preservation; empty/`NULL` elements;
  internal consistency of `certainty`, `lower`/`upper`, and
  `na_ignored`.

Verification after the changes: brute-force oracle results unchanged (0
mismatches across all three functions), full test suite passing, and
`R CMD check --no-manual` clean — no errors, warnings, or notes.

## Still open

- **F3**, if you want `even = "low"` / `"high"` to report determinacy
  for their own estimands rather than for the median proper. Requires
  reworking
  [`median_count_tolerable()`](https://lhdjung.github.io/naidem/reference/median_count_tolerable.md)
  for the asymmetric case and extending the proof vignette; the analysis
  is under that finding.
- **F2(c)**, if you want users to be able to control the comparison
  tolerance. One argument added to four exported functions; the
  internals are ready for it.
