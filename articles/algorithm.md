# Implementing the algorithm

Follow these steps to implement naidem’s median algorithm in another
language. It is tailored to numeric arrays in which some values are
missing. For a proof, see [*Proving the
algorithm*](https://lhdjung.github.io/naidem/articles/proof.html).

This article uses pseudo-code to present two distinct sub-algorithms for
arrays of odd and even length (i.e., number of values). Then, it
explains the algorithm as a whole. Finally, it discusses the R
implementation in naidem.

Below, `x` is the input array. `length(a)` computes the number of values
in an array `a`, `sort(a)` is a sorting algorithm, and `keep_known(a)`
returns all known values in `a` (but no missing values). `NA` denotes a
single missing value. Unlike R, this algorithm uses zero-indexing. Step
4 of the sub-algorithm for odd lengths is therefore equivalent to
integer division for such arrays.

## Median pseudo-code

```
# 1. Count the elements of `x`.
n := length(x)

# 2. Sort `x` after removing missing values from it.
x := sort(keep_known(x))

# 3. Infer the number of missing values.
nna := n - length(x)

# For odd-length arrays:
if n mod 2 == 1:
   
   # 4. Determine the central index of `x` (including missing values).
   half := n / 2 - 0.5
   
   # 5. If the missing values could potentially form a block
   # that starts at one end and extends into the central position,
   # the median is uncertain.
   if nna > half:
      return NA
   
   # 6. Check values at two specific indices for equality.
   # If they are equal, return the central `x` value,
   # which is the median in this case.
   if x[half - nna] == x[half]:
      return x[half]
   
   # 7. If they are not equal, return a missing value.
   return NA
   
# For even-length arrays:
else:
   
   # 4a. Determine the upper central index of `x`.
   half_2 := n / 2
   
   # 4b. Determine the lower central index.
   half_1 := half_2 - 1
   
   # 5. If the missing values could potentially form a block
   # that starts at one end and extends into either central position,
   # the median is uncertain.
   if nna > half_1:
      return NA
   
   # 6. Check whether both pairs are equal.
   # If they are, return the mean of the two central
   # values (which is equal to each member of the pair).
   if x[half_1 - nna] == x[half_1] && x[half_2 - nna] == x[half_2]:
      return x[half_1]
   
   # 7. If one or both are not equal, return a missing value.
   return NA
```

## Explanation

Missing values may or may not make it impossible to determine the
median. Implementations of the median should check whether they do for
any given input, rather than simply assuming that they do every time.

The algorithm checks whether the putative median can be changed by a
shift due to missing values. If so, the median depends on the positions
of the missing elements within the sorted array — and thus, on their
values. Since these are unknown, the median cannot be determined.
However, if the median remains the same after the shift, it is
indifferent to the missing values: the median is identical for all
possible values behind the missing ones. See [*Proving the
algorithm*](https://lhdjung.github.io/naidem/articles/proof.html) for
details.

Subtraction is used for the shift because `x` is still indexed at `half`
(the midpoint of the input `x`) even though all missing values were
already removed from `x` by that point. Therefore, `x[half]` is not
necessarily the midpoint of `x`. The maximum possible number of steps by
which missing values can shift the median is the total number of missing
values (`nna`), so this quantity is subtracted.

In practice, it might be important to use a “safe” comparison in step 6.
Exact equality is too high of a bar for floating-point numbers because
there can be spurious differences between them. For example,
`0.1 + 0.2 == 0.3` is false for deep technical reasons that have no
place in this context, so we need functions that disregard such
artifacts. See [*Floating-point comparison*](#floating-point-comparison)
below.

Median algorithms are generally more simple for arrays of an odd length.
This includes cases where missing values are present. The even-length
sub-algorithm operates with two central indices instead of one because
even-length arrays do not have a single central value. The algorithm
needs to compare `x` at each of these indices with the respective value
offset by `nna`. In this way, it effectively checks whether the pair of
`x` values at the central indices in the offset case is equal to the
pair without the offset. If so, the two values are the same, so there is
no need to compute the average, and `x[half_1]` is returned.

In step 5, both sub-algorithms return `NA` if `nna` is greater than
`half` or `half_1`, respectively. In the even-length case, only `half_1`
needs to be tested: it is the smaller of the two central indices, so
`nna` exceeds it whenever `nna` exceeds `half_2`. Why return `NA` here?
Imagine an uninterrupted sequence of missing values at the start or end
of the array. If it extends into the central position(s), at least one
central value is missing. This case cannot be ruled out, so the median
is unknown. Furthermore, not returning here would allow for negative
indices in step 6.

As an aside,
[`median2()`](https://lhdjung.github.io/naidem/reference/median2.md) has
an `even` argument that allows users to opt for the value just above or
below the median if the length of the array is even. Note that this
argument does not relax step 6: even under `even = "low"` or
`even = "high"`, both central values must be equal to their offset
counterparts before a value is returned.

This is a deliberate choice, not a mathematical necessity, and it is
worth being precise about the difference. The estimand under
`even = "mean"` is the median proper, which needs both central values.
The estimand under `even = "low"` is only the lower central value, and
*that* value can be pinned down by the data while the upper one is not.
For instance, the lower central value of `c(1, 1, 2, NA)` is `1` no
matter what the missing value turns out to be, yet
`median2(c(1, 1, 2, NA), even = "low")` returns `NA`. The algorithm
always asks whether the median proper is determined, and reports the
requested central value only once it is. It is therefore conservative
for `even = "low"` and `even = "high"`: it may return `NA` where the
requested value is in fact determined, but this choice never makes it
return a wrong value. (The floating-point tolerance is a separate
matter; see below.)

## R details

The R implementation in
[`naidem::median2()`](https://lhdjung.github.io/naidem/reference/median2.md)
is more succinct than the pseudo-code, condensing much of the two
sub-algorithms into one. This is because vectorization in R allows for
code that de-emphasizes the difference in length. Such elegant code
plays into the strengths of R, but it does look a little different from
the above. R connoisseurs are asked for patience with more pedestrian
languages that might need more explicit instructions.

Again, note that the pseudo-code uses zero-indexing but R uses
one-indexing. This is why `nna >= half` in
[`median2()`](https://lhdjung.github.io/naidem/reference/median2.md)
casts a broader net than `nna > half` here.

The offset comparison `near(x[half - nna], x[half])` is wrapped into
`isTRUE(all(.))`, so that [`all()`](https://rdrr.io/r/base/all.html)
reduces two logical test results to one if the input has an even length.
(More on `near()` below.) If any comparison between the possible median
values returns either `NA` or `FALSE`, the
[`isTRUE()`](https://rdrr.io/r/base/Logic.html) wrapping returns `FALSE`
and the function returns `NA` because the median cannot be determined
with certainty.

[`isTRUE()`](https://rdrr.io/r/base/Logic.html) will only return `TRUE`
if all comparisons do. Their number is either 1 or 2: recall that the
`half` object is either length 1 (the index of the median of an
odd-length vector) or 2 (the indices of the two values right above and
below the median of an even-length vector). If the median can be
determined in the even-length scenario, it is [equal to both values
around
it](https://lhdjung.github.io/naidem/articles/proof.html#proof-of-step-6).
This is why the function returns `x[half[1L]]`, i.e., the first of these
two values. For an odd-length vector, the index is redundant because
`half[1L]` equals `half`. Thus, `x[half[1L]]` is the correct return
value whenever the median can be determined, regardless of the length of
the vector.

Note the use of `near_or_equal()`, which was adapted from
`dplyr::near()` but without depending on dplyr. Consistent with the
explanation above, it compares two numeric vectors while disregarding
any spurious floating-point differences that `==` would take seriously
(see also [*R for Data Science* on this
point](https://r4ds.hadley.nz/logicals.html#sec-fp-comparison)). So
`near_or_equal(0.1 + 0.2, 0.3)` is `TRUE` even though `0.1 + 0.2 == 0.3`
is `FALSE`. For non-numeric data, such as strings, it falls back to
`==`, where the problem does not arise in the first place.

## Floating-point comparison

Whichever comparison is used in step 6, it decides what the algorithm
counts as certainty, so it deserves a closer look. `near_or_equal()`
treats two numbers as equal if they are exactly equal, or if they differ
by less than a tolerance. Four points about that tolerance are worth
spelling out.

**Infinities are compared exactly.** A tolerance test alone would
compute `Inf - Inf`, which is `NaN`, and the resulting `NA` would make a
perfectly determinate median look uncertain. Testing for exact equality
first avoids this, and it costs nothing: two finite numbers that are
exactly equal pass either test. So `median2(c(Inf, Inf, Inf, NA))`
returns `Inf`, which is correct, because no value behind the missing one
can move that median.

**The tolerance is relative to the magnitude of the values.**
Floating-point representation error is roughly proportional to the size
of the numbers involved. `near_or_equal()` therefore counts two numbers
as equal if they differ by less than 8 double epsilons (about `1.8e-15`)
relative to the larger of them. The common artifacts, such as
`0.1 + 0.2` versus `0.3`, are under 1 epsilon, so they are caught at
every scale. The slack is kept small on purpose: every additional
epsilon conflates more values that genuinely differ. Two distinct
integers stored as doubles only count as equal above a magnitude of
about `5e14`, close to where doubles stop representing integers exactly
anyway.

**There is no absolute floor.** `dplyr::near()` treats any two numbers
closer than `sqrt(.Machine$double.eps)`, about `1.5e-8`, as equal,
whatever their size. For the median, that would be a problem: a
distribution of small values would look determinate when it is not.
Without a floor,
[`median2()`](https://lhdjung.github.io/naidem/reference/median2.md)
gets this right:

``` r

median2(c(1e-9, 2e-9, NA))
#> [1] NA
```

The cost is that a value that should be zero but carries rounding error
is not equal to zero: `0.1 + 0.2 - 0.3` is about `5.6e-17`, which is far
from `0` in relative terms. If your data contain such values, round them
to their actual precision before calling
[`median2()`](https://lhdjung.github.io/naidem/reference/median2.md).

**No tolerance can be exactly right.** A tolerance cannot distinguish a
difference that is an artifact of floating-point arithmetic from one
that is real but small. Values that differ by less than the tolerance
are treated as equal, so a distribution whose values genuinely differ by
that little will be reported as having a determinate median when,
strictly speaking, it does not:

``` r

median2(c(1, 1 + 2 * .Machine$double.eps, NA))
#> [1] 1
```

Such differences are at the limit of what doubles can represent at all,
so real data are rarely this fine-grained. Exact equality is not used
instead because it would reintroduce the `0.1 + 0.2 != 0.3` problem,
which is far more common in practice. Whatever the tolerance,
[`median2()`](https://lhdjung.github.io/naidem/reference/median2.md),
[`median_bounds()`](https://lhdjung.github.io/naidem/reference/median-bounds.md)
and
[`median_count_tolerable()`](https://lhdjung.github.io/naidem/reference/median_count_tolerable.md)
all apply the same comparison to the same pairs of values, so they
always agree with each other about which distributions have a
determinate median.
