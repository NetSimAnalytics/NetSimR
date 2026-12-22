# Mack's tests of the chain ladder's assumptions

Tests a triangle for calendar period effects and for correlation between
neighbouring development factors, the two tests of Mack (1994) that a
reviewer runs before relying on the chain ladder.

## Usage

``` r
mack_tests(triangle, calendar_level = 0.95, correlation_level = 0.5)

# S3 method for class 'netsimr_mack_tests'
print(x, ...)
```

## Arguments

- triangle:

  A triangle of cumulative claims, as for
  [`chain_ladder`](https://netsimr.netsimanalytics.com/reference/chain_ladder.md),
  or the result of
  [`chain_ladder()`](https://netsimr.netsimanalytics.com/reference/chain_ladder.md).

- calendar_level:

  The confidence level of the calendar period test's range (0.95, the
  default).

- correlation_level:

  The confidence level of the correlation test's range (0.5, the
  default, as Mack recommends).

- x:

  The result of `mack_tests()`.

- ...:

  Not used.

## Value

An object of class `netsimr_mack_tests`: a list with

- calendar:

  a list with `table` (each diagonal's small and large link ratios, `z`,
  `n`, mean and variance), the statistic `z`, its mean `expected`,
  `variance`, `range`, `level` and `passed` (`TRUE` when `z` is within
  the range);

- correlation:

  a list with `table` (each pair of development factors' rank
  correlation, pairs and weight), the statistic `t`, its `variance`,
  `range`, `level` and `passed`.

## Details

**Calendar periods.** In each column of link ratios, those below the
column's median are *small* and those above it *large* (one equal to the
median is neither). A calendar period that pushes claims up or down
(inflation, a change in case reserving or settlement) makes one
diagonal's link ratios mostly large or mostly small. For each diagonal
with \\n\\ small or large ratios, \\Z\\ is the smaller of the two
counts; with no calendar effect it has mean \\E\[Z\] = n/2 -
\binom{n-1}{m} n / 2^n\\ and variance \\n(n-1)/4 - \binom{n-1}{m}
n(n-1)/2^n + E\[Z\] - E\[Z\]^2\\, with \\m = \lfloor (n-1)/2 \rfloor\\.
The sum of \\Z\\ over the diagonals is taken as normal: below the range,
some diagonals are mostly large or mostly small, a sign of calendar
period effects.

**Correlation of the factors.** The chain ladder assumes that the
development factors of an origin are uncorrelated. For each pair of
neighbouring columns of link ratios, \\T_k\\ is Spearman's rank
correlation of the origins with both, and \\T\\ their average weighted
by the number of pairs less one. With no correlation, \\T\\ has mean 0
and variance \\1 / \sum (n_k - 1)\\; outside the range, the factors are
correlated. Mack uses a 50% range, as the test is meant to detect
correlation in the triangle as a whole and not to reject the chain
ladder lightly.

All link ratios are used, whatever the chain ladder leaves out. These
are the tests of the ChainLadder package's `cyEffTest()` and
`dfCorTest()`, whose results the function reproduces for a full
triangle; it also takes triangles with fewer development periods than
origins.

## References

Mack, T. (1994). Measuring the variability of chain ladder reserve
estimates. Casualty Actuarial Society Forum, Spring 1994, 101-182
(Appendix H).

## See also

[`chain_ladder`](https://netsimr.netsimanalytics.com/reference/chain_ladder.md).

## Examples

``` r
mack_tests(raa_triangle)
#> Mack's tests of the chain ladder's assumptions
#> 
#> Calendar period effects: Z = 14, expected 12.88, 95% range 8.97 to 16.78: no calendar effect found.
#> Correlation of the development factors: T = 0.0696, 50% range -0.1275 to 0.1275: no correlation found.
mack_tests(raa_triangle)$calendar$table
#>   diagonal small large z n    mean  variance
#> 1        3     1     1 1 2 0.50000 0.2500000
#> 2        4     3     0 0 3 0.75000 0.1875000
#> 3        5     3     1 1 4 1.25000 0.4375000
#> 4        6     1     3 1 4 1.25000 0.4375000
#> 5        7     1     3 1 4 1.25000 0.4375000
#> 6        8     2     4 2 6 2.06250 0.6210938
#> 7        9     4     4 4 8 2.90625 0.8037109
#> 8       10     4     4 4 8 2.90625 0.8037109
```
