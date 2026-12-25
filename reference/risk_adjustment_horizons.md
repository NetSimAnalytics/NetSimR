# The confidence level of a risk adjustment over one year and until ultimate

A risk adjustment has two confidence levels, by the time over which the
claims may move: until they are all paid, the level IFRS 17 is usually
read on, and over the next year, the view of Solvency II capital. The
same amount covers more of a year's movement than of the whole
run-off's, so a level without its horizon says little; this gives both
side by side.

## Usage

``` r
risk_adjustment_horizons(
  risk_adjustment,
  one_year,
  boot = NULL,
  discounted = NULL,
  distribution = c("lognormal", "normal"),
  levels = c(0.6, 0.75, 0.9, 0.995)
)
```

## Arguments

- risk_adjustment:

  The risk adjustment: a
  [`risk_adjustment`](https://netsimr.netsimanalytics.com/reference/risk_adjustment.md)
  result, or its amount.

- one_year:

  The
  [`merz_wuthrich`](https://netsimr.netsimanalytics.com/reference/merz_wuthrich.md)
  result of the triangle, or the triangle.

- boot:

  The
  [`bootstrap_chain_ladder`](https://netsimr.netsimanalytics.com/reference/bootstrap_chain_ladder.md)
  of the reserves, or `NULL`.

- discounted:

  The
  [`discount_reserves`](https://netsimr.netsimanalytics.com/reference/discount_reserves.md)
  of the reserves when the risk adjustment is of discounted reserves, or
  `NULL`.

- distribution:

  The distribution of the reserve around its mean: `"lognormal"` (the
  default) or `"normal"`.

- levels:

  The confidence levels to give the risk adjustment of, on each horizon.

## Value

A list of class `netsimr_risk_horizons`: `risk_adjustment`; `horizons`,
a data frame with a row for each horizon and basis: its standard error,
coefficient of variation and the confidence level of the risk
adjustment; and `levels`, the risk adjustment that each of `levels`
needs, a column for each row of `horizons`.

## Details

The ultimate level comes from the simulated reserves of `boot`, as in
[`risk_adjustment`](https://netsimr.netsimanalytics.com/reference/risk_adjustment.md),
and from a distribution with Mack's standard error; the one-year level
from a distribution with the standard error of the one-year claims
development result of Merz and Wuthrich. The distributions have the mean
of the chain ladder's reserve; compare the two levels that use the same
distribution, as the bootstrap has another standard error. Discounting
scales the reserve and its errors by the ratio of the discounted to the
undiscounted reserve.

The one-year error is over the triangle's next development period. When
that is shorter than a year, the row is named after the period, and its
confidence level is higher than a one-year one: use a yearly triangle
for that. The length of a period is the `period` of `discounted`.
Without `discounted` it is read from the names of the origins when these
plainly are months, quarters or half-years (`"2024-01"`, `"Jan 2024"`,
`"2024 Q1"`, `"2024 H1"`), and years developed by quarter are known by
their shape; otherwise a period is taken to be a year.

## See also

[`risk_adjustment`](https://netsimr.netsimanalytics.com/reference/risk_adjustment.md),
[`merz_wuthrich`](https://netsimr.netsimanalytics.com/reference/merz_wuthrich.md).

## Examples

``` r
boot <- bootstrap_chain_ladder(taylor_ashe_triangle, n = 1000, seed = 1)
ra <- risk_adjustment("percentile", boot = boot, level = 0.75)
risk_adjustment_horizons(ra, taylor_ashe_triangle, boot = boot)
#> A risk adjustment of 1,978,729 on a reserve of 18,680,856 
#> 
#>         Horizon     Basis Standard error Confidence level
#>        One year lognormal      1,774,014            86.6%
#>  Until ultimate lognormal      2,441,364            79.9%
#>  Until ultimate bootstrap      3,147,753            75.0%
```
