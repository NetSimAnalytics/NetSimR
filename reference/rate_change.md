# The risk-adjusted rate change and price adequacy of a book of renewals

Splits the change of the premium of each renewed policy into what the
risk changed (its exposure, limit, deductible and other terms) and what
is left, the change of the rate: the risk-adjusted rate change (RARC).
It adds the retention of the expiring premium, and the price adequacy,
the premium charged over the technical premium, for the policies renewed
and the new ones.

## Usage

``` r
rate_change(renewals, terms = NULL, by = NULL, exchange_rates = NULL)

# S3 method for class 'netsimr_rate_change'
print(x, ...)
```

## Arguments

- renewals:

  A data frame with a row per policy and the columns

  `expiring_premium`, `renewing_premium`

  :   the premium of last year and of this year. Without the first the
      policy is new; without the second it lapsed. They are for the same
      share and term, unless the next columns say how these changed.

  `expiring_share`, `renewing_share`

  :   optional: your share of the policy, such as the signed line, when
      the premiums are of that share. Shares or percentages, the same in
      both years.

  `expiring_term`, `renewing_term`

  :   optional: the length of the policy, in months or any other unit,
      the same in both years.

  `expiring_exposure`, `renewing_exposure`

  :   optional: the exposure, such as the sum insured, the turnover or
      the number of vehicles. In property classes valued with an
      exposure curve it is the sum insured (or the maximum possible
      loss).

  `expiring_limit`, `renewing_limit`

  :   optional: the limit, in excess of the deductible; empty in both
      years for none.

  `expiring_deductible`, `renewing_deductible`

  :   optional: the deductible; empty in both years for none.

  `other_change`

  :   optional: what other changes of the cover are worth, as a share of
      the premium: -0.03 for an exclusion worth 3% less. Empty for none.

  `technical_premium`

  :   optional: this year's premium by the pricing model.

  `class`

  :   optional: the class of business, which `terms` can name.

  `currency`

  :   the currency of the policy's amounts, needed with
      `exchange_rates`.

  Any other column is kept, and can be named in `by`.

- terms:

  How a change of the limit or the deductible is valued: one of
  `list(curve = "Y3")`, an exposure curve on the sum insured
  ([`property_exposure_rating`](https://netsimr.netsimanalytics.com/reference/property_exposure_rating.md)
  says which); `list(doubling = 0.2)`, 20% more for each doubling of the
  limit (Riebesell's rule); or
  `list(severity = "LogNormal", severity_params = c(10, 2))`, the capped
  mean of a claim size distribution, as in
  [`casualty_exposure_rating`](https://netsimr.netsimanalytics.com/reference/property_exposure_rating.md).
  For several classes, a list of these named by `class`. `NULL`, or a
  class left out, for none.

- by:

  The names of the columns to show the figures by.

- exchange_rates:

  For policies in several currencies, what one unit of each is worth in
  the currency of the results, named by the values of the column
  `currency`: `c(GBP = 1, EUR = 0.85)`. Both years are converted at the
  same rate, so that a move of the currencies is not taken for one of
  the premium. `NULL` (the default) when all are in one.

- x:

  The result of `rate_change()`.

- ...:

  Not used.

## Value

An object of class `netsimr_rate_change`, a list with

- policies:

  the renewals with, for each, its `status` (`"renewed"`, `"new"`,
  `"lapsed"` or `"left out"`); the amounts that its share and term
  (`share_effect`), exposure, limit, deductible and other changes add to
  the expiring premium; the `as_if_premium`, their sum, which is the
  premium at last year's rate for this year's risk; the `rate_change`,
  the `adequacy`, and the `problem` of a policy without a rate change.
  With `exchange_rates` the premiums, limits, deductibles and exposures
  are in the currency of the results, and `exchange_rate` has the rate
  used.

- total:

  one row with the counts, the premiums, the amounts of each step, the
  premium change, the rate change, the retention, and the price adequacy
  with the share of the premium written below the technical premium and
  the policies without one (`unpriced`).

- by:

  the same for each value of the columns of `by`.

- problems:

  the reasons policies have no rate change, with their number and
  premium.

- terms:

  how each class was valued.

## Details

For each renewed policy \$\$RARC = \frac{\textrm{renewing
premium}}{\textrm{expiring premium} \times S \times E \times L \times D
\times (1 + o)} - 1\$\$ where \\S\\ is the ratio of the shares times
that of the terms, \\E\\ the ratio of the exposures, \\L\\ and \\D\\ the
ratios of the value of the cover after and before the change of the
limit and then of the deductible, and \\o\\ the other changes. A cover
of \\l\\ in excess of \\d\\ is worth \\G((d + l) / M) - G(d / M)\\ of a
sum insured \\M\\ with an exposure curve, \\(d + l)^a - d^a\\ with \\a =
\log_2(1 + z)\\ for \\z\\ more a doubling, and the difference of the
capped means with a claim size distribution. With an exposure curve,
\\E\\ also has the value of the old terms on the new sum insured, as the
same limit covers less of a larger risk. The steps are taken in that
order; another order would move amounts between them, not change the
rate change.

The rate change of several policies is their total renewing premium over
their total as-if premium, less 1, so that a large policy counts for
more. The premium is taken to follow the expected claims: expenses that
do not grow with the cover are not allowed for. Claims inflation is not
part of the rate change: a rate change below it is a fall in real terms.

A policy whose limit or deductible changed in a class that `terms` does
not value, or that has one of a pair of values and not the other, has no
rate change: `problems` lists them, and they are in no rate change
figure.

## References

Mack, T. and Fackler, M. (2003). Exposure rating in liability
reinsurance. ASTIN Bulletin 33(2), 229-238, for Riebesell's rule.

## See also

[`plan_against_actual`](https://netsimr.netsimanalytics.com/reference/plan_against_actual.md),
[`rate_impact`](https://netsimr.netsimanalytics.com/reference/rate_impact.md)
for the effect of new rates before they are charged, and
[`run_shiny_rate_change_tool`](https://netsimr.netsimanalytics.com/reference/run_shiny_rate_change_tool.md).

## Examples

``` r
# the premium is up 10%, and the rate down 4.8%
rate_change(data.frame(expiring_premium = 100000, renewing_premium = 110000,
                       expiring_exposure = 10, renewing_exposure = 11, other_change = 0.05))
#> Rate monitoring: 1 renewed, 0 new, 0 lapsed
#> 
#> Expiring premium  100,000
#> Exposure           10,000
#> Limit                   0
#> Deductible              0
#> Other terms         5,500
#> Rate               -5,500
#> Renewing premium  110,000
#> 
#> Premium change:            10.0%
#> Risk-adjusted rate change: -4.8%
#> Retention (of premium):    100.0%

book <- rate_change(renewal_book, by = c("class", "underwriter"),
                    terms = list(Property = list(curve = "Y3"), Liability = list(doubling = 0.2),
                                 Cyber = list(severity = "LogNormal", severity_params = c(11, 2))))
book
#> Rate monitoring: 489 renewed, 63 new, 48 lapsed
#> 
#> Expiring premium  39,934,580
#> Exposure           1,318,374
#> Limit                306,437
#> Deductible          -252,679
#> Other terms          -22,450
#> Rate                -247,661
#> Renewing premium  41,036,600
#> 
#> Premium change:            2.8%
#> Risk-adjusted rate change: -0.6%
#> Retention (of premium):    88.9%
#> Price adequacy:            91.9% (71.8% of the premium is below technical)
book$by[, c("level", "premium_change", "rate_change", "adequacy")]
#>           level premium_change  rate_change  adequacy
#> 1         Cyber   -0.028192002 -0.087783166 0.8481317
#> 2     Liability    0.077704470  0.054784947 0.9605908
#> 3      Property    0.007375184 -0.017568725 0.9201529
#> 4 Underwriter A    0.007014963 -0.009734335 0.9205787
#> 5 Underwriter B    0.054901822  0.015555078 0.9333332
#> 6 Underwriter C    0.018206079 -0.024804113 0.9085016
#> 7 Underwriter D    0.028686606 -0.019243767 0.9009651
```
