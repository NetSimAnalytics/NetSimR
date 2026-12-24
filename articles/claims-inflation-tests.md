# Three tests for claims inflation in your reserves, in 20 lines of R

**The ask.** In [October
2022](https://www.bankofengland.co.uk/prudential-regulation/letter/2022/october/insights-from-thematic-review)
the UK’s Prudential Regulation Authority wrote to the chief actuaries of
general insurers about claims inflation. It noted that reserving
techniques that adjust for inflation were no longer widely used, and
suggested that firms consider bringing them back. In its [June 2023
follow-up](https://www.bankofengland.co.uk/-/media/boe/files/prudential-regulation/letter/2023/june/insights-from-thematic-review.pdf)
it reported that the firms it reviewed could not yet compare actual with
expected claims inflation explicitly.

Three questions follow: is it in the data, how clearly does it show, and
what is it worth?

## A triangle with a known answer

To see whether the tests work, we put the inflation in ourselves.
Payments of the simulated motor portfolio are raised by 8% in 2022, a
further 10% in 2023 and a further 6% in 2024. Every test is run before
and after.

``` r

library(NetSimR)
claims <- simulated_motor_claims
year <- claims$accident_year + claims$development_year - 1
extra <- c(rep(0, 7), 0.08, 0.10, 0.06, 0)           # 2015 to 2025
inflated <- transform(claims, paid = paid * cumprod(1 + c(0, extra))[year - 2013])
triangles <- lapply(list(before = claims, after = inflated), as_triangle,
                    "accident_year", "development_year", "paid", cumulative = FALSE)
```

## Test 1: is there a calendar year effect?

Inflation hits all accident years in the same calendar year, along a
diagonal of the triangle. Mack’s test counts how often a diagonal has
mostly high or mostly low link ratios. `z` below the range means that it
does:

``` r

sapply(triangles, function(paid)
  round(unlist(mack_tests(paid)$calendar[c("z", "range", "passed")]), 1))
```

    ##        before after
    ## z        16.0  15.0
    ## range1   15.6  15.6
    ## range2   24.6  24.6
    ## passed    1.0   0.0

## Test 2: what does the business pay, for its size?

Link ratios compare payments with earlier payments, which hides part of
the inflation. Payments against premium don’t. For each calendar year,
this is how far the payments per unit of premium are from the average of
the same development years, in percent:

``` r

per_premium <- function(data) {
  share <- data$paid / data$earned_premium
  usual <- ave(share, data$development_year)
  100 * (tapply(share, year, sum) / tapply(usual, year, sum) - 1)
}
(by_year <- round(rbind(before = per_premium(claims), after = per_premium(inflated))))
```

    ##        2014 2015 2016 2017 2018 2019 2020 2021 2022 2023 2024 2025
    ## before   -4    4   -2    2   -2    5   -8   -9    6   -1    5    3
    ## after   -10   -3   -8   -5   -9   -3  -15  -16    6    8   22   20

![Payments per unit of premium by calendar year, before and after the
inflation is added: after, they step up in 2022 and stay
up](claims-inflation-tests_files/figure-html/chart-1.png)

## Test 3: what is it worth?

The payments are restated in today’s money, developed, and inflated
again at the extra rate you expect from now on:

``` r

future <- c("0%" = 0, "3%" = 0.03, "6%" = 0.06)
adjusted <- sapply(future, function(rate)
  inflation_adjusted_chain_ladder(triangles$after, past = extra, future = rate)$total[["ibnr"]])
plain <- chain_ladder(triangles$after)$total[["ibnr"]]
round(c(chain_ladder = plain, adjusted))
```

    ## chain_ladder           0%           3%           6% 
    ##     20281285     18912552     20429109     22084591

## How to read it

- **Test 1 hardly notices.** The added inflation, 26% over three years,
  moves Z from 16 to 15. That happens to cross the line here, and on
  another triangle it might not. Passing this test is no evidence that
  inflation is absent.
- **Test 2 shows it, and when it began.** With the inflation, every year
  from 2022 is above every year before it. But a single year proves
  little: even before we added any, payments per premium moved by up to
  15 points from one year to the next.
- **Test 3 is the one to discuss.** The plain chain ladder holds 20.3
  million. If the extra inflation has stopped, 18.9 million is enough.
  If payments go on rising by an extra 6% a year, it takes 22.1 million.
  The chain ladder has quietly assumed something in between.

This may be why several firms told the PRA in 2022 that their reserving
figures showed no effect yet, while their claims teams were seeing it in
settlements.

## What it doesn’t settle

- **The past rates were known here.** In practice they come from the
  claims team, an index, or the average cost per claim.
- **Premium moves for its own reasons.** After a rate increase, payments
  per premium fall. Use premium at current rates
  ([`on_level_premium()`](https://netsimr.netsimanalytics.com/reference/on_level_premium.md)),
  or a count of policies.
- **A calendar effect isn’t always inflation.** Faster settlement or a
  cleared backlog leaves the same mark.
  [`berquist_sherman()`](https://netsimr.netsimanalytics.com/reference/berquist_sherman.md)
  allows for changes in settlement speed and in case reserves, given
  claim counts.
- **Excess layers gain more than the index**, so they need their own
  calculation.

## Without code

[NetReserve](https://netsimr.netsimanalytics.com/apps/reserving/) runs
the first test on the **Tests** tab of its Development page, plots the
residuals by calendar period under **Uncertainty**, and has the
inflation-adjusted chain ladder under **More methods**, with one past
and one future rate.

## The series

Each article answers one question that a regulator or a standard asks,
in at most 20 lines of R:

- [What changed in the reserves since last
  year?](https://netsimr.netsimanalytics.com/articles/reserve-walk.md)
- [The IFRS 17 claims development
  table](https://netsimr.netsimanalytics.com/articles/ifrs17-claims-development.md)
- [Which confidence level is your risk
  adjustment?](https://netsimr.netsimanalytics.com/articles/ifrs17-confidence-level.md)
- [What the 2027 Solvency II rules do to the risk
  margin](https://netsimr.netsimanalytics.com/articles/solvency2-risk-margin-2027.md)
- [Three tests for claims inflation in your
  reserves](https://netsimr.netsimanalytics.com/articles/claims-inflation-tests.md)
- [Lloyd’s six loss ratio
  tests](https://netsimr.netsimanalytics.com/articles/lloyds-loss-ratio-tests.md)

The code needs NetSimR 0.4.1 or later: until that is on CRAN, install
the [version on
GitHub](https://github.com/NetSimAnalytics/NetSimR#installation). The
[validation
article](https://netsimr.netsimanalytics.com/articles/validation.md)
compares the methods with other packages. If your team needs this on its
own data every quarter, see [custom
tools](https://netsimr.netsimanalytics.com/articles/custom-tools.md).

*General information from the texts linked above, as they stood in
December 2026. It is not regulatory or actuarial advice: check the
current text, and what your own regulator and auditor ask for.*
