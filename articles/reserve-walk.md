# What changed in the reserves since last year? In 20 lines of R

**The ask.** [Article 83 of the Solvency II
Directive](https://eur-lex.europa.eu/legal-content/EN/TXT/?uri=CELEX:02009L0138-20240109)
requires insurers to compare their best estimates, and the assumptions
behind them, regularly with experience. Where experience deviates
systematically, the methods or the assumptions have to change. A
reserving committee asks the same thing in fewer words: what moved, and
was it the claims or us?

## The code

The example is a simulated motor portfolio, `simulated_motor_claims`.
Last year’s valuation is rebuilt by taking the latest calendar year off
the triangle. This year the actuary also moves from the average of all
years to that of the latest five.

``` r

library(NetSimR)
paid <- as_triangle(simulated_motor_claims, "accident_year", "development_year", "paid",
                    cumulative = FALSE)
before <- paid[-12, -12]
before[row(before) + col(before) > 12] <- NA

last_year <- reserving_valuation(before)
this_year <- reserving_valuation(paid, periods = 5)
walk <- roll_forward(this_year, last_year)
walk
```

    ## Roll-forward from the previous valuation
    ## 
    ##                                          Claims       IBNR   Ultimate
    ##  Previous valuation                  61,194,906 14,711,398 75,906,304
    ##  Expected development                 5,592,464 -5,592,464          0
    ##  Actual less expected development        86,374    137,653    224,027
    ##  Factors updated with the new claims          0    103,868    103,868
    ##  Changed factors and tail                     0    213,135    213,135
    ##  Changed premiums and loss ratios             0          0          0
    ##  Changed methods                              0          0          0
    ##  New origins                          2,420,850  6,046,158  8,467,008
    ##  This valuation                      69,294,594 15,619,748 84,914,342
    ## 
    ## Actual to expected development: 101.5%, 0.19 standard errors from the expected

``` r

shown <- walk$by_origin[2:11, c("origin", "expected", "actual", "difference", "z")]
shown[2:4] <- round(shown[2:4])
shown$z <- round(shown$z, 1)
shown
```

    ##    origin expected  actual difference    z
    ## 2    2015    10552    2292      -8260 -0.3
    ## 3    2016    73861   70738      -3123  0.0
    ## 4    2017    70494   90235      19741  0.6
    ## 5    2018    97916   98054        138  0.0
    ## 6    2019   153218  285080     131862  3.9
    ## 7    2020   290745  264490     -26255 -0.4
    ## 8    2021   561657  445225    -116432 -1.1
    ## 9    2022   693113  699512       6399  0.1
    ## 10   2023  1226081 1001064    -225017 -1.0
    ## 11   2024  2414826 2714510     299684  1.0

## How to read it

- **The claims were close to expected overall**: 5,679 thousand against
  5,592 thousand. That moved the ultimates of the old years by 224
  thousand.
- **The choice of five years moved them almost as much**: 213 thousand.
  This is the line to explain to a committee, because it is a decision
  and not experience.
- **A good total can hide an odd year.** 2019 paid 285 thousand against
  153 thousand expected, 3.9 standard errors away. Anything beyond about
  2 deserves a look at the claims themselves. The first question would
  be whether one large payment explains it.
- **The new accident year has a line of its own**, so it doesn’t blur
  the comparison.

The lines add up exactly, but the split depends on their order: the
claims come first, then the choices.

## What it doesn’t settle

One year’s difference is not a *systematic* deviation. Keep each year’s
result, by class, and look for the same sign several years running. The
standard errors are Mack’s, for the chain ladder.

If you kept last year’s own selections, give those to
[`reserving_valuation()`](https://netsimr.netsimanalytics.com/reference/reserving_valuation.md)
rather than rebuilding them: what matters is what was expected at the
time.

## Without code

[NetReserve](https://netsimr.netsimanalytics.com/apps/reserving/) does
this in the browser on its **Roll-forward** tab. Save the settings file
at one valuation and load it at the next: it holds the factors and
ultimates to compare with. The walk also goes into the report and the
Excel workbook.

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
