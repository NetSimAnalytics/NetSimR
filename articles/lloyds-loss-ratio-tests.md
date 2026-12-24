# Lloyd's six loss ratio tests, and the ones 20 lines of R can do

**The ask.** Lloyd’s [Internal Model Validation
Guidance](https://assets.lloyds.com/media-651c0e64-c1d0-4f97-90f7-883c69fe2ef2/81508fa3-aede-4faa-b696-c4af20d6e9ea/Internal%20Model%20Validation%20Guidance%20-%20April%202026%20FINAL.pdf)
(April 2026, section 4.10) sets a minimum of six tests of the loss
ratios in a syndicate’s capital model. The [pack for the 2027
process](https://assets.lloyds.com/media-651c0e64-c1d0-4f97-90f7-883c69fe2ef2/8b0fbf54-1e9a-4f0f-8cea-def9955cdf03/Reserving%20Tests%20of%20Uncertainty%20-%202027%20Process.pdf)
(June 2026) puts more weight on planned against achieved rate changes,
and singles out cyber, energy, property D&F and property treaty, where
rates are weakening.

| Test | In the code below? |
|:---|:---|
| 1\. Back-testing of plan or modelled loss ratios by year of account | Yes |
| 2\. Whether the uplift of the model over the plan is appropriate | The history to compare it with |
| 3\. The average on-level historical loss ratio against the prospective one | Yes |
| 4\. Analysis of change of the modelled loss ratio since last year | No: it needs your own model’s steps |
| 5\. Sensitivity of the underwriting profit | The rate change only |
| 6\. Planned against actual risk-adjusted rate change | Yes |

## The code

The data is a row per class and year, with the premium, the plan and
actual loss ratios, and the plan and actual rate changes. `plan_history`
is a made-up example of three classes. The claims trend of 4% a year and
the planned rate change of −3% are assumptions.

``` r

library(NetSimR)
result <- plan_against_actual(plan_history, trend = 0.04, next_rate_change = -0.03)
result
```

    ## Plan against actual, 2017 to 2025
    ## 
    ##      class  plan actual difference years over on level next year
    ##   Property 54.0%  56.8%       2.8%     7 of 9    58.4%     62.6%
    ##  Liability 61.4%  64.5%       3.1%     8 of 9    64.2%     68.8%
    ##      Cyber 48.8%  50.8%       2.0%     4 of 9    52.8%     56.6%
    ##      Total 55.6%  58.4%       2.8%     7 of 9    59.5%     63.8%
    ## 
    ## Next year: 2026, with a claims trend of 4.0% and a rate change of -3.0%

Tests 1, 3 and 6 by year, all classes together, in percent:

``` r

rates <- sapply(split(plan_history, plan_history$year), function(year)
  sapply(year[c("plan_rate_change", "actual_rate_change")], weighted.mean, year$premium))
years <- result$all_years
round(100 * data.frame(plan = years$plan_loss_ratio, actual = years$actual_loss_ratio,
                       on_level = years$on_level_loss_ratio, t(rates), row.names = years$year), 1)
```

    ##      plan actual on_level plan_rate_change actual_rate_change
    ## 2017 57.5   68.7     67.2              0.0               -2.7
    ## 2018 57.4   63.3     59.7              1.5                0.4
    ## 2019 58.0   61.4     57.4              3.5                3.7
    ## 2020 57.4   63.6     61.8              7.6                8.7
    ## 2021 56.2   58.0     60.4             10.0               12.2
    ## 2022 54.9   57.1     61.5              8.3                7.7
    ## 2023 53.9   52.5     57.0              5.5                4.8
    ## 2024 53.6   53.4     56.1              2.2                0.5
    ## 2025 54.6   56.5     56.5              0.7               -1.0

Test 5, for the rate change: the loss ratio indicated for next year if
rates fall further than planned.

``` r

change <- c(0, -0.03, -0.06, -0.10)
indicated <- sapply(change, function(rate)
  plan_against_actual(plan_history, trend = 0.04,
                      next_rate_change = rate)$by_class$next_loss_ratio)
dimnames(indicated) <- list(result$by_class$class, paste0(100 * change, "%"))
round(100 * indicated, 1)
```

    ##             0%  -3%  -6% -10%
    ## Property  60.7 62.6 64.6 67.5
    ## Liability 66.8 68.8 71.0 74.2
    ## Cyber     54.9 56.6 58.4 61.0
    ## Total     61.9 63.8 65.9 68.8

![The planned and the actual rate change of each year: the actual was
above the plan in the hard market and below it before and
after](lloyds-loss-ratio-tests_files/figure-html/chart-1.png)

## How to read it

- **Test 1: the plans were too low.** The actual loss ratio was above
  plan in 7 of 9 years, by 2.8 points on average. Liability was over in
  8 of 9, which would happen by chance about 2.0% of the time if each
  year were a fair toss.
- **Test 2: that average is the yardstick for the uplift.** Lloyd’s
  expects the uplift of the model over the plan to be consistent with
  this history, or an explanation of why not.
- **Test 3: at today’s rates and claims level the history averages
  59.5%**, and 63.8% for next year with the trend and the planned rate
  change. A plan well below that needs its reasons written down.
- **Test 6: rate changes beat the plan in the hard market, and have
  missed it since 2022.** It is the pattern the 2027 pack asks
  validators to look for: a history with only hard years would have
  shown the opposite.
- **Test 5: another 3 points off the rates costs about 2.0 points of
  loss ratio.**

## What it doesn’t settle

- **Nine years is short.** Lloyd’s asks for years that span the whole
  underwriting cycle.
- **Weighting by premium hides the mix.** If the classes’ shares have
  changed, compare at class level too.
- **Test 4 and the rest of test 5** need your capital model: the walk
  from last year’s modelled loss ratio, and the profit at the 1 in 200.
- **The write-up is the point.** The guidance asks validators why they
  are comfortable, not only for the figures.

## Without code

[NetRateChange](https://netsimr.netsimanalytics.com/apps/rate-change/)
does this on its **Plan against actual** tab: paste the years from
Excel, and the table, charts and report come out by class. Its other
tabs work out the achieved rate change from a list of renewals.

NetSimR and this article have no connection with Lloyd’s, which has not
reviewed them.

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
