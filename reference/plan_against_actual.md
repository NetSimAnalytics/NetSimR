# Planned loss ratios and rate changes against what happened

Compares the loss ratio planned for each underwriting year with the
current view of it: the difference, how much of it comes from a rate
change other than the one planned, the years over plan, and each year's
loss ratio brought to the latest year's rates, the basis for the next
plan.

## Usage

``` r
plan_against_actual(results, trend = 0, next_rate_change = 0)

# S3 method for class 'netsimr_plan_actual'
print(x, ...)
```

## Arguments

- results:

  A data frame with a row per underwriting year (and class) and the
  columns `year`, `premium`, `plan_loss_ratio` and `actual_loss_ratio`
  (the current ultimate loss ratio, 0.65 for 65%); optionally
  `plan_rate_change` and `actual_rate_change` (against the year before,
  0.05 for 5%) and `class`.

- trend:

  The claims trend a year, over the growth of the exposure: 0.04 for 4%.

- next_rate_change:

  The rate change planned for the year after the latest.

- x:

  The result of `plan_against_actual()`.

- ...:

  Not used.

## Value

An object of class `netsimr_plan_actual`, a list with

- by_year:

  the results with the `difference` of the loss ratios (actual less
  plan), its `rate_effect` and the rest (`claims_effect`), and
  `on_level_loss_ratio`, the actual one at the latest year's rates and
  claims level.

- all_years:

  the same for each year, all classes together.

- by_class:

  for each class, and for the total: the premium, the plan and the
  actual loss ratio, their difference, the number of `years`, those
  `over` plan, and `chance`, the probability of at least as many years
  over plan if each were as likely to be over as under; the mean
  `on_level_loss_ratio` and the `next_loss_ratio`, for the year after
  the latest (`next_year`).

## Details

With the planned rate change \\p\\ and the achieved one \\r\\, the loss
ratio planned would have been \\plan (1 + p) / (1 + r)\\: the rate
effect is that less the plan, the claims effect the rest. The on-level
loss ratio of year \\y\\ is the actual one times \\(1 + trend) / (1 +
r)\\ of each later year. Loss ratios of several years or classes are
weighted by premium, those on level by on-level premium.

Rate changes compare each year with the one before, so the years of a
class must follow each other; without them for every year after the
first, the class has no on-level loss ratio. The chance takes the years
as independent, which a market cycle makes them not: with few years it
is an indication.

## See also

[`rate_change`](https://netsimr.netsimanalytics.com/reference/rate_change.md)
for the rate change achieved,
[`rate_index`](https://netsimr.netsimanalytics.com/reference/rate_index.md)
for the changes of several years together,
[`on_level_premium`](https://netsimr.netsimanalytics.com/reference/on_level_premium.md)
and
[`indicated_rate_change`](https://netsimr.netsimanalytics.com/reference/indicated_rate_change.md).

## Examples

``` r
plan <- plan_against_actual(plan_history, trend = 0.04, next_rate_change = 0.03)
plan
#> Plan against actual, 2017 to 2025
#> 
#>      class  plan actual difference years over on level next year
#>   Property 54.0%  56.8%       2.8%     7 of 9    58.4%     59.0%
#>  Liability 61.4%  64.5%       3.1%     8 of 9    64.2%     64.8%
#>      Cyber 48.8%  50.8%       2.0%     4 of 9    52.8%     53.3%
#>      Total 55.6%  58.4%       2.8%     7 of 9    59.5%     60.1%
#> 
#> Next year: 2026, with a claims trend of 4.0% and a rate change of 3.0%
plan$all_years[, c("year", "plan_loss_ratio", "actual_loss_ratio", "rate_effect", "claims_effect")]
#>   year plan_loss_ratio actual_loss_ratio   rate_effect claims_effect
#> 1 2017       0.5750000         0.6872581  0.0158082035   0.096449861
#> 2 2018       0.5735385         0.6333846  0.0062816573   0.053564497
#> 3 2019       0.5802857         0.6142857 -0.0007597982   0.034759798
#> 4 2020       0.5742308         0.6356410 -0.0057302609   0.067140517
#> 5 2021       0.5615730         0.5800000 -0.0097182994   0.028145266
#> 6 2022       0.5485859         0.5714141  0.0031303038   0.019697979
#> 7 2023       0.5393458         0.5245794  0.0039952666  -0.018761622
#> 8 2024       0.5362162         0.5335135  0.0087866546  -0.011489357
#> 9 2025       0.5462832         0.5648673  0.0092645371   0.009319534
```
