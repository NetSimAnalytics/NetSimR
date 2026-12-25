# Rate reviews: on-level premiums, the indicated rate change and credibility

A rate review asks whether the current rates will pay for next year’s
claims. This vignette works through the loss ratio method with NetSimR:
the past premiums brought to today’s rates, the past losses brought to
next year’s cost, and the indicated change, with credibility for the
segments that have little data of their own.

``` r

library("NetSimR")
```

## Premiums at today’s rates

The premium a year earned was charged at the rates of its policies.
Rates rose 5% in July 2021, fell 2% in January 2023 and rose 8% in April
2024; with annual policies written evenly through the year, the premium
of each calendar year mixes the rates of two years of writing.
[`on_level_premium()`](https://netsimr.netsimanalytics.com/reference/on_level_premium.md)
works out each year’s average rate level, the parallelogram method, and
the factor that brings its premium to today’s rates:

``` r

changes <- data.frame(date = as.Date(c("2021-07-01", "2023-01-01", "2024-04-01")),
                      change = c(0.05, -0.02, 0.08))
onl <- on_level_premium(premium = c(9.2e6, 9.8e6, 10.4e6, 11.1e6), years = 2021:2024, changes)
onl
```

    ##   year  premium average_level on_level_factor on_level_premium
    ## 1 2021  9200000      1.006353        1.104304         10159598
    ## 2 2022  9800000      1.043852        1.064633         10433407
    ## 3 2023 10400000      1.039500        1.069091         11118545
    ## 4 2024 11100000      1.052237        1.056150         11723265

## The indicated rate change

The ultimate losses of each year, from a reserving method such as the
chain ladder, are trended at 4% a year to the claims of the policies the
new rates will price: rates taking effect in January 2026 for a year, on
annual policies, whose average claim date is the start of 2027. The
experience loss ratio is compared with the permissible loss ratio, which
leaves 27% of the premium for expenses and 5% for profit:

``` r

rate <- indicated_rate_change(losses = c(6.3e6, 6.6e6, 7.4e6, 7.6e6), premium = onl$on_level_premium,
                              years = 2021:2024, trend = 0.04, effective = as.Date("2026-01-01"),
                              expense_ratio = 0.27, profit = 0.05)
rate$by_year
```

    ##   year  losses trend_factor trended_losses  premium loss_ratio
    ## 1 2021 6300000     1.240747        7816708 10159598  0.7693915
    ## 2 2022 6600000     1.193026        7873974 10433407  0.7546886
    ## 3 2023 7400000     1.147141        8488841 11118545  0.7634849
    ## 4 2024 7600000     1.103020        8382951 11723265  0.7150697

``` r

c(experience = rate$experience_loss_ratio, permissible = rate$permissible_loss_ratio,
  indicated_change = rate$indicated_change)
```

    ##       experience      permissible indicated_change 
    ##        0.7496860        0.6800000        0.1024795

A small portfolio’s experience is not fully credible: with `credibility`
below 1, its loss ratio is blended with a complement, such as the loss
ratio the current rates assume
([`credibility_weight()`](https://netsimr.netsimanalytics.com/reference/credibility_weight.md)
gives the limited fluctuation credibility of a number of claims).

## Credibility between segments

Schemes, fleets or regions each have their own experience, more or less
of it. Buhlmann-Straub credibility gives each one’s estimate as its own
mean shrunk towards the collective, the more so the less premium it has
and the less the segments differ:

``` r

set.seed(1)
schemes <- data.frame(scheme = rep(c("A", "B", "C", "D", "E"), each = 4),
                      premium = round(runif(20, 1e5, 1.5e6)))
true <- c(A = 0.55, B = 0.62, C = 0.66, D = 0.75, E = 0.60)[schemes$scheme]
schemes$loss_ratio <- rgamma(20, shape = schemes$premium / 1e4, rate = schemes$premium / 1e4 / true)
bs <- buhlmann_straub(schemes$loss_ratio, schemes$premium, schemes$scheme)
bs$by_group
```

    ##   group  weight periods      mean credibility  estimate
    ## 1     A 3366171       4 0.5544676   0.8470481 0.5661548
    ## 2     B 4187763       4 0.6253037   0.8732521 0.6260103
    ## 3     C 1902804       4 0.6620445   0.7578974 0.6544991
    ## 4     D 3674134       4 0.7512478   0.8580485 0.7341612
    ## 5     E 4413807       4 0.5656745   0.8789576 0.5735670

The scheme with the least premium gets the least credibility, so its
estimate closes the largest share of its gap to the collective loss
ratio of 63.1%: 24%, one minus its credibility. How far each estimate
moves also depends on how far its own mean is from the collective. The
results match those of the actuar package’s
[`cm()`](https://rdrr.io/r/grDevices/cm.html).

## From a model to a tariff

Where the policies are rated by a generalised linear model, the tariff
charged is seldom the model as fitted.
[`refine_relativities()`](https://netsimr.netsimanalytics.com/reference/refine_relativities.md)
smooths, limits or sets the relativities of chosen rating factors, and
fits the rest of the model again around them, so that the total of the
predictions stays that of the claims:

``` r

frequency <- glm(claim_count ~ offset(log(exposure)) + splines::ns(age, 5) + region + vehicle,
                 family = poisson(), data = motor_policies)
tariff <- refine_relativities(frequency, motor_policies, list(
  age = list(max = 1.8, reason = "No more than 80% above the base"),
  region = list(set = c(East = 0.9), reason = "Agreed with underwriting")
))
tariff$base_rate
```

    ##    fitted    tariff 
    ## 0.1446885 0.1408295

``` r

c(claims = sum(motor_policies$claim_count), predicted = sum(predict(tariff, motor_policies)))
```

    ##    claims predicted 
    ##      1008      1008

[`rate_impact()`](https://netsimr.netsimanalytics.com/reference/rate_impact.md)
shows what new premiums do to each policy, with their effect by segment.
NetGLM
([`run_shiny_glm_fitting_tool()`](https://netsimr.netsimanalytics.com/reference/run_shiny_glm_fitting_tool.md))
does both on its Rates and Rate impact tabs.

## The rate change achieved

After the renewals, the question is what the new rates did. The premium
of a renewed policy also moves with its exposure, limit and deductible,
so
[`rate_change()`](https://netsimr.netsimanalytics.com/reference/rate_change.md)
takes those out: what is left is the risk-adjusted rate change. A change
of cover is valued by class, here with the Swiss Re Y3 exposure curve
for property, 20% more for each doubling of the limit for liability, and
a LogNormal claim size for cyber:

``` r

book <- rate_change(renewal_book, by = "class",
                    terms = list(Property = list(curve = "Y3"), Liability = list(doubling = 0.2),
                                 Cyber = list(severity = "LogNormal", severity_params = c(11, 2))))
book
```

    ## Rate monitoring: 489 renewed, 63 new, 48 lapsed
    ## 
    ## Expiring premium  39,934,580
    ## Exposure           1,318,374
    ## Limit                306,437
    ## Deductible          -252,679
    ## Other terms          -22,450
    ## Rate                -247,661
    ## Renewing premium  41,036,600
    ## 
    ## Premium change:            2.8%
    ## Risk-adjusted rate change: -0.6%
    ## Retention (of premium):    88.9%
    ## Price adequacy:            91.9% (71.8% of the premium is below technical)

``` r

book$by[, c("level", "premium_change", "rate_change", "adequacy")]
```

    ##       level premium_change rate_change  adequacy
    ## 1     Cyber   -0.028192002 -0.08778317 0.8481317
    ## 2 Liability    0.077704470  0.05478495 0.9605908
    ## 3  Property    0.007375184 -0.01756872 0.9201529

The premium of the renewals changed by 2.8%, but their rate by -0.6%:
the risks grew faster than the premium. The price adequacy is the
premium over the technical premium, for renewals and new business.

When the share signed or the length of the policy changes at renewal,
give both as columns (`expiring_share` and `renewing_share`,
`expiring_term` and `renewing_term`), and the rate change takes them out
too. A `currency` column with `exchange_rates` brings every policy to
one currency at the same rate, so a move of the currency isn’t taken for
one of the rates.
[`rate_index()`](https://netsimr.netsimanalytics.com/reference/rate_index.md)
chains the changes of several years into an index, here with the plan’s
and one that allows for claims rising by 4% a year:

``` r

index <- rate_index(plan_history, trend = 0.04)
index[index$class == "Total", ]
```

    ##    class year  rate_change    index plan_index real_index
    ## 28 Total 2017 -0.027127898 100.0000   100.0000  100.00000
    ## 29 Total 2018  0.004053709 100.4054   101.5328   96.54363
    ## 30 Total 2019  0.036465327 104.0667   105.0765   96.21550
    ## 31 Total 2020  0.086475862 113.0659   113.0077  100.51521
    ## 32 Total 2021  0.115841268 126.1636   123.8351  107.84521
    ## 33 Total 2022  0.074191089 135.5239   133.7323  111.39074
    ## 34 Total 2023  0.047740983 141.9939   141.1288  112.21985
    ## 35 Total 2024  0.004762195 142.6701   144.2341  108.41756
    ## 36 Total 2025 -0.011304762 141.0573   145.1516  103.06916

[`plan_against_actual()`](https://netsimr.netsimanalytics.com/reference/plan_against_actual.md)
sets the loss ratios planned for each underwriting year against the
current ones, and brings the actual ones to the latest rates, the
starting point of the next plan:

``` r

plan_against_actual(plan_history, trend = 0.04, next_rate_change = 0.03)
```

    ## Plan against actual, 2017 to 2025
    ## 
    ##      class  plan actual difference years over on level next year
    ##   Property 54.0%  56.8%       2.8%     7 of 9    58.4%     59.0%
    ##  Liability 61.4%  64.5%       3.1%     8 of 9    64.2%     64.8%
    ##      Cyber 48.8%  50.8%       2.0%     4 of 9    52.8%     53.3%
    ##      Total 55.6%  58.4%       2.8%     7 of 9    59.5%     60.1%
    ## 
    ## Next year: 2026, with a claims trend of 4.0% and a rate change of 3.0%

The tool NetRateChange
([`run_shiny_rate_change_tool()`](https://netsimr.netsimanalytics.com/reference/run_shiny_rate_change_tool.md))
does the same without code.
