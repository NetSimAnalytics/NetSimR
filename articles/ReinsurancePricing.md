# Pricing an excess of loss layer

## 1. Introduction

This vignette prices a layer of an excess of loss treaty: 4 million
excess of 1 million, each and every loss, with one reinstatement at
100%, for the year 2025. It rates the layer on its loss experience, with
the burning cost and a Pareto model of the large losses, then on its
exposure, with a risk profile and an exposure curve, blends the two and
turns the expected loss into a premium.

Every step here also runs in the reinsurance pricing tool,
[`run_shiny_reinsurance_pricing_tool()`](https://netsimr.netsimanalytics.com/reference/run_shiny_reinsurance_pricing_tool.md),
which can be tried in the browser on the package’s website.

## 2. The experience

`xl_large_losses` holds the large losses of a simulated portfolio from
2015 to 2024, those of at least 500,000 in the money of their year, and
`xl_premium` the subject premium of each year, with a rate index that
brings it to the rates of 2025 and the development factor of its layer
losses:

``` r

library("NetSimR")
head(xl_large_losses)
```

    ##      claim year  amount
    ## 1 C2015-01 2015 5477300
    ## 2 C2015-02 2015  798900
    ## 3 C2015-03 2015  696600
    ## 4 C2015-04 2015  552700
    ## 5 C2015-05 2015  534100
    ## 6 C2016-01 2016  910700

``` r

xl_premium
```

    ##    year  premium rate_index development
    ## 1  2015 41200000       0.94        1.00
    ## 2  2016 42500000       0.96        1.00
    ## 3  2017 43100000       0.99        1.00
    ## 4  2018 44800000       1.02        1.01
    ## 5  2019 46000000       1.05        1.02
    ## 6  2020 47900000       1.06        1.04
    ## 7  2021 50600000       1.04        1.08
    ## 8  2022 53200000       1.03        1.15
    ## 9  2023 55800000       1.01        1.30
    ## 10 2024 58400000       1.00        1.65

## 3. The burning cost

[`burning_cost()`](https://netsimr.netsimanalytics.com/reference/burning_cost.md)
brings each loss to the money of 2025 with the claims inflation, takes
its part in the layer, develops each year’s layer losses to ultimate,
applies the annual aggregate limit (two limits, with one reinstatement)
and divides by the year’s on-level premium:

``` r

development <- setNames(xl_premium$development, xl_premium$year)
rate_index <- setNames(xl_premium$rate_index, xl_premium$year)
premium <- xl_premium[, c("year", "premium")]
bc <- burning_cost(xl_large_losses, premium, deductible = 1e6, limit = 4e6, aggregate_limit = 8e6,
                   inflation = 0.04, rating_year = 2025, development = development,
                   premium_index = rate_index, threshold = 5e5, rating_premium = 60e6)
bc
```

    ## Burning cost of 4,000,000 xs 1,000,000 for 2025
    ##   Years:              10 (2015 to 2024)
    ##   Losses in the layer: 25 
    ##   Burning cost:       4.972% of subject premium (premium weighted)
    ##   Expected layer loss: 2,983,162

``` r

bc$by_year[, c("year", "layer_count", "aggregate_losses", "onlevel_premium", "burning_cost")]
```

    ##    year layer_count aggregate_losses onlevel_premium burning_cost
    ## 1  2015           3        4213705.3        38728000  0.108802554
    ## 2  2016           2         550147.8        40800000  0.013484014
    ## 3  2017           0              0.0        42669000  0.000000000
    ## 4  2018           2         445862.7        45696000  0.009757150
    ## 5  2019           5        6403567.0        48300000  0.132579026
    ## 6  2020           1          46782.5        50774000  0.000921387
    ## 7  2021           4        4393616.6        52624000  0.083490738
    ## 8  2022           4        5627256.8        54796000  0.102694664
    ## 9  2023           3        2034220.0        56358000  0.036094610
    ## 10 2024           1         604824.0        58400000  0.010356575

The threshold of the data matters: a loss just below 500,000 in 2015 is
about 740,000 in the money of 2025. Had the deductible been below the
indexed threshold, losses missing from the data could have reached the
layer, and
[`burning_cost()`](https://netsimr.netsimanalytics.com/reference/burning_cost.md)
would have warned.

## 4. The Pareto model

The burning cost rests on the few losses that reached the layer, and it
cannot price a layer above the largest loss seen.
[`pareto_rating()`](https://netsimr.netsimanalytics.com/reference/pareto_rating.md)
fits a Pareto distribution to the indexed losses above a threshold and
prices the layer from the frequency of large losses and their expected
part in the layer. The threshold must be at least the reporting
threshold indexed from the oldest year, here about 740,000: below it,
the oldest years lack the losses that were under 500,000 in their own
money, and the fitted alpha comes out too low. So the threshold is
750,000:

``` r

pr <- pareto_rating(xl_large_losses, premium, threshold = 7.5e5, deductible = 1e6, limit = 4e6,
                    inflation = 0.04, rating_year = 2025, development = development,
                    premium_index = rate_index, rating_premium = 60e6)
pr
```

    ## Pareto rating of 4,000,000 xs 1,000,000 for 2025
    ##   Threshold:          750,000
    ##   Losses above it:    34
    ##   Alpha:              1.567 (90% interval 1.19 to 2.09)
    ##   Rate:               4.894% of subject premium (90% interval 2.902 to 8.168%)
    ##   Expected count:     4.56 losses above the threshold
    ##   Expected layer loss: 2,936,573

The alpha rests on a few dozen losses, so the result gives it with a 90%
interval, and the rate too. The price allows for this too: priced at the
estimated alpha as if it were known, a layer would be too expensive on
average, the more so with fewer losses. A market alpha can replace the
one estimated with `alpha =`, which is how a thin experience is often
priced; it is then taken as it is.

## 5. Exposure rating

Exposure rating needs no loss experience. `xl_property_profile` is the
risk profile of a property portfolio: bands of sum insured with their
premium. With an expected loss ratio of 55%, each band’s expected loss
is shared between the layer and the rest by an exposure curve, here
Swiss Re’s Y3 curve
([`mbbefd_curve()`](https://netsimr.netsimanalytics.com/reference/mbbefd_curve.md),
[`swiss_re_curve()`](https://netsimr.netsimanalytics.com/reference/mbbefd_curve.md)):

``` r

exposure <- property_exposure_rating(xl_property_profile, deductible = 1e6, limit = 4e6,
                                     curve = "Y3", loss_ratio = 0.55)
exposure
```

    ## Exposure rating (property) of 4,000,000 xs 1,000,000
    ##   Curve:              Swiss Re Y3 (c = 3)
    ##   Bands:              9
    ##   Subject premium:    57,227,000
    ##   Ground-up loss:     31,474,850
    ##   Expected layer loss: 3,705,907 
    ##   Rate:               6.476% of subject premium

``` r

exposure$bands[, c("band", "sum_insured", "deductible_share", "exhaustion_share", "layer_share", "layer_loss")]
```

    ##           band sum_insured deductible_share exhaustion_share layer_share
    ## 1    0 to 250k      138000       1.00000000       1.00000000   0.0000000
    ## 2 250k to 500k      382000       1.00000000       1.00000000   0.0000000
    ## 3   500k to 1m      750000       1.00000000       1.00000000   0.0000000
    ## 4   1m to 2.5m     1715000       0.58309038       1.00000000   0.1788200
    ## 5   2.5m to 5m     3638000       0.27487631       1.00000000   0.3774279
    ## 6    5m to 10m     7200000       0.13888889       0.69444444   0.4035249
    ## 7   10m to 25m    16450000       0.06079027       0.30395137   0.3317604
    ## 8   25m to 50m    34875000       0.02867384       0.14336918   0.2767503
    ## 9  50m to 100m    69000000       0.01449275       0.07246377   0.2221608
    ##   layer_loss
    ## 1       0.00
    ## 2       0.00
    ## 3       0.00
    ## 4  897354.50
    ## 5 1129056.65
    ## 6  805415.62
    ## 7  528245.44
    ## 8  254804.03
    ## 9   91030.37

The curves run from Y1, for personal lines, where a loss is often a
large part of a small sum insured (24% of the losses are total losses),
to Y4, for large industrial risks, whose losses are mostly small against
the sum insured (under 1% are total losses). The Lloyd’s curve (c = 5),
also for industrial risks, has the fewest total losses, 0.1%:

``` r

x <- seq(0, 1, by = 0.01)
plot(x, swiss_re_curve(x, "Y1"), type = "l", xlab = "Deductible as a share of the sum insured",
     ylab = "Share of the expected loss below it")
for (c in c("Y2", "Y3", "Y4", "Lloyds")) lines(x, swiss_re_curve(x, c))
```

![](ReinsurancePricing_files/figure-html/curves-1.png)

A portfolio with enough losses of its own can have its own curve.
`xl_property_losses` holds the losses of a property portfolio with the
sum insured, deductible and limit of each risk.
[`fit_mbbefd()`](https://netsimr.netsimanalytics.com/reference/fit_mbbefd.md)
fits an MBBEFD curve to the destruction rates, the losses as shares of
their sums insured, by maximum likelihood: a loss at the sum insured is
a total loss, the losses under a deductible that were never reported are
allowed for (truncation), and a loss paid at a limit below the sum
insured counts as at least that large (censoring). The bootstrap band
shows how far the curve is pinned down by the losses:

``` r

losses <- xl_property_losses
fit <- fit_mbbefd(losses$loss / losses$sum_insured,
                  truncation = losses$deductible / losses$sum_insured,
                  censored = losses$loss >= losses$limit & losses$limit < losses$sum_insured,
                  boot = 100, seed = 1)
fit
```

    ## MBBEFD exposure curve fitted to 568 losses (23 total, 2 censored, 568 truncated)
    ## 
    ## b = 3.498 (se 1.83)   g = 49.84 (se 11) 
    ## Probability of a total loss: 0.0201   log likelihood: 973.623   AIC: -1943.25 
    ## Best Swiss Re curve: c = 3.38 (b = 2.402, g = 55.21), AIC -1944.68
    ## 
    ## Exposure curve at 0.05, 0.1, 0.2, 0.5: 0.330, 0.451, 0.588, 0.798
    ## 90% bootstrap band: 0.304-0.365, 0.420-0.498, 0.554-0.641, 0.770-0.833

``` r

fitted <- property_exposure_rating(xl_property_profile, deductible = 1e6, limit = 4e6,
                                   curve = c(b = fit$b, g = fit$g), loss_ratio = 0.55)
c(Y3 = exposure$expected_loss, fitted = fitted$expected_loss)
```

    ##      Y3  fitted 
    ## 3705907 3438429

Without the deductibles, the small losses that were never reported would
make the curve look flatter than it is, and the layer’s share too large.
In the distribution fitting tool, the Exposure curve tab does the same
and saves the fitted curve as a settings file that NetTreaty loads. The
[validation
article](https://netsimr.netsimanalytics.com/articles/validation.html)
on the package’s website compares the curves and the fits with those of
the mbbefd package.

For casualty business,
[`casualty_exposure_rating()`](https://netsimr.netsimanalytics.com/reference/property_exposure_rating.md)
does the same with the policy limits of the profile and a claim size
distribution, such as one fitted with the distribution fitting tool:

``` r

casualty_exposure_rating(xl_casualty_profile, deductible = 1e6, limit = 4e6, severity = "LogNormal",
                         severity_params = c(meanlog = 10, sdlog = 2), loss_ratio = 0.65)
```

    ## Exposure rating (casualty) of 4,000,000 xs 1,000,000
    ##   Curve:              Log-Normal (meanlog = 10, sdlog = 2)
    ##   Bands:              6
    ##   Subject premium:    49,000,000
    ##   Ground-up loss:     31,850,000
    ##   Expected layer loss: 3,298,205 
    ##   Rate:               6.731% of subject premium

## 6. The annual terms

The burning cost applies an annual aggregate deductible and the limit of
the reinstatements to each past year. The Pareto and the exposure rates
are before them:
[`annual_layer_loss()`](https://netsimr.netsimanalytics.com/reference/annual_layer_loss.md)
works out the distribution of the layer’s losses in a year from either
rating, with the losses coming one by one at a constant rate, and the
rate after the terms. With one reinstatement the layer pays at most
twice its limit in a year:

``` r

annual <- annual_layer_loss(exposure, aggregate_limit = 2 * 4e6, rating_premium = 60e6)
annual
```

    ## Annual terms of 4,000,000 xs 1,000,000
    ##   Aggregate deductible: 0
    ##   Aggregate limit:      8,000,000
    ##   Losses to the layer:  3.19 a year
    ##   Expected layer loss:  3,667,013 (3,885,481 before the annual terms)
    ##   Rate:                 6.112% of subject premium

## 7. Blending and the premium

The experience and exposure rates are blended with a credibility weight.
Limited fluctuation credibility gives the experience the weight
$`\sqrt{n / n_{full}}`$ for $`n`$ losses in the layer; the standard of
1,082 losses for full credibility is a strict one for a layer, and a
lower one is often chosen:

``` r

z <- credibility_weight(bc$n_layer_losses, full = 100)
z
```

    ## [1] 0.5

``` r

rate <- z * bc$rate + (1 - z) * annual$rate
expected_loss <- rate * 60e6
expected_loss
```

    ## [1] 3325088

[`technical_premium()`](https://netsimr.netsimanalytics.com/reference/technical_premium.md)
loads the expected loss for expenses, brokerage and profit: the upfront
premium and the expected reinstatement premium together are the expected
loss over one minus the loading. The reinstatement premium depends on
how much of the reinstated cover is used each year. This is a working
layer, whose losses some years exceed the one reinstated limit, so the
expected loss over the limit would overstate it; the burning cost’s
years, at the rating year’s premium and scaled to the blended expected
loss, give a better estimate:

``` r

years <- bc$by_year$at_rating_premium * expected_loss / bc$expected_loss
used <- mean(pmin(years, 1 * 4e6)) / 4e6
used
```

    ## [1] 0.5180611

``` r

premium <- technical_premium(expected_loss, limit = 4e6, loading = 0.25, reinstatements = 1,
                             reinstatement_rate = 1, used = used)
premium
```

    ## $expected_loss
    ## [1] 3325088
    ## 
    ## $total_premium
    ## [1] 4433450
    ## 
    ## $upfront_premium
    ## [1] 2920469
    ## 
    ## $reinstatement_premium
    ## [1] 1512981
    ## 
    ## $rate_on_line
    ## [1] 0.7301172
    ## 
    ## $payback
    ## [1] 1.369643
    ## 
    ## $used
    ## [1] 0.5180611

The upfront premium is 73% of the limit, a rate on line typical of a
working layer, which pays back the limit in 1.4 years. For the
distribution of the layer’s annual losses and reinstatement premiums,
simulate the portfolio with
[`simulate_claims()`](https://netsimr.netsimanalytics.com/reference/simulate_claims.md),
using the Pareto fitted here for the large losses.

## 8. A catastrophe layer

For natural catastrophes the losses come from a catastrophe model, as a
table of events with their annual rates and losses, or of simulated
years with their events.
[`cat_loss_table()`](https://netsimr.netsimanalytics.com/reference/cat_loss_table.md)
reads either one, and simulates the years of a table of events.
[`cat_exceedance()`](https://netsimr.netsimanalytics.com/reference/cat_exceedance.md)
gives the loss of each return period, for the largest event of the year
(OEP) and for its total (AEP):

``` r

events <- data.frame(event = c("Windstorm A", "Windstorm B", "Flood", "Earthquake"),
                     rate = c(0.1, 0.04, 0.02, 0.004), mean_loss = c(2e6, 1e7, 3e7, 1.5e8),
                     sd = c(1e6, 6e6, 2e7, 8e7), exposure = c(5e7, 2e8, 5e8, 1e9))
losses <- cat_loss_table(events, "elt", loss = "mean_loss", rate = "rate", sd = "sd",
                         exposure = "exposure", years = 20000, seed = 1)
cat_exceedance(losses, return_periods = c(10, 50, 100, 200))
```

    ## Average annual loss 1,775,069 (standard deviation 11,951,011) over 20,000 years
    ## 
    ##  Return period        OEP        AEP    OEP TVaR    AEP TVaR
    ##             10  2,115,540  2,173,114  16,621,674  16,974,594
    ##             50 19,548,842 20,109,889  57,128,538  58,097,158
    ##            100 34,827,306 35,705,220  88,728,306  89,966,168
    ##            200 57,859,138 58,158,658 132,059,570 134,108,637

[`cat_layer()`](https://netsimr.netsimanalytics.com/reference/cat_layer.md)
prices a layer on each event, here 20 million excess of 5 million with
one reinstatement, and a load of 30% of the standard deviation:

``` r

cat_layer(losses, retention = 5e6, limit = 2e7, reinstatements = 1, sd_load = 0.3)
```

    ## Layer 20,000,000 xs 5,000,000, 1 reinstatement
    ## 
    ##  Measure                        Value    
    ##  Expected recovery              596,850  
    ##  Standard deviation             3,034,824
    ##  Upfront premium                1,464,058
    ##  Expected reinstatement premium 43,240   
    ##  Rate on line                   7.32%    
    ##  Loss on line                   2.98%    
    ##  Years the layer is reached     5.58%    
    ##  Years it is all used           0.01%

## 9. The quotes of a renewal

[`compare_quotes()`](https://netsimr.netsimanalytics.com/reference/compare_quotes.md)
sets the premiums quoted for each layer against the technical ones, and
against the expiring premiums:

``` r

quotes <- data.frame(layer = c("First", "Second"), deductible = c(1e6, 5e6), limit = c(4e6, 5e6),
                     reinstatements = 1, expected_loss = c(expected_loss, 3e5), used = c(used, 0.05),
                     quoted = c(2.6e6, 5.5e5), expiring = c(2.4e6, 5e5))
compare_quotes(quotes, loading = 0.25)
```

    ##   Layer    Quoted Technical Difference Rate on line Loss on line Margin Change
    ##   First 2,600,000 2,920,469     -11.0%        65.0%        83.1%  15.8%   8.3%
    ##  Second   550,000   380,952      44.4%        11.0%         6.0%  48.1%  10.0%
    ##             View
    ##  below technical
    ##  above technical

NetTreaty does both, on its Catastrophe and Renewal tabs.
