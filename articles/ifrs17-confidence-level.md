# Which confidence level is your risk adjustment? In 20 lines of R

**The ask.** [IFRS
17](https://www.ifrs.org/issued-standards/list-of-standards/ifrs-17-insurance-contracts/),
paragraph 119, requires insurers to disclose the confidence level of
their risk adjustment. Those who use another technique, such as the cost
of capital, have to name it and still disclose the confidence level its
result corresponds to. So a cost of capital calculation is not the end
of the work: it has to be placed on a distribution of the reserves.

## The code

``` r

library(NetSimR)
paid <- as_triangle(simulated_motor_claims, "accident_year", "development_year", "paid",
                    cumulative = FALSE)
boot <- bootstrap_chain_ladder(paid, n = 10000, seed = 1)
best_estimate <- discount_reserves(paid, yield_curve = 0.03)
capital <- boot$total[["p99.5"]] - boot$total[["ibnr"]]

rates <- c(0.04, 0.06, 0.08)
result <- lapply(rates, function(rate)
  risk_adjustment("cost of capital", boot = boot, discounted = best_estimate,
                  capital = capital, coc_rate = rate))
data.frame(cost_of_capital = rates,
           risk_adjustment = round(sapply(result, `[[`, "risk_adjustment")),
           confidence_level = round(sapply(result, `[[`, "confidence_level"), 3))
```

    ##   cost_of_capital risk_adjustment confidence_level
    ## 1            0.04          241547            0.607
    ## 2            0.06          362320            0.659
    ## 3            0.08          483094            0.707

![The simulated reserves as a histogram, with the mean and the mean plus
the risk adjustment at 6%
marked](ifrs17-confidence-level_files/figure-html/chart-1.png)

## How to read it

- **At 6% the risk adjustment corresponds to a confidence level of
  65.9%**: that share of the simulated reserves, discounted, is at or
  below their mean plus the risk adjustment.
- **Doubling the rate from 4% to 8% only moves the level from 60.7% to
  70.7%.** For a short-tailed class the capital is held for a short
  time, so its cost is small beside the uncertainty of the reserves. A
  level that looks low is not necessarily a mistake.
- **Simulation error is about 0.5 points** with 10,000 simulations, so
  quote the level to the nearest point.

## What it doesn’t settle

- **Over which horizon?** The bootstrap covers the reserves until they
  are all paid. A capital figure over one year gives another level for
  the same amount:
  [`risk_adjustment_horizons()`](https://netsimr.netsimanalytics.com/reference/risk_adjustment_horizons.md)
  shows both. Say which one the disclosure uses.
- **One class is not the company.** The disclosure is for the entity,
  after the diversification between its classes, which lowers the
  uncertainty of the total. The levels of the classes can’t be averaged
  to find it.
- **The capital is an assumption here**: the 99.5% quantile of the
  reserves less their mean. Use your own.

## Without code

[NetReserve](https://netsimr.netsimanalytics.com/apps/reserving/) shows
the confidence level under **IFRS 17 & SII**, once the bootstrap has
run, for the percentile and the cost of capital methods.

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
