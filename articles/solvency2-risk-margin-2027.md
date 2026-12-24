# What the 2027 Solvency II rules do to the risk margin, in 20 lines of R

**The ask.** [Delegated Regulation (EU)
2026/269](https://eur-lex.europa.eu/eli/reg_del/2026/269/oj/eng) changes
the Solvency II risk margin from 30 January 2027. The cost of capital
rate in Article 39 falls from 6% to 4.75%. In the formula of Article 37,
the capital of each later year *t* is multiplied by max(0.96^(*t*),
50%). The United Kingdom has had its own rules since the end of 2023: a
rate of 4%, with a taper for long-term business only.

How much lower will *your* risk margin be? It depends on how long your
reserves take to run off.

## The code

First a class with a triangle, the simulated motor portfolio with a
capital of 2.4 million, under each set of rules. `solvency_uk` is the
UK’s rules for general business:

``` r

library(NetSimR)
paid <- as_triangle(simulated_motor_claims, "accident_year", "development_year", "paid",
                    cumulative = FALSE)
best_estimate <- discount_reserves(paid, yield_curve = 0.03)
regimes <- c("solvency_ii", "solvency_ii_2027", "solvency_uk")
margin <- sapply(regimes, function(regime)
  risk_adjustment("cost of capital", discounted = best_estimate, capital = 2.4e6,
                  regime = regime)$risk_adjustment)
round(rbind(margin, change = 100 * (margin / margin[1] - 1)), 1)
```

    ##        solvency_ii solvency_ii_2027 solvency_uk
    ## margin      343391         257830.6    228927.3
    ## change           0            -24.9       -33.3

Then any class, from the average time its reserves take to run off. Here
the capital falls by the same share each year, and the discount rate is
3%:

``` r

run_off <- c(1, 2, 5, 10, 15, 20)
margin_of <- function(years, rate, taper, floor, t = 0:300)
  sum(rate * pmax(taper^t, floor) * exp(-t / years) / 1.03^(t + 1))
change <- sapply(run_off, function(years)
  margin_of(years, 0.0475, 0.96, 0.5) / margin_of(years, 0.06, 1, 0) - 1)
round(setNames(100 * change, paste0(run_off, "y")), 1)
```

    ##    1y    2y    5y   10y   15y   20y 
    ## -22.6 -25.1 -31.4 -37.6 -41.1 -43.3

![The fall of the risk margin by the run-off of the reserves: the part
from the lower rate is the same for all, the part from the taper grows
with the
length](solvency2-risk-margin-2027_files/figure-html/chart-1.png)

## How to read it

- **The lower rate takes 21% off everyone’s risk margin.** That part is
  a simple ratio, 4.75 / 6.
- **The taper adds little to short-tailed business and a lot to
  long-tailed.** The motor portfolio’s margin falls by 25% in all. With
  an average run-off of 10 years the fall is 38%, and with 20 years 43%.
- **For general business the UK’s 4% gives a lower margin still**, 33%
  below the 6% rules for this portfolio. A group reporting under both
  regimes will show two margins for the same reserves.

## What it doesn’t settle

- **The capital itself is held the same.** The same regulation changes
  other parts of the calculation, including the standard formula, which
  can move the capital that the margin is worked out from.
- **The capital runs off in proportion to the reserves here**, a
  simplification. A projection of the capital by risk is more exact.
- **IFRS 17’s risk adjustment doesn’t follow by itself.** If yours uses
  the Solvency II rate, changing it changes an accounting estimate,
  which is a decision to document.

## Without code

[NetReserve](https://netsimr.netsimanalytics.com/apps/reserving/) has
the rules as a **Regime** choice under **IFRS 17 & SII**, with the taper
of each year shown, and a custom rate and taper for anything else.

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
