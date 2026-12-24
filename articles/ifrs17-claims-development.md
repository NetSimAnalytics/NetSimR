# The IFRS 17 claims development table in 20 lines of R

**The ask.** [IFRS
17](https://www.ifrs.org/issued-standards/list-of-standards/ifrs-17-insurance-contracts/),
paragraph 130, asks insurers to show their actual claims beside the
earlier estimates of the undiscounted amount of those claims. The table
goes back to the oldest claims that are still uncertain, but no more
than ten years. Claims normally settled within a year can be left out.
It has to be reconciled to the carrying amount of the insurance
contracts in the balance sheet.

## The code

``` r

library(NetSimR)
thousands <- transform(simulated_motor_claims, paid = paid / 1000)
paid <- as_triangle(thousands, "accident_year", "development_year", "paid",
                    cumulative = FALSE)
best_estimate <- discount_reserves(paid, yield_curve = 0.03)
boot <- bootstrap_chain_ladder(paid, n = 5000, seed = 1)
adjustment <- risk_adjustment("percentile", boot = boot, level = 0.75,
                              discounted = best_estimate)
table <- claims_development(paid, years = 5, discounted = best_estimate,
                            risk_adjustment = adjustment)
table
```

    ## Claims development: the estimates of the undiscounted ultimate claims
    ## 
    ##                                                2021   2022   2023   2024   2025   Total
    ##  At the end of the year                       7,098  6,468  7,171  9,200  8,079        
    ##  1 year later                                 8,258  6,930  7,618  9,692               
    ##  2 years later                                8,572  6,791  7,312                      
    ##  3 years later                                8,710  6,802                             
    ##  4 years later                                8,604                                    
    ##  Claims paid                                 -7,640 -5,616 -5,290 -5,479 -2,421 -26,446
    ##  Undiscounted liability of the origins shown    965  1,186  2,021  4,213  5,658  14,043
    ##  Liability of earlier origins                                                       976
    ##  Undiscounted liability                                                          15,019
    ##  Effect of discounting                                                             -867
    ##  Risk adjustment                                                                    584
    ##  Liability for incurred claims                                                   14,736

The example is a simulated motor portfolio, in thousands. It shows five
accident years to fit the page; `years = 10` gives the full table.

## How to read it

- **Each column is an accident year, read downwards.** For 2021 the
  estimate was 7,098 thousand at the end of the year and is 8,604
  thousand now. A reader of the accounts will ask why it rose.
- **Under the estimates come the claims paid**, which leave the
  undiscounted liability.
- **The last lines are the reconciliation**: the earlier accident years,
  the effect of discounting and the risk adjustment lead to the
  liability for incurred claims. That is the figure to agree with the
  ledger.

## What it doesn’t settle

- **The past estimates are rebuilt here**, by applying today’s method to
  the triangle as it stood each year. The standard is about the
  estimates actually made. If you have them, give them in `ultimates =`,
  and the table uses those.
- **The amounts are of one class, gross.** For the figures net of
  reinsurance, run it again on the net triangle.
- **The liability has other parts**, such as claims handling costs,
  amounts payable and other classes. They belong in your reconciliation
  too.

## Without code

[NetReserve](https://netsimr.netsimanalytics.com/apps/reserving/) has
the table under **IFRS 17 & SII**, on the **Claims development** tab,
and puts it in the report and the Excel workbook.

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
