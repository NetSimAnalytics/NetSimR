# Simulate claims from their loss to their last payment

Simulates each claim of several accident years with its reporting delay,
its payments and its case estimates, and makes the listing and the
triangles of what was known at a valuation date. As the rest of each
claim is simulated too, the reserve that turned out to be needed is
known, which real triangles never tell: use it to try a reserving
method, or to see which one copes with a portfolio like yours.

## Usage

``` r
simulate_claim_histories(
  first_year = 2016,
  years = 10,
  claims = 200,
  severity = "LogNormal",
  severity_params = c(8, 1.2),
  severity_cap = NULL,
  report_delay = 0.4,
  settlement_delay = 1.5,
  payments = 3,
  size_effect = 0,
  inflation = 0,
  settlement_speed = 1,
  case_adequacy = 1,
  case_error = 0.4,
  loss_ratio = 0.7,
  seed = NULL
)
```

## Arguments

- first_year, years:

  The first accident year and the number of them. The valuation is at
  the end of the last.

- claims:

  The expected number of claims of a year: one number, or one for each
  year.

- severity, severity_params:

  The claim size distribution and its parameters, as for
  [`simulate_claims`](https://netsimr.netsimanalytics.com/reference/simulate_claims.md).

- severity_cap:

  The largest claim size, or `NULL` for none.

- report_delay, settlement_delay:

  The mean time in years from loss to reporting, and from reporting to
  settlement.

- payments:

  The mean number of payments of a claim, at least 1.

- size_effect:

  How much longer large claims take to settle: 0 (the default) for no
  longer.

- inflation:

  The claims inflation a year: one rate, or one for each calendar year
  from the first (the last is used for the later ones).

- settlement_speed:

  The speed of settlement: one number, or one for each calendar year of
  reporting (the last is used for the later ones). 2 halves the delays.

- case_adequacy:

  The case estimate at reporting over the claim's true cost, on average:
  one number, or one for each calendar year of reporting.

- case_error:

  The coefficient of variation of the error of the first case estimate.

- loss_ratio:

  The expected loss ratio that the premiums are set for, with the
  inflation up to the payment of the claims.

- seed:

  A whole number for a reproducible run, or `NULL`.

## Value

A list of class `netsimr_claim_histories`: `transactions`, the listing
known at the valuation date, a row for each report and payment with the
claim, its dates, and the movement of its paid and incurred amounts;
`paid`, `incurred` and `counts`, the cumulative triangles by year of the
payments, of the incurred claims and of the number of claims reported;
`by_origin`, each year's premium, claims, paid and incurred to date and
true ultimate; `claims`, every claim with its dates and true cost,
reported or not; `future`, the transactions after the valuation date;
and `valuation_date`.

## Details

Each accident year has a Poisson number of claims, with loss dates
spread evenly over it. A claim is reported after an exponential delay
with mean `report_delay` years, and settled after a further gamma delay
(shape 2) with mean `settlement_delay`, longer for large claims when
`size_effect` is above 0: the mean is multiplied by the claim's size
over the median size, to that power (and no more than 5 times). It is
paid in one or more payments, one of them at settlement, in random
shares; the claim sizes are in the money of the start of the first year,
and each payment is inflated to its date.

The case estimate at reporting is the rest of the claim times
`case_adequacy` and a lognormal error with a mean of 1; it moves towards
the rest of the claim with each payment, and is 0 at settlement.
`settlement_speed` above 1 for later years of reporting is a claims
department that has speeded up, which misleads a chain ladder of
payments; `case_adequacy` that changes misleads one of incurred claims.

## See also

[`compare_reserving_methods`](https://netsimr.netsimanalytics.com/reference/compare_reserving_methods.md),
[`claims_triangle`](https://netsimr.netsimanalytics.com/reference/claims_triangle.md),
[`average_cost_reserve`](https://netsimr.netsimanalytics.com/reference/average_cost_reserve.md),
[`large_losses`](https://netsimr.netsimanalytics.com/reference/large_losses.md).

## Examples

``` r
claims <- simulate_claim_histories(years = 8, claims = 200, seed = 1)
claims
#> 1,633 simulated claims, known as at 2023-12-31 
#> 
#>  origin claims reported      paid  incurred true ultimate
#>    2016    191      191 1,129,062 1,129,062     1,129,062
#>    2017    218      218 1,319,935 1,319,935     1,319,935
#>    2018    217      217 1,585,191 1,588,215     1,588,006
#>    2019    205      205 1,184,554 1,199,849     1,201,186
#>    2020    178      178 1,053,429 1,118,460     1,122,583
#>    2021    206      206   995,191 1,218,606     1,203,483
#>    2022    210      200   895,676 1,442,305     1,530,000
#>    2023    208      123   147,948   622,660     1,168,408
#>   Total  1,633    1,538 8,310,987 9,639,093    10,262,663
# the chain ladder's reserve against the one that turned out to be needed
c(chain_ladder = chain_ladder(claims$paid)$total[["ibnr"]],
  needed = sum(claims$by_origin$ultimate - claims$by_origin$paid))
#> chain_ladder       needed 
#>      1386087      1951677 
```
