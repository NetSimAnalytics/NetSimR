# Risk adjustment for non-financial risk

The compensation for bearing the uncertainty of the claims, the risk
adjustment of IFRS 17 or the risk margin of Solvency II, by one of two
methods: a percentile of the distribution of the reserves, or the cost
of the capital held until the claims are paid.

## Usage

``` r
risk_adjustment(
  method = c("percentile", "cost of capital"),
  boot = NULL,
  level = 0.75,
  discounted = NULL,
  capital = NULL,
  coc_rate = NULL,
  regime = "solvency_ii",
  taper = NULL,
  taper_floor = NULL
)
```

## Arguments

- method:

  `"percentile"` or `"cost of capital"`.

- boot:

  The
  [`bootstrap_chain_ladder`](https://netsimr.netsimanalytics.com/reference/bootstrap_chain_ladder.md)
  of the reserves: needed for the percentile method, and for the
  confidence level of the cost of capital method.

- level:

  The confidence level of the percentile method, such as 0.75: at least
  the confidence level of the mean reserve, where the risk adjustment is
  0.

- discounted:

  The
  [`discount_reserves`](https://netsimr.netsimanalytics.com/reference/discount_reserves.md)
  of the reserves: its payments give the run-off of the cost of capital
  method, its yield curve the discounting, and its ratio of discounted
  to undiscounted reserve scales the percentile method. Needed for the
  cost of capital method.

- capital:

  The capital held now for the reserves, such as their Solvency II
  reserve risk
  ([`sii_premium_reserve_risk`](https://netsimr.netsimanalytics.com/reference/sii_premium_reserve_risk.md))
  or the bootstrap's 99.5% quantile less its mean. Needed for the cost
  of capital method.

- coc_rate:

  The cost of capital rate a year, or `NULL` (the default) for the
  regime's.

- regime:

  The regime of the cost of capital method, one of
  `cost_of_capital_regimes$regime`: `"solvency_ii"` (the default, 6%,
  the rules until 29 January 2027), `"solvency_ii_2027"`,
  `"solvency_uk"` (general business) or `"solvency_uk_life"`.

- taper, taper_floor:

  The taper \\\lambda\\ of the capital of each later year and its floor,
  or `NULL` (the default) for the regime's. A taper of 1 is none.

## Value

A list with the `method`, the `risk_adjustment`, the `confidence_level`
(NA without the bootstrap for the cost of capital method), and for the
cost of capital method the regime, rate, taper and floor, and `run_off`,
the projected capital, its taper and its discounted cost by year (by
development period where those are longer than a year), and `years`,
whether by year.

## Details

The percentile method takes the bootstrap's total reserves: the risk
adjustment is their `level` quantile less their mean, and the confidence
level is `level`.

The cost of capital method projects the capital `capital` held now over
the run-off of the reserves, in proportion to the reserve still to be
paid at the start of each year, and charges `coc_rate` of it for each
year, discounted to now, as the Solvency II risk margin is found. The
capital does not go below 0, as it would where payments still to come
are negative (recoveries): \$\$RA = CoC \sum\_{t \ge 0} \max(\lambda^t,
f) \\ SCR(t) \\ (1 + r\_{t+1})^{-(t+1)}\$\$ where \\SCR(t)\\ is the
capital at the start of year \\t + 1\\, held for the whole year also
where the triangle's periods are shorter, and the taper \\\lambda\\ with
its floor \\f\\ reduces the capital of later years. The `regime` sets
the rate, taper and floor
([`cost_of_capital_regimes`](https://netsimr.netsimanalytics.com/reference/cost_of_capital_regimes.md)):
Solvency II's 6% without a taper until 29 January 2027, and 4.75% with a
taper of 0.96 a year down to 50% from 30 January 2027; Solvency UK's 4%,
with a taper of 0.9 down to 25% for long-term (life) business only.
`coc_rate`, `taper` and `taper_floor` override the regime's values. With
the bootstrap given too, the confidence level that IFRS 17 asks to
disclose is the share of the simulated reserves at or below the mean
plus the risk adjustment, all discounted.

The discounting of the reserves applies to the risk adjustment too: with
a discounted best estimate
([`discount_reserves`](https://netsimr.netsimanalytics.com/reference/discount_reserves.md)),
the percentile risk adjustment is scaled by the ratio of the discounted
to the undiscounted reserve.

## See also

[`discount_reserves`](https://netsimr.netsimanalytics.com/reference/discount_reserves.md),
[`bootstrap_chain_ladder`](https://netsimr.netsimanalytics.com/reference/bootstrap_chain_ladder.md).

## Examples

``` r
paid <- as_triangle(simulated_motor_claims, "accident_year", "development_year", "paid",
                    cumulative = FALSE)
boot <- bootstrap_chain_ladder(paid, n = 2000, seed = 1)
be <- discount_reserves(paid, yield_curve = 0.03)
risk_adjustment("percentile", boot = boot, level = 0.75, discounted = be)$risk_adjustment
#> [1] 610284.9
# the cost of 6% a year of the capital at 99.5%, over the run-off
capital <- boot$total[["p99.5"]] - boot$total[["ibnr"]]
ra <- risk_adjustment("cost of capital", boot = boot, discounted = be, capital = capital)
c(ra$risk_adjustment, ra$confidence_level)
#> [1] 360810.7193      0.6615
# the Solvency II rules from 30 January 2027, and Solvency UK's
sapply(c("solvency_ii", "solvency_ii_2027", "solvency_uk"), function(r) {
  risk_adjustment("cost of capital", discounted = be, capital = capital,
                  regime = r)$risk_adjustment
})
#>      solvency_ii solvency_ii_2027      solvency_uk 
#>         360810.7         270909.9         240540.5 
```
