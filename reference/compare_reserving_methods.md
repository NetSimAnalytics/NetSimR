# How well each reserving method finds a known reserve

Simulates a portfolio many times with
[`simulate_claim_histories`](https://netsimr.netsimanalytics.com/reference/simulate_claim_histories.md),
reserves each with every method, and compares the reserves with those
that turned out to be needed: which method is right on average, and
which is close each time.

## Usage

``` r
compare_reserving_methods(
  n = 100,
  ...,
  methods = c("chain ladder paid", "chain ladder incurred", "bornhuetter-ferguson",
    "cape cod", "payments per claim", "average cost"),
  seed = NULL,
  progress = NULL
)
```

## Arguments

- n:

  The number of portfolios to simulate.

- ...:

  The arguments of
  [`simulate_claim_histories`](https://netsimr.netsimanalytics.com/reference/simulate_claim_histories.md)
  other than `seed`.

- methods:

  The methods: any of `"chain ladder paid"`, `"chain ladder incurred"`,
  `"bornhuetter-ferguson"` (of paid claims, with the loss ratio the
  premiums are set for), `"cape cod"` (paid), `"payments per claim"` and
  `"average cost"` (both with the inflation given to
  [`simulate_claim_histories`](https://netsimr.netsimanalytics.com/reference/simulate_claim_histories.md)).

- seed:

  A whole number for a reproducible run, or `NULL`.

- progress:

  An optional function called after each portfolio with the fraction
  done.

## Value

A list of class `netsimr_method_comparison`: `summary`, a data frame
with a row for each method: the mean reserve, its bias (the mean error
over the mean reserve needed), its error (the root mean squared error
over the same), the share of the portfolios in which it was too low, and
those it could not reserve (the bias and the error are `NA` when no
portfolio needs a reserve); `reserves`, the reserves of each portfolio
and the one needed; and `needed`, the mean reserve needed.

## See also

[`simulate_claim_histories`](https://netsimr.netsimanalytics.com/reference/simulate_claim_histories.md),
[`backtest_development`](https://netsimr.netsimanalytics.com/reference/backtest_development.md).

## Examples

``` r
# claims settled twice as fast from 2023: the chain ladder of payments is misled
compare_reserving_methods(20, years = 8, claims = 200, seed = 1,
                          settlement_speed = c(1, 1, 1, 1, 1, 1, 1, 2))$summary
#>                  method reserve        bias      error too_low failed
#> 1     chain ladder paid 2482981  0.70398542 0.77774223    0.00      0
#> 2 chain ladder incurred 1453814 -0.00229683 0.09115351    0.45      0
#> 3  bornhuetter-ferguson 1797921  0.23385218 0.27307988    0.10      0
#> 4              cape cod 1876846  0.28801565 0.32896681    0.00      0
#> 5    payments per claim 1799559  0.23497588 0.27600565    0.05      0
#> 6          average cost 2488214  0.70757632 0.78173055    0.00      0
```
