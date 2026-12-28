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
  progress = NULL,
  parallel = "auto",
  workers = NULL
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

  An optional function called with the fraction of the portfolios done,
  as they are (on worker processes, only before and after them).

- parallel:

  "auto" (the default) to share the portfolios between worker processes
  when that is expected to be at least a quarter faster, which takes a
  run of some seconds; TRUE to do so always, or FALSE to run them all in
  this session. The results are the same either way.

- workers:

  The workers of a parallel run, as for
  [`optimise_reinsurance`](https://netsimr.netsimanalytics.com/reference/optimise_reinsurance.md).

## Value

A list of class `netsimr_method_comparison`: `summary`, a data frame
with a row for each method: the mean reserve, its bias (the mean error
over the mean reserve needed), its error (the root mean squared error
over the same), the share of the portfolios in which it was too low, and
those it could not reserve (the bias and the error are `NA` when no
portfolio needs a reserve); `reserves`, the reserves of each portfolio
and the one needed; and `needed`, the mean reserve needed; and `after`,
the share of the first year's claims that is paid after its last
development year. The chain ladders, Bornhuetter-Ferguson and Cape Cod
have no tail factor here, so those of paid claims leave that share out
of every year: with many years, or claims settled fast, it is next to
nothing.

## See also

[`simulate_claim_histories`](https://netsimr.netsimanalytics.com/reference/simulate_claim_histories.md),
[`backtest_development`](https://netsimr.netsimanalytics.com/reference/backtest_development.md).

## Examples

``` r
# claims settled twice as fast from 2023: the chain ladder of payments is misled
compare_reserving_methods(20, years = 8, claims = 200, seed = 1,
                          settlement_speed = c(1, 1, 1, 1, 1, 1, 1, 2))$summary
#>                  method reserve        bias     error too_low failed
#> 1     chain ladder paid 2630434 0.716361622 0.7895302     0.0      0
#> 2 chain ladder incurred 1541131 0.005590299 0.0965475     0.5      0
#> 3  bornhuetter-ferguson 1804688 0.177561415 0.2257597     0.1      0
#> 4              cape cod 1864838 0.216809178 0.2752500     0.1      0
#> 5    payments per claim 1837284 0.198830157 0.2660325     0.1      0
#> 6          average cost 2632272 0.717560649 0.7903039     0.0      0
```
