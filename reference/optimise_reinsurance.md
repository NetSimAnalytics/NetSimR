# Search for a reinsurance programme

Tries every combination of the retentions, limits, quota shares and
reinstatements given for an excess of loss layer on the same simulated
claims, and finds the one that is worth the most, needs the least
capital or costs the least, within a capital or a budget if you give
one. It also says which others are as good, as far as the simulation can
tell.

## Usage

``` r
optimise_reinsurance(
  frequency,
  frequency_params,
  severity,
  severity_params,
  premium,
  retentions,
  limits,
  quota_shares = 0,
  commission = 0,
  reinstatements = Inf,
  reinstatement_rate = 1,
  objective = c("value", "capital", "margin"),
  max_capital = NULL,
  max_premium = NULL,
  sd_loading = 0,
  minimum_rate = 0,
  n = 10000,
  level = 0.995,
  loading = 0.25,
  coc_rate = 0.1,
  seed = NULL,
  pareto_thresholds = NULL,
  pareto_alphas = NULL,
  parallel = "auto",
  workers = NULL
)
```

## Arguments

- frequency, frequency_params:

  The claim count distribution and its parameters, as in
  [`simulate_claims`](https://netsimr.netsimanalytics.com/reference/simulate_claims.md),
  such as "Poisson" (lambda) or "Negative Binomial" (r, beta).

- severity, severity_params:

  The claim size distribution and its parameters, as in
  [`simulate_claims`](https://netsimr.netsimanalytics.com/reference/simulate_claims.md),
  such as "LogNormal" (meanlog, sdlog) or "Pareto" (alpha, x_m).

- premium:

  The subject premium of the year.

- retentions, limits:

  The layer's deductibles and limits to try. A limit can be `Inf`.

- quota_shares:

  The quota shares to try before the layer, from 0 to below 1.

- commission:

  The ceding commission of the quota share, a share of the ceded
  premium.

- reinstatements:

  The numbers of reinstatements to try, `Inf` for unlimited.

- reinstatement_rate:

  The share of the upfront premium paid for each limit reinstated.

- objective:

  What the best programme has: the highest `"value"`, the lowest
  `"capital"` or the lowest `"margin"` paid to the reinsurers.

- max_capital, max_premium:

  The most capital the programme may need, and the most it may cost in
  reinsurance premiums a year, less commission. `NULL` for no limit.

- sd_loading:

  The share of the standard deviation of a layer's yearly recoveries in
  its price.

- minimum_rate:

  The lowest price of a layer, as a share of its limit (the rate on
  line). It is not for a layer without a limit.

- n:

  The number of simulated years.

- level:

  The level of the value at risk, such as 0.995.

- loading:

  The share of a priced layer's or stop loss's premium for the
  reinsurer's expenses and profit.

- coc_rate:

  The cost of capital a year, for the value of the capital relief.

- seed:

  A whole number for a reproducible run, or `NULL`. The stream of the R
  session is restored after a run with a seed.

- pareto_thresholds, pareto_alphas:

  Pareto slices of the claim size, as in
  [`simulate_claims`](https://netsimr.netsimanalytics.com/reference/simulate_claims.md):
  increasing claim sizes above which the tail of the severity is a
  Pareto, and the alpha of each. `NULL` (the default) for none.

- parallel:

  "auto" (the default) to share the programmes between worker processes
  when that is expected to be at least a quarter faster, which takes a
  search of some seconds; TRUE to do so always, or FALSE to try them all
  in this session. The results are the same either way.

- workers:

  The workers of a parallel run: `NULL` (the default) for up to one per
  available core, a number of workers (both started for the call and
  shut down after it), or a cluster from
  [`parallel::makeCluster()`](https://rdrr.io/r/parallel/makeCluster.html),
  which is used and left running. See
  [`simulate_claims`](https://netsimr.netsimanalytics.com/reference/simulate_claims.md).

## Value

An object of class `netsimr_programme_search`, a list with `programmes`,
a data frame with a row per programme (its `quota_share`, `retention`,
`limit`, `reinstatements` and `layer_premium`, the columns of
[`compare_reinsurance`](https://netsimr.netsimanalytics.com/reference/compare_reinsurance.md)'s
summary, and whether it is `allowed` within the capital and the budget,
`efficient` and `close` to the best); `best`, the row number of the
best, or `NA` when none is allowed; `check`, the summary of the best and
of no reinsurance on other simulated years; and the settings.

## Details

Each combination is a programme of
[`compare_reinsurance`](https://netsimr.netsimanalytics.com/reference/compare_reinsurance.md):
the quota share cedes its share of every claim first, and the layer then
covers what is left of each. With a quota share above 0, the quota share
on its own is tried too, and "No reinsurance" is always one of the
programmes.

A layer's price decides what is best. It is \$\$\frac{E + s \sigma}{(1 -
\textrm{loading}) (1 + r)}\$\$ with \\E\\ and \\\sigma\\ the mean and
the standard deviation of the layer's yearly recoveries, \\s\\ the
`sd_loading` and \\r\\ the mean reinstatement premium as a share of the
upfront one, and at least `minimum_rate` of the limit. With `sd_loading`
and `minimum_rate` at 0, a layer that is hardly ever hit costs next to
nothing, so the search takes the highest limit: set them to what your
reinsurers ask.

The `value` of a programme is `coc_rate` of the capital it saves less
its margin, as in
[`compare_reinsurance`](https://netsimr.netsimanalytics.com/reference/compare_reinsurance.md).
A programme is `efficient` when no other needs as little capital for a
margin as low.

The capital is a percentile of simulated years, so programmes close to
each other cannot be told apart. The years are split into 10 parts, and
a programme is `close` to the best when its difference to it is within
two standard errors, from the differences in each part. The best of many
is also a little lucky: `check` has its figures on other simulated
years, and those of no reinsurance.

## See also

[`compare_reinsurance`](https://netsimr.netsimanalytics.com/reference/compare_reinsurance.md),
and
[`run_shiny_reinsurance_pricing_tool`](https://netsimr.netsimanalytics.com/reference/run_shiny_reinsurance_pricing_tool.md),
which searches on its Programmes tab.

## Examples

``` r
found <- optimise_reinsurance("Poisson", 200, "LogNormal", c(11, 1.5), premium = 60e6,
                              retentions = c(0.5e6, 1e6, 2e6), limits = c(2e6, 4e6, 8e6),
                              reinstatements = 1, sd_loading = 0.1, n = 5000, seed = 1)
found
#> Search of 9 reinsurance programmes, 5,000 simulated years, capital at 99.5%
#> 
#> Highest value: No reinsurance
#> As good, as far as these years can tell: no other
#> 
#> The programmes that no other beats on both margin and capital:
#>               programme    margin    capital    relief      value
#>          No reinsurance         0 30,032,694         0          0
#>  2,000,000 xs 2,000,000   792,384 28,819,359 1,213,334   -671,051
#>  4,000,000 xs 2,000,000 1,170,177 26,950,964 3,081,730   -862,004
#>  8,000,000 xs 2,000,000 1,472,534 24,110,351 5,922,343   -880,300
#>  8,000,000 xs 1,000,000 2,669,970 24,018,689 6,014,005 -2,068,570

# the lowest margin for a capital of at most 12m, with a quota share or without
optimise_reinsurance("Poisson", 200, "LogNormal", c(11, 1.5), premium = 60e6,
                     retentions = c(0.5e6, 1e6, 2e6), limits = c(2e6, 4e6, 8e6),
                     quota_shares = c(0, 0.2), commission = 0.25, sd_loading = 0.1,
                     objective = "margin", max_capital = 12e6, n = 5000, seed = 1)
#> Search of 19 reinsurance programmes, 5,000 simulated years, capital at 99.5%
#> 
#> No programme is within the capital or the budget. The lowest capital is 17,989,142, and the lowest reinsurance premium 2,870,530.
```
