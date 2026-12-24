# Reserves gross and net of reinsurance, with large losses on their own

Adds to the reserve of the capped claims the large losses above the
threshold: the known ones at their latest amounts, and those still to
emerge from their expected number and a Pareto tail. The excess of loss
layers are then applied to each large claim, for the reserve ceded and
net.

## Usage

``` r
gross_to_net_reserve(
  split,
  capped_ultimate = NULL,
  retention = NULL,
  limit = Inf,
  share = 1,
  alpha = NULL,
  severity_cap = Inf,
  exposure = NULL
)
```

## Arguments

- split:

  The
  [`large_losses`](https://netsimr.netsimanalytics.com/reference/large_losses.md)
  of the claims listing.

- capped_ultimate:

  The ultimate of each origin's capped claims: one amount for each, a
  result of the reserving functions such as
  [`bornhuetter_ferguson`](https://netsimr.netsimanalytics.com/reference/bornhuetter_ferguson.md)
  on `split$capped`, or `NULL` (the default) for its chain ladder.

- retention, limit:

  The retention and limit of each excess of loss layer: one number, or
  one for each layer. `NULL` (the default) for none. A retention may not
  be below the threshold, as claims are not split below it.

- share:

  The share of each layer that is ceded.

- alpha:

  The Pareto parameter of claims above the threshold, or `NULL` (the
  default) to fit it to the known large claims.

- severity_cap:

  The largest amount one claim can cost, or `Inf`. Needed when `alpha`
  is 1 or less, as the mean is then infinite.

- exposure:

  The exposure of each origin to large claims, such as its premium, or
  `NULL` (the default) for the capped ultimate.

## Value

An object of class `netsimr_reserve`: a list with `by_origin`, a data
frame with each origin's latest claims, ultimate and IBNR gross, ceded
and net, and the parts of the gross ultimate; `total`; `large`, the
number of large claims known and still expected and the share known by
origin; `claims`, the large claims with the amount ceded; `alpha`, and
the mean cost and mean ceded cost above the threshold of a future large
claim.

## Details

The number of large claims still to emerge is found as the Cape Cod
method finds claims: \\\lambda\\ is the known number of large claims
over the `exposure` of the origins times the share of large claims known
at their age (from the development of `split$numbers`), and each origin
expects \\\lambda E_i (1 - p_i)\\ more. Each is taken to cost the
threshold (already in the capped ultimate) plus the mean excess of a
Pareto distribution from the threshold with parameter `alpha`, up to
`severity_cap`; its ceded cost is the mean of the layers' share of it.

The layers are per claim: aggregate deductibles, reinstatement limits
and losses of several claims in one event are not considered, nor is the
reinsurer's credit risk.

## See also

[`large_losses`](https://netsimr.netsimanalytics.com/reference/large_losses.md),
[`risk_adjustment`](https://netsimr.netsimanalytics.com/reference/risk_adjustment.md).

## Examples

``` r
claims <- simulate_claim_histories(years = 8, claims = 200, severity_params = c(8, 1.8), seed = 2)
split <- large_losses(claims$transactions, "loss_date", "transaction_date", "incurred", "claim",
                      threshold = 1e5, valuation_date = claims$valuation_date)
net <- gross_to_net_reserve(split, retention = 250000, limit = 750000, severity_cap = 5e6)
net$total[c("ibnr", "ceded_ibnr", "net_ibnr")]
#>       ibnr ceded_ibnr   net_ibnr 
#>  1275941.1   134583.6  1141357.4 
```
