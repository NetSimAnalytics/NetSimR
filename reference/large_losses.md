# Large losses and the rest of a claims listing

Splits a dated claims listing at a threshold: the triangle of claims
each capped at the threshold, which develops steadily, the triangle of
the number of claims above it, and the large claims themselves.
[`gross_to_net_reserve`](https://netsimr.netsimanalytics.com/reference/gross_to_net_reserve.md)
makes the reserve of them, gross and net of reinsurance.

## Usage

``` r
large_losses(
  data,
  origin_date,
  transaction_date,
  value,
  claim,
  threshold,
  origin_period = "year",
  development_period = origin_period,
  valuation_date = NULL,
  values = c("movements", "snapshots"),
  dec = "."
)
```

## Arguments

- data, origin_date, transaction_date, value, claim, origin_period,
  development_period, valuation_date, values, dec:

  As for
  [`claims_triangle`](https://netsimr.netsimanalytics.com/reference/claims_triangle.md).
  Incurred amounts are best: the known large claims are taken at their
  latest value.

- threshold:

  The amount above which a claim is large.

## Value

A list of class `netsimr_large_losses`: `capped`, the triangle with each
claim capped at the threshold; `numbers`, the triangle of the number of
claims above it; `claims`, a data frame of the large claims with their
origin and amount; and `threshold`.

## See also

[`gross_to_net_reserve`](https://netsimr.netsimanalytics.com/reference/gross_to_net_reserve.md),
[`claims_triangle`](https://netsimr.netsimanalytics.com/reference/claims_triangle.md).

## Examples

``` r
claims <- simulate_claim_histories(years = 8, claims = 200, severity_params = c(8, 1.8), seed = 2)
large_losses(claims$transactions, "loss_date", "transaction_date", "incurred", "claim",
             threshold = 1e5, valuation_date = claims$valuation_date)
#> 48 claims above 100,000 
#> 
#>  claim origin  amount
#>  C0128   2016 133,004
#>  C0010   2016 128,473
#>  C0156   2016 125,338
#>  C0041   2016 122,927
#>  C0095   2016 118,952
#>  C0051   2016 115,409
#>  C0097   2016 110,817
#>  C0035   2016 107,329
#>  C0086   2016 101,401
#>  C0013   2016 100,546
#>  C0231   2017 539,907
#>  C0192   2017 523,146
#>  C0367   2017 284,818
#>  C0344   2017 197,338
#>  C0361   2017 182,139
#>  C0219   2017 173,660
#>  C0270   2017 116,361
#>  C0556   2018 377,078
#>  C0503   2018 149,875
#>  C0539   2018 144,643
#> ... and 28 more
```
