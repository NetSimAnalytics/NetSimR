# Price an occurrence layer on a catastrophe model's losses

Applies an excess of loss layer to each event of a year loss table, with
its reinstatements and aggregate deductible in the order the events
happen, and prices it: the expected recovery, its standard deviation,
and the technical premium with a load for the capital or the volatility.

## Usage

``` r
cat_layer(
  ylt,
  retention,
  limit,
  reinstatements = 1,
  reinstatement_rate = 1,
  aggregate_deductible = 0,
  sd_load = 0.3,
  coc_rate = NULL,
  level = 0.995,
  expenses = 0
)
```

## Arguments

- ylt:

  A
  [`cat_loss_table`](https://netsimr.netsimanalytics.com/reference/cat_loss_table.md)
  result.

- retention, limit:

  The retention and limit of each event.

- reinstatements:

  The number of reinstatements, or `Inf`.

- reinstatement_rate:

  The premium rate of the reinstatements: one for all, or one for each.

- aggregate_deductible:

  The annual aggregate deductible of the recoveries.

- sd_load:

  The load as a share of the standard deviation of the annual recovery.

- coc_rate:

  The cost of capital rate, or `NULL` (the default) to load by the
  standard deviation.

- level:

  The level of the capital, with `coc_rate`.

- expenses:

  The reinsurer's expenses and brokerage as a share of the premium.

## Value

A list of class `netsimr_cat_layer`: `summary`, a named vector with the
expected recovery, its standard deviation, the load, the upfront and
expected reinstatement premiums, the rate on line, the loss on line (the
expected recovery over the limit), the probability that the layer is
reached (attached) and that it is all used (exhausted), and the capital;
and `annual`, a data frame with each year's recovery, reinstated share
and net loss before premiums.

## Details

Each event recovers \\\min(\max(loss - retention, 0), limit)\\. The
year's recoveries, less the aggregate deductible, are paid up to
`(reinstatements + 1)` limits, and the cover used is reinstated, up to
the reinstatements, for a premium pro rata to the amount at
`reinstatement_rate` of the upfront premium.

The technical premium is the one from which the reinsurer expects its
recoveries plus the load: the upfront premium \\P\\ solves \\P (1 +
E\[reinstated share\]) (1 - expenses) = E\[recovery\] + load\\, with the
load `sd_load` standard deviations of the recovery, or `coc_rate` of the
capital at `level` (the recovery's TVaR less its mean) when that is
given.

## See also

[`cat_loss_table`](https://netsimr.netsimanalytics.com/reference/cat_loss_table.md),
[`cat_exceedance`](https://netsimr.netsimanalytics.com/reference/cat_exceedance.md).

## Examples

``` r
elt <- data.frame(rate = c(0.1, 0.04, 0.01), mean_loss = c(2e6, 1e7, 4e7))
ylt <- cat_loss_table(elt, "elt", loss = "mean_loss", rate = "rate", years = 20000, seed = 1)
cat_layer(ylt, retention = 5e6, limit = 2e7, reinstatements = 1, sd_load = 0.3)
#> Layer 20,000,000 xs 5,000,000, 1 reinstatement
#> 
#>  Measure                        Value    
#>  Expected recovery              394,500  
#>  Standard deviation             2,200,480
#>  Upfront premium                1,034,358
#>  Expected reinstatement premium 20,286   
#>  Rate on line                   5.17%    
#>  Loss on line                   1.97%    
#>  Years the layer is reached     4.87%    
#>  Years it is all used           0.00%    
```
