# Exceedance curves of a catastrophe model

The average annual loss, and the loss of each return period by
occurrence (the largest event of a year, OEP) and in aggregate (the
year's total, AEP), with the tail value at risk of each.

## Usage

``` r
cat_exceedance(
  ylt,
  return_periods = c(2, 5, 10, 25, 50, 100, 200, 250, 500, 1000)
)
```

## Arguments

- ylt:

  A
  [`cat_loss_table`](https://netsimr.netsimanalytics.com/reference/cat_loss_table.md)
  result.

- return_periods:

  The return periods in years.

## Value

A list of class `netsimr_exceedance`: `aal`, the average annual loss and
its standard deviation; `curve`, a data frame with a row for each return
period: the OEP and AEP losses and their TVaR; `events_a_year`; and
`years`. A return period longer than the years simulated gives `NA`.

## See also

[`cat_loss_table`](https://netsimr.netsimanalytics.com/reference/cat_loss_table.md),
[`cat_layer`](https://netsimr.netsimanalytics.com/reference/cat_layer.md).

## Examples

``` r
ylt <- cat_loss_table(data.frame(year = c(1, 1, 3, 7), loss = c(5, 20, 8, 60)), "ylt",
                      loss = "loss", year = "year", years = 10)
cat_exceedance(ylt, return_periods = c(2, 5, 10))
#> Average annual loss 9 (standard deviation 20) over 10 years
#> 
#>  Return period OEP AEP OEP TVaR AEP TVaR
#>              2   0   0       18       19
#>              5  20  25       40       42
#>             10  60  60       60       60
```
