# Simulate destruction rates

Draws destruction rates (losses as shares of their sums insured) from
the MBBEFD distribution of an exposure curve, by its inverse
distribution function: a total loss (1) with probability \\1/g\\.

## Usage

``` r
simulate_destruction_rates(n, curve = "Y3")
```

## Arguments

- n:

  The number of rates.

- curve:

  The exposure curve, as for
  [`property_exposure_rating`](https://netsimr.netsimanalytics.com/reference/property_exposure_rating.md):
  a Swiss Re curve by name or by its parameter c, or `c(b = , g = )`.

## Value

A vector of `n` destruction rates, above 0 and at most 1.

## See also

[`fit_mbbefd`](https://netsimr.netsimanalytics.com/reference/fit_mbbefd.md),
[`mbbefd_curve`](https://netsimr.netsimanalytics.com/reference/mbbefd_curve.md).

Other reinsurance pricing functions:
[`annual_layer_loss()`](https://netsimr.netsimanalytics.com/reference/annual_layer_loss.md),
[`burning_cost()`](https://netsimr.netsimanalytics.com/reference/burning_cost.md),
[`credibility_weight()`](https://netsimr.netsimanalytics.com/reference/credibility_weight.md),
[`fit_mbbefd()`](https://netsimr.netsimanalytics.com/reference/fit_mbbefd.md),
[`mbbefd_curve()`](https://netsimr.netsimanalytics.com/reference/mbbefd_curve.md),
[`pareto_rating()`](https://netsimr.netsimanalytics.com/reference/pareto_rating.md),
[`property_exposure_rating()`](https://netsimr.netsimanalytics.com/reference/property_exposure_rating.md),
[`technical_premium()`](https://netsimr.netsimanalytics.com/reference/technical_premium.md)

## Examples

``` r
x <- simulate_destruction_rates(1000, "Y3")
mean(x == 1)  # about 1 / g = 0.033
#> [1] 0.034
```
