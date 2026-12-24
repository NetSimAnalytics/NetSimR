# Percentiles of the total claims of a year

Percentiles of the total claims of a year

## Usage

``` r
# S3 method for class 'netsimr_aggregate'
quantile(x, probs = c(0.5, 0.75, 0.9, 0.95, 0.99, 0.995), ...)
```

## Arguments

- x:

  An
  [`aggregate_distribution`](https://netsimr.netsimanalytics.com/reference/aggregate_distribution.md)
  result.

- probs:

  The probabilities of the percentiles.

- ...:

  Not used.

## Value

The smallest amount whose probability of not being passed is at least
each of `probs`.
