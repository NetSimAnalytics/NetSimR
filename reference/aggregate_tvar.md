# The tail value at risk of the total claims of a year

The tail value at risk of the total claims of a year

## Usage

``` r
aggregate_tvar(x, level = 0.995)
```

## Arguments

- x:

  An
  [`aggregate_distribution`](https://netsimr.netsimanalytics.com/reference/aggregate_distribution.md)
  result.

- level:

  The level, such as 0.995: the mean of the worst 0.5% of years.

## Value

The mean of the worst `1 - level` of the distribution, for each of
`level`.

## See also

[`aggregate_distribution`](https://netsimr.netsimanalytics.com/reference/aggregate_distribution.md).

## Examples

``` r
year <- aggregate_distribution("Poisson", 20, "Gamma", c(2, 5000))
aggregate_tvar(year, c(0.99, 0.995))
#> [1] 365915.9 382368.1
```
