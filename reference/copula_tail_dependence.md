# Tail dependence of a copula

How likely one line is to have its worst years when another does: the
coefficient of upper tail dependence, the limit of the probability that
one line is beyond its \\q\\ quantile given that the other is beyond its
own, as \\q\\ goes to 1. It is 0 for the Gaussian copula, however strong
the correlation (below 1), so extreme years come one line at a time, and
above 0 for the t, Gumbel and survival Clayton copulas.

## Usage

``` r
copula_tail_dependence(
  copula = c("gaussian", "t", "gumbel", "survival clayton"),
  correlation,
  df = 4
)
```

## Arguments

- copula:

  `"gaussian"`, `"t"`, `"gumbel"` or `"survival clayton"`.

- correlation:

  The correlation of the pair, as
  [`simulate_portfolio`](https://netsimr.netsimanalytics.com/reference/simulate_portfolio.md)
  takes it: the Gumbel and Clayton copulas have the Kendall's tau it
  gives, \\\tau = (2 / \pi) \arcsin r\\.

- df:

  The degrees of freedom of the t copula.

## Value

A data frame with a row for each correlation: the correlation, Kendall's
tau, the copula's strength `theta` (NA for the Gaussian and t copulas)
and the tail dependence.

## References

McNeil, A. J., Frey, R. and Embrechts, P. (2015). Quantitative Risk
Management, chapter 7. Princeton University Press.

## See also

[`simulate_portfolio`](https://netsimr.netsimanalytics.com/reference/simulate_portfolio.md),
[`compare_copulas`](https://netsimr.netsimanalytics.com/reference/compare_copulas.md).

## Examples

``` r
copula_tail_dependence("gaussian", 0.5)
#>   correlation       tau theta tail_dependence
#> 1         0.5 0.3333333    NA               0
copula_tail_dependence("t", 0.5, df = 4)
#>   correlation       tau theta tail_dependence
#> 1         0.5 0.3333333    NA         0.25317
copula_tail_dependence("gumbel", c(0.25, 0.5, 0.75))
#>   correlation       tau    theta tail_dependence
#> 1        0.25 0.1608612 1.191698       0.2110181
#> 2        0.50 0.3333333 1.500000       0.4125989
#> 3        0.75 0.5398931 2.173408       0.6243562
```
