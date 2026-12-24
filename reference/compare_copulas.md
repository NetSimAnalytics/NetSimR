# The capital of a portfolio under different copulas

Joins the same simulated lines with each copula in turn, at the same
strength, to show how much of the capital, and of each line's share of
it, rests on the choice of copula.

## Usage

``` r
compare_copulas(
  lines,
  correlation = 0.25,
  copulas = c("gaussian", "t", "gumbel", "survival clayton"),
  df = 4,
  n = 10000,
  level = 0.995,
  seed = NULL
)
```

## Arguments

- lines, correlation, df, n, level, seed:

  As for
  [`simulate_portfolio`](https://netsimr.netsimanalytics.com/reference/simulate_portfolio.md).
  The Gumbel and Clayton copulas take one correlation for every pair of
  lines, at least 0; without it they are left out, with a note.

- copulas:

  The copulas to compare.

## Value

A list of class `netsimr_copula_comparison`: `summary`, a data frame
with a row for each copula: the tail dependence of a pair (the mean over
the pairs), the total's VaR and TVaR and the diversification benefit as
a share; `allocation`, each line's share of the TVaR, a column for each
copula; and `notes`.

## See also

[`simulate_portfolio`](https://netsimr.netsimanalytics.com/reference/simulate_portfolio.md),
[`copula_tail_dependence`](https://netsimr.netsimanalytics.com/reference/copula_tail_dependence.md).

## Examples

``` r
lines <- list(
  motor = list(frequency = "Poisson", frequency_params = 50,
               severity = "LogNormal", severity_params = c(8, 1)),
  property = list(frequency = "Poisson", frequency_params = 5,
                  severity = "Pareto", severity_params = c(1.8, 20000))
)
compare_copulas(lines, correlation = 0.5, n = 10000, seed = 1)
#> The same lines joined by each copula, at 99.5%: 
#> 
#>            Copula Tail dependence       VaR      TVaR Diversification
#>          gaussian           0.000 1,452,772 2,391,627            8.0%
#>                 t           0.253 1,435,985 2,388,727            9.1%
#>            gumbel           0.413 1,541,073 2,446,548            2.4%
#>  survival clayton           0.500 1,509,956 2,479,193            4.4%
```
