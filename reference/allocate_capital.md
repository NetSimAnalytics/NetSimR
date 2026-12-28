# Share a portfolio's capital between its lines

Allocates the tail value at risk, or the value at risk, of a simulated
portfolio to its lines by five methods, to see how far each line's share
rests on the method chosen. Each method's amounts add up to the capital
of the total.

## Usage

``` r
allocate_capital(
  portfolio,
  measure = c("tvar", "var"),
  methods = c("euler", "covariance", "proportional", "marginal", "shapley"),
  level = NULL
)
```

## Arguments

- portfolio:

  The result of
  [`simulate_portfolio`](https://netsimr.netsimanalytics.com/reference/simulate_portfolio.md),
  or a data frame of simulated losses with a column per line and a row
  per year.

- measure:

  `"tvar"` (the default) or `"var"`.

- methods:

  Which methods, of `"euler"`, `"covariance"`, `"proportional"`,
  `"marginal"` and `"shapley"`; all by default.

- level:

  The level of the measure, such as 0.995; by default that of the
  portfolio.

## Value

An object of class `netsimr_allocation`, a list with `amounts`, a data
frame with a row per line and the `total`: its capital on its own
(`stand_alone`) and a column per method; `shares`, the same as shares of
the total; the `measure`, the `level`, the `capital` and `marginal_sum`,
what the last-in capitals add up to before they are scaled.

## Details

- Euler:

  A line's mean loss in the years that set the capital: the worst years
  for the TVaR (co-TVaR, the allocation of
  [`simulate_portfolio`](https://netsimr.netsimanalytics.com/reference/simulate_portfolio.md)),
  and the years around the VaR for the VaR, scaled to add up to it. It
  is the rate at which the capital grows with the line, so it says
  whether a line earns its cost of capital at the margin.

- Covariance:

  The line's mean, and of the capital above the mean the share of its
  covariance with the total in the total's variance. It is stable, but
  looks at all years and not at the bad ones.

- In proportion:

  The capital each line would need on its own, scaled down alike, so
  every line has the same diversification.

- Last in:

  What the capital falls by when the line is taken out of the portfolio,
  scaled to add up to the total.

- Shapley:

  What the line adds to the capital, on average over every order in
  which the lines could join. It takes the capital of every combination
  of the lines, so at most 12 lines.

The capital includes the expected loss, as the TVaR and the VaR do.

## References

Tasche, D. (2008) Capital allocation to business units and
sub-portfolios: the Euler principle. In Resti, A. (ed.) Pillar II in the
New Basel Accord. Risk Books.

Denault, M. (2001) Coherent allocation of risk capital. Journal of Risk
4(1), 1–34.

## See also

[`simulate_portfolio`](https://netsimr.netsimanalytics.com/reference/simulate_portfolio.md);
[`return_on_capital`](https://netsimr.netsimanalytics.com/reference/return_on_capital.md)
for what each line earns on its share.

## Examples

``` r
lines <- list(
  motor = list(frequency = "Poisson", frequency_params = 50,
               severity = "LogNormal", severity_params = c(8, 1)),
  property = list(frequency = "Poisson", frequency_params = 5,
                  severity = "Pareto", severity_params = c(1.8, 20000))
)
portfolio <- simulate_portfolio(lines, correlation = 0.3, n = 20000, seed = 1)
allocate_capital(portfolio)
#> Allocation of the TVaR 99.5% of 2,290,232
#> 
#>      Line On its own     Euler Covariance In proportion   Last in   Shapley
#>     motor    474,597   307,704    438,652       441,713   328,558   389,348
#>  property  1,986,134 1,982,527  1,851,580     1,848,519 1,961,674 1,900,884
#>     total  2,460,731 2,290,232  2,290,232     2,290,232 2,290,232 2,290,232
```
