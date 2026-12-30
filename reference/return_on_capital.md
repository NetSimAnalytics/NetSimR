# Return on capital by line of business

Sets what each line of a simulated portfolio is expected to earn, its
premium less its expenses and expected losses, against its share of the
portfolio's capital, and gives the premium each line needs for a target
return.

## Usage

``` r
return_on_capital(
  portfolio,
  premium = NULL,
  expenses = 0,
  target = 0.1,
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

- premium:

  The premium of each line, for the same year and the same share of the
  business as its losses (net of the cost of reinsurance, where the
  losses are net of it): a number per line, in the order of the lines or
  named by them. `NA` for a line whose premium is not known, and NULL
  (the default) for all of them: the premium needed is given all the
  same.

- expenses:

  The expenses and commission of each line as a share of its premium,
  such as 0.3: one for all the lines, or one per line, as `premium`. 0
  by default.

- target:

  The return on capital aimed at, 0.1 by default.

- measure:

  `"tvar"` (the default) or `"var"`.

- methods:

  How the capital is shared, as in
  [`allocate_capital`](https://netsimr.netsimanalytics.com/reference/allocate_capital.md).
  The returns are given by each method, and the figures of `by_line` are
  of the first.

- level:

  The level of the measure, such as 0.995; by default that of the
  portfolio.

## Value

An object of class `netsimr_return_on_capital`, a list with `by_line`, a
data frame with a row per line and the `total`: `premium`, `expenses`
(an amount), `expected_loss`, `expected_result`, `capital`,
`return_on_capital`, `return_low` and `return_high`, its 95% range from
the number of simulations, which leaves a doubt in the capital and in
the expected loss (for Euler's method with the TVaR, NA for the others),
and `premium_for_target`; `returns`, the return of each line by each
method; and the `target`, the `measure`, the `level` and the `methods`.

## Details

The capital is the measure of the losses less their mean: the expected
loss is paid from the premium, and the capital is for what is beyond it.
([`allocate_capital`](https://netsimr.netsimanalytics.com/reference/allocate_capital.md)
shares the whole measure, the expected loss included.) The expected
result is before tax and the income of investments, and the capital is
for the losses simulated only: not for reserves, assets or other risks.

With Euler's method, a line whose return is above the total's raises the
portfolio's return when it grows by a little, and one below it lowers it
(Tasche, 2008). The other methods do not have this property in general.

The premium for the target is \\(m + rK) / (1 - e)\\, with the line's
expected loss \\m\\, capital \\K\\ and share of expenses \\e\\, and the
target \\r\\. A line that is expected to offset the others' bad years
can have no capital, or less than none: it has no return, and its
premium for the target is below its expected cost.

## References

Tasche, D. (2008) Capital allocation to business units and
sub-portfolios: the Euler principle. In Resti, A. (ed.) Pillar II in the
New Basel Accord. Risk Books.

## See also

[`simulate_portfolio`](https://netsimr.netsimanalytics.com/reference/simulate_portfolio.md),
[`allocate_capital`](https://netsimr.netsimanalytics.com/reference/allocate_capital.md).

## Examples

``` r
lines <- list(
  motor = list(frequency = "Poisson", frequency_params = 50,
               severity = "LogNormal", severity_params = c(8, 1)),
  property = list(frequency = "Poisson", frequency_params = 5,
                  severity = "Pareto", severity_params = c(1.8, 20000))
)
portfolio <- simulate_portfolio(lines, correlation = 0.3, n = 20000, seed = 1)
return_on_capital(portfolio, premium = c(motor = 420000, property = 480000),
                  expenses = c(motor = 0.25, property = 0.3), target = 0.1)
#> Return on capital by line: TVaR 99.5% less the expected loss, shared by Euler's method
#> 
#>      Line Premium Expected result   Capital Return Premium for 10%
#>     motor 420,000          69,327    62,032 111.8%         335,834
#>  property 480,000         112,145 1,758,672   6.4%         571,032
#>     total 900,000         181,472 1,820,704  10.0%         906,866
```
