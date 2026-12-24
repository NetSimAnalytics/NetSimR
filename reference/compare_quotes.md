# Compare reinsurance quotes with technical prices

Puts the premiums quoted for the layers of a programme beside the
technical premium of each: the rates on line, the loss on line, the
payback, the margin left to the reinsurer and the change on the expiring
premium.

## Usage

``` r
compare_quotes(quotes, loading = 0, tolerance = 0.05)
```

## Arguments

- quotes:

  A data frame with a row for each layer: `layer` (its name),
  `deductible`, `limit`, `expected_loss` and `quoted`, the upfront
  premium quoted (NA without a quote). Optional columns: `expiring`, the
  premium that expires; `reinstatements` (`Inf` by default) and
  `reinstatement_rate` (1 by default); and `used`, the expected
  reinstated cover as a share of the limit.

- loading:

  The loading of the technical premium, as a share of the premium.

- tolerance:

  The difference from the technical premium that counts as in line with
  it.

## Value

A data frame of class `netsimr_quotes`, a row for each layer: the
columns given and `technical` (the technical upfront premium),
`difference` and `difference_share` (of the quote from it),
`rol_quoted`, `rol_technical`, `loss_on_line`, `payback`, `margin`,
`change` (on the expiring premium) and `view`: `"above technical"`,
`"in line"`, `"below technical"` or `"no quote"`.

## Details

The technical premium is
[`technical_premium`](https://netsimr.netsimanalytics.com/reference/technical_premium.md)'s,
with the loading. The margin of a quote is what is left of its expected
premium, with the expected reinstatement premiums, after the expected
loss: \\1 - EL / (P (1 + r u))\\, for the reinstatement rate \\r\\ and
the expected reinstated share \\u\\. The payback is the number of years
of the premium that pay one full limit.

## See also

[`technical_premium`](https://netsimr.netsimanalytics.com/reference/technical_premium.md),
[`burning_cost`](https://netsimr.netsimanalytics.com/reference/burning_cost.md).

## Examples

``` r
compare_quotes(data.frame(
  layer = c("First", "Second"), deductible = c(1e6, 5e6), limit = c(4e6, 5e6),
  reinstatements = c(1, 1), expected_loss = c(1.2e6, 3e5),
  quoted = c(1.5e6, 5.5e5), expiring = c(1.4e6, 5e5)
), loading = 0.25)
#>   Layer    Quoted Technical Difference Rate on line Loss on line Margin Change
#>   First 1,500,000 1,230,769      21.9%        37.5%        30.0%  38.5%   7.1%
#>  Second   550,000   377,358      45.8%        11.0%         6.0%  48.5%  10.0%
#>             View
#>  above technical
#>  above technical
```
