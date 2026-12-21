# Cost of capital regimes

The cost of capital rate, and the taper of the capital of later years,
of the Solvency II and Solvency UK risk margins: the presets of
[`risk_adjustment`](https://netsimr.netsimanalytics.com/reference/risk_adjustment.md)'s
cost of capital method.

## Usage

``` r
cost_of_capital_regimes
```

## Format

A data frame with 4 rows and 6 columns: `regime`, its name in
[`risk_adjustment()`](https://netsimr.netsimanalytics.com/reference/risk_adjustment.md);
`label`; `coc_rate`, the cost of capital rate a year; `taper`, the
factor \\\lambda\\ by which each later year's capital is reduced (1 for
none); `taper_floor`, the floor of \\\lambda^t\\ (0 for none); and
`from`, the date the rules apply from.

## Source

The texts above.

## Details

The risk margin is \\CoC \sum\_{t \ge 0} \max(\lambda^t, f) \\ SCR(t) /
(1 + r\_{t+1})^{t+1}\\.

- Solvency II until 29 January 2027: 6%, no taper (Delegated Regulation
  (EU) 2015/35, Articles 37 and 39).

- Solvency II from 30 January 2027: 4.75%, \\\max(0.96^t, 50\\)\\
  (Directive (EU) 2025/2 and the Commission Delegated Regulation of 29
  October 2025, C(2025) 7206, amending Articles 37 and 39).

- Solvency UK from 31 December 2023: 4%; a taper of 0.9 with a floor of
  25% for long-term insurance obligations, none (1) for general
  insurance (the Insurance and Reinsurance Undertakings (Prudential
  Requirements) (Risk Margin) Regulations 2023, SI 2023/1347).

## See also

[`risk_adjustment`](https://netsimr.netsimanalytics.com/reference/risk_adjustment.md).

## Examples

``` r
cost_of_capital_regimes
#>             regime                             label coc_rate taper taper_floor
#> 1      solvency_ii Solvency II until 29 January 2027   0.0600  1.00        0.00
#> 2 solvency_ii_2027  Solvency II from 30 January 2027   0.0475  0.96        0.50
#> 3      solvency_uk     Solvency UK, general business   0.0400  1.00        0.00
#> 4 solvency_uk_life   Solvency UK, long-term business   0.0400  0.90        0.25
#>         from
#> 1 2016-01-01
#> 2 2027-01-30
#> 3 2023-12-31
#> 4 2023-12-31
# the taper of each year's capital from 2027
pmax(0.96^(0:20), 0.5)
#>  [1] 1.0000000 0.9600000 0.9216000 0.8847360 0.8493466 0.8153727 0.7827578
#>  [8] 0.7514475 0.7213896 0.6925340 0.6648326 0.6382393 0.6127098 0.5882014
#> [15] 0.5646733 0.5420864 0.5204029 0.5000000 0.5000000 0.5000000 0.5000000
```
