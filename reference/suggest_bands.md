# Suggest the bands of a number for a tariff

Tariffs often rate a number, such as age, in bands. This finds the
limits that separate the experience best: the splits of a regression
tree on the one variable.

## Usage

``` r
suggest_bands(x, claims, exposure = NULL, bands = 6, min_share = 0.05)
```

## Arguments

- x:

  The variable, numbers.

- claims:

  The claim counts or amounts of the same rows, 0 or more.

- exposure:

  The exposure of the same rows, or the claims a model expects; 1 each
  by default.

- bands:

  The largest number of bands.

- min_share:

  The smallest share of the exposure in a band.

## Value

A list with `breaks`, the limits between the bands with `-Inf` and `Inf`
at the ends (a band takes its upper limit, as
[`cut`](https://rdrr.io/r/base/cut.html) does); `table`, a row per band
with its exposure, claims and `rate` against the overall one; and
`explained`, the share of the deviance of `x`'s own values that the
bands keep.

## Details

Starting from a single band, each step splits one band in two where the
Poisson deviance of the claims falls the most, until there are `bands`
of them or no split is left that gives both sides at least `min_share`
of the exposure. With `exposure` the claims expected by a model without
the variable, the bands follow what that model leaves unexplained.

The limits are chosen for this data, so they flatter it. Check them on
rows held out, and round them to limits that can be explained.

## See also

[`refine_relativities`](https://netsimr.netsimanalytics.com/reference/refine_relativities.md)

## Examples

``` r
bands <- suggest_bands(motor_policies$age, motor_policies$claim_count, motor_policies$exposure)
bands$table
#>        band exposure claims      rate
#> 1 (-Inf,24]   469.34     96 1.6924841
#> 2   (24,29]   563.12     65 0.9551099
#> 3   (29,34]   765.28     70 0.7568653
#> 4   (34,40]  1195.26    152 1.0522577
#> 5   (40,43]   672.17    102 1.2556308
#> 6 (43, Inf]  4675.51    523 0.9255793
frequency <- glm(claim_count ~ offset(log(exposure)) + cut(age, bands$breaks),
                 family = poisson(), data = motor_policies)
```
