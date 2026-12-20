# Random claim amounts from a Sliced Gamma Pareto severity distribution

Draws claim amounts from a sliced severity distribution, with Gamma
attritional claims below the slice point and a Pareto tail above it, by
inverting its cumulative distribution function
([`qSlicedGammaPareto`](https://netsimr.netsimanalytics.com/reference/qSlicedGammaPareto.md)
of uniform numbers), so that
[`set.seed()`](https://rdrr.io/r/base/Random.html) makes the draws
repeatable.

## Usage

``` r
rSlicedGammaPareto(n, GShape, GRate, SlicePoint, PShape)

rsliced_gamma_pareto(n, GShape, GRate, SlicePoint, PShape)
```

## Arguments

- n:

  The number of claim amounts; a vector longer than 1 gives as many
  amounts as its length, as in
  [`rlnorm()`](https://rdrr.io/r/stats/Lognormal.html).

- GShape:

  A positive real number - the shape parameter of the attritional Claim
  Severity's Gamma distribution.

- GRate:

  A positive real number - the rate parameter of the attritional Claim
  Severity's Gamma distribution.

- SlicePoint:

  A positive real number - the slice point and the scale parameter of
  the tail Claim Severity's Pareto distribution. An infinite slice point
  gives the Gamma distribution.

- PShape:

  A positive real number - the shape parameter of the tail Claim
  Severity's Pareto distribution.

## Value

A vector of `n` claim amounts. The parameters are recycled to `n`; a
non-numeric argument or a non-positive parameter is an error, and `NA`
parameters give `NA`.

## See also

Other sliced distribution functions:
[`SlicedGammaParetoMean()`](https://netsimr.netsimanalytics.com/reference/SlicedGammaParetoMean.md),
[`SlicedLNormParetoMean()`](https://netsimr.netsimanalytics.com/reference/SlicedLNormParetoMean.md),
[`dSlicedGammaPareto()`](https://netsimr.netsimanalytics.com/reference/dSlicedGammaPareto.md),
[`dSlicedLNormPareto()`](https://netsimr.netsimanalytics.com/reference/dSlicedLNormPareto.md),
[`pSlicedGammaPareto()`](https://netsimr.netsimanalytics.com/reference/pSlicedGammaPareto.md),
[`pSlicedLNormPareto()`](https://netsimr.netsimanalytics.com/reference/pSlicedLNormPareto.md),
[`qSlicedGammaPareto()`](https://netsimr.netsimanalytics.com/reference/qSlicedGammaPareto.md),
[`qSlicedLNormPareto()`](https://netsimr.netsimanalytics.com/reference/qSlicedLNormPareto.md),
[`rSlicedLNormPareto()`](https://netsimr.netsimanalytics.com/reference/rSlicedLNormPareto.md)

## Examples

``` r
set.seed(1)
rSlicedGammaPareto(5, 1, 0.0005, 1000, 1.2)
#> [1]  617.1542  930.8248 1339.3574 4823.6129  450.4964
```
