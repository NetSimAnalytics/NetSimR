# Random claim amounts from a Sliced LogNormal Pareto severity distribution

Draws claim amounts from a sliced severity distribution, with LogNormal
attritional claims below the slice point and a Pareto tail above it, by
inverting its cumulative distribution function
([`qSlicedLNormPareto`](https://netsimr.netsimanalytics.com/reference/qSlicedLNormPareto.md)
of uniform numbers), so that
[`set.seed()`](https://rdrr.io/r/base/Random.html) makes the draws
repeatable.

## Usage

``` r
rSlicedLNormPareto(n, mu, sigma, SlicePoint, shape)

rsliced_lnorm_pareto(n, mu, sigma, SlicePoint, shape)
```

## Arguments

- n:

  The number of claim amounts; a vector longer than 1 gives as many
  amounts as its length, as in
  [`rlnorm()`](https://rdrr.io/r/stats/Lognormal.html).

- mu:

  A real number - the first parameter of the attritional Claim
  Severity's LogNormal distribution.

- sigma:

  A positive real number - the second parameter of the attritional Claim
  Severity's LogNormal distribution.

- SlicePoint:

  A positive real number - the slice point and the scale parameter of
  the tail Claim Severity's Pareto distribution. An infinite slice point
  gives the LogNormal distribution.

- shape:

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
[`rSlicedGammaPareto()`](https://netsimr.netsimanalytics.com/reference/rSlicedGammaPareto.md)

## Examples

``` r
set.seed(1)
rSlicedLNormPareto(5, 6, 1.5, 1000, 1.2)
#> [1]  157.6408  247.3118  531.3734 2476.5343  115.1870
```
