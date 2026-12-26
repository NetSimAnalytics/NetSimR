# Fit an MBBEFD exposure curve to losses

Fits the MBBEFD distribution of Bernegger to destruction rates (each
loss as a share of its risk's sum insured or maximum possible loss) by
maximum likelihood, with a point mass at 1 for total losses, and gives
the exposure curve that
[`property_exposure_rating`](https://netsimr.netsimanalytics.com/reference/property_exposure_rating.md)
rates layers with.

## Usage

``` r
fit_mbbefd(
  x,
  truncation = 0,
  censored = FALSE,
  boot = 0,
  seed = NULL,
  parallel = "auto",
  workers = NULL
)

# S3 method for class 'netsimr_mbbefd_fit'
print(x, ...)
```

## Arguments

- x:

  The destruction rates: losses over their sums insured, above 0. Rates
  above 1 are taken as total losses (1), with a warning.

- truncation:

  The reporting threshold of each loss as a share of its sum insured (0,
  the default, for none): one for all losses or one each.

- censored:

  Whether each loss is censored at its rate (paid at a policy limit
  below the sum insured): one for all losses or one each.

- boot:

  The number of bootstrap samples for the band of the curve (0, the
  default, for none).

- seed:

  A seed for the bootstrap, or `NULL`.

- parallel:

  "auto" (the default) to share the bootstrap samples between worker
  processes when that is expected to be at least a quarter faster, which
  takes thousands of losses; TRUE to do so always, or FALSE to fit them
  all in this session. The results are the same either way.

- workers:

  The workers of a parallel run, as for
  [`optimise_reinsurance`](https://netsimr.netsimanalytics.com/reference/optimise_reinsurance.md).

- ...:

  Not used.

## Value

An object of class `netsimr_mbbefd_fit`: a list with `b`, `g`, their
standard errors `se`, `total_loss_probability`, `loglik`, `aic`, `n` and
`total_losses`; `swiss_re`, the Swiss Re curve of the best \\c\\ (`c`,
`b`, `g`, `loglik`, `aic`); `curve`, the fitted exposure curve as a
function of the deductible's share; `empirical`, the empirical exposure
curve; `boot`, the bootstrap fits' b and g; `band(d, level)`, the
bootstrap band of the curve at `d` (`level` 0.9 by default); and
`converged`, FALSE when the losses do not determine b and g, as few
losses without a total one may not: use `swiss_re` then.

## Details

The destruction rates \\x\\ have the distribution function \\F(x) = 1 -
(1 - b) / ((g - 1) b^{1 - x} + 1 - gb)\\ below 1, and a total loss (\\x
= 1\\) has probability \\1/g\\. Its exposure curve, the share of the
expected loss below a deductible of \\d\\ times the sum insured, is
[`mbbefd_curve`](https://netsimr.netsimanalytics.com/reference/mbbefd_curve.md)`(d, b, g)`.

A loss only reported above a threshold (a deductible, or a reporting
limit) is *truncated*: give the threshold as a share of the sum insured
in `truncation`, and the likelihood is that of the losses above it. A
loss paid at a policy limit below the sum insured is *censored*: the
damage was at least that much. Give its rate at the limit and
`censored = TRUE`.

The fit starts from the best of the Swiss Re curves and maximises the
likelihood over \\\log b\\ and \\\log(g - 1)\\; the standard errors come
from the Hessian. The Swiss Re curve of the best \\c\\ is fitted too,
for comparison. A bootstrap (resampling the losses) gives the spread of
the fitted curve: with a few hundred losses it is wide, which matters
for the layers rated with it.

The empirical exposure curve, the losses limited to \\d\\ over their
total, is the curve of the data without a model; with truncated or
censored losses it is biased, and only a guide.

## References

Bernegger, S. (1997). The Swiss Re exposure curves and the MBBEFD
distribution class. ASTIN Bulletin 27(1), 99-111.

Dutang, C., Gesmann, M. and Spedicato, G. (2023). Exposure rating,
destruction rate models and the mbbefd package. R package vignette.

## See also

[`mbbefd_curve`](https://netsimr.netsimanalytics.com/reference/mbbefd_curve.md),
[`property_exposure_rating`](https://netsimr.netsimanalytics.com/reference/property_exposure_rating.md).

Other reinsurance pricing functions:
[`annual_layer_loss()`](https://netsimr.netsimanalytics.com/reference/annual_layer_loss.md),
[`burning_cost()`](https://netsimr.netsimanalytics.com/reference/burning_cost.md),
[`credibility_weight()`](https://netsimr.netsimanalytics.com/reference/credibility_weight.md),
[`mbbefd_curve()`](https://netsimr.netsimanalytics.com/reference/mbbefd_curve.md),
[`pareto_rating()`](https://netsimr.netsimanalytics.com/reference/pareto_rating.md),
[`property_exposure_rating()`](https://netsimr.netsimanalytics.com/reference/property_exposure_rating.md),
[`simulate_destruction_rates()`](https://netsimr.netsimanalytics.com/reference/simulate_destruction_rates.md),
[`technical_premium()`](https://netsimr.netsimanalytics.com/reference/technical_premium.md)

## Examples

``` r
# destruction rates of 400 losses from the Swiss Re Y3 curve
set.seed(1)
x <- simulate_destruction_rates(400, "Y3")
fit <- fit_mbbefd(x, boot = 100, seed = 1)
fit
#> MBBEFD exposure curve fitted to 400 losses (14 total, 0 censored, 0 truncated)
#> 
#> b = 5.31 (se 3.84)   g = 27.88 (se 7.17) 
#> Probability of a total loss: 0.0359   log likelihood: 801.364   AIC: -1598.73 
#> Best Swiss Re curve: c = 3.03 (b = 3.559, g = 31.93), AIC -1600.41
#> 
#> Exposure curve at 0.05, 0.1, 0.2, 0.5: 0.276, 0.395, 0.535, 0.764
#> 90% bootstrap band: 0.246-0.320, 0.357-0.455, 0.491-0.606, 0.726-0.824 
fit$curve(c(0.1, 0.5))
#> [1] 0.3949766 0.7639175
fit$band(c(0.1, 0.5))
#>     d       low      high
#> 1 0.1 0.3574823 0.4549136
#> 2 0.5 0.7261025 0.8238797

# rate a layer with the fitted curve
property_exposure_rating(xl_property_profile, deductible = 2e6, limit = 8e6,
                         curve = c(b = fit$b, g = fit$g), loss_ratio = 0.55)$rate
#> [1] 0.04240933
```
