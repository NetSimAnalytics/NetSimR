# The annual terms of a layer on its Pareto or exposure rating

The Pareto and the exposure rates are the expected loss of a layer
before its annual aggregate deductible and the limit of its
reinstatements. This works out the distribution of the layer's losses in
a year from such a rating, and the rate after those terms.

## Usage

``` r
annual_layer_loss(
  rating,
  aggregate_deductible = 0,
  aggregate_limit = Inf,
  rating_premium = NULL
)
```

## Arguments

- rating:

  The result of
  [`pareto_rating`](https://netsimr.netsimanalytics.com/reference/pareto_rating.md),
  [`property_exposure_rating`](https://netsimr.netsimanalytics.com/reference/property_exposure_rating.md)
  or
  [`casualty_exposure_rating`](https://netsimr.netsimanalytics.com/reference/property_exposure_rating.md).

- aggregate_deductible, aggregate_limit:

  The annual aggregate deductible and limit of the layer's losses, as in
  [`burning_cost`](https://netsimr.netsimanalytics.com/reference/burning_cost.md):
  the aggregate limit is often the limit times one plus the number of
  reinstatements.

- rating_premium:

  The subject premium of the year rated, which sets how many losses to
  expect. By default that of the Pareto rating, or the premium of the
  risk profile.

## Value

An object of class `netsimr_annual_layer`, a list with the `rate` and
the `expected_loss` after the annual terms; `rate_before` and
`expected_loss_before`; `expected_count`, the losses that reach the
layer in a year; `p_zero`, the probability of a year without a loss to
pay; `reinstated`, the expected reinstated cover as a share of the
limit, for the `used` of
[`technical_premium`](https://netsimr.netsimanalytics.com/reference/technical_premium.md);
`distribution`, a data frame of the year's loss before the annual terms
and its probabilities; and the terms.

## Details

The losses are taken to come one by one at a constant rate (a Poisson
number a year). The Pareto rating gives their number and sizes as they
are. An exposure rating gives them too: the expected loss of a band with
sum insured \\M\\ and exposure curve \\G\\ comes from losses that pass
an amount \\y\\ at the rate of \\E \\ G'(y / M) / M\\ a year, for \\E\\
the band's expected loss, and those of a policy limit \\P\\ at \\E \\
S(y) / LEV(P)\\, for \\S\\ the probability that a claim is above \\y\\.
The distribution of the year's total follows by the fast Fourier
transform, as in
[`aggregate_distribution`](https://netsimr.netsimanalytics.com/reference/aggregate_distribution.md).

Losses that come together, such as those of one event or in bad years,
make the total vary more than this, so that more of it is above an
annual limit.

## See also

[`burning_cost`](https://netsimr.netsimanalytics.com/reference/burning_cost.md),
which applies the annual terms to each past year.

Other reinsurance pricing functions:
[`burning_cost()`](https://netsimr.netsimanalytics.com/reference/burning_cost.md),
[`credibility_weight()`](https://netsimr.netsimanalytics.com/reference/credibility_weight.md),
[`fit_mbbefd()`](https://netsimr.netsimanalytics.com/reference/fit_mbbefd.md),
[`mbbefd_curve()`](https://netsimr.netsimanalytics.com/reference/mbbefd_curve.md),
[`pareto_rating()`](https://netsimr.netsimanalytics.com/reference/pareto_rating.md),
[`property_exposure_rating()`](https://netsimr.netsimanalytics.com/reference/property_exposure_rating.md),
[`simulate_destruction_rates()`](https://netsimr.netsimanalytics.com/reference/simulate_destruction_rates.md),
[`technical_premium()`](https://netsimr.netsimanalytics.com/reference/technical_premium.md)

## Examples

``` r
rating <- property_exposure_rating(xl_property_profile, deductible = 1e6, limit = 4e6,
                                   curve = "Y3", loss_ratio = 0.55)
# one reinstatement, and an annual aggregate deductible of 2m
annual_layer_loss(rating, aggregate_deductible = 2e6, aggregate_limit = 8e6)
#> Annual terms of 4,000,000 xs 1,000,000
#>   Aggregate deductible: 2,000,000
#>   Aggregate limit:      8,000,000
#>   Losses to the layer:  3.04 a year
#>   Expected layer loss:  2,021,020 (3,705,907 before the annual terms)
#>   Rate:                 3.532% of subject premium
```
