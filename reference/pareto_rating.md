# Pareto rating of an excess of loss layer

Experience rating of a layer with a Pareto distribution fitted to the
large losses: the losses above a `threshold`, brought to the money of
the rating year, give the frequency of large losses per unit of on-level
premium and the Pareto alpha; the layer's expected loss is the frequency
times the expected part of a large loss in the layer. Unlike the burning
cost it prices layers above the largest loss seen.

## Usage

``` r
pareto_rating(
  losses,
  premium,
  threshold,
  deductible,
  limit,
  inflation = 0,
  rating_year = NULL,
  development = 1,
  premium_index = 1,
  exclude = NULL,
  alpha = NULL,
  rating_premium = NULL,
  reporting_threshold = NULL
)
```

## Arguments

- losses:

  A data frame of the large losses with the columns `year` and `amount`
  (in the money of their year); other columns, such as a claim number,
  are kept (one named `index`, `indexed` or `layer`, like a column the
  function adds, with `_input` added to its name).

- premium:

  The subject premium of each year: a data frame with the columns `year`
  and `premium`, or numbers named by year. Its years are those of the
  experience; a year without losses has none in the layer.

- threshold:

  The threshold of the Pareto, in the money of the rating year: the
  losses above it, indexed, are used. At most the deductible.

- deductible, limit:

  The layer, `limit` (or `Inf`) excess of `deductible`, for each loss.

- inflation:

  An annual rate (0.05 for 5%) or index values named by year, including
  the rating year (unnamed, one per year in the order of `premium`, then
  the rating year's).

- rating_year:

  The year being priced; by default the year after the last.

- development:

  One factor for all years, one per year, or factors named by year,
  applied to each year's number of large losses. Defaults to 1.

- premium_index:

  The factor that brings each year's premium to the rating year's rates
  and exposure, as `development`. Defaults to 1.

- exclude:

  Years left out of the burning cost (they are still shown).

- alpha:

  The Pareto alpha, to use a market or selected alpha instead of the one
  estimated; NULL (the default) estimates it.

- rating_premium:

  The subject premium of the rating year; the expected layer loss is the
  burning cost times it. NULL (the default) gives no expected loss.

- reporting_threshold:

  The reporting threshold of the losses, in the money of each year, used
  for the warning; NULL (the default) for none. Indexed to the rating
  year, it should be at most the Pareto threshold: above it, the losses
  between the two are missing in that year and alpha comes out too low.

## Value

An object of class `netsimr_pareto_rating`, a list with `alpha`,
`alpha_estimated` (the estimate, also when `alpha` is given), `n` (the
losses above the threshold in the years included), `frequency` (large
losses per unit of on-level premium), `expected_count` (at the rating
premium), `layer_severity` (the expected part of a large loss in the
layer), `rate`, `expected_loss`, `alpha_interval` and `rate_interval`
(their 90% intervals, NA for those of an `alpha` given), `by_year` and
`losses` (the indexed losses above the threshold).

## Details

Alpha is estimated by maximum likelihood, corrected for its bias:
\\\hat\alpha = (n - 1) / S\\ with \\S = \sum \log(x_i / t)\\ for the
\\n\\ indexed losses \\x_i\\ above the threshold \\t\\. The price of a
layer at an alpha without bias would still be too high on average, the
more so for few losses and a high layer, as an alpha that is too low
adds more to it than one as much too high takes off. So the share of the
large losses above an amount \\y\\ is taken as \\(1 - \log(y / t) /
S)^{n - 1}\\, and 0 where that is below 0, whose average is right. It is
close to the Pareto's \\(t / y)^{\hat\alpha}\\ with many losses. An
`alpha` that is given is used as it is. The number of large losses of
each year is multiplied by its `development` factor, for the losses not
reported yet, and their total divided by the total on-level premium. The
expected part of a large loss in the layer is \\E\[\min(X, d + l)\] -
E\[\min(X, d)\]\\, the area under that share from \\d\\ to \\d + l\\,
which needs a deductible of at least the threshold.

The interval of alpha is that of the losses' logs, and the interval of
the rate allows for alpha and for the number of large losses. Neither
allows for the development, the inflation or losses that are not Pareto.
Annual aggregate terms are not applied:
[`annual_layer_loss`](https://netsimr.netsimanalytics.com/reference/annual_layer_loss.md)
does.

## References

Schmutz, M. and Doerr, R. R. (1998). The Pareto model in property
reinsurance: formulas and applications. Swiss Re.

## See also

[`burning_cost`](https://netsimr.netsimanalytics.com/reference/burning_cost.md)
and
[`technical_premium`](https://netsimr.netsimanalytics.com/reference/technical_premium.md).

Other reinsurance pricing functions:
[`annual_layer_loss()`](https://netsimr.netsimanalytics.com/reference/annual_layer_loss.md),
[`burning_cost()`](https://netsimr.netsimanalytics.com/reference/burning_cost.md),
[`credibility_weight()`](https://netsimr.netsimanalytics.com/reference/credibility_weight.md),
[`fit_mbbefd()`](https://netsimr.netsimanalytics.com/reference/fit_mbbefd.md),
[`mbbefd_curve()`](https://netsimr.netsimanalytics.com/reference/mbbefd_curve.md),
[`property_exposure_rating()`](https://netsimr.netsimanalytics.com/reference/property_exposure_rating.md),
[`simulate_destruction_rates()`](https://netsimr.netsimanalytics.com/reference/simulate_destruction_rates.md),
[`technical_premium()`](https://netsimr.netsimanalytics.com/reference/technical_premium.md)

## Examples

``` r
pareto_rating(xl_large_losses, xl_premium[, c("year", "premium")], threshold = 7.5e5,
              deductible = 1e6, limit = 4e6, inflation = 0.04,
              premium_index = setNames(xl_premium$rate_index, xl_premium$year),
              rating_premium = 60e6)
#> Pareto rating of 4,000,000 xs 1,000,000 for 2025
#>   Threshold:          750,000
#>   Losses above it:    34
#>   Alpha:              1.567 (90% interval 1.19 to 2.09)
#>   Rate:               4.474% of subject premium (90% interval 2.654 to 7.467%)
#>   Expected count:     4.17 losses above the threshold
#>   Expected layer loss: 2,684,686 
```
