# Run the reinsurance pricing application

Opens NetTreaty, a shiny application for pricing an excess of loss
layer: it rates the layer on its loss experience, with the burning cost
and a Pareto model of the large losses, and on its exposure, with a risk
profile and an MBBEFD exposure curve (property) or a claim size
distribution (casualty), blends the two with a credibility weight, and
gives the technical premium, with reinstatements, rate on line and
payback. It also compares reinsurance programmes, prices an occurrence
layer on a catastrophe model's losses, and sets the premiums quoted at a
renewal against the technical ones.

## Usage

``` r
run_shiny_reinsurance_pricing_tool()
```

## Value

A shiny app object. Printing it, as happens when the function is called
at the console, opens the application; it can also be passed to
[`shiny::runApp()`](https://rdrr.io/pkg/shiny/man/runApp.html).

## See also

[`burning_cost`](https://netsimr.netsimanalytics.com/reference/burning_cost.md),
[`pareto_rating`](https://netsimr.netsimanalytics.com/reference/pareto_rating.md),
[`property_exposure_rating`](https://netsimr.netsimanalytics.com/reference/property_exposure_rating.md),
[`casualty_exposure_rating`](https://netsimr.netsimanalytics.com/reference/property_exposure_rating.md)
and
[`technical_premium`](https://netsimr.netsimanalytics.com/reference/technical_premium.md),
the methods of the application;
[`compare_reinsurance`](https://netsimr.netsimanalytics.com/reference/compare_reinsurance.md),
[`cat_layer`](https://netsimr.netsimanalytics.com/reference/cat_layer.md)
and
[`compare_quotes`](https://netsimr.netsimanalytics.com/reference/compare_quotes.md),
those of its other tabs; and the package's other applications.

## Examples

``` r
if (interactive()) {
  run_shiny_reinsurance_pricing_tool()
}
```
