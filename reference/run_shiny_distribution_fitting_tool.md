# Run the distribution fitting application

Opens NetDisFit, a shiny application that fits frequency and severity
distributions to an uploaded claims file, compares them with the data,
and splices Pareto tails onto a LogNormal body or fits a piecewise
Pareto at chosen slicing points, ready for the NetSimR simulator. It
also fits an MBBEFD exposure curve to property losses with their sums
insured.

## Usage

``` r
run_shiny_distribution_fitting_tool()
```

## Value

A shiny app object. Printing it, as happens when the function is called
at the console, opens the application; it can also be passed to
[`shiny::runApp()`](https://rdrr.io/pkg/shiny/man/runApp.html).

## See also

[`run_shiny_simulator`](https://netsimr.netsimanalytics.com/reference/run_shiny_simulator.md)
and
[`run_shiny_glm_fitting_tool`](https://netsimr.netsimanalytics.com/reference/run_shiny_glm_fitting_tool.md),
two of the package's other applications;
[`SlicedLNormParetoMean`](https://netsimr.netsimanalytics.com/reference/SlicedLNormParetoMean.md)
and
[`SlicedLNormParetoCappedMean`](https://netsimr.netsimanalytics.com/reference/SlicedLNormParetoCappedMean.md)
for the means of a LogNormal body with one Pareto tail, as the tool fits
it, and
[`fit_mbbefd`](https://netsimr.netsimanalytics.com/reference/fit_mbbefd.md)
for the exposure curves of its Exposure curve tab.

## Examples

``` r
if (interactive()) {
  run_shiny_distribution_fitting_tool()
}
```
