# Run the claims inflation application

Opens NetInflation, a shiny application for the trends of claims: it
splits the change of the average cost of a claim into inflation, the mix
of the types of claim and the large losses; measures the trends of the
frequency and of the cost, by type and by size, with their intervals;
and projects the cost of the periods to come. The trends go to the
reserving, reinsurance pricing and rate change tools as settings files.

## Usage

``` r
run_shiny_claims_inflation_tool()
```

## Value

A shiny app object. Printing it, as happens when the function is called
at the console, opens the application; it can also be passed to
[`shiny::runApp()`](https://rdrr.io/pkg/shiny/man/runApp.html).

## See also

[`claims_inflation`](https://netsimr.netsimanalytics.com/reference/claims_inflation.md)
and
[`project_claims`](https://netsimr.netsimanalytics.com/reference/project_claims.md),
the functions behind the application, and the package's other
applications.

## Examples

``` r
if (interactive()) {
  run_shiny_claims_inflation_tool()
}
```
