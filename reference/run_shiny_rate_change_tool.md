# Run the rate change monitoring application

Opens NetRateChange, a shiny application for monitoring the rates of a
book of renewals: it splits the change of the premium into exposure,
limit, deductible and other terms, and the rate (the risk-adjusted rate
change, RARC); compares the premium charged with the technical premium;
and compares the planned loss ratios and rate changes with what
happened. The figures are shown by class, underwriter, month or any
other column, with charts, downloads and a report.

## Usage

``` r
run_shiny_rate_change_tool()
```

## Value

A shiny app object. Printing it, as happens when the function is called
at the console, opens the application; it can also be passed to
[`shiny::runApp()`](https://rdrr.io/pkg/shiny/man/runApp.html).

## See also

[`rate_change`](https://netsimr.netsimanalytics.com/reference/rate_change.md)
and
[`plan_against_actual`](https://netsimr.netsimanalytics.com/reference/plan_against_actual.md),
the functions behind the application, and the package's other
applications.

## Examples

``` r
if (interactive()) {
  run_shiny_rate_change_tool()
}
```
