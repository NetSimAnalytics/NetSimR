# Run the data check application

Opens NetDataCheck, a shiny application that checks a listing of claims
before it is analysed: it finds values that cannot be read, claims that
are there twice, dates that cannot be right, amounts that do not add up
and classes written in several ways; makes the fixes you choose;
compares the totals with those of the ledger; and gives the clean
listing with a record of every change, and a report.

## Usage

``` r
run_shiny_data_check_tool()
```

## Value

A shiny app object. Printing it, as happens when the function is called
at the console, opens the application; it can also be passed to
[`shiny::runApp()`](https://rdrr.io/pkg/shiny/man/runApp.html).

## See also

[`check_claims`](https://netsimr.netsimanalytics.com/reference/check_claims.md)
and
[`clean_claims`](https://netsimr.netsimanalytics.com/reference/clean_claims.md),
the functions behind the application, and the package's other
applications.

## Examples

``` r
if (interactive()) {
  run_shiny_data_check_tool()
}
```
