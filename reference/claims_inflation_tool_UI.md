# User interface of the Shiny claims inflation tool

The page of the claims inflation application: a welcome tab, the claims,
what changed their average cost, the trends and the projection;
[`run_shiny_claims_inflation_tool`](https://netsimr.netsimanalytics.com/reference/run_shiny_claims_inflation_tool.md)
pairs it with `claims_inflation_tool_Server`. Like the package's other
applications, the page is built each time the application starts, not
when the package is installed.

## Usage

``` r
claims_inflation_tool_UI(request)
```

## Arguments

- request:

  The request of the browser, passed by shiny; not used.

## Value

The user interface of the application, a bslib navbar page.
