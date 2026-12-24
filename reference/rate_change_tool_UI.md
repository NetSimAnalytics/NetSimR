# User interface of the Shiny rate change tool

The page of the rate change monitoring application: a welcome tab, the
renewals, their rate change, the price adequacy and the plan against
actual;
[`run_shiny_rate_change_tool`](https://netsimr.netsimanalytics.com/reference/run_shiny_rate_change_tool.md)
pairs it with `rate_change_tool_Server`. Like the package's other
applications, the page is built each time the application starts, not
when the package is installed.

## Usage

``` r
rate_change_tool_UI(request)
```

## Arguments

- request:

  The request of the browser, passed by shiny; not used.

## Value

The user interface of the application, a bslib navbar page.
