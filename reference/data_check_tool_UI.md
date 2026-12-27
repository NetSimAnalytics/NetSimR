# User interface of the Shiny data check tool

The page of the data check application: a welcome tab, the data, the
problems found in it, their fixes and the clean data;
[`run_shiny_data_check_tool`](https://netsimr.netsimanalytics.com/reference/run_shiny_data_check_tool.md)
pairs it with `data_check_tool_Server`. Like the package's other
applications, the page is built each time the application starts, not
when the package is installed.

## Usage

``` r
data_check_tool_UI(request)
```

## Arguments

- request:

  The request of the browser, passed by shiny; not used.

## Value

The user interface of the application, a bslib navbar page.
