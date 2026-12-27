# Server function of the data check tool

Reads the claims, checks them with
[`check_claims`](https://netsimr.netsimanalytics.com/reference/check_claims.md),
makes the fixes chosen with
[`clean_claims`](https://netsimr.netsimanalytics.com/reference/clean_claims.md),
and shows them; paired with `data_check_tool_UI` by
[`run_shiny_data_check_tool`](https://netsimr.netsimanalytics.com/reference/run_shiny_data_check_tool.md).

## Usage

``` r
data_check_tool_Server(input, output, session)
```

## Arguments

- input:

  Input for the server function.

- output:

  Output for the server function.

- session:

  Session for the server function.

## Value

Called by shiny for its side effects, the outputs and observers of a
session; the value is not used.
