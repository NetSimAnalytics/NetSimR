# Server function of the claims inflation tool

Reads the claims and the figures of their periods, works out what
changed the average cost and the trends with
[`claims_inflation`](https://netsimr.netsimanalytics.com/reference/claims_inflation.md)
and the periods to come with
[`project_claims`](https://netsimr.netsimanalytics.com/reference/project_claims.md),
and shows them; paired with `claims_inflation_tool_UI` by
[`run_shiny_claims_inflation_tool`](https://netsimr.netsimanalytics.com/reference/run_shiny_claims_inflation_tool.md).

## Usage

``` r
claims_inflation_tool_Server(input, output, session)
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
