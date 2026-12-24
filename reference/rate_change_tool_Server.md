# Server function of the rate change tool

Reads the renewals and the plan, works out the rate change and the price
adequacy with
[`rate_change`](https://netsimr.netsimanalytics.com/reference/rate_change.md)
and the plan against actual with
[`plan_against_actual`](https://netsimr.netsimanalytics.com/reference/plan_against_actual.md),
and shows them; paired with `rate_change_tool_UI` by
[`run_shiny_rate_change_tool`](https://netsimr.netsimanalytics.com/reference/run_shiny_rate_change_tool.md).

## Usage

``` r
rate_change_tool_Server(input, output, session)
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
