# Run the claims simulator application

Opens NetSimulator, a Shiny app for running the frequency-severity model
of
[`simulate_function`](https://netsimr.netsimanalytics.com/reference/simulate_function.md)
from a form, with charts, a report and saved settings, without writing
any code. It also simulates claims from their loss to their last
payment, for triangles whose true reserve is known.

## Usage

``` r
run_shiny_simulator()
```

## Value

A shiny app object (class `shiny.appobj`). Printing it, as happens when
`run_shiny_simulator()` is called at the console, opens the app; pass it
to [`shiny::runApp()`](https://rdrr.io/pkg/shiny/man/runApp.html) to
choose options such as the port.

## Details

A run with Multiprocessing on, or on "auto" when that is faster, starts
parallel workers for the session, one per available core: the `mc.cores`
option when it is set, otherwise
[`parallel::detectCores()`](https://rdrr.io/r/parallel/detectCores.html).
They stay running for the session's later runs and stop when it ends.
When the app is hosted for several people, as on Shiny Server, each
session has workers of its own, so set `options(mc.cores = 2)` (or
another small number) in the app's `app.R` to keep the number of R
processes in check.

## See also

[`simulate_claims`](https://netsimr.netsimanalytics.com/reference/simulate_claims.md)
and
[`simulate_function`](https://netsimr.netsimanalytics.com/reference/simulate_function.md),
which run the same model from R code.

## Examples

``` r
if (interactive()) {
  run_shiny_simulator()
}
```
