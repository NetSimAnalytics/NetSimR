# Planned and actual loss ratios of three classes

The planned and actual loss ratios and rate changes of nine underwriting
years of three classes, made up for the example of
[`plan_against_actual`](https://netsimr.netsimanalytics.com/reference/plan_against_actual.md)
and of the rate change tool. The script that made it is in the package's
source, under data-raw.

## Usage

``` r
plan_history
```

## Format

A data frame with 27 rows, one per class and year, and 7 columns:

- year:

  the underwriting year, 2017 to 2025;

- class:

  Property, Liability or Cyber;

- premium:

  the premium of the year;

- plan_loss_ratio, actual_loss_ratio:

  the loss ratio planned and the current ultimate one;

- plan_rate_change, actual_rate_change:

  the rate change planned and achieved, against the year before.

## Examples

``` r
head(plan_history)
#>   year    class premium plan_loss_ratio actual_loss_ratio plan_rate_change
#> 1 2017 Property 3.8e+07            0.56              0.71             0.00
#> 2 2018 Property 3.9e+07            0.56              0.63             0.02
#> 3 2019 Property 4.1e+07            0.57              0.58             0.04
#> 4 2020 Property 4.5e+07            0.56              0.62             0.08
#> 5 2021 Property 5.0e+07            0.54              0.55             0.08
#> 6 2022 Property 5.4e+07            0.53              0.57             0.06
#>   actual_rate_change
#> 1              -0.03
#> 2               0.01
#> 3               0.05
#> 4               0.09
#> 5               0.09
#> 6               0.05
```
