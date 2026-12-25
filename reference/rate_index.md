# The cumulative index of the rates

Chains the rate changes of the underwriting years into an index: where
the rates stand against those of a base year, where the plans would have
taken them, and where they stand once the claims trend is allowed for.

## Usage

``` r
rate_index(results, trend = 0, base_year = NULL)
```

## Arguments

- results:

  A data frame with a row per underwriting year (and class) and the
  columns `year` and `actual_rate_change` (against the year before, 0.05
  for 5%); optionally `plan_rate_change`, `class`, and `premium`, which
  several classes need for their total. The `by_year` of
  [`plan_against_actual`](https://netsimr.netsimanalytics.com/reference/plan_against_actual.md)
  is one.

- trend:

  The claims trend a year, over the growth of the exposure: 0.04 for 4%.

- base_year:

  The year whose index is 100, by default the first. A class that starts
  later has 100 in its own first year.

## Value

A data frame with a row per class and year, and with several classes a
row per year for the `Total`: the `rate_change`, the `index`, the
`plan_index` had each year's planned rate change been achieved, and the
`real_index`, the index over the claims trend since the base year. A
real index below 100 says that the rates have not kept up with the
claims.

## Details

The index of a year is that of the year before times 1 plus its rate
change. The rate change of the total is the premium of the classes over
their premium at the year before's rates, less 1. A class without a rate
change in its first year, which may be against nothing, counts from the
year after it. After a year without a rate change there is no index.

## See also

[`plan_against_actual`](https://netsimr.netsimanalytics.com/reference/plan_against_actual.md)
and
[`rate_change`](https://netsimr.netsimanalytics.com/reference/rate_change.md).

## Examples

``` r
index <- rate_index(plan_history, trend = 0.04)
index[index$class == "Total", ]
#>    class year  rate_change    index plan_index real_index
#> 28 Total 2017 -0.027127898 100.0000   100.0000  100.00000
#> 29 Total 2018  0.004053709 100.4054   101.5328   96.54363
#> 30 Total 2019  0.036465327 104.0667   105.0765   96.21550
#> 31 Total 2020  0.086475862 113.0659   113.0077  100.51521
#> 32 Total 2021  0.115841268 126.1636   123.8351  107.84521
#> 33 Total 2022  0.074191089 135.5239   133.7323  111.39074
#> 34 Total 2023  0.047740983 141.9939   141.1288  112.21985
#> 35 Total 2024  0.004762195 142.6701   144.2341  108.41756
#> 36 Total 2025 -0.011304762 141.0573   145.1516  103.06916
```
