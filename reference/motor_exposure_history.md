# The exposure and the development of nine years of motor claims

The vehicle years of the book of
[`motor_claims_history`](https://netsimr.netsimanalytics.com/reference/motor_claims_history.md),
and what is still to come of its latest years, as
[`claims_inflation`](https://netsimr.netsimanalytics.com/reference/claims_inflation.md)
takes them.

## Usage

``` r
motor_exposure_history
```

## Format

A data frame with a row per year and 4 columns:

- period:

  the year, 2017 to 2025;

- exposure:

  the vehicle years;

- count_factor:

  the ultimate number of claims over the number reported so far;

- amount_factor:

  the ultimate average cost over that so far.

## Examples

``` r
motor_exposure_history
#>   period exposure count_factor amount_factor
#> 1   2017     5200         1.00          1.00
#> 2   2018     5400         1.00          1.00
#> 3   2019     5700         1.00          1.00
#> 4   2020     5900         1.00          1.00
#> 5   2021     6000         1.00          1.00
#> 6   2022     6300         1.00          1.00
#> 7   2023     6700         1.00          1.01
#> 8   2024     7000         1.01          1.03
#> 9   2025     7200         1.06          1.09
```
