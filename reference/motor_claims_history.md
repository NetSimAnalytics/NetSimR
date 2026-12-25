# Nine years of simulated motor claims

5,490 simulated claims of a book of cars, 2017 to 2025: the example of
[`claims_inflation`](https://netsimr.netsimanalytics.com/reference/claims_inflation.md)
and of the claims inflation tool. The prices rise by 4% to 7% a year, by
type; windscreen claims become fewer, and there are fewer claims of
every type in 2020. Nothing in it comes from a real book. The script
that made it is in the package's source, under data-raw.

## Usage

``` r
motor_claims_history
```

## Format

A data frame with a row per claim and 5 columns:

- claim:

  the claim's identifier;

- accident_date:

  when it happened;

- type:

  Accidental damage, Windscreen, Third party damage, Injury or Theft;

- region:

  North, South, East or West;

- incurred:

  its cost so far, paid and reserved.

## See also

[`motor_exposure_history`](https://netsimr.netsimanalytics.com/reference/motor_exposure_history.md)
for the exposure of the years, and
[`run_shiny_claims_inflation_tool`](https://netsimr.netsimanalytics.com/reference/run_shiny_claims_inflation_tool.md).

## Examples

``` r
table(motor_claims_history$type)
#> 
#>  Accidental damage             Injury              Theft Third party damage 
#>               2174                356                280               1443 
#>         Windscreen 
#>               1237 
```
