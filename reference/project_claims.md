# The cost of the claims of the periods to come

Projects the number of claims, their average cost and their total cost
with the trends of
[`claims_inflation`](https://netsimr.netsimanalytics.com/reference/claims_inflation.md),
or with your own.

## Usage

``` r
project_claims(
  x,
  periods = 3,
  frequency_trend = NULL,
  inflation = NULL,
  exposure_growth = 0,
  mix_trend = FALSE,
  level = 0.8
)
```

## Arguments

- x:

  The result of
  [`claims_inflation`](https://netsimr.netsimanalytics.com/reference/claims_inflation.md).
  The number of claims needs the exposure of its periods.

- periods:

  The number of periods to project.

- frequency_trend, inflation:

  The change a year of the frequency and of the costs from the latest
  period on, as shares, such as 0.05; NULL for the trends measured. The
  level they start from is that of the trends measured.

- exposure_growth:

  The change of the exposure a year, as a share.

- mix_trend:

  Whether the mix goes on changing as it did: with FALSE it stays that
  of the latest year, and with TRUE its cost at constant prices follows
  its own trend.

- level:

  The level of the intervals.

## Value

An object of class `netsimr_claims_projection`, a list with `projection`
(a row per period: its exposure, frequency, claims, average cost and
claims cost, with the lower and upper ends of the intervals), the trends
used, those `measured` and `level`. Without exposure, it has the average
cost only.

## Details

The frequency starts from the level of its line at the latest period,
not from the latest figure, which may be a good or a bad one; and so
does the index of inflation, at the mix of claims of the latest year;
with halves or quarters each season keeps its own mix. The line is of
logs, whose middle is below the average cost: the average is raised by
what the periods show of that. The large losses per claim are the
average of the periods used, each brought to the latest prices with the
inflation. The exposure is that of the same period of the latest year,
of the periods the trends use, so a period left out as unfinished does
not count.

The intervals are of a period's figure: they allow for the uncertainty
of the lines, for that of the average large losses, for how far single
periods fall from them, and for the mix. They do not allow for a trend
that changes, for your own trends being wrong, or for errors in the
development factors.

## See also

[`claims_inflation`](https://netsimr.netsimanalytics.com/reference/claims_inflation.md).

## Examples

``` r
claims <- data.frame(date = motor_claims_history$accident_date,
                     amount = motor_claims_history$incurred,
                     type = motor_claims_history$type)
x <- claims_inflation(claims, motor_exposure_history, large_loss = 50000,
                      threshold_trend = 0.05, exclude = "2020")
project_claims(x, periods = 3)
#> Projected claims, with inflation of 6.2% a year and a frequency trend of -1.6%
#> 
#>  Period Claims Average cost Claims cost      From        To
#>    2026    685        3,350   2,295,478 1,926,732 2,727,116
#>    2027    674        3,558   2,398,380 1,997,454 2,871,691
#>    2028    663        3,778   2,505,895 2,068,673 3,026,999
#> 
#> From and To: the 80% interval of the claims cost
# with an inflation of your own, and 2% more vehicles a year
project_claims(x, periods = 3, inflation = 0.04, exposure_growth = 0.02)
#> Projected claims, with inflation of 4.0% a year and a frequency trend of -1.6%
#> 
#>  Period Claims Average cost Claims cost      From        To
#>    2026    699        3,281   2,292,980 1,930,083 2,716,459
#>    2027    701        3,412   2,393,162 2,005,103 2,848,302
#>    2028    704        3,549   2,497,721 2,081,483 2,988,777
#> 
#> From and To: the 80% interval of the claims cost
```
