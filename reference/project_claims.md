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

  The change a year of the frequency and of the costs, as shares, such
  as 0.05; NULL for the trends measured.

- exposure_growth:

  The change of the exposure a year, as a share.

- mix_trend:

  Whether the mix goes on changing as it did: with FALSE it stays that
  of the latest period, and with TRUE its cost at constant prices
  follows its own trend.

- level:

  The level of the intervals.

## Value

An object of class `netsimr_claims_projection`, a list with `projection`
(a row per period: its exposure, frequency, claims, average cost and
claims cost, with the lower and upper ends of the intervals), the trends
used and `level`. Without exposure, it has the average cost only.

## Details

The frequency starts from the level of its line at the latest period,
not from the latest figure, which may be a good or a bad one; and so
does the index of inflation, at the latest period's mix of claims. The
large losses per claim are the average of the periods used, each brought
to the latest prices with the inflation. The exposure is that of the
same period of the latest year, of the periods the trends use, so a
period left out as unfinished does not count.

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
#>    2026    685        3,345   2,292,252 1,926,714 2,727,141
#>    2027    674        3,553   2,395,010 1,997,437 2,871,716
#>    2028    663        3,773   2,502,373 2,068,656 3,027,023
#> 
#> From and To: the 80% interval of the claims cost
# with an inflation of your own, and 2% more vehicles a year
project_claims(x, periods = 3, inflation = 0.04, exposure_growth = 0.02)
#> Projected claims, with inflation of 4.0% a year and a frequency trend of -1.6%
#> 
#>  Period Claims Average cost Claims cost      From        To
#>    2026    699        3,030   2,117,307 1,756,839 2,551,734
#>    2027    701        3,151   2,209,813 1,825,822 2,674,562
#>    2028    704        3,277   2,306,362 1,896,172 2,805,286
#> 
#> From and To: the 80% interval of the claims cost
```
