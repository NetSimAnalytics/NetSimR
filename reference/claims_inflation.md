# Claims inflation: what changed the average cost of a claim, and the trends

Splits the change in the average cost of claims from period to period
into inflation, the mix of the types of claim and the large losses, and
measures the trends a year of the frequency, of the inflation and of the
cost of claims, each with its interval. The average cost alone misleads:
it rises when there are fewer small claims, and jumps with one large
loss, without any inflation.

## Usage

``` r
claims_inflation(
  claims,
  periods = NULL,
  period = c("year", "half", "quarter"),
  large_loss = NULL,
  threshold_trend = 0,
  trend_periods = NULL,
  exclude = NULL,
  level = 0.9,
  span = NULL
)
```

## Arguments

- claims:

  A data frame with a row per claim and the columns `date` (when it
  happened: dates, or whole years with periods of a year), `amount` (its
  cost, such as the incurred amount) and, optional, `type` (the type of
  claim, such as the peril or the cover). Claims without a date or an
  amount, and those of 0 or less, are left out.

- periods:

  A data frame with a row per period, for those there are figures for,
  and the columns `period` (written as in the results: 2024, 2024 H1 or
  2024 Q1) and any of `exposure` (such as the vehicle years, for the
  frequency), `count_factor` (the ultimate number of claims over the
  number reported so far) and `amount_factor` (the ultimate average cost
  over that so far). NULL for none.

- period:

  The length of a period: `"year"`, `"half"` or `"quarter"`. With halves
  and quarters, the trends allow for the seasons when there are enough
  periods.

- large_loss:

  An amount: what a claim costs above it is the large losses, at the
  level of prices of the latest period. NULL for none.

- threshold_trend:

  The change of `large_loss` a year, as a share: about the inflation
  itself. A threshold that stays the same as the costs rise moves
  inflation to the large losses.

- trend_periods:

  The number of the latest periods the trends are measured on; NULL for
  all.

- exclude:

  The periods the trends leave out, such as a year of lockdowns or an
  unfinished one.

- level:

  The level of the intervals of the trends.

- span:

  The first and the last period, such as `c("2016", "2025")`, when there
  are periods without claims before the first claim or after the last
  one: they count in the frequency, and the periods to come start after
  the last of them. NULL for those of the claims.

## Value

An object of class `netsimr_claims_inflation`, a list with `periods` (a
row per period: its claims, reported and ultimate, exposure, frequency,
average cost, the part below the threshold and the large losses per
claim, the cost per unit of exposure, the index of inflation, the cost
of the mix at constant prices, the inflation on the period before, and
whether the trends use it), `steps` (the change of the average cost from
the period before in its three parts), `trends` (the trends a year with
their intervals), `types` (the claims, costs and inflation of each
type), `sizes` (the trends of the small and the large claims: the
quantiles of the amounts), `windows` (the trends on fewer of the latest
periods), `left_out`, `unfinished` (the last period and the date of its
last claim, when it seems to have only begun) and the settings.

## Details

The index of inflation is that of Geary and Khamis for prices. Each type
of claim has a price, its average cost below the threshold over all
periods, each period at its index; and each period's index is its cost
over what its claims would cost at those prices. It is 1 in the latest
period. It does not change with the mix, and, unlike a chain of the
changes from one period to the next, it does not drift when there are
few claims.

A period's average cost is its index times the cost of its mix at those
prices, and the cost above the threshold per claim. The change between
two periods is the change of each, at the average of the two periods'
other one: the inflation, the mix and the large losses add up to it.

The trends of the costs are straight lines through the logs, weighted by
the number of claims. That of the frequency is of the numbers of claims
(a quasi-Poisson model), so that a period without claims counts too. The
interval of a trend is that of the line, with Student's distribution: it
is wide when there are few periods, or when they do not follow a line.

The latest periods are not finished: more claims are reported and their
costs change. Give their development factors, such as those of a
triangle of numbers and of average costs, or leave them out. A last
period whose claims stop well before its end is pointed out:
`unfinished` of the result has it.

The factor of a period's costs is the same for all its types. Where one
type develops more than the others, the trends of the types lean to the
average, and that of all claims stands.

## See also

[`project_claims`](https://netsimr.netsimanalytics.com/reference/project_claims.md)
for the cost of the periods to come,
[`claims_triangle`](https://netsimr.netsimanalytics.com/reference/claims_triangle.md)
for a triangle from a listing, and
[`run_shiny_claims_inflation_tool`](https://netsimr.netsimanalytics.com/reference/run_shiny_claims_inflation_tool.md).

## Examples

``` r
claims <- data.frame(date = motor_claims_history$accident_date,
                     amount = motor_claims_history$incurred,
                     type = motor_claims_history$type)
x <- claims_inflation(claims, motor_exposure_history, large_loss = 50000,
                      threshold_trend = 0.05, exclude = "2020")
x
#> 5,490 claims, 2017 to 2025
#> 
#> Average cost from 1,715 to 3,142: inflation 1,098, mix 341.81, large losses -13.57
#> 
#> Trends a year, with their 90% intervals
#>              Trend  From    To
#> Frequency    -1.6% -3.3% +0.1%
#> Inflation    +6.2% +4.8% +7.6%
#> Average cost +6.9% +4.2% +9.6%
#> Claims cost  +5.1% +3.7% +6.6%
x$steps
#>   period     from inflation        mix large_losses       to
#> 1   2018 1715.078  64.16768  109.47315     96.07095 1984.790
#> 2   2019 1984.790 -36.77208   20.45607    -99.58637 1868.888
#> 3   2020 1868.888  92.91781   23.91720    -10.05325 1975.670
#> 4   2021 1975.670 386.15553  115.50049    151.19887 2628.524
#> 5   2022 2628.524 314.54431   13.35071    -88.84632 2867.573
#> 6   2023 2867.573 -66.68451 -166.04556    -62.35254 2572.491
#> 7   2024 2572.491  18.01616  -77.16534      0.00000 2513.341
#> 8   2025 2513.341 363.24902  265.11162      0.00000 3141.702
project_claims(x, periods = 3)
#> Projected claims, with inflation of 6.2% a year and a frequency trend of -1.6%
#> 
#>  Period Claims Average cost Claims cost      From        To
#>    2026    685        3,350   2,295,478 1,926,732 2,727,116
#>    2027    674        3,558   2,398,380 1,997,454 2,871,691
#>    2028    663        3,778   2,505,895 2,068,673 3,026,999
#> 
#> From and To: the 80% interval of the claims cost
```
