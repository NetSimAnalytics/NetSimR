# Reserves from claim counts and average costs

Projects the number of claims and their average cost separately, with
claims inflation, in place of the total amounts of the chain ladder. It
suits a portfolio whose mix or volume moves, or whose inflation has
changed, and shows what the reserve assumes of each claim.

## Usage

``` r
average_cost_reserve(
  counts,
  amounts,
  method = c("payments per claim", "average cost"),
  past = 0,
  future = if (length(past) == 1) past else 0,
  average = c("volume", "simple"),
  periods = NULL,
  tail = 1,
  counts_tail = 1,
  tail_payments = NULL
)
```

## Arguments

- counts:

  The triangle of cumulative claim numbers, with the origins and
  development periods of `amounts`: reported claims, or settled claims
  (with their payments in `amounts`).

- amounts:

  The triangle of cumulative claims, paid ones for inflation to apply to
  the period of each payment.

- method:

  `"payments per claim"` (the default) or `"average cost"`.

- past, future:

  The claims inflation, as for
  [`inflation_adjusted_chain_ladder`](https://netsimr.netsimanalytics.com/reference/inflation_adjusted_chain_ladder.md).

- average:

  How the payments per claim, or the development factors of the average
  cost, are averaged over the origins: `"volume"` (the default) or
  `"simple"`.

- periods:

  The number of latest calendar periods to average over, or `NULL` (the
  default) for all.

- tail, counts_tail:

  The tail factors of the amounts and of the numbers of claims.

- tail_payments:

  When the tail is paid, as for
  [`inflation_adjusted_chain_ladder`](https://netsimr.netsimanalytics.com/reference/inflation_adjusted_chain_ladder.md).
  By default as an exponential curve through the development factors
  falls, as the tail is a factor.

## Value

An object of class `netsimr_reserve`: a list with `by_origin`, a data
frame with each origin's latest claims, claims reported and ultimate
number of claims, ultimate, IBNR, the IBNR in today's money, the cost of
future inflation, and the ultimate cost per claim; `total`; `per_claim`,
the payments per claim (or average cost) by origin and development
period in today's money; `averages`, the average of each development
period (or its factor); `counts`, the chain ladder of the counts; the
inflation used; `tail_payments`, the shares of the tail paid in each
period after the triangle's last; and `notes`.

## Details

The ultimate number of claims of each origin is the chain ladder's of
`counts`. The payments are first brought to the money of the latest
calendar period by `past` inflation, and the future ones are inflated by
`future`, as in
[`inflation_adjusted_chain_ladder`](https://netsimr.netsimanalytics.com/reference/inflation_adjusted_chain_ladder.md).
Then, by `method`:

- `"payments per claim"`:

  The payments of each development period per ultimate claim, averaged
  over the origins that have it, are paid on the ultimate claims of the
  later origins (payments per claim incurred). What an origin has paid
  so far does not change what it is still expected to pay, so a year
  whose payments ran early or late is not projected in proportion.

- `"average cost"`:

  The cumulative payments per claim to date are developed by the chain
  ladder, and multiplied by the ultimate number of claims. With no
  inflation, counts that are fully reported at once and simple averages,
  this is the chain ladder with simple averages.

## See also

[`chain_ladder`](https://netsimr.netsimanalytics.com/reference/chain_ladder.md),
[`simulate_claim_histories`](https://netsimr.netsimanalytics.com/reference/simulate_claim_histories.md)
for triangles of numbers and amounts, and
[`claims_triangle`](https://netsimr.netsimanalytics.com/reference/claims_triangle.md).

## Examples

``` r
claims <- simulate_claim_histories(years = 8, claims = 300, inflation = 0.04, seed = 1)
average_cost_reserve(claims$counts, claims$paid, past = 0.04)
#> Payments per claim 
#> 
#>  origin     latest claims ultimate_claims   ultimate      ibnr ibnr_today
#>    2016  1,913,137    289             289  1,913,137         0          0
#>    2017  2,457,173    323             323  2,457,173         0          0
#>    2018  2,339,861    322             322  2,347,336     7,476      7,188
#>    2019  2,142,883    307             307  2,179,527    36,643     34,960
#>    2020  2,259,509    273             273  2,408,822   149,313    142,073
#>    2021  1,975,029    308             310  2,426,103   451,074    425,513
#>    2022  1,873,121    304             314  2,967,004 1,093,884  1,025,897
#>    2023    383,877    195             312  2,845,439 2,461,563  2,299,419
#>   Total 15,344,589  2,321           2,449 19,544,541 4,199,952  3,935,051
#>  future_inflation cost_per_claim
#>                 0          6,620
#>                 0          7,607
#>               288          7,290
#>             1,683          7,099
#>             7,240          8,824
#>            25,560          7,835
#>            67,987          9,451
#>           162,144          9,134
#>           264,902          7,980
average_cost_reserve(claims$counts, claims$paid, "average cost", past = 0.04)$total[["ibnr"]]
#> [1] 4476068
# the reserve that turned out to be needed
sum(claims$by_origin$ultimate - claims$by_origin$paid)
#> [1] 4005398
```
