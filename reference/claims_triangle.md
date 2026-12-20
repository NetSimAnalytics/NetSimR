# Build claims triangles from a dated claims listing

Makes the triangle of cumulative claims that the reserving functions
take from a listing of claim transactions: a row per payment (or
movement of the incurred, or valuation of a claim), with the date its
origin is counted from (the accident, underwriting or reporting date),
the date of the transaction and its amount. The origins are years, half
years, quarters or months, the development periods the same or shorter,
and the triangle is as at a valuation date.

## Usage

``` r
claims_triangle(
  data,
  origin_date,
  transaction_date,
  value,
  origin_period = c("year", "half", "quarter", "month"),
  development_period = origin_period,
  valuation_date = NULL,
  values = c("movements", "snapshots"),
  claim = NULL,
  large_loss = NULL,
  large_losses = c("cap", "exclude"),
  by = NULL,
  dec = "."
)
```

## Arguments

- data:

  A data frame of claim transactions, a row each.

- origin_date, transaction_date, value:

  The names of the columns of the date the origin is counted from, the
  date of the transaction and its amount.

- origin_period:

  The length of the origin periods: `"year"` (the default), `"half"`,
  `"quarter"` or `"month"`.

- development_period:

  The length of the development periods, the same as `origin_period`
  (the default) or shorter.

- valuation_date:

  The date the triangle is as at: a Date or text such as `"2025-12-31"`.
  By default the latest transaction date.

- values:

  `"movements"` (the default) when each row is an amount paid or a
  change in the amount, `"snapshots"` when it is a claim's amount as at
  its date.

- claim:

  The name of the claim identifier column, needed for snapshots and
  large losses.

- large_loss:

  A claim amount above which claims are capped or left out, or `NULL`
  (the default) for neither.

- large_losses:

  `"cap"` (the default) or `"exclude"`.

- by:

  The name of a column to make a triangle for each of its values (a
  class of business, say), or `NULL`.

- dec:

  The decimal mark of amounts written as text.

## Value

A numeric matrix of cumulative claims, one row per origin and one column
per development period, with `NA` for the future. Its attributes
`valuation_date`, `origin_period` and `development_period` record how it
was built. With `by`, a named list of such triangles, one per value of
the column, each with the origins of the whole listing.

## Details

A transaction falls in the development period that holds its date,
counted from the start of its origin period: with quarterly origins and
development, a claim of 10 February 2024 paid on 5 May 2024 is in origin
"2024 Q1" and development period 2. Periods are calendar periods (years
from 1 January). The triangle holds every origin from the earliest in
the listing to the one of the valuation date, origins without claims as
rows of zeros, and its past is every development period that starts on
or before the valuation date. Transactions after the valuation date are
left out, with a warning, and a transaction dated before its origin date
is counted in the first development period, with a warning. When the
valuation date is not the last day of a development period, the latest
diagonal holds part of a period, which a warning says.

With `values = "snapshots"`, each row is a claim's value (its incurred,
say) as at its date, and the movements are the changes between a claim's
successive values; this needs `claim`.

Large losses need `claim`. With `large_losses = "cap"` each claim's
cumulative amount is capped at `large_loss` as it develops; with
`"exclude"` the claims whose amount at the valuation date is above it
are left out.

Dates may be Date or POSIXct values, or text as
[`as_triangle`](https://netsimr.netsimanalytics.com/reference/as_triangle.md)
reads origins: `"2024-03-31"`, `"31/03/2024"`, `"31 Mar 2024"` and the
like.

## See also

[`as_triangle`](https://netsimr.netsimanalytics.com/reference/as_triangle.md)
for a table of origins and development periods.

## Examples

``` r
set.seed(1)
n <- 300
loss <- as.Date("2021-01-01") + sample(0:1825, n, replace = TRUE)
listing <- data.frame(claim = seq_len(n), loss_date = loss,
                      payment_date = loss + round(rexp(n, 1 / 400)),
                      paid = round(rlnorm(n, 8, 1.2)))
claims_triangle(listing, "loss_date", "payment_date", "paid", valuation_date = "2025-12-31")
#> Warning: 66 transactions dated after the valuation date 2025-12-31 are left out.
#>           1      2      3      4      5
#> 2021  70879 188704 231521 238698 240479
#> 2022  98949 219346 306032 306032     NA
#> 2023 171147 258806 289967     NA     NA
#> 2024 178249 251731     NA     NA     NA
#> 2025  80016     NA     NA     NA     NA
#> attr(,"valuation_date")
#> [1] "2025-12-31"
#> attr(,"origin_period")
#> [1] "year"
#> attr(,"development_period")
#> [1] "year"

# accident quarters, developed by quarter, with each claim capped at 50,000
tri <- claims_triangle(listing, "loss_date", "payment_date", "paid", origin_period = "quarter",
                       valuation_date = "2025-12-31", claim = "claim", large_loss = 5e4)
#> Warning: 66 transactions dated after the valuation date 2025-12-31 are left out.
chain_ladder(tri)$total
#>       latest    developed     ultimate         ibnr           se           cv 
#> 1.168225e+06 8.986229e-01 1.300017e+06 1.317920e+05 8.422627e+04 6.390851e-01 
#>   process_se parameter_se 
#> 7.904370e+04 2.908881e+04 
```
