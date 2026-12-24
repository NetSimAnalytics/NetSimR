# Simulated claims of accident years developed by quarter

The paid and incurred claims and the number of claims of a simulated
portfolio, by accident year 2018 to 2025 and development quarter, with
each accident year's earned premium: a table in the long form that
[`as_triangle`](https://netsimr.netsimanalytics.com/reference/as_triangle.md)
turns into triangles whose origins are four development periods long.
The claims were simulated one by one to their last payment with
[`simulate_claim_histories`](https://netsimr.netsimanalytics.com/reference/simulate_claim_histories.md),
so the reserve that was needed is known, which real triangles never
tell: 6,043,904 in all at the end of 2025.

## Usage

``` r
simulated_quarterly_claims
```

## Format

A data frame with 144 rows, one per accident year and development
quarter of the past, and 6 columns:

- accident_year:

  the accident year, 2018 to 2025;

- development_quarter:

  the development quarter, 1 for the first quarter of the accident year;

- paid:

  the claims paid in the development quarter (incremental);

- incurred:

  the change in the incurred claims (paid claims and case estimates)
  over the development quarter (incremental);

- claims:

  the number of claims reported in the development quarter;

- earned_premium:

  the accident year's earned premium, on each of its rows.

## Details

The true ultimate claims of the accident years are 2,597,753, 2,497,620,
2,985,881, 3,382,681, 2,829,977, 3,291,141, 3,087,424 and 3,566,431.
There are about 400 claims a year, paid over some years with 4% claims
inflation a year, and case estimates 5% too high on average. The script
that made the data is in the package's source, under data-raw.

## See also

[`as_triangle`](https://netsimr.netsimanalytics.com/reference/as_triangle.md),
[`chain_ladder`](https://netsimr.netsimanalytics.com/reference/chain_ladder.md),
[`average_cost_reserve`](https://netsimr.netsimanalytics.com/reference/average_cost_reserve.md)
and
[`compare_reserving_methods`](https://netsimr.netsimanalytics.com/reference/compare_reserving_methods.md).

## Examples

``` r
paid <- as_triangle(simulated_quarterly_claims, "accident_year", "development_quarter", "paid",
                    cumulative = FALSE)
paid[, 1:8]
#>       development
#> origin     1      2      3      4      5       6       7       8
#>   2018  4608  47908 135727 309585 561654  884032 1144165 1314087
#>   2019  1348  26776 137537 377866 611058  750087  991357 1203147
#>   2020  5028  34934 180153 357560 634096  950163 1202135 1398788
#>   2021 13893  75415 194075 486802 800300 1163257 1399753 1684143
#>   2022 43270 115316 215169 428119 610966  837656 1070389 1347628
#>   2023  3226  32976 155044 309974 574024  811908 1056184 1382697
#>   2024 13092 103721 243234 403549 721539 1111289 1379829 1722908
#>   2025  4299  97238 261141 505685     NA      NA      NA      NA
chain_ladder(paid)$total
#>       latest    developed     ultimate         ibnr           se           cv 
#> 1.819500e+07 7.343903e-01 2.477566e+07 6.580654e+06 7.093922e+05 1.077997e-01 
#>   process_se parameter_se 
#> 5.828605e+05 4.043648e+05 
# the payments expected in the next year, discounted: its development periods are quarters
discount_reserves(paid, yield_curve = 0.03, period = 0.25)$total
#>      reserve   discounted     discount    mean_term 
#> 6.580654e+06 6.322823e+06 2.578311e+05 1.371477e+00 
```
