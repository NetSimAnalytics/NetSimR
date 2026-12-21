# Case outstanding development

Projects each origin's payments and case reserves from its case reserves
alone: the method for claims that are all reported, such as the later
periods of a report-year triangle or claims-made business.

## Usage

``` r
case_outstanding(
  paid,
  incurred,
  average = c("volume", "simple"),
  periods = NULL
)
```

## Arguments

- paid, incurred:

  Triangles of cumulative paid and incurred claims, as for
  [`chain_ladder`](https://netsimr.netsimanalytics.com/reference/chain_ladder.md),
  with values in the same cells.

- average:

  `"volume"` (the default) for volume-weighted ratios, or `"simple"` for
  simple averages of the origins' ratios.

- periods:

  The number of latest calendar periods (diagonals) whose ratios are
  used, or `NULL` (the default) for all of them.

## Value

An object of class `netsimr_reserve`: a list with `by_origin`, a data
frame with each origin's latest paid, case reserve and incurred claims,
its projected payments, ultimate and IBNR (on incurred) and unpaid
claims (the ultimate less paid); `total`; `paid_to_case` and
`case_to_case`, the ratios; and `full_paid` and `full_case`, the
projected triangles.

## Details

The case reserve is incurred less paid. Two ratios are estimated for
each development period \\j\\ from the origins with a value at \\j +
1\\: the payments in \\j + 1\\ to the case reserves at \\j\\, and the
case reserves at \\j + 1\\ to those at \\j\\, as volume-weighted ratios
(sums over the origins) or simple averages. From each origin's latest
case reserve, the ratios project its payments and case reserves period
by period; the case reserve left at the last development period is taken
to be paid as it stands. The ultimate is the latest paid claims plus the
projected payments and that last case reserve, and the IBNR is the
ultimate less the latest incurred claims: what the case reserves will
develop by.

## References

Friedland, J. (2010). Estimating Unpaid Claims Using Basic Techniques.
Casualty Actuarial Society, chapter 12.

## See also

[`munich_chain_ladder`](https://netsimr.netsimanalytics.com/reference/munich_chain_ladder.md),
[`berquist_sherman`](https://netsimr.netsimanalytics.com/reference/berquist_sherman.md).

## Examples

``` r
case_outstanding(quarg_mack_paid, quarg_mack_incurred)
#> Case outstanding development 
#> 
#>  origin latest_paid latest_case latest_incurred future_payments ultimate  ibnr
#>       1       2,131          43           2,174               0    2,174     0
#>       2       2,348         106           2,454              38    2,443   -11
#>       3       4,494         150           4,644              74    4,614   -30
#>       4       5,850         292           6,142             219    6,146     4
#>       5       4,648         204           4,852             169    4,854     2
#>       6       4,010         396           4,406             411    4,452    46
#>       7       2,044       2,978           5,022           7,618    9,801 4,779
#>   Total      25,525       4,169          29,694           8,529   34,484 4,790
#>  unpaid
#>      43
#>      95
#>     120
#>     296
#>     206
#>     442
#>   7,757
#>   8,959
```
