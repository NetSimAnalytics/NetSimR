# IFRS 17 claims development table

The disclosure of IFRS 17 paragraph 130: how the estimates of each
origin's undiscounted ultimate claims have moved from one year-end to
the next, less the claims paid, reconciled to the liability for incurred
claims with the effect of discounting and the risk adjustment.

## Usage

``` r
claims_development(
  triangle,
  years = 10,
  method = "chain ladder",
  premium = NULL,
  loss_ratio = NULL,
  ...,
  decay = 1,
  ultimates = NULL,
  paid = NULL,
  discounted = NULL,
  risk_adjustment = NULL,
  beyond = c("latest", "none"),
  unit = "year"
)

# S3 method for class 'netsimr_claims_development'
print(x, ...)
```

## Arguments

- triangle:

  A triangle of cumulative claims, as for
  [`chain_ladder`](https://netsimr.netsimanalytics.com/reference/chain_ladder.md),
  gross or net of reinsurance.

- years:

  The number of latest origins shown (10 by default).

- method:

  The method of the estimates, one for all origins or one for each:
  `"chain ladder"`, `"bornhuetter-ferguson"`, `"benktander"` or
  `"cape cod"`.

- premium, loss_ratio:

  The premium and the a priori loss ratio of each origin (one loss ratio
  for all will do), for the methods that need them.

- ...:

  Arguments of
  [`chain_ladder`](https://netsimr.netsimanalytics.com/reference/chain_ladder.md),
  such as `average`, `periods`, `exclude`, `factors` and `tail`.

- decay:

  The decay of the
  [`cape_cod`](https://netsimr.netsimanalytics.com/reference/cape_cod.md)
  method.

- ultimates:

  The estimates on record, or `NULL`: a matrix laid out as the triangle,
  with a row for each origin (named, or in the triangle's order) and the
  ultimate estimated at the end of the origin's first period, second
  period, and so on. `NA` where there is none, for the reconstructed
  estimate.

- paid:

  A triangle of the cumulative paid claims of the same origins, or
  `NULL` (the default) when `triangle` is of paid claims.

- discounted:

  The
  [`discount_reserves`](https://netsimr.netsimanalytics.com/reference/discount_reserves.md)
  of the same reserves, for the effect of discounting, or `NULL`.

- risk_adjustment:

  The
  [`risk_adjustment`](https://netsimr.netsimanalytics.com/reference/risk_adjustment.md),
  or its amount, or `NULL`.

- beyond:

  The development beyond the last period of an earlier triangle:
  `"latest"` or `"none"`, as above.

- unit:

  What a period is called in the table: `"year"`, `"quarter"` and so on.

- x:

  The result of `claims_development()`.

## Value

An object of class `netsimr_claims_development`, a list with:

- table:

  the disclosure as a data frame: a row for the estimates at the end of
  each origin's first period and of each period after it, then the
  claims paid, the undiscounted liability and its reconciliation, with a
  column for each origin and a total;

- by_origin:

  each origin shown, with its first and latest estimate, the change
  between them (positive when the claims proved dearer), the claims paid
  and the liability;

- ultimates:

  the estimates, a matrix with a row for each origin shown and a column
  for each number of periods after its first;

- reconciliation:

  the undiscounted liability of the origins shown and of the earlier
  ones, the effect of discounting, the risk adjustment and the liability
  for incurred claims;

- notes:

  messages on the year-ends without estimates.

## Details

The estimates are found by applying the method again to the triangle as
it stood at each earlier year-end, with the development settings in
`...`, the link ratios left out and the factors entered carried back
where they exist. They are a reconstruction: what today's method would
have said, not what was reported at the time. IFRS 17 asks for the
previous estimates, so where those are on record give them in
`ultimates`, which replaces the reconstructed ones.

An earlier triangle has fewer development periods, so it says nothing of
the development beyond its last. With `beyond = "latest"` (the default)
that development is taken from the latest triangle's factors, which
keeps the estimates of each year-end comparable, at the cost of some
hindsight; with `"none"` each estimate stops at its own triangle's last
period (times the tail given), so the early estimates of a small
triangle are too low. A year-end whose triangle is too small for the
method has no estimates (`NA`).

Each row of the triangle is an origin year and each diagonal a year-end,
so the origins and the development periods must have the same length: a
quarterly triangle gives a table of quarter-ends, and years developed by
quarter are refused. The payments come from the triangle itself, which
must then be of paid claims, or from `paid`, for a method applied to
incurred claims. For the table net of reinsurance, give the net
triangle.

IFRS 17 does not ask for more than ten years, nor for claims whose
amount and timing are typically settled within a year. The liability of
the origins before those shown is one line of the reconciliation.

## References

IFRS 17 Insurance Contracts, paragraph 130.

## See also

[`chain_ladder`](https://netsimr.netsimanalytics.com/reference/chain_ladder.md),
[`discount_reserves`](https://netsimr.netsimanalytics.com/reference/discount_reserves.md),
[`risk_adjustment`](https://netsimr.netsimanalytics.com/reference/risk_adjustment.md),
[`actual_vs_expected`](https://netsimr.netsimanalytics.com/reference/actual_vs_expected.md).

## Examples

``` r
paid <- as_triangle(simulated_motor_claims, "accident_year", "development_year", "paid",
                    cumulative = FALSE)
be <- discount_reserves(paid, yield_curve = 0.03)
ra <- risk_adjustment("cost of capital", discounted = be, capital = 3e6)
cd <- claims_development(paid, years = 5, discounted = be, risk_adjustment = ra)
cd
#> Claims development: the estimates of the undiscounted ultimate claims
#> 
#>                                                    2021       2022       2023
#>  At the end of the year                       7,097,901  6,467,538  7,171,475
#>  1 year later                                 8,257,533  6,930,339  7,618,292
#>  2 years later                                8,571,889  6,791,114  7,311,556
#>  3 years later                                8,709,735  6,801,772           
#>  4 years later                                8,604,127                      
#>  Claims paid                                 -7,639,503 -5,615,887 -5,290,187
#>  Undiscounted liability of the origins shown    964,624  1,185,885  2,021,369
#>  Liability of earlier origins                                                
#>  Undiscounted liability                                                      
#>  Effect of discounting                                                       
#>  Risk adjustment                                                             
#>  Liability for incurred claims                                               
#>        2024       2025       Total
#>   9,199,645  8,078,939            
#>   9,692,085                       
#>                                   
#>                                   
#>                                   
#>  -5,479,114 -2,420,850 -26,445,541
#>   4,212,971  5,658,089  14,042,937
#>                            975,606
#>                         15,018,544
#>                           -866,807
#>                            429,239
#>                         14,580,975
cd$by_origin
#>   origin   first  latest    change    paid liability
#> 1   2021 7097901 8604127 1506225.2 7639503  964623.5
#> 2   2022 6467538 6801772  334233.7 5615887 1185885.1
#> 3   2023 7171475 7311556  140081.2 5290187 2021369.1
#> 4   2024 9199645 9692085  492439.9 5479114 4212970.7
#> 5   2025 8078939 8078939       0.0 2420850 5658088.7
```
