# A reserving valuation

Records a valuation of a claims triangle: the ultimate selected for each
origin, the development factors and the choices behind them, so that the
next valuation can be compared with it by
[`roll_forward`](https://netsimr.netsimanalytics.com/reference/roll_forward.md).

## Usage

``` r
reserving_valuation(
  triangle,
  method = "chain ladder",
  premium = NULL,
  loss_ratio = NULL,
  decay = 1,
  ...
)

# S3 method for class 'netsimr_valuation'
print(x, ...)
```

## Arguments

- triangle:

  A triangle of cumulative claims, as for
  [`chain_ladder`](https://netsimr.netsimanalytics.com/reference/chain_ladder.md).

- method:

  The method of the selected ultimates, one for all origins or one for
  each: `"chain ladder"` (the default), `"bornhuetter-ferguson"`,
  `"benktander"` or `"cape cod"`.

- premium, loss_ratio:

  The premium and the a priori loss ratio of each origin (one loss ratio
  for all will do), for the methods that need them.

- decay:

  The decay of the
  [`cape_cod`](https://netsimr.netsimanalytics.com/reference/cape_cod.md)
  method.

- ...:

  Arguments of
  [`chain_ladder`](https://netsimr.netsimanalytics.com/reference/chain_ladder.md),
  such as `average`, `periods`, `exclude`, `factors` and `tail`.

- x:

  The result of `reserving_valuation()`.

## Value

An object of class `netsimr_valuation`, a list with `by_origin`, a data
frame with each origin's number of development periods, claims,
ultimate, IBNR, method, premium and a priori loss ratio; `total`, the
claims, ultimate and IBNR of all origins; `factors` and `tail`, the
development factors selected; `chain_ladder`, the
[`chain_ladder`](https://netsimr.netsimanalytics.com/reference/chain_ladder.md)
they come from; and the choices made, which
[`roll_forward()`](https://netsimr.netsimanalytics.com/reference/roll_forward.md)
applies to the next triangle.

## See also

[`roll_forward`](https://netsimr.netsimanalytics.com/reference/roll_forward.md)

## Examples

``` r
reserving_valuation(raa_triangle, tail = 1.01)
#> Reserving valuation: 10 origins, 1981 to 1990 
#> 
#>  origin  latest ultimate   ibnr       method
#>    1981  18,834   19,022    188 chain ladder
#>    1982  16,704   17,027    323 chain ladder
#>    1983  23,466   24,324    858 chain ladder
#>    1984  27,067   28,990  1,923 chain ladder
#>    1985  26,180   29,216  3,036 chain ladder
#>    1986  15,852   19,696  3,844 chain ladder
#>    1987  12,314   17,927  5,613 chain ladder
#>    1988  13,112   24,259 11,147 chain ladder
#>    1989   5,395   16,205 10,810 chain ladder
#>    1990   2,063   18,586 16,523 chain ladder
#>   Total 160,987  215,253 54,266             
```
