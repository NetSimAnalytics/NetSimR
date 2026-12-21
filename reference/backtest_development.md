# Back-test development factor selections

Scores choices of development factors by how well they would have
predicted the triangle's latest diagonals: evidence for the selection,
rather than judgement alone.

## Usage

``` r
backtest_development(
  triangle,
  diagonals = 3,
  average = c("volume", "simple"),
  periods = c(NA, 3, 5),
  high_low = c(FALSE, TRUE),
  selected = NULL,
  rank_by = c("rmse", "error", "bias", "cdr"),
  top = 3
)

# S3 method for class 'netsimr_backtest'
print(x, ...)
```

## Arguments

- triangle:

  A triangle of cumulative claims, as for
  [`chain_ladder`](https://netsimr.netsimanalytics.com/reference/chain_ladder.md).

- diagonals:

  The number of latest calendar diagonals predicted (3 by default).

- average:

  The averages to try: any of `"volume"`, `"simple"` and `"regression"`.

- periods:

  The numbers of latest calendar periods to try, `NA` for all of them.

- high_low:

  Whether to try leaving out the highest and lowest link ratios:
  `FALSE`, `TRUE` or both.

- selected:

  A further choice to score, or `NULL`: a list with `average`, `periods`
  (`NULL` for all), `exclude` (a logical matrix for the link ratios of
  `triangle`, as for
  [`chain_ladder()`](https://netsimr.netsimanalytics.com/reference/chain_ladder.md),
  or `NULL`) and `factors` (factors entered by judgement, or `NULL`),
  and optionally a `label`. Factors entered with the latest diagonals in
  view have the advantage of hindsight over the others.

- rank_by:

  The score the choices are ranked by: `"rmse"` (the default),
  `"error"`, `"bias"` (the distance of actual to expected from 1) or
  `"cdr"`.

- top:

  The number of best choices whose IBNR range is given (3 by default).

- x:

  The result of `backtest_development()`.

- ...:

  Not used.

## Value

An object of class `netsimr_backtest`: a list with `table`, a data frame
of the choices ranked, with their settings, scores and IBNR; `cells`,
the predicted cells of each choice; `ibnr_range`, the range of the IBNR
of the `top` choices; and the settings.

## Details

For each of the latest `diagonals` calendar periods, the triangle is cut
back to the period before it, each choice's chain ladder is fitted to
the cut triangle, and the development of the next diagonal is predicted:
an origin with \\C\\ claims at age \\k\\ is expected to develop by \\C
(f_k - 1)\\. The predictions are compared with what was reported:

- actual to expected:

  the actual development over the expected, of all the cells together:
  above 1, the choice predicted too little;

- RMSE:

  the root mean square of the cells' actual less expected development;

- error:

  the cells' absolute differences over their expected development, a
  share;

- CDR:

  the mean absolute claims development result: the change in the
  origins' projected claims (to the cut triangle's last development
  period) from refitting the choice with the next diagonal.

The choices are every combination of `average`, `periods` and `high_low`
(leaving out the highest and lowest link ratio of each development
period that has three or more). Numbers of `periods` that are not fewer
than the calendar periods of the smallest cut triangle are dropped, as
they are all of them. A further choice, such as the one in use with link
ratios left out by hand, can be given as `selected`. The tail is not
tested: it lies beyond the triangle, so its diagonals cannot judge it.

The reserves of the best choices show how much the selection matters:
their IBNR, from the whole triangle without a tail, is in the `ibnr`
column.

## References

Richman, R. and Balona, C. (2020). The actuary and IBNR techniques: a
machine learning approach. SSRN 3697256.

## See also

[`chain_ladder`](https://netsimr.netsimanalytics.com/reference/chain_ladder.md),
[`actual_vs_expected`](https://netsimr.netsimanalytics.com/reference/actual_vs_expected.md).

## Examples

``` r
bt <- backtest_development(raa_triangle)
bt
#> Back-test of development factor selections on the latest 3 diagonals, ranked by rmse 
#> 
#>  rank                                                            choice
#>     1 Volume-weighted, all periods                                     
#>     2 Volume-weighted, all periods, without the highest and lowest     
#>     3 Volume-weighted, latest 5 periods                                
#>     4 Volume-weighted, latest 3 periods                                
#>     5 Simple, latest 3 periods, without the highest and lowest         
#>     6 Volume-weighted, latest 3 periods, without the highest and lowest
#>     7 Simple, all periods, without the highest and lowest              
#>     8 Volume-weighted, latest 5 periods, without the highest and lowest
#>     9 Simple, latest 3 periods                                         
#>    10 Simple, latest 5 periods, without the highest and lowest         
#>    11 Simple, latest 5 periods                                         
#>    12 Simple, all periods                                              
#>  actual_to_expected  rmse error    cdr   ibnr
#>               0.986 2,255 0.642 10,377 52,135
#>               1.008 2,388 0.684 10,032 52,450
#>               0.928 2,408 0.617 13,858 61,792
#>               0.794 2,902 0.525 16,370 55,892
#>               0.778 2,941 0.531 20,450 62,380
#>               0.778 2,941 0.531 20,602 62,184
#>               0.892 2,960 0.627 11,319 60,838
#>               0.891 3,027 0.658 17,124 69,032
#>               0.728 3,155 0.519 23,137 68,645
#>               0.847 3,210 0.611 16,266 72,328
#>               0.731 3,242 0.520 25,106 75,886
#>               0.616 5,505 0.617 35,576 93,643
#> 
#> IBNR of the best 3: 52,135 to 61,792
bt$ibnr_range
#> [1] 52135.23 61792.21
```
