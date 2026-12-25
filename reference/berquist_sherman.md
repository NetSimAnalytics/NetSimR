# Berquist-Sherman adjustments of paid and incurred triangles

Restates past paid and incurred claims as they would have been at
today's settlement rates and today's case reserve adequacy, so that the
chain ladder is not misled by a change in either.

## Usage

``` r
berquist_sherman(
  paid,
  incurred,
  reported,
  settled,
  trend = 0,
  ultimate_reported = NULL
)

# S3 method for class 'netsimr_berquist_sherman'
print(x, ...)
```

## Arguments

- paid, incurred:

  Triangles of cumulative paid and incurred claims, as for
  [`chain_ladder`](https://netsimr.netsimanalytics.com/reference/chain_ladder.md),
  with values in the same cells.

- reported, settled:

  Triangles of the cumulative number of claims reported and settled
  (closed), in the same cells. The open claims are reported less
  settled.

- trend:

  The annual trend in the average case reserve, for the case reserve
  adjustment (0.05 for 5% a year), with one origin period a year.

- ultimate_reported:

  The ultimate number of reported claims of each origin, or `NULL` (the
  default) to project it with the chain ladder.

- x:

  The result of `berquist_sherman()`.

- ...:

  Not used.

## Value

An object of class `netsimr_berquist_sherman`: a list with the adjusted
triangles `paid` and `incurred`, `settled` (the adjusted settled
claims), `average_case` (the adjusted average case reserves),
`disposal_rate` (of each development period, from the latest diagonal),
`ultimate_reported` and `notes`.

## Details

**Case reserves.** The average case reserve per open claim, \\(I - P) /
(R - S)\\, of each development period on the latest diagonal is taken
back to the earlier origins with the annual severity `trend`: the
average of origin \\i\\ at development period \\j\\ is that of the
latest origin at \\j\\, \\k\\ origins later, divided by \\(1 +
trend)^k\\. The adjusted incurred claims are the paid claims plus the
adjusted average times the open claims. Where the latest diagonal has no
open claims in a development period, that period's incurred claims are
kept.

**Settlement rates.** The ultimate number of reported claims of each
origin is projected with the volume-weighted chain ladder of the
reported counts (or given). The share of them settled by each
development period on the latest diagonal (the disposal rate) gives each
earlier origin's adjusted number of settled claims, and its adjusted
paid claims are read off its own paid claims against its settled claims,
by linear interpolation between its development periods (from zero
claims settled and paid), extended along the last segment beyond its
latest.

The two adjustments are made separately, from the data as given, as
Friedland describes. The latest diagonal is unchanged by either. The
adjusted triangles then go to
[`chain_ladder`](https://netsimr.netsimanalytics.com/reference/chain_ladder.md)
or the other methods. In a triangle with more origins than development
periods, the oldest origins reached the last period before the latest
diagonal, so their last values are restated like the rest of the past:
take their claims from the triangles as given (a note names these
origins).

## References

Berquist, J. R. and Sherman, R. E. (1977). Loss reserve adequacy
testing: a comprehensive, systematic approach. Proceedings of the
Casualty Actuarial Society 64, 123-184.

Friedland, J. (2010). Estimating Unpaid Claims Using Basic Techniques.
Casualty Actuarial Society, chapter 13.

## See also

[`chain_ladder`](https://netsimr.netsimanalytics.com/reference/chain_ladder.md),
[`case_outstanding`](https://netsimr.netsimanalytics.com/reference/case_outstanding.md).

## Examples

``` r
# a small example: settlement sped up and case reserves strengthened lately
paid <- rbind(c(1000, 2500, 3500, 4000), c(1200, 3200, 4500, NA),
              c(1600, 4000, NA, NA), c(1900, NA, NA, NA))
incurred <- rbind(c(2800, 3800, 4200, 4300), c(3300, 4600, 5100, NA),
                  c(4200, 5600, NA, NA), c(4800, NA, NA, NA))
reported <- rbind(c(60, 80, 84, 85), c(62, 82, 86, NA), c(64, 84, NA, NA), c(66, NA, NA, NA))
settled <- rbind(c(20, 50, 70, 80), c(24, 56, 76, NA), c(30, 62, NA, NA), c(34, NA, NA, NA))
bs <- berquist_sherman(paid, incurred, reported, settled, trend = 0.05)
bs$incurred
#>       development
#> origin        1        2    3    4
#>      1 4131.411 4478.973 4300 4300
#>      2 4323.583 5000.866 5100   NA
#>      3 4534.524 5600.000   NA   NA
#>      4 4800.000       NA   NA   NA
chain_ladder(bs$paid)$total
#>       latest    developed     ultimate         ibnr           se           cv 
#> 1.440000e+04 7.299065e-01 1.972856e+04 5.328555e+03 5.032836e+02 9.445029e-02 
#>   process_se parameter_se 
#> 4.149273e+02 2.848328e+02 
```
