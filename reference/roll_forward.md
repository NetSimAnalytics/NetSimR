# Roll a reserving valuation forward

Compares a valuation with the one before it: how the claims developed
since then against what the previous valuation expected, and how much of
the change in the ultimates and the IBNR comes from the claims and how
much from other choices.

## Usage

``` r
roll_forward(current, previous = 1)

# S3 method for class 'netsimr_roll_forward'
print(x, ...)
```

## Arguments

- current:

  This valuation, a
  [`reserving_valuation`](https://netsimr.netsimanalytics.com/reference/reserving_valuation.md).

- previous:

  The previous valuation, a
  [`reserving_valuation()`](https://netsimr.netsimanalytics.com/reference/reserving_valuation.md)
  of the triangle as it stood then, or a number of development periods
  to go back (1 by default). With a number the previous valuation is
  rebuilt from the current triangle and choices: what they would have
  given, not what was estimated at the time.

- x:

  The result of `roll_forward()`.

- ...:

  Not used.

## Value

An object of class `netsimr_roll_forward`, a list with:

- walk:

  a data frame of the steps from the previous valuation to this one,
  with the claims, the IBNR and the ultimate of each, which add up down
  and across;

- by_origin:

  each origin's previous and current figures, its expected and actual
  development, their difference and ratio, its standard error and `z`,
  and the steps of the change in its ultimate (`experience`,
  `updated_factors`, `changed_factors`, `changed_premiums`,
  `changed_methods`);

- total:

  the same for the origins of both valuations;

- previous, current:

  the two valuations;

- rebuilt:

  whether the previous valuation was rebuilt;

- notes:

  messages, such as on claims restated since.

## Details

The previous valuation expected an origin with IBNR \\R\\ and a share
\\p_0\\ of its ultimate developed to develop by \\R (p_1 - p_0) / (1 -
p_0)\\ up to its age now, where \\p_1\\ is the share developed at that
age by the previous factors. For the chain ladder that is the claims
times the factors less 1, as in
[`actual_vs_expected`](https://netsimr.netsimanalytics.com/reference/actual_vs_expected.md),
which estimates the factors again; here they are the ones selected at
the time, whatever the method. The standard error is Mack's, of the
chain ladder's development over the periods since (process and parameter
error), and `z` the difference over it: beyond about 2 either way is
worth a look. An origin that went past the previous triangle's last
period develops by the previous tail: along its curve or, for a tail
entered, as an exponential curve of the factors decays. It has no
standard error, and is left out of the total's.

The change in the ultimates is then split by moving from the previous
valuation to this one a step at a time, on the claims as they are now:

1.  actual less expected development: the previous factors, methods,
    premiums and loss ratios, with the new claims;

2.  factors updated with the new claims: the previous choices (the
    average, the periods, the link ratios left out, the factors entered
    and the tail) made again on the new triangle;

3.  changed factors and tail: this valuation's choices of them;

4.  changed premiums and loss ratios, and the Cape Cod decay;

5.  changed methods.

The steps add up to the change exactly, but the split depends on their
order. When the claims develop just as expected, the first step is zero
for the chain ladder and Bornhuetter-Ferguson; Benktander and Cape Cod
also move as they give the claims more weight. If the previous choices
cannot be applied to the new triangle, steps 2 and 3 are one. Origins
that are new, or no longer in the triangle, have lines of their own.

## See also

[`reserving_valuation`](https://netsimr.netsimanalytics.com/reference/reserving_valuation.md),
[`actual_vs_expected`](https://netsimr.netsimanalytics.com/reference/actual_vs_expected.md),
[`claims_development`](https://netsimr.netsimanalytics.com/reference/claims_development.md)

## Examples

``` r
# the RAA triangle a year ago, valued with a tail, and now, with the latest 5 years' factors
a_year_ago <- raa_triangle[1:9, 1:9]
a_year_ago[row(a_year_ago) + col(a_year_ago) > 10] <- NA
then <- reserving_valuation(a_year_ago, tail = 1.01)
now <- reserving_valuation(raa_triangle, tail = 1.01, periods = 5)
rolled <- roll_forward(now, then)
rolled
#> Roll-forward from the previous valuation
#> 
#>                                       Claims    IBNR Ultimate
#>  Previous valuation                  143,693  68,310  212,003
#>  Expected development                 22,462 -22,462        0
#>  Actual less expected development     -7,231  -8,602  -15,833
#>  Factors updated with the new claims       0     497      497
#>  Changed factors and tail                  0     577      577
#>  Changed premiums and loss ratios          0       0        0
#>  Changed methods                           0       0        0
#>  New origins                           2,063  25,700   27,763
#>  This valuation                      160,987  64,020  225,007
#> 
#> Actual to expected development: 67.8%, -0.62 standard errors from the expected
rolled$by_origin[, c("origin", "expected", "actual", "z", "change")]
#>    origin   expected actual          z      change
#> 1    1981  101.19342    172         NA    173.7200
#> 2    1982   46.92208    535  4.0504517    648.4522
#> 3    1983  867.98197    603 -1.4557689    286.3574
#> 4    1984 1146.81339    984 -0.1060883    361.1181
#> 5    1985 3958.19260    225 -3.6751055  -3617.1232
#> 6    1986 2110.82325   2917  0.8128652    663.1177
#> 7    1987 3203.06059   1368 -0.5873377  -2838.7843
#> 8    1988 4091.89296   6165  0.6746367   2843.8199
#> 9    1989 6934.62805   2262 -0.4386906 -13279.3622
#> 10   1990         NA     NA         NA          NA

# without a record of the previous valuation
roll_forward(now, previous = 1)$walk
#>                                  item    claims       ibnr   ultimate
#> 1                  Previous valuation 143693.00  81330.549 225023.549
#> 2                Expected development  25362.66 -25362.664      0.000
#> 3    Actual less expected development -10131.66 -14848.222 -24979.886
#> 4 Factors updated with the new claims      0.00  -2799.484  -2799.484
#> 5            Changed factors and tail      0.00      0.000      0.000
#> 6    Changed premiums and loss ratios      0.00      0.000      0.000
#> 7                     Changed methods      0.00      0.000      0.000
#> 8                         New origins   2063.00  25699.818  27762.818
#> 9                      This valuation 160987.00  64019.998 225006.998
```
