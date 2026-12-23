# The impact of new rates on a portfolio

Compares the premium each policy pays now with the one proposed, such as
the predictions of a pricing model: the change of each policy, how the
changes are spread, the change of the total premium, and who gets what
change by segment (a dislocation analysis). The changes can be capped,
and the premium the caps give up made up by the other policies.

## Usage

``` r
rate_impact(
  current,
  proposed,
  segments = NULL,
  overall = NULL,
  cap = NULL,
  floor = NULL,
  rebalance = FALSE,
  threshold = 0.1,
  breaks = c(-0.3, -0.2, -0.15, -0.1, -0.05, 0, 0.05, 0.1, 0.15, 0.2, 0.3),
  bands = 10
)

# S3 method for class 'netsimr_rate_impact'
print(x, ...)
```

## Arguments

- current:

  The premium of each policy now.

- proposed:

  The proposed premium of each policy, for the same exposure and term.
  With `overall` it can be anything proportional to it, such as a
  predicted claims cost.

- segments:

  The columns to show the changes by, a data frame with a row per policy
  (or one column as a vector). A number with more than `bands` values is
  put in bands.

- overall:

  The change wanted in the total premium, 0.05 for 5% more and 0 for the
  same total: the proposed premiums are scaled to it. `NULL`, the
  default, takes them as they are.

- cap, floor:

  The largest increase and the largest decrease of a policy: `cap = 0.2`
  and `floor = -0.1` keep every change between -10% and 20%. `NULL`, the
  default, for none.

- rebalance:

  Whether the policies that the cap and the floor do not hold make up
  for them, so that the total premium is the one before capping.

- threshold:

  The size of change to count the policies above, 0.1 for 10%.

- breaks:

  The bands of the distribution of the changes.

- bands:

  The number of bands of a numeric segment.

- x:

  The result of `rate_impact()`.

- ...:

  Not used.

## Value

An object of class `netsimr_rate_impact`, a list with

- policies:

  a data frame with a row per policy: `current`, `uncapped` (the
  proposed premium, scaled to `overall`), `proposed` (after the cap and
  floor), `change` and `held`, `"cap"` or `"floor"` for a policy at one.

- total:

  a data frame of one row: the number of policies, their current,
  uncapped and proposed premium, the change of the total before and
  after capping, the lowest, 5%, median, 95% and highest change of a
  policy, and the shares of policies that go up, go down, change by more
  than `threshold` up and down, and are held by the cap and floor.

- distribution:

  the policies, their share and their premiums in each band of changes.

- by_segment:

  for each level of each segment, the policies, their premiums, the
  change of their total, their median change, and the shares above the
  threshold.

- scale:

  what the proposed premiums were multiplied by.

- left_out:

  the number of policies without a positive current premium or a
  proposed one, which have `NA` in `policies` and are in none of the
  figures.

## Details

Each premium is
`current * min(max(k * proposed / current, 1 + floor), 1 + cap)`. With
`rebalance` the scale `k` is the one that gives the total wanted; it is
an error when no scale does, as when every policy would need more than
the cap.

## See also

[`indicated_rate_change`](https://netsimr.netsimanalytics.com/reference/indicated_rate_change.md)
for the overall change a portfolio needs.

## Examples

``` r
# a claims cost model against a flat tariff, for the same total premium
model <- glm(claim_cost ~ region + vehicle + offset(log(exposure)), quasipoisson, motor_policies)
current <- 400 * motor_policies$exposure
impact <- rate_impact(current, fitted(model), motor_policies["region"],
                      overall = 0, cap = 0.25, floor = -0.2, rebalance = TRUE)
impact
#> Rate impact on 10,000 policies
#> 
#> Premium: 3,336,272 now, 3,336,272 proposed (0.0%)
#> Before the cap and floor: 0.0%
#> Change of a policy: median -15.7%, 90% of them from -18.3% to 25.0%
#> Up by more than 10.0%: 42.2% of policies; down by more: 50.7%
#> 
#>        change policies share
#>    Below -30%        0  0.0%
#>  -30% to -20%        0  0.0%
#>  -20% to -15%    5,075 50.7%
#>  -15% to -10%        0  0.0%
#>   -10% to -5%        0  0.0%
#>     -5% to 0%      709  7.1%
#>     0% to +5%        0  0.0%
#>   +5% to +10%        0  0.0%
#>  +10% to +15%        0  0.0%
#>  +15% to +20%    2,126 21.3%
#>  +20% to +30%    2,090 20.9%
#>    Above +30%        0  0.0%
impact$by_segment
#>   segment level policies current  proposed      change     median share_above
#> 1  region  East     2450  817956  753845.0 -0.07837952 -0.1697467   0.1828571
#> 2  region North     2968  994808 1181924.3  0.18809293  0.1635354   1.0000000
#> 3  region South     2513  835504  776067.7 -0.07113820 -0.1567705   0.1750895
#> 4  region  West     2069  688004  624434.9 -0.09239640 -0.1829601   0.1739971
#>   share_below
#> 1   0.7187755
#> 2   0.0000000
#> 3   0.7246319
#> 4   0.7216046
```
