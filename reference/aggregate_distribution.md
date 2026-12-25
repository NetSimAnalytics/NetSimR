# The distribution of the total claims of a year, without simulation

Works out the distribution of a year's total claims, or of what a layer
of reinsurance pays in a year, from the claim count and claim size
distributions, by the fast Fourier transform. The percentiles do not
move with a seed, so a rare layer's 1 in 200 year is a figure rather
than a draw, and a simulation can be checked against it.

## Usage

``` r
aggregate_distribution(
  frequency,
  frequency_params,
  severity,
  severity_params,
  pareto_thresholds = NULL,
  pareto_alphas = NULL,
  severity_cap = NULL,
  deductible = 0,
  limit = Inf,
  reinstatements = Inf,
  aggregate_deductible = 0,
  points = 2^16,
  upper = NULL
)
```

## Arguments

- frequency, frequency_params, severity, severity_params,
  pareto_thresholds, pareto_alphas, severity_cap:

  The claim count and claim size, as for
  [`simulate_claims`](https://netsimr.netsimanalytics.com/reference/simulate_claims.md).
  The Normal distribution, whose claims can be negative, is not offered.

- deductible, limit:

  The each-and-every-loss layer: each claim pays \\\min(\max(x -
  deductible, 0), limit)\\. By default the whole claim.

- reinstatements:

  The number of reinstatements of the layer, so that it pays at most
  `(reinstatements + 1) * limit` in a year, or `Inf` (the default).

- aggregate_deductible:

  The annual aggregate deductible, taken from the year's total before
  the reinstatement limit.

- points:

  The number of points of the grid, rounded up to a power of 2. By
  default \\2^{16}\\, and more where a heavy tail needs them.

- upper:

  The largest total on the grid, or `NULL` (the default) to choose it.

## Value

An object of class `netsimr_aggregate`: a list with `distribution`, a
data frame of the amounts and the probability of each; `mean`, `sd` and
`p_zero`, the probability of a year without a loss; `check`, the mean on
the grid before the annual terms, the exact mean and the step; and the
settings. Its
[`quantile`](https://netsimr.netsimanalytics.com/reference/quantile.netsimr_aggregate.md)
method gives percentiles.

## Details

Each claim's size, after the each-and-every-loss layer, is put on a grid
of `points` equal steps so that its mean is kept exactly (the claims
between two points are shared between them). The transform of the total
is the probability generating function of the claim count at the
transform of the claim size.

With a `limit`, a claim costs at most that, and the grid is as long as
the most that so many claims can reach. Without one it has to stop
somewhere: at `upper`, or at an amount that one claim of the year passes
with a probability of about one in a million, and larger claims are
counted at the end of the grid. The result says how far its mean is from
the exact mean (`check`), which can be infinite for a heavy tail; more
`points`, or a smaller `upper`, make the steps finer. Where a heavy tail
makes such a grid too long for steps as fine as the smaller claims need,
it has up to \\2^{19}\\ points (unless `points` is given), and then ends
at an amount passed with a probability of up to about one in ten
thousand a year. More than 50,000 claims a year in the layer are
refused, as the steps would be too coarse for them.

## See also

[`aggregate_tvar`](https://netsimr.netsimanalytics.com/reference/aggregate_tvar.md)
for the tail value at risk,
[`simulate_claims`](https://netsimr.netsimanalytics.com/reference/simulate_claims.md)
for the simulation.

## Examples

``` r
layer <- aggregate_distribution("Poisson", 3, "LogNormal", c(8, 1.5), deductible = 20000,
                                limit = 50000, reinstatements = 2)
layer
#> Total claims of a year: Poisson claims of Log-Normal size, in the layer 50,000 xs 20,000
#> 
#>  Measure              Value 
#>  Mean                 6,353 
#>  Standard deviation   15,077
#>  Years without a loss 73.59%
#>  50.0%                0     
#>  75.0%                1,122 
#>  90.0%                26,507
#>  95.0%                50,000
#>  99.0%                59,293
#>  99.5%                73,714
quantile(layer, c(0.9, 0.99, 0.995))
#>    90.0%    99.0%    99.5% 
#> 26506.94 59293.45 73714.33 
aggregate_tvar(layer, 0.99)
#> [1] 78330.02
```
