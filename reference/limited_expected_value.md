# Limited expected values and increased limits factors

`limited_expected_value()` is the mean claim cost up to a limit,
\\E\[\min(X, x)\]\\, of a claim size distribution.
`increased_limits_factors()` turns it into the factors that price a
policy limit against a basic limit, as the claims cost of the same
policy at a higher (or lower) limit.

## Usage

``` r
limited_expected_value(
  x,
  severity,
  severity_params,
  pareto_thresholds = NULL,
  pareto_alphas = NULL
)

increased_limits_factors(
  limits,
  basic_limit,
  severity,
  severity_params,
  pareto_thresholds = NULL,
  pareto_alphas = NULL,
  claim_expense = 0
)
```

## Arguments

- x:

  The limits at which to find it, 0 or above; `Inf` gives the mean.

- severity:

  The claim size distribution, as in
  [`simulate_claims`](https://netsimr.netsimanalytics.com/reference/simulate_claims.md):
  "LogNormal" (meanlog, sdlog), "Gamma" (shape, scale), "Exponential"
  (rate), "Pareto" (alpha, x_m), "Weibull" (shape, scale), "Burr"
  (alpha, gamma, scale) or "Generalised Pareto" (location, scale,
  shape). For `increased_limits_factors()` also "Riebesell", with the
  share by which the claims cost rises when the limit doubles (0.2 for
  20%).

- severity_params:

  Its parameters, in that order or named.

- pareto_thresholds, pareto_alphas:

  Pareto tails above increasing thresholds, as in
  [`casualty_exposure_rating`](https://netsimr.netsimanalytics.com/reference/property_exposure_rating.md).
  `NULL` (the default) for none.

- limits:

  The policy limits to find the factors of, above 0.

- basic_limit:

  The limit whose factor is 1.

- claim_expense:

  The expense of a claim paid on top of the limit, whatever the claim's
  size, such as the average cost of its defence.

## Value

`limited_expected_value()` returns a number per limit.
`increased_limits_factors()` returns a data frame with a row per limit,
in increasing order: the `limit`, its `limited_expected_value`, the
`share_above`, the share of the claims over it, the `factor`, and the
`layer_factor`, the part of the factor for the layer from the limit
before (from 0 for the first).

## Details

The factor of a limit \\L\\ is \\(E\[\min(X, L)\] + e) / (E\[\min(X,
B)\] + e)\\, with \\B\\ the basic limit and \\e\\ the claim expense. The
number of claims is taken to be the same at every limit, so it cancels.
The factors rise by less and less for each unit of limit, as those of
any claim size distribution do. The Riebesell factors are \\(1 +
z)^{\log_2(L / B)}\\ for a rise of \\z\\ each time the limit doubles;
they have no distribution, so no limited expected value and no share
above.

## References

Miccolis, R. S. (1977) On the theory of increased limits and excess of
loss pricing. Proceedings of the Casualty Actuarial Society, 64.

Riegel, U. (2008) Generalizations of common ILF models. Blaetter der
DGVFM, 29, 45–71.

## See also

[`casualty_exposure_rating`](https://netsimr.netsimanalytics.com/reference/property_exposure_rating.md),
which prices layers with the same curves.

## Examples

``` r
limited_expected_value(c(1e5, 1e6, Inf), "LogNormal", c(10, 2))
#> [1]  39856.49 103607.88 162754.79

increased_limits_factors(c(1e6, 2e6, 5e6), basic_limit = 1e6, "LogNormal", c(10, 2))
#>   limit limited_expected_value share_above   factor layer_factor
#> 1 1e+06               103607.9 0.028211427 1.000000    1.0000000
#> 2 2e+06               121890.1 0.012087743 1.176456    0.1764558
#> 3 5e+06               140701.0 0.003339149 1.358014    0.1815584

# with a Pareto tail, and 10,000 of expenses a claim on top of the limit
increased_limits_factors(c(5e5, 1e6, 2e6, 5e6), 1e6, "LogNormal", c(10, 2),
                         pareto_thresholds = 5e5, pareto_alphas = 1.5, claim_expense = 1e4)
#>   limit limited_expected_value share_above    factor layer_factor
#> 1 5e+05               83393.85 0.059240444 0.8433236   0.84332360
#> 2 1e+06              100744.98 0.020944660 1.0000000   0.15667640
#> 3 2e+06              113014.07 0.007405056 1.1107869   0.11078695
#> 4 5e+06              123900.82 0.001873347 1.2090916   0.09830467
```
