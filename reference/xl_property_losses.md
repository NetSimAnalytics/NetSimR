# Property losses with their sums insured

The losses of a simulated property portfolio with the sum insured,
deductible and limit of each risk: the example of
[`fit_mbbefd`](https://netsimr.netsimanalytics.com/reference/fit_mbbefd.md)
and of the exposure curve tab of the distribution fitting tool. The
destruction rates follow the Swiss Re curve of c = 3.5. A loss is only
reported above its risk's deductible (1% of the sum insured, at least
5,000), and risks over 10 million have a first loss limit of half their
sum insured, at which their larger losses are paid.

## Usage

``` r
xl_property_losses
```

## Format

A data frame with 568 rows and 5 columns:

- claim:

  The claim's reference.

- sum_insured:

  The sum insured of the risk.

- deductible:

  The risk's deductible: losses at or below it are not reported.

- limit:

  The risk's limit: its sum insured, or half of it for a first loss
  policy.

- loss:

  The loss, from the ground up, paid up to the limit.

## Source

Simulated.

## See also

[`fit_mbbefd`](https://netsimr.netsimanalytics.com/reference/fit_mbbefd.md).

## Examples

``` r
x <- xl_property_losses$loss / xl_property_losses$sum_insured
censored <- xl_property_losses$loss >= xl_property_losses$limit &
  xl_property_losses$limit < xl_property_losses$sum_insured
fit_mbbefd(x, truncation = xl_property_losses$deductible / xl_property_losses$sum_insured,
           censored = censored)
#> MBBEFD exposure curve fitted to 568 losses (23 total, 2 censored, 568 truncated)
#> 
#> b = 3.498 (se 1.83)   g = 49.84 (se 11) 
#> Probability of a total loss: 0.0201   log likelihood: 973.623   AIC: -1943.25 
#> Best Swiss Re curve: c = 3.38 (b = 2.402, g = 55.21), AIC -1944.68
#> 
#> Exposure curve at 0.05, 0.1, 0.2, 0.5: 0.330, 0.451, 0.588, 0.798
```
