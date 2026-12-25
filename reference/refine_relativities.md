# Refine the relativities of a fitted model into a tariff

A fitted generalised linear model is seldom the tariff that is charged.
This smooths, limits or sets the relativities of chosen rating factors,
and fits the rest of the model again around them, so that the other
factors and the base rate make up for what was changed.

## Usage

``` r
refine_relativities(model, data, changes, refit = TRUE, max_values = 100)
```

## Arguments

- model:

  A model fitted by [`glm`](https://rdrr.io/r/stats/glm.html) with the
  log link (relativities) or the logit link (odds ratios).

- data:

  The data the model was fitted to, a data frame.

- changes:

  A named list with an element for each rating factor to change, named
  by its column. Each is a list with any of `smooth`, `min`, `max`,
  `set` (relativities named by the value they are for) and `reason`
  (text, kept for the record).

- refit:

  Whether the other rating factors are fitted again: `TRUE` (the
  default), or `FALSE` for the base rate alone.

- max_values:

  The most values shown for a number; one with more is shown at that
  many quantiles.

## Value

A list of class `"netsimr_tariff"`: `relativities`, a data frame with
every value of every rating factor, its relativity as `fitted` and in
the `tariff` and whether it was `refined`; `base_rate`, as fitted and in
the tariff (with the logit link, the base odds); `deviance`, of the
model and of the tariff on the same rows; `changes`; and `model`, the
rest of the model fitted again. `predict(tariff, newdata)` gives its
predictions.

## Details

The relativities of a factor are taken from the model at each of its
values, 1 at its base: the most common level, or the value nearest the
median of a number. The changes are applied in this order:

1.  `smooth`: a natural cubic spline with this many degrees of freedom
    (1 for a straight line) is fitted to the logarithms of a number's
    relativities, each weighted by the model's information on it, and
    moved to give 1 at the base.

2.  `min` and `max`: relativities outside these limits are brought to
    them.

3.  `set`: these values take the relativity given, whatever the limits.

The model is then fitted again to the same rows with the logarithms of
the refined relativities as an offset. With the canonical link (such as
the log link of a Poisson model) the total of the predictions is that of
the response, as it was before.

A number between two values of its table has the relativity of the
straight line between their logarithms, and one beyond the table that of
its first or last value. A number that the model has as levels, by
`factor`, has them only at its own values unless it is smoothed.

A number the model uses only in bands, by `cut` with its breaks, has a
relativity for each band, named as in `set = c("Over 25 to 40" = 0.9)`.
To `smooth` it instead makes a curve of its values.

A factor that is part of an interaction cannot be refined, as its
relativity depends on the other variable.

## References

Goldburd, M., Khare, A., Tevet, D. and Guller, D. (2020) *Generalized
Linear Models for Insurance Rating*, second edition, CAS Monograph 5.

## See also

[`suggest_bands`](https://netsimr.netsimanalytics.com/reference/suggest_bands.md)
for the bands of a number,
[`rate_impact`](https://netsimr.netsimanalytics.com/reference/rate_impact.md)
for the change of each policy's premium, and
[`run_shiny_glm_fitting_tool`](https://netsimr.netsimanalytics.com/reference/run_shiny_glm_fitting_tool.md),
whose Rates tab does this.

## Examples

``` r
frequency <- glm(claim_count ~ offset(log(exposure)) + splines::ns(age, 5) + region + vehicle,
                 family = poisson(), data = motor_policies)
tariff <- refine_relativities(frequency, motor_policies, list(
  age = list(smooth = 3, max = 1.8, reason = "No more than 80% above the base"),
  region = list(set = c(East = 0.9), reason = "Agreed with underwriting")
))
tariff
#> Tariff: 2 of 3 rating factors refined, the others fitted again
#> 
#>   age: smoothed with 3 degrees of freedom, at most 1.8 (No more than 80% above the base)
#>   region: East set to 0.9 (Agreed with underwriting)
#> 
#> Base rate: 0.14469 as fitted, 0.12209 in the tariff
#> Deviance: 4,681.159 as fitted, 4,703.628 in the tariff
#> 
#>  rating_factor level fitted tariff
#>            age    18  2.117  1.633
#>            age    19  1.911  1.592
#>            age    20  1.727  1.552
#>            age    21  1.564  1.513
#>            age    22  1.420  1.476
#>            age    23  1.294  1.439
#>            age    24  1.185  1.404
#>            age    25  1.092  1.371
#>            age    26  1.012  1.339
#>            age    27  0.946  1.308
#>            age    28  0.892  1.279
#>            age    29  0.849  1.251
#> ... and 60 more in $relativities
head(predict(tariff, motor_policies))
#> [1] 0.08571184 0.11909228 0.10038638 0.04303423 0.08349022 0.09112589
```
