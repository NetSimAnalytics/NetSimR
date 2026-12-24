# A simulated book of renewals

600 simulated commercial policies of a year of renewals, with the
premium, exposure, limit and deductible of last year and this year: the
example of
[`rate_change`](https://netsimr.netsimanalytics.com/reference/rate_change.md)
and of the rate change tool. The rates fall a little in Property and
more in Cyber, and rise in Liability. Nothing in it comes from a real
book. The script that made it is in the package's source, under
data-raw.

## Usage

``` r
renewal_book
```

## Format

A data frame with 600 rows, one per policy, and 15 columns:

- policy:

  the policy's identifier;

- renewal_date:

  its renewal date, in 2026;

- class:

  Property, Liability or Cyber;

- underwriter:

  Underwriter A to D;

- region:

  UK, Europe, North America or Rest of world;

- expiring_premium, renewing_premium:

  the premium of last year (empty for a new policy) and this year (empty
  for one that lapsed);

- expiring_exposure, renewing_exposure:

  the sum insured for Property, the turnover for Liability and Cyber;

- expiring_limit, renewing_limit:

  the limit in excess of the deductible, empty for a Property policy
  without one;

- expiring_deductible, renewing_deductible:

  the deductible;

- other_change:

  what other changes of the cover are worth, as a share of the premium,
  empty for none;

- technical_premium:

  this year's premium by a pricing model.

## See also

[`run_shiny_rate_change_tool`](https://netsimr.netsimanalytics.com/reference/run_shiny_rate_change_tool.md).

## Examples

``` r
table(renewal_book$class, is.na(renewal_book$expiring_premium))
#>            
#>             FALSE TRUE
#>   Cyber       126    9
#>   Liability   175   25
#>   Property    236   29
```
