# Read a catastrophe model's loss table

Reads the output of a catastrophe model as a year loss table: from a
year loss table (a row for each event of each simulated year), or from
an event loss table (a row for each event with its annual rate and
loss), whose years are then simulated. The result gives exceedance
curves
([`cat_exceedance`](https://netsimr.netsimanalytics.com/reference/cat_exceedance.md)),
prices occurrence layers
([`cat_layer`](https://netsimr.netsimanalytics.com/reference/cat_layer.md))
and its annual losses can be a line of
[`simulate_portfolio`](https://netsimr.netsimanalytics.com/reference/simulate_portfolio.md).

## Usage

``` r
cat_loss_table(
  data,
  type = c("ylt", "elt"),
  loss,
  year = NULL,
  years = NULL,
  rate = NULL,
  sd = NULL,
  exposure = NULL,
  event = NULL,
  order = NULL,
  seed = NULL
)
```

## Arguments

- data:

  A data frame, a row per event (and year).

- type:

  `"ylt"` for a year loss table, `"elt"` for an event loss table.

- loss:

  The name of the column of losses (an event's mean loss, in an event
  loss table).

- year:

  The name of the column of the simulated year, for a year loss table.

- years:

  The number of simulated years. For a year loss table, the years the
  model ran, as those without an event are often left out of the file;
  by default the largest year number. For an event loss table, the years
  to simulate (10,000 by default).

- rate:

  The name of the column of annual rates, for an event loss table.

- sd:

  The names of one or two columns of standard deviations, or `NULL`.

- exposure:

  The name of the column of the event's exposed value (its largest
  loss), needed with `sd`.

- event:

  The name of the column of event identifiers, or `NULL`.

- order:

  The name of a column that orders the events of a year (a day or a
  date), or `NULL` for the order of the rows. It orders the events of
  the result; what a layer recovers in a year, up to its reinstatements,
  is the same in any order.

- seed:

  A whole number for a reproducible simulation, or `NULL`.

## Value

A list of class `netsimr_ylt`: `events`, a data frame with the year,
event and loss of each event in order; `years`, the number of years;
`annual`, the total loss of each year (0 for the years without an
event); and `type`.

## Details

An event loss table is sampled as usual: the number of events of a year
is Poisson with the total rate, and each is an event of the table with a
probability in proportion to its rate. With a standard deviation and an
exposure, an event's loss is drawn from a beta distribution of the
exposure with the event's mean and standard deviation (secondary
uncertainty); without them it is the mean loss. When the standard
deviation is given in two parts, the independent and the correlated one,
give both columns: they are added, as the event's losses are taken as a
whole.

## See also

[`cat_exceedance`](https://netsimr.netsimanalytics.com/reference/cat_exceedance.md),
[`cat_layer`](https://netsimr.netsimanalytics.com/reference/cat_layer.md).

## Examples

``` r
elt <- data.frame(event = 1:4, rate = c(0.1, 0.04, 0.01, 0.002),
                  mean_loss = c(2e6, 1e7, 4e7, 2e8), sd = c(1e6, 6e6, 2e7, 8e7),
                  exposure = c(5e7, 2e8, 5e8, 1e9))
ylt <- cat_loss_table(elt, "elt", loss = "mean_loss", rate = "rate", sd = "sd",
                      exposure = "exposure", years = 20000, seed = 1)
cat_exceedance(ylt)
#> Average annual loss 1,345,368 (standard deviation 10,182,807) over 20,000 years
#> 
#>  Return period         OEP         AEP    OEP TVaR    AEP TVaR
#>              2           0           0   2,639,794   2,690,736
#>              5           0           0   6,599,484   6,726,841
#>             10   1,746,646   1,767,770  12,656,894  12,907,704
#>             25   5,831,488   6,006,190  27,235,294  27,698,810
#>             50  13,781,855  14,176,893  45,168,177  45,830,474
#>            100  25,590,804  25,929,596  71,813,381  72,756,354
#>            200  48,408,143  49,036,983 109,514,140 110,428,265
#>            250  53,248,464  54,847,186 124,176,378 125,061,628
#>            500  77,816,063  77,816,063 187,115,108 187,326,255
#>           1000 184,375,410 184,375,410 249,194,811 249,617,105
```
