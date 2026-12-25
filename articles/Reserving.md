# Claims reserving with the chain ladder and its relatives

## 1. Introduction

This vignette estimates the reserves of a claims triangle: the claims of
each origin period (such as an accident year) that are still to be paid
or reported. It goes from the chain ladder to methods that use premiums,
measures how uncertain the reserves are, and projects paid and incurred
claims together.

Every method here also runs in the reserving tool,
[`run_shiny_reserving_tool()`](https://netsimr.netsimanalytics.com/reference/run_shiny_reserving_tool.md),
where the link ratios can be left out with a click and the method of
each origin chosen from a list.

## 2. A triangle

A triangle is a matrix of cumulative claims, one row per origin and one
column per development period, with `NA` for the future. `raa_triangle`
holds the incurred claims of the Reinsurance Association of America (in
thousands), a triangle much used to compare methods:

``` r

library("NetSimR")
raa_triangle
```

    ##       development
    ## origin    1     2     3     4     5     6     7     8     9    10
    ##   1981 5012  8269 10907 11805 13539 16181 18009 18608 18662 18834
    ##   1982  106  4285  5396 10666 13782 15599 15496 16169 16704    NA
    ##   1983 3410  8992 13873 16141 18735 22214 22863 23466    NA    NA
    ##   1984 5655 11555 15766 21266 23425 26083 27067    NA    NA    NA
    ##   1985 1092  9565 15836 22169 25955 26180    NA    NA    NA    NA
    ##   1986 1513  6445 11702 12935 15852    NA    NA    NA    NA    NA
    ##   1987  557  4020 10946 12314    NA    NA    NA    NA    NA    NA
    ##   1988 1351  6947 13112    NA    NA    NA    NA    NA    NA    NA
    ##   1989 3133  5395    NA    NA    NA    NA    NA    NA    NA    NA
    ##   1990 2063    NA    NA    NA    NA    NA    NA    NA    NA    NA

Data usually comes as a table, one row per origin and development
period, or one row per payment.
[`as_triangle()`](https://netsimr.netsimanalytics.com/reference/as_triangle.md)
builds the triangle from it. With incremental amounts, those of the same
cell are added up:

``` r

head(simulated_motor_claims)
```

    ##   accident_year development_year    paid incurred earned_premium
    ## 1          2014                1 1644095  3709012        8150000
    ## 2          2014                2 1502381  1044516        8150000
    ## 3          2014                3  714586   164925        8150000
    ## 4          2014                4  491949   222467        8150000
    ## 5          2014                5  362668    48340        8150000
    ## 6          2014                6  249976    64828        8150000

``` r

motor <- as_triangle(simulated_motor_claims, "accident_year", "development_year", "paid", cumulative = FALSE)
motor[1:4, 1:6]
```

    ##       development
    ## origin       1       2       3       4       5       6
    ##   2014 1644095 3146476 3861062 4353011 4715679 4965655
    ##   2015 1879754 3451386 4286565 4805419 5109496 5419496
    ##   2016 1948022 3576956 4752049 5456660 5792357 6080841
    ##   2017 2248011 3842756 5095157 5668707 6200949 6579528

A claims system usually gives a listing instead: a row per payment, with
the claim’s accident (or underwriting or reporting) date and the date
paid.
[`claims_triangle()`](https://netsimr.netsimanalytics.com/reference/claims_triangle.md)
builds the triangle from the dates, with origins and development periods
of a year, half year, quarter or month, as at a valuation date. Here
accident years are developed by quarter, with each claim capped at
50,000:

``` r

set.seed(1)
loss <- as.Date("2021-01-01") + sample(0:1825, 300, replace = TRUE)
listing <- data.frame(claim = 1:300, loss_date = loss, payment_date = loss + round(rexp(300, 1 / 400)),
                      paid = round(rlnorm(300, 8, 1.2)))
quarterly <- suppressWarnings(claims_triangle(listing, "loss_date", "payment_date", "paid", development_period = "quarter",
                                              valuation_date = "2025-12-31", claim = "claim", large_loss = 5e4))
quarterly[, 1:8]
```

    ##          1     2      3      4      5      6      7      8
    ## 2021  1029 17421  58632  70879 111902 150641 172289 188704
    ## 2022   489 45811  62672  98949 139144 192289 208965 219346
    ## 2023 17322 60966  87301 171147 207687 227755 250660 258806
    ## 2024 16735 72069 144775 178249 188678 195537 210636 251731
    ## 2025 10389 23027  47463  80016     NA     NA     NA     NA

The origins here are four development periods long, which the reserving
functions find from the triangle. The data set
`simulated_quarterly_claims` is a longer example of the same form, whose
true reserve is known. When you discount such a triangle, give the
length of its development periods: `period = 0.25` for quarters.

The warning of
[`claims_triangle()`](https://netsimr.netsimanalytics.com/reference/claims_triangle.md)
says that the payments after the valuation date are left out. With
`values = "snapshots"` each row is a claim’s incurred as at its date
instead, and `by` gives a triangle for each class of business.
NetReserve does the same with its “A claims listing” layout.

## 3. The chain ladder and Mack’s standard errors

The chain ladder develops each origin’s latest claims to ultimate with
the average ratio of one development period’s claims to the previous
one’s.
[`chain_ladder()`](https://netsimr.netsimanalytics.com/reference/chain_ladder.md)
also gives Mack’s standard error of each origin’s reserve and of the
total, split into the process error (the randomness of the claims to
come) and the parameter error (that of the estimated factors):

``` r

cl <- chain_ladder(raa_triangle)
cl
```

    ## Chain ladder 
    ## 
    ##  origin  latest developed ultimate   ibnr     se    cv process_se parameter_se
    ##    1981  18,834     1.000   18,834      0      0                0            0
    ##    1982  16,704     0.991   16,858    154    143 0.928        104           98
    ##    1983  23,466     0.974   24,083    617    592 0.959        451          383
    ##    1984  27,067     0.943   28,703  1,636    713 0.436        530          476
    ##    1985  26,180     0.905   28,927  2,747  1,452 0.529      1,219          790
    ##    1986  15,852     0.813   19,501  3,649  1,995 0.547      1,820          817
    ##    1987  12,314     0.694   17,749  5,435  2,204 0.405      2,039          837
    ##    1988  13,112     0.546   24,019 10,907  5,354 0.491      4,946        2,051
    ##    1989   5,395     0.336   16,045 10,650  6,332 0.595      6,034        1,918
    ##    1990   2,063     0.112   18,402 16,339 24,566 1.503     23,464        7,275
    ##   Total 160,987     0.755  213,122 52,135 26,881 0.516     24,917       10,085

``` r

round(cl$factors, 3)
```

    ##   1-2   2-3   3-4   4-5   5-6   6-7   7-8   8-9  9-10 
    ## 2.999 1.624 1.271 1.172 1.113 1.042 1.033 1.017 1.009

The IBNR is the ultimate less the latest claims: for an incurred
triangle the claims not yet reported, for a paid one the case reserves
as well. These results match those of the ChainLadder package’s
`MackChainLadder()`; the [validation
article](https://netsimr.netsimanalytics.com/articles/validation.html)
on the package’s website compares the two on 17 triangles, and with the
tables of Mack’s papers.

### Testing the assumptions

The chain ladder assumes that calendar periods have no effect of their
own and that an origin’s development factors are uncorrelated.
[`mack_tests()`](https://netsimr.netsimanalytics.com/reference/mack_tests.md)
runs Mack’s (1994) two tests of these. RAA passes both, with the same
figures as the ChainLadder package’s `cyEffTest()` and `dfCorTest()`:

``` r

mack_tests(raa_triangle)
```

    ## Mack's tests of the chain ladder's assumptions
    ## 
    ## Calendar period effects: Z = 14, expected 12.88, 95% range 8.97 to 16.78: no calendar effect found.
    ## Correlation of the development factors: T = 0.0696, 50% range -0.1275 to 0.1275: no correlation found.

When the calendar test fails, some diagonals are mostly high or mostly
low link ratios, as claims inflation or a change in case reserving makes
them.
[`berquist_sherman()`](https://netsimr.netsimanalytics.com/reference/berquist_sherman.md)
restates past paid and incurred claims at the latest settlement rates
and case reserve adequacy, from triangles of reported and settled claim
counts, before the chain ladder.

### Choosing the factors

The volume-weighted factors can be replaced by simple averages, limited
to the latest calendar periods, or computed without the link ratios that
look out of line. The first link ratio of 1982 is 40: its claims grew
from 106 to 4,285.

``` r

round(cl$link_ratios[1:3, 1:3], 2)
```

    ##       development
    ## origin   1-2  2-3  3-4
    ##   1981  1.65 1.32 1.08
    ##   1982 40.42 1.26 1.98
    ##   1983  2.64 1.54 1.16

``` r

exclude <- matrix(FALSE, 10, 9)
exclude[2, 1] <- TRUE
selected <- chain_ladder(raa_triangle, average = "simple", periods = 5, exclude = exclude)
round(selected$factors, 3)
```

    ##   1-2   2-3   3-4   4-5   5-6   6-7   7-8   8-9  9-10 
    ## 5.420 1.889 1.229 1.190 1.127 1.043 1.034 1.018 1.009

``` r

selected$total[c("ultimate", "ibnr", "se")]
```

    ##  ultimate      ibnr        se 
    ## 236873.41  75886.41  27435.99

A factor can also be set by judgement, in place of its average. The
reason goes with it, so that the selection can be explained later:
`selections` shows each average, the factor used and why. The
Bornhuetter-Ferguson, Cape Cod and discounting functions below take the
selected factors, and `bootstrap_chain_ladder(factors = )` centres its
simulations on them.

``` r

judged <- chain_ladder(raa_triangle, factors = c("1-2" = 2.5),
                       reasons = c("1-2" = "The ratio of 40 for 1982 distorts the average"))
head(judged$selections, 3)
```

    ##   factor  average selected entered
    ## 1    1-2 2.999359 2.500000    TRUE
    ## 2    2-3 1.623523 1.623523   FALSE
    ## 3    3-4 1.270888 1.270888   FALSE
    ##                                          reason
    ## 1 The ratio of 40 for 1982 distorts the average
    ## 2                                              
    ## 3

``` r

judged$total[c("ultimate", "ibnr", "se")]
```

    ##  ultimate      ibnr        se 
    ## 210058.43  49071.43  26664.44

Which choice is better can be tested on the triangle itself.
[`backtest_development()`](https://netsimr.netsimanalytics.com/reference/backtest_development.md)
cuts the latest diagonals off in turn, fits each choice of averages,
calendar periods and outliers left out to what is left, and scores how
well it predicts the next diagonal. On RAA the volume-weighted factors
of all periods predict best, and the best three choices’ IBNR shows how
much the selection matters:

``` r

bt <- backtest_development(raa_triangle)
head(bt$table[, c("rank", "choice", "actual_to_expected", "rmse", "ibnr")], 5)
```

    ##   rank                                                       choice
    ## 1    1                                 Volume-weighted, all periods
    ## 2    2 Volume-weighted, all periods, without the highest and lowest
    ## 3    3                            Volume-weighted, latest 5 periods
    ## 4    4                            Volume-weighted, latest 3 periods
    ## 5    5     Simple, latest 3 periods, without the highest and lowest
    ##   actual_to_expected     rmse     ibnr
    ## 1          0.9860177 2255.197 52135.23
    ## 2          1.0078726 2387.989 52449.76
    ## 3          0.9280410 2408.223 61792.21
    ## 4          0.7935179 2901.582 55891.53
    ## 5          0.7782532 2941.152 62379.55

``` r

bt$ibnr_range
```

    ## [1] 52135.23 61792.21

### A tail

The triangle stops at ten years, but claims can develop after that. A
tail factor takes the last development period to ultimate. It can be
entered, or fitted as a curve to the factors and extrapolated: an
exponential or inverse power curve, or Bondy’s generalised curve:

``` r

tailed <- chain_ladder(raa_triangle, tail = "exponential")
tailed$tail
```

    ## [1] 1.009436

``` r

tailed$total[c("ultimate", "ibnr", "se")]
```

    ##  ultimate      ibnr        se 
    ## 215133.20  54146.20  27153.69

``` r

chain_ladder(raa_triangle, tail = "bondy")$tail
```

    ## [1] 1.0118

The methods that need to know when the tail is paid, those with claims
inflation and the discounting, pay it over the next periods as its curve
falls. `tail_payments` sets another number of periods. An inverse power
curve falls so slowly that future inflation can make its payments grow,
and the reserve would then depend mostly on how far the curve is
extrapolated. Such a tail is paid in the period after the triangle’s
last instead, and a warning gives both reserves;
`tail_payments = "curve"` follows the curve all the same.

## 4. Methods with premiums

The chain ladder relies only on each origin’s own claims, which for the
latest origins are few. The Bornhuetter-Ferguson method adds an a priori
ultimate, premium times an expected loss ratio, and keeps the latest
claims plus the share of the a priori still to develop. Benktander
iterates the method once more, and the Cape Cod estimates the loss ratio
from the triangle itself. The simulated motor portfolio has premiums:

``` r

premium <- unique(simulated_motor_claims[c("accident_year", "earned_premium")])$earned_premium
cl_motor <- chain_ladder(motor)
bf <- bornhuetter_ferguson(cl_motor, premium, loss_ratio = 0.68)
bk <- bornhuetter_ferguson(cl_motor, premium, loss_ratio = 0.68, iterations = 2)
cc <- cape_cod(cl_motor, premium)
cc$total[["loss_ratio"]]
```

    ## [1] 0.6971151

``` r

ultimates <- data.frame(
  origin = cl_motor$by_origin$origin,
  developed = round(cl_motor$by_origin$developed, 3),
  chain_ladder = round(cl_motor$by_origin$ultimate),
  bornhuetter_ferguson = round(bf$by_origin$ultimate),
  benktander = round(bk$by_origin$ultimate),
  cape_cod = round(cc$by_origin$ultimate)
)
tail(ultimates, 4)
```

    ##    origin developed chain_ladder bornhuetter_ferguson benktander cape_cod
    ## 9    2022     0.826      6801772              6900577    6818999  6932912
    ## 10   2023     0.724      7311556              7476373    7357122  7531398
    ## 11   2024     0.565      9692085              8938032    9364312  9025090
    ## 12   2025     0.300      8078939              7985219    8013302  8125270

For the latest years the chain ladder multiplies few claims by large
factors: for 2024, 57% developed, its ultimate is 9.7 million, against
8.9 to 9.4 million from the methods that lean on the premium. For the
older years all the methods agree. Divided by the premiums, the
ultimates give each year’s loss ratio, a starting point for pricing:

``` r

round(tail(cc$by_origin$ultimate_loss_ratio, 4), 3)
```

    ## [1] 0.640 0.648 0.771 0.695

## 5. How uncertain the reserves are

### Until the claims are all paid

Mack’s standard error measures the uncertainty of the reserve until
every claim is paid. A bootstrap gives the whole distribution: England
and Verrall’s method resamples the residuals of an over-dispersed
Poisson chain ladder, refits it to each simulated triangle and simulates
the future payments:

``` r

boot <- bootstrap_chain_ladder(raa_triangle, n = 5000, seed = 1)
round(boot$total[c("ibnr", "se", "p75", "p99.5")])
```

    ##   ibnr     se    p75  p99.5 
    ##  54261  19720  66117 117015

``` r

hist(boot$total_reserves, breaks = 50, main = "Simulated total IBNR", xlab = NULL)
abline(v = boot$total[c("ibnr", "p99.5")], lty = c(1, 2))
```

![](Reserving_files/figure-html/bootstrap-1.png)

### Over one year

Solvency II looks at one year: how much the ultimate can move as the
next year’s claims emerge and the factors are estimated again, the
claims development result. Merz and Wuthrich’s formulas give its
standard error, which is below Mack’s, as part of the uncertainty is
resolved only in later years:

``` r

merz_wuthrich(raa_triangle)
```

    ## Merz-Wuthrich one-year claims development result 
    ## 
    ##  origin  latest ultimate   ibnr one_year_se mack_se
    ##    1981  18,834   18,834      0           0       0
    ##    1982  16,704   16,858    154         143     143
    ##    1983  23,466   24,083    617         570     592
    ##    1984  27,067   28,703  1,636         378     713
    ##    1985  26,180   28,927  2,747       1,299   1,452
    ##    1986  15,852   19,501  3,649       1,668   1,995
    ##    1987  12,314   17,749  5,435       1,186   2,204
    ##    1988  13,112   24,019 10,907       4,691   5,354
    ##    1989   5,395   16,045 10,650       4,707   6,332
    ##    1990   2,063   18,402 16,339      23,610  24,566
    ##   Total 160,987  213,122 52,135      25,166  26,881

## 6. Paid and incurred claims together

The chain ladders of paid and of incurred claims often disagree. An
origin whose paid claims are low against its incurred claims is
projected low on paid and high on incurred. The Munich chain ladder of
Quarg and Mack corrects each factor by how far the origin’s paid to
incurred ratio is from its development period’s average, so that the two
projections meet:

``` r

mcl <- munich_chain_ladder(quarg_mack_paid, quarg_mack_incurred)
shown <- mcl$by_origin[, c("origin", "latest_ratio", "chain_ladder_paid", "chain_ladder_incurred",
                           "ultimate_paid", "ultimate_incurred")]
shown[-1] <- round(shown[-1], 2)
shown
```

    ##   origin latest_ratio chain_ladder_paid chain_ladder_incurred ultimate_paid
    ## 1      1         0.98           2131.00               2174.00       2131.00
    ## 2      2         0.96           2380.39               2445.00       2384.84
    ## 3      3         0.97           4652.18               4581.51       4553.62
    ## 4      4         0.95           6181.61               6126.36       6069.51
    ## 5      5         0.96           5055.60               4839.02       4878.95
    ## 6      6         0.91           4934.09               4476.12       4599.00
    ## 7      7         0.41           6128.34               8428.84       7504.58
    ##   ultimate_incurred
    ## 1           2174.00
    ## 2           2443.22
    ## 3           4634.36
    ## 4           6182.35
    ## 5           4957.81
    ## 6           4672.40
    ## 7           7655.38

The case outstanding method projects each origin from its case reserves
alone: the payments of each period and the case reserves left, as ratios
to the case reserves before them. It suits claims that are all reported,
as in report-year triangles:

``` r

case_outstanding(quarg_mack_paid, quarg_mack_incurred)$total
```

    ##     latest_paid     latest_case latest_incurred future_payments        ultimate 
    ##       25525.000        4169.000       29694.000        8528.722       34484.225 
    ##            ibnr          unpaid 
    ##        4790.225        8959.225

## 7. Large losses, gross and net of reinsurance

A few large claims can bend the factors of a whole triangle.
[`large_losses()`](https://netsimr.netsimanalytics.com/reference/large_losses.md)
splits a claims listing at a threshold: a triangle with each claim
capped there, which develops steadily, a triangle of the number of
claims above it, and the large claims themselves.
[`gross_to_net_reserve()`](https://netsimr.netsimanalytics.com/reference/gross_to_net_reserve.md)
then adds the large losses back, those known and those still to emerge,
and takes the excess of loss layers off each of them. The listing here
is simulated, claim by claim until the last payment, by
[`simulate_claim_histories()`](https://netsimr.netsimanalytics.com/reference/simulate_claim_histories.md):

``` r

history <- simulate_claim_histories(years = 8, claims = 200, severity_params = c(8, 1.8), seed = 2)
split <- large_losses(history$transactions, "loss_date", "transaction_date", "incurred", "claim",
                      threshold = 1e5, valuation_date = history$valuation_date)
split$numbers[, 1:8]
```

    ##      1  2  3  4  5  6  7  8
    ## 2016 3 10 10 10 10 10 10 10
    ## 2017 5  7  8  7  7  7  7 NA
    ## 2018 5  5  5  5  5  5 NA NA
    ## 2019 3  5  5  5  5 NA NA NA
    ## 2020 5  8  8  8 NA NA NA NA
    ## 2021 2  3  3 NA NA NA NA NA
    ## 2022 2  4 NA NA NA NA NA NA
    ## 2023 6 NA NA NA NA NA NA NA

``` r

net <- gross_to_net_reserve(split, retention = 250000, limit = 750000, severity_cap = 5e6)
round(net$total[c("ibnr", "ceded_ibnr", "net_ibnr")])
```

    ##       ibnr ceded_ibnr   net_ibnr 
    ##    1275941     134584    1141357

The layers here are claim by claim: reinstatement limits, aggregate
deductibles and events of several claims are not taken into account.

## 8. Which method suits the claims

With real claims the reserve that was needed is known only years later.
With simulated ones it is known at once, so a method can be tried on a
portfolio like yours.
[`compare_reserving_methods()`](https://netsimr.netsimanalytics.com/reference/compare_reserving_methods.md)
simulates many and reserves each with every method. Here the claims
reported in the latest year are settled twice as fast as before:

``` r

compared <- compare_reserving_methods(20, years = 8, claims = 200, seed = 1,
                                      settlement_speed = c(1, 1, 1, 1, 1, 1, 1, 2))
compared
```

    ## 20 simulated portfolios; the mean reserve needed is 1,457,161 
    ## 
    ##                 Method   Reserve  Bias Error Too low
    ##      chain ladder paid 2,482,981 70.4% 77.8%    0.0%
    ##  chain ladder incurred 1,453,814 -0.2%  9.1%   45.0%
    ##   bornhuetter-ferguson 1,797,921 23.4% 27.3%   10.0%
    ##               cape cod 1,876,846 28.8% 32.9%    0.0%
    ##     payments per claim 1,799,559 23.5% 27.6%    5.0%
    ##           average cost 2,488,214 70.8% 78.2%    0.0%

The chain ladder of the payments takes the faster payments for larger
claims, and its reserve is on average 70% too high. That of the incurred
claims is not misled, as the case estimates did not change. The result
depends on what is assumed of the claims, so describe your own portfolio
before you read much into it.

The two methods named after the cost of a claim, in
[`average_cost_reserve()`](https://netsimr.netsimanalytics.com/reference/average_cost_reserve.md),
project the number of claims and their average cost apart, with the
claims inflation.

## 9. From one valuation to the next

At the next valuation the first question is what changed.
[`reserving_valuation()`](https://netsimr.netsimanalytics.com/reference/reserving_valuation.md)
records a valuation: the ultimate selected for each origin, by its
method, and the factors behind it.
[`roll_forward()`](https://netsimr.netsimanalytics.com/reference/roll_forward.md)
compares the next one with it. Here is the RAA triangle a year ago,
valued with volume-weighted factors, and now, with those of the latest
five calendar years:

``` r

a_year_ago <- raa_triangle[1:9, 1:9]
a_year_ago[row(a_year_ago) + col(a_year_ago) > 10] <- NA
then <- reserving_valuation(a_year_ago)
now <- reserving_valuation(raa_triangle, periods = 5)
rolled <- roll_forward(now, then)
rolled
```

    ## Roll-forward from the previous valuation
    ## 
    ##                                       Claims    IBNR Ultimate
    ##  Previous valuation                  143,693  66,211  209,904
    ##  Expected development                 22,360 -22,360        0
    ##  Actual less expected development     -7,129  -8,445  -15,574
    ##  Factors updated with the new claims       0     390      390
    ##  Changed factors and tail                  0     571      571
    ##  Changed premiums and loss ratios          0       0        0
    ##  Changed methods                           0       0        0
    ##  New origins                           2,063  25,425   27,488
    ##  This valuation                      160,987  61,792  222,779
    ## 
    ## Actual to expected development: 68.1%, -0.62 standard errors from the expected

The claims developed less than the previous valuation expected, which
lowers the ultimates by more than the shortfall, as the chain ladder
projects it forward. The next lines tell what the new diagonal does to
the factors apart from the choice of five years, and the new origin has
a line of its own. By origin, `z` is the difference from the expected
development over Mack’s standard error:

``` r

shown <- rolled$by_origin[, c("origin", "expected", "actual", "z", "previous_ultimate", "ultimate")]
shown[-c(1, 4)] <- round(shown[-c(1, 4)])
shown$z <- round(shown$z, 1)
shown
```

    ##    origin expected actual    z previous_ultimate ultimate
    ## 1    1981        0    172   NA             18662    18834
    ## 2    1982       47    535  4.1             16216    16858
    ## 3    1983      868    603 -1.5             23800    24083
    ## 4    1984     1147    984 -0.1             28346    28703
    ## 5    1985     3958    225 -3.7             32508    28927
    ## 6    1986     2111   2917  0.8             18845    19501
    ## 7    1987     3203   1368 -0.6             20613    17803
    ## 8    1988     4092   6165  0.7             20788    23604
    ## 9    1989     6935   2262 -0.4             30126    16978
    ## 10   1990       NA     NA   NA                NA    27488

NetReserve does the same on its Roll-forward tab, from the settings file
saved at the previous valuation. That file, and the report, can also
record who prepared and reviewed the valuation; both then say when the
data or the settings changed after it was approved.

## 10. References

Mack, T. (1993). Distribution-free calculation of the standard error of
chain ladder reserve estimates. ASTIN Bulletin 23(2), 213-225.

England, P. D. and Verrall, R. J. (2002). Stochastic claims reserving in
general insurance. British Actuarial Journal 8(3), 443-518.

Merz, M. and Wuthrich, M. V. (2008). Modelling the claims development
result for solvency purposes. CAS E-Forum, Fall 2008, 542-568.

Quarg, G. and Mack, T. (2004). Munich chain ladder. Blatter DGVFM 26(4),
597-630.

Mack, T. (1994). Measuring the variability of chain ladder reserve
estimates. Casualty Actuarial Society Forum, Spring 1994, 101-182.

Berquist, J. R. and Sherman, R. E. (1977). Loss reserve adequacy
testing: a comprehensive, systematic approach. Proceedings of the
Casualty Actuarial Society 64, 123-184.

Friedland, J. (2010). Estimating Unpaid Claims Using Basic Techniques.
Casualty Actuarial Society.
