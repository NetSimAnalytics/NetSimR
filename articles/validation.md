# Validation: NetSimR against other packages and published results

This page compares NetSimR’s results with those of other R packages, and
with the tables printed in the papers the methods come from. It is for
anyone who has to show that a model’s software was checked before it was
relied on, and for anyone choosing a package.

- **The comparisons run each time this website is built**, with the
  versions listed [at the end](#versions). If one falls outside its
  tolerance, the build stops and the new version of the site isn’t
  published. The code is all here, so you can run it on your own
  computer. It needs NetSimR 0.4.1 or later: until that is on CRAN,
  install the [version on
  GitHub](https://github.com/NetSimAnalytics/NetSimR#installation).
- **Where the results differ, [section 7](#differences) says why.**
  There are five cases.
- **For a model inventory or a validation file**, the [validation
  evidence
  pack](https://netsimr.netsimanalytics.com/articles/validation-pack.md)
  puts these results with the tests, the change history and the known
  limitations, and comes as a PDF.
- **[Section 8](#not-covered) lists what isn’t compared here**, and
  [section 9](#summary) has every comparison in one table.

Each comparison is recorded with its largest relative difference: the
largest of \|NetSimR - reference\| / \|reference\| over all the figures
compared. Closed formulas should agree to the computer’s rounding, about
1e-15 to 1e-10. Fits found by an optimiser agree only as closely as both
optimisers converge.

``` r

library("NetSimR")

checks <- data.frame()
record <- function(area, compared, against, netsimr, reference, tolerance = 1e-8) {
  netsimr <- as.numeric(unlist(netsimr))
  reference <- as.numeric(unlist(reference))
  stopifnot(length(netsimr) == length(reference), length(netsimr) > 0,
            !anyNA(netsimr), !anyNA(reference))
  gap <- ifelse(netsimr == reference, 0, abs(netsimr - reference) / abs(reference))
  if (max(gap) > tolerance) stop(compared, " differs from ", against, " by ", signif(max(gap), 3))
  checks <<- rbind(checks, data.frame(area, compared, against, figures = length(gap),
                                      largest = max(gap), tolerance))
  invisible(max(gap))
}
```

## 1. Reserving, against ChainLadder

[ChainLadder](https://cran.r-project.org/package=ChainLadder) is the
established R package for claims reserving. It also comes with a good
collection of triangles, 17 of which are used here: paid and incurred,
from 7 to 17 periods, long and short tailed, some with factors below 1.

``` r

library("ChainLadder")
triangles <- list(RAA = RAA, GenIns = GenIns, ABC = ABC, UKMotor = UKMotor, MW2008 = MW2008, MW2014 = MW2014,
                  Mortgage = Mortgage, M3IR5 = M3IR5, MCLpaid = MCLpaid, MCLincurred = MCLincurred,
                  USAApaid = USAApaid, USAAincurred = USAAincurred,
                  PersonalAutoPaid = auto$PersonalAutoPaid, PersonalAutoIncurred = auto$PersonalAutoIncurred,
                  CommercialAutoPaid = auto$CommercialAutoPaid,
                  GeneralLiab = liab$GeneralLiab, AutoLiab = liab$AutoLiab)
```

### The chain ladder, the one-year view and Mack’s tests

For each triangle, with both rules for the last variance parameter: the
ultimate and Mack standard error of each origin and in total, against
[`MackChainLadder()`](http://mages.github.io/ChainLadder/reference/MackChainLadder.md);
the one-year standard errors of Merz and Wüthrich, against
[`CDR()`](http://mages.github.io/ChainLadder/reference/CDR.md); and
Mack’s tests of calendar year effects and of correlated factors, against
[`cyEffTest()`](http://mages.github.io/ChainLadder/reference/cyEffTest.md)
and
[`dfCorTest()`](http://mages.github.io/ChainLadder/reference/dfCorTest.md).

``` r

ours <- theirs <- list()
for (rule in c("log-linear", "Mack")) for (name in names(triangles)) {
  triangle <- triangles[[name]]
  cl <- chain_ladder(triangle, sigma = rule)
  one_year <- merz_wuthrich(triangle, sigma = rule)
  mack <- MackChainLadder(triangle, est.sigma = rule)
  cdr <- CDR(mack)
  last <- nrow(cdr)

  ours$ultimate <- c(ours$ultimate, cl$by_origin$ultimate)
  theirs$ultimate <- c(theirs$ultimate, summary(mack)$ByOrigin$Ultimate)
  ours$se <- c(ours$se, cl$by_origin$se, cl$total[["se"]])
  theirs$se <- c(theirs$se, summary(mack)$ByOrigin[["Mack.S.E"]], mack$Total.Mack.S.E)
  ours$one_year <- c(ours$one_year, one_year$by_origin$one_year_se, one_year$total[["one_year_se"]])
  theirs$one_year <- c(theirs$one_year, cdr[-last, 2], cdr[last, 2])
}
for (triangle in triangles) {
  tests <- mack_tests(triangle)
  calendar <- cyEffTest(triangle)
  ours$tests <- c(ours$tests, tests$calendar$z, tests$calendar$expected, tests$calendar$variance, tests$correlation$t)
  theirs$tests <- c(theirs$tests, calendar$Z, calendar$E, calendar$Var, dfCorTest(triangle)$T_stat)
}

record("Reserving", "Chain ladder ultimates, 17 triangles", "ChainLadder", ours$ultimate, theirs$ultimate)
record("Reserving", "Mack standard errors, 17 triangles", "ChainLadder", ours$se, theirs$se)
record("Reserving", "One-year standard errors, 17 triangles", "ChainLadder", ours$one_year, theirs$one_year)
record("Reserving", "Mack's two tests, 17 triangles", "ChainLadder", ours$tests, theirs$tests)
```

The totals of each triangle, with the log-linear rule:

| Triangle | Reserve, NetSimR | Reserve, ChainLadder | Standard error, NetSimR | Standard error, ChainLadder |
|:---|---:|---:|---:|---:|
| RAA | 52,135 | 52,135 | 26,881 | 26,881 |
| GenIns | 18,680,856 | 18,680,856 | 2,441,364 | 2,441,364 |
| ABC | 5,277,760 | 5,277,760 | 152,713 | 152,713 |
| UKMotor | 28,656 | 28,656 | 1,417 | 1,417 |
| MW2008 | 2,237,826 | 2,237,826 | 108,732 | 108,732 |
| MW2014 | 24,135 | 24,135 | 3,243 | 3,243 |
| Mortgage | 14,546,730 | 14,546,730 | 3,753,169 | 3,753,169 |
| M3IR5 | -1,831,505 | -1,831,505 | 266,306 | 266,306 |
| MCLpaid | 5,938 | 5,938 | 995 | 995 |
| MCLincurred | 3,377 | 3,377 | 995 | 995 |
| USAApaid | 1,964,890 | 1,964,890 | 148,923 | 148,923 |
| USAAincurred | -755,258 | -755,258 | 160,720 | 160,720 |
| PersonalAutoPaid | 624,247 | 624,247 | 29,859 | 29,859 |
| PersonalAutoIncurred | -2,430 | -2,430 | 28,090 | 28,090 |
| CommercialAutoPaid | 428,781 | 428,781 | 31,783 | 31,783 |
| GeneralLiab | 6,155,261 | 6,155,261 | 428,317 | 428,317 |
| AutoLiab | 2,063,612 | 2,063,612 | 163,151 | 163,151 |

### Averages, tails and link ratios left out

``` r

against_mack <- function(what, cl, mack) {
  record("Reserving", what, "ChainLadder",
         c(cl$by_origin$ultimate, cl$by_origin$se, cl$total[["se"]]),
         c(summary(mack)$ByOrigin$Ultimate, summary(mack)$ByOrigin[["Mack.S.E"]], mack$Total.Mack.S.E))
}
against_mack("Simple averages of the link ratios", chain_ladder(GenIns, average = "simple"),
             MackChainLadder(GenIns, alpha = 0))
against_mack("Regression through the origin", chain_ladder(GenIns, average = "regression"),
             MackChainLadder(GenIns, alpha = 2))
against_mack("A tail factor of 1.05", chain_ladder(GenIns, tail = 1.05), MackChainLadder(GenIns, tail = 1.05))
against_mack("A fitted exponential tail", chain_ladder(RAA, tail = "exponential"), MackChainLadder(RAA, tail = TRUE))

left_out <- matrix(FALSE, 10, 9)
left_out[2, 1] <- left_out[5, 3] <- TRUE
weights <- matrix(1, 10, 10)
weights[2, 1] <- weights[5, 3] <- 0
against_mack("Two link ratios left out", chain_ladder(RAA, exclude = left_out), MackChainLadder(RAA, weights = weights))
```

### The Munich chain ladder

``` r

munich <- munich_chain_ladder(MCLpaid, MCLincurred)$by_origin
reference <- summary(MunichChainLadder(MCLpaid, MCLincurred))$ByOrigin
record("Reserving", "Munich chain ladder ultimates", "ChainLadder",
       c(munich$ultimate_paid, munich$ultimate_incurred),
       c(reference[["Ult. Paid"]], reference[["Ult. Incurred"]]))
```

### Clark’s growth curves

Clark’s method finds its curve by maximum likelihood, so the two
packages agree as closely as their optimisers do. The curves here are
cut off at 20 years.

``` r

premium <- 1e7 + 4e5 * (0:9)
clark <- list(ldf = clark_growth(GenIns, truncation = 20),
              cape_cod = clark_growth(GenIns, truncation = 20, premium = premium, method = "cape cod"),
              weibull = clark_growth(GenIns, curve = "weibull", truncation = 20))
reference <- list(ldf = ClarkLDF(GenIns, maxage = 20),
                  cape_cod = ClarkCapeCod(GenIns, Premium = premium, maxage = 20),
                  weibull = ClarkLDF(GenIns, G = "weibull", maxage = 20))
total <- function(fit) unlist(tail(summary(fit), 1)[c("FutureValue", "StdError")])
record("Reserving", "Clark's reserve and standard error, three fits", "ChainLadder",
       lapply(clark, function(fit) fit$total[c("ibnr", "se")]), lapply(reference, total), tolerance = 0.005)
```

NetSimR’s fit has the higher likelihood. This is the log-likelihood of
the over-dispersed Poisson model, written out here independently of both
packages, at the two sets of parameters:

``` r

cumulative <- unclass(taylor_ashe_triangle)
increments <- cbind(cumulative[, 1], cumulative[, -1] - cumulative[, -10])
log_likelihood <- function(omega, theta) {
  growth <- function(age) age^omega / (age^omega + theta^omega)
  share <- diff(growth(c(0, 1:10 - 0.5)))
  sum(vapply(1:10, function(i) {
    known <- 1:(11 - i)
    fitted <- cumulative[i, 11 - i] / growth(11 - i - 0.5) * share[known]
    sum(increments[i, known] * log(fitted) - fitted)
  }, numeric(1)))
}
netsimr <- log_likelihood(clark$ldf$parameters[["omega"]], clark$ldf$parameters[["theta"]])
chainladder <- log_likelihood(reference$ldf$THETAG[[1]], reference$ldf$THETAG[[2]])
stopifnot(netsimr >= chainladder)
netsimr - chainladder
```

    ## [1] 0.3051069

### The bootstrap

The bootstrap is a simulation, so two runs never agree exactly. With
50,000 simulations each, on the Taylor and Ashe triangle:

``` r

simulations <- 50000
boot <- bootstrap_chain_ladder(GenIns, n = simulations, probs = c(0.75, 0.95, 0.995), seed = 1)
set.seed(1)
reference <- BootChainLadder(GenIns, R = simulations, process.distr = "gamma")
analytic <- tail(glmReserve(GenIns)$summary, 1)
```

|  | NetSimR | ChainLadder’s bootstrap | ChainLadder’s formula (glmReserve) |
|:---|---:|---:|---:|
| Mean reserve | 18,877,550 | 18,854,255 | 18,680,856 |
| Standard error | 3,063,168 | 3,006,133 | 2,945,661 |
| 75th percentile | 20,776,209 | 20,720,675 |  |
| 95th percentile | 24,233,366 | 24,070,622 |  |
| 99.5th percentile | 28,140,394 | 27,989,974 |  |

NetSimR’s standard error is about 2% above that of
[`BootChainLadder()`](http://mages.github.io/ChainLadder/reference/BootChainLadder.md).
This is a choice, not simulation error. The oldest origin’s last payment
and the newest origin’s only payment are fitted exactly, whatever the
data, so their residuals are always zero. NetSimR leaves these two out
when it resamples; ChainLadder draws them with the other 53, which
shrinks the parameter variance by 53/55. With the same shrinkage,
NetSimR’s figure is ChainLadder’s:

``` r

process <- boot$scale * boot$total[["ibnr"]]
with_zeros <- sqrt(process + (boot$total[["se"]]^2 - process) * 53 / 55)
c(NetSimR = with_zeros, ChainLadder = sd(reserve))
```

    ##     NetSimR ChainLadder 
    ##     3012957     3006133

``` r

record("Reserving", "Bootstrap mean", "ChainLadder", boot$total[["ibnr"]], mean(reserve), tolerance = 0.01)
record("Reserving", "Bootstrap standard error, with the zero residuals", "ChainLadder", with_zeros, sd(reserve),
       tolerance = 0.02)
```

## 2. Reserving, against the published tables

The figures below are typed in from the papers, to the digits they
print.

**Mack (1993)**, Tables 2 and 3: the Taylor and Ashe triangle, with
reserves in thousands and standard errors as a percentage of the
reserve. **Mack (1994)**: the triangle of the Reinsurance Association of
America.

``` r

mack_1993 <- data.frame(reserve = c(95, 470, 710, 985, 1419, 2178, 3920, 4279, 4626, 18681),
                        percent = c(80, 26, 19, 27, 29, 26, 22, 23, 29, 13))
mack_1994 <- data.frame(reserve = c(154, 617, 1636, 2747, 3649, 5435, 10907, 10650, 16339, 52135),
                        se = c(206, 623, 747, 1469, 2002, 2209, 5358, 6333, 24566, 26909))
origins_and_total <- function(cl, column) c(cl$by_origin[[column]][-1], cl$total[[column]])

taylor_ashe <- chain_ladder(taylor_ashe_triangle, sigma = "Mack")
raa <- chain_ladder(raa_triangle, sigma = "Mack")
record("Reserving", "Reserves and standard errors, as printed", "Mack (1993)",
       c(round(origins_and_total(taylor_ashe, "ibnr") / 1000), round(100 * origins_and_total(taylor_ashe, "cv"))),
       mack_1993, tolerance = 0)
record("Reserving", "Reserves and standard errors, as printed", "Mack (1994)",
       c(round(origins_and_total(raa, "ibnr")), round(origins_and_total(raa, "se"))), mack_1994, tolerance = 0)
```

Every figure in both tables is the same, to the last digit printed.

**Merz and Wüthrich (2008)**: the one-year standard error, and Mack’s
until ultimate, for each origin and in total.

``` r

paper <- data.frame(one_year = c(567, 1488, 3923, 9723, 28443, 20954, 28119, 53320, 81080),
                    ultimate = c(567, 1566, 4157, 10536, 30319, 35967, 45090, 69552, 108401))
fit <- merz_wuthrich(MW2008, sigma = "Mack")
ours <- data.frame(one_year = c(fit$by_origin$one_year_se[-1], fit$total[["one_year_se"]]),
                   ultimate = c(fit$by_origin$mack_se[-1], fit$total[["mack_se"]]))
stopifnot(abs(ours - paper) < 3)
record("Reserving", "One-year and ultimate standard errors", "Merz and Wüthrich (2008)", ours, paper, tolerance = 0.002)
```

| Origin | One year, NetSimR | One year, paper | Ultimate, NetSimR | Ultimate, paper |
|:-------|------------------:|----------------:|------------------:|----------------:|
| 1      |               566 |             567 |               566 |             567 |
| 2      |             1,487 |           1,488 |             1,564 |           1,566 |
| 3      |             3,923 |           3,923 |             4,157 |           4,157 |
| 4      |             9,723 |           9,723 |            10,536 |          10,536 |
| 5      |            28,443 |          28,443 |            30,319 |          30,319 |
| 6      |            20,954 |          20,954 |            35,967 |          35,967 |
| 7      |            28,119 |          28,119 |            45,090 |          45,090 |
| 8      |            53,321 |          53,320 |            69,552 |          69,552 |
| Total  |            81,081 |          81,080 |           108,401 |         108,401 |

Every figure is within three dollars of the paper’s.

**Clark (2003)**: the Taylor and Ashe triangle with a loglogistic curve
cut off at 240 months. The paper measures ages in months, so its theta
is 12 times NetSimR’s.

``` r

paper <- data.frame(ldf = c(1.434294, 48.6249, 65029, 28987633, 4885707),
                    cape_cod = c(1.447634, 48.0205, 61577, 29707484, 3422547))
figures <- function(fit) c(fit$parameters[["omega"]], 12 * fit$parameters[["theta"]], fit$parameters[["sigma2"]],
                           fit$total[["ibnr"]], fit$total[["se"]])
ours <- data.frame(ldf = figures(clark$ldf), cape_cod = figures(clark$cape_cod))
record("Reserving", "Growth curve, reserve and standard error", "Clark (2003)", ours, paper, tolerance = 0.012)
```

|                 | LDF, NetSimR | LDF, paper | Cape Cod, NetSimR | Cape Cod, paper |
|:----------------|-------------:|-----------:|------------------:|----------------:|
| Omega           |       1.4355 |     1.4343 |            1.4488 |          1.4476 |
| Theta, months   |        48.50 |      48.62 |             47.92 |           48.02 |
| Scale parameter |       64,401 |     65,029 |            61,147 |          61,577 |
| Reserve         |   28,925,039 | 28,987,633 |        29,655,392 |      29,707,484 |
| Standard error  |    4,851,670 |  4,885,707 |         3,402,729 |       3,422,547 |

These agree within about 1%, not exactly. The paper notes that its curve
can be fitted in a spreadsheet, and the parameters it prints have a
slightly lower likelihood than NetSimR’s:

``` r

stopifnot(netsimr > log_likelihood(1.434294, 48.6249 / 12))
netsimr - log_likelihood(1.434294, 48.6249 / 12)
```

    ## [1] 11.49597

## 3. Severity distributions, against actuar and fitdistrplus

### Capped means

The capped mean, E\[min(X, cap)\], is behind the increased limit
factors, the exposure curves and the layer prices.
[actuar](https://cran.r-project.org/package=actuar) has it in its `lev`
functions. NetSimR’s Pareto is the one with a minimum claim size,
actuar’s `pareto1`, not its two-parameter `pareto`.

``` r

library("actuar")
caps <- c(2e3, 1e4, 5e4, 1e5, 1e6, 1e7)
grid <- expand.grid(cap = caps, mu = c(8, 10), sigma = c(0.5, 1, 2))
record("Severity", "LogNormal capped means", "actuar", with(grid, lnorm_capped_mean(cap, mu, sigma)),
       with(grid, levlnorm(cap, mu, sigma)))
grid <- expand.grid(cap = caps, shape = c(0.3, 1, 5), rate = c(1e-3, 1e-5))
record("Severity", "Gamma capped means", "actuar", with(grid, gamma_capped_mean(cap, shape, rate)),
       with(grid, levgamma(cap, shape, rate)))
grid <- expand.grid(cap = caps, shape = c(0.8, 1.5, 3))
record("Severity", "Pareto capped means", "actuar", with(grid, pareto_capped_mean(cap, 1000, shape)),
       with(grid, levpareto1(cap, shape, min = 1000)))
record("Severity", "LogNormal increased limit factor", "actuar", ilf_lnorm(1e5, 1e6, 10, 1.5),
       levlnorm(1e6, 10, 1.5) / levlnorm(1e5, 10, 1.5))
record("Severity", "LogNormal exposure curve", "actuar", exposure_curve_lnorm(1e5, 10, 1.5),
       levlnorm(1e5, 10, 1.5) / mlnorm(1, 10, 1.5))
```

actuar has no sliced distributions, so the capped means of a LogNormal
or Gamma body with a Pareto tail are compared with a numerical integral
of the probability of exceeding each amount:

``` r

capped_by_integration <- function(cap, exceeds, slice) {
  # in pieces, as the curve has a kink at the slice point
  points <- sort(unique(pmin(c(0, slice, 5 * slice, cap), cap)))
  sum(mapply(function(from, to) integrate(exceeds, from, to, rel.tol = 1e-11, subdivisions = 1000)$value,
             head(points, -1), points[-1]))
}
caps <- c(5e3, 5e4, 1e6)
lognormal <- function(x) psliced_lnorm_pareto(x, 9, 1.2, 2e4, 1.6, lower.tail = FALSE)
gamma_body <- function(x) psliced_gamma_pareto(x, 2, 1e-4, 2e4, 1.6, lower.tail = FALSE)
record("Severity", "Sliced LogNormal-Pareto capped means", "Numerical integration",
       sliced_lnorm_pareto_capped_mean(caps, 9, 1.2, 2e4, 1.6), sapply(caps, capped_by_integration, lognormal, 2e4))
record("Severity", "Sliced Gamma-Pareto capped means", "Numerical integration",
       sliced_gamma_pareto_capped_mean(caps, 2, 1e-4, 2e4, 1.6), sapply(caps, capped_by_integration, gamma_body, 2e4))
```

### Maximum likelihood fits

The fitting tool, NetDisFit, has its own maximum likelihood fits. They
are internal functions, so they are called here with `:::`.
[fitdistrplus](https://cran.r-project.org/package=fitdistrplus) fits the
same claims, the counts and costs of the package’s motor policies, with
its optimiser run to a tight tolerance.

``` r

library("fitdistrplus")
tight <- list(reltol = 1e-14, maxit = 5000)
counts <- motor_policies$claim_count
costs <- motor_policies$claim_cost[motor_policies$claim_cost > 0] / 1000

nbinom <- NetSimR:::fit_nbinom_mle(counts)
reference <- fitdist(counts, "nbinom", control = tight)
record("Severity", "Negative Binomial fit to 10,000 counts", "fitdistrplus", nbinom$estimate, reference$estimate, 1e-3)
record("Severity", "Its log-likelihood", "fitdistrplus", nbinom$loglik, reference$loglik)

gamma_fit <- NetSimR:::fit_gamma_mle(costs)$estimate
reference <- fitdist(costs, "gamma", control = tight)$estimate
record("Severity", "Gamma fit to the claim costs", "fitdistrplus", gamma_fit[c("shape", "scale")],
       c(reference[["shape"]], 1 / reference[["rate"]]), 1e-3)

weibull <- NetSimR:::dft_fit_weibull(costs)$estimate
record("Severity", "Weibull fit to the claim costs", "fitdistrplus", weibull[c("shape", "scale")],
       fitdist(costs, "weibull", control = tight)$estimate[c("shape", "scale")], 1e-3)

burr <- NetSimR:::dft_fit_burr(costs)
reference <- fitdist(costs, "burr", start = list(shape1 = 2, shape2 = 1.5, scale = 2), lower = c(0, 0, 0),
                     control = list(maxit = 5000))
record("Severity", "Log-likelihood of the Burr fit", "fitdistrplus", burr$loglik, reference$loglik, 1e-6)
```

## 4. Reinsurance, against mbbefd and actuar

[mbbefd](https://cran.r-project.org/package=mbbefd) has Bernegger’s
exposure curves for property, and fits them to losses.

``` r

library("mbbefd")
share <- c(0.01, 0.05, 0.1, 0.25, 0.5, 0.75, 0.9)
curves <- c(1.5, 2, 3, 4, 5)
parameters <- lapply(curves, function(c) unlist(swiss_re_parameters(c)[c("b", "g")]))
record("Reinsurance", "Parameters of the Swiss Re curves", "mbbefd", parameters,
       lapply(curves, function(c) swissRe(c)[c("b", "g")]))
record("Reinsurance", "MBBEFD exposure curves, five curves", "mbbefd",
       lapply(curves, function(c) swiss_re_curve(share, c)),
       lapply(parameters, function(p) ecMBBEFD(share, b = p[["b"]], g = p[["g"]])))

set.seed(1)
rates <- simulate_destruction_rates(2000, curve = 3)
fit <- fit_mbbefd(rates)
reference <- fitDR(rates, "MBBEFD")
record("Reinsurance", "Log-likelihood of a fitted curve, 2,000 losses", "mbbefd", fit$loglik, reference$loglik, 1e-5)
record("Reinsurance", "The fitted exposure curve", "mbbefd", fit$curve(share),
       ecMBBEFD(share, b = reference$estimate[["b"]], g = reference$estimate[["g"]]), 0.01)
stopifnot(fit$loglik >= reference$loglik)
```

The two fitted curves differ by up to 0.5%, although their likelihoods
are almost the same: b and g offset each other, so quite different pairs
give nearly the same curve. NetSimR’s fit has the slightly higher
likelihood.

The expected loss of an excess of loss layer, from a Pareto model of the
large losses and from exposure rating, is rebuilt with actuar’s capped
means. The Pareto is priced twice: with a given alpha, and with its
alpha estimated from the losses, whose price allows for the error of the
estimate ([below](#differences), point 5) and is rebuilt by numerical
integration:

``` r

pareto_price <- function(...) pareto_rating(xl_large_losses, xl_premium[, c("year", "premium")], threshold = 7.5e5, deductible = 1e6,
                                            limit = 4e6, inflation = 0.04, rating_premium = 60e6, ...)
market <- pareto_price(alpha = 1.5)
record("Reinsurance", "Pareto rating of 4m xs 1m, given alpha", "actuar", market$expected_loss,
       market$expected_count * (levpareto1(5e6, 1.5, 7.5e5) - levpareto1(1e6, 1.5, 7.5e5)))

pareto <- pareto_price()
indexed <- xl_large_losses$amount * 1.04^(pareto$rating_year - xl_large_losses$year)
large <- indexed[indexed > 7.5e5]
above <- function(y) pmax(1 - log(y / 7.5e5) / sum(log(large / 7.5e5)), 0)^(length(large) - 1)
record("Reinsurance", "Pareto rating of 4m xs 1m, estimated alpha", "Integration", pareto$expected_loss,
       pareto$expected_count * integrate(above, 1e6, 5e6, rel.tol = 1e-10)$value)

exposure <- casualty_exposure_rating(xl_casualty_profile, deductible = 1e6, limit = 4e6, severity = "LogNormal",
                                     severity_params = c(10, 2), loss_ratio = 0.65)
in_layer <- with(xl_casualty_profile, levlnorm(pmin(policy_limit, 5e6), 10, 2) - levlnorm(pmin(policy_limit, 1e6), 10, 2))
share_of_loss <- in_layer / levlnorm(xl_casualty_profile$policy_limit, 10, 2)
record("Reinsurance", "Casualty exposure rating of 4m xs 1m", "actuar", exposure$expected_loss,
       sum(0.65 * xl_casualty_profile$premium * share_of_loss))
```

## 5. Simulated claims, against the exact distribution

[`simulate_claims()`](https://netsimr.netsimanalytics.com/reference/simulate_claims.md)
simulates a year’s claims. For a frequency and a severity without
reinsurance, actuar’s
[`aggregateDist()`](https://rdrr.io/pkg/actuar/man/aggregateDist.html)
computes the distribution of the total with Panjer’s recursion instead,
on claim sizes rounded to a small unit. If the simulation is right, then
90% of its years fall at or below the exact 90th percentile, give or
take the simulation error.

``` r

percentiles <- c(0.5, 0.75, 0.9, 0.95, 0.99, 0.995)
years <- 200000

sizes <- discretize(plnorm(x, 8, 1), from = 0, to = 1.5e6, by = 100, method = "unbiased", lev = levlnorm(x, 8, 1))
exact <- aggregateDist("recursive", model.freq = "poisson", model.sev = sizes, lambda = 20, x.scale = 100, maxit = 1e6)
poisson <- list(exact = quantile(exact, percentiles),
                simulated = simulate_claims(years, "Poisson", 20, "LogNormal", c(8, 1), seed = 1)$total_claims)

sizes <- discretize(pgamma(x, 0.8, scale = 5000), from = 0, to = 3e5, by = 50, method = "unbiased",
                    lev = levgamma(x, 0.8, scale = 5000))
exact <- aggregateDist("recursive", model.freq = "negative binomial", model.sev = sizes, size = 4, prob = 1 / 3.5,
                       x.scale = 50, maxit = 1e6)
negative_binomial <- list(exact = quantile(exact, percentiles),
                          simulated = simulate_claims(years, "Negative Binomial", c(4, 2.5), "Gamma", c(0.8, 5000),
                                                      seed = 2)$total_claims)

below <- function(model) vapply(model$exact, function(amount) mean(model$simulated <= amount), numeric(1))
simulation_error <- sqrt(percentiles * (1 - percentiles) / years)
for (model in list(poisson, negative_binomial)) stopifnot(abs(below(model) - percentiles) < 3 * simulation_error)
record("Simulation", "Share of Poisson-LogNormal years below each percentile", "actuar", below(poisson), percentiles, 0.005)
record("Simulation", "Share of Negative Binomial-Gamma years below each percentile", "actuar", below(negative_binomial),
       percentiles, 0.005)
```

| Percentile | Poisson-LogNormal, exact | Simulated | Years below the exact | Negative Binomial-Gamma, exact | Simulated | Years below the exact |
|:---|---:|---:|---:|---:|---:|---:|
| 50% | 93,500 | 93,580 | 49.91% | 34,800 | 34,750 | 50.08% |
| 75% | 118,500 | 118,496 | 75.00% | 54,850 | 54,887 | 74.97% |
| 90% | 145,300 | 145,160 | 90.05% | 77,150 | 77,096 | 90.02% |
| 95% | 163,900 | 163,797 | 95.02% | 92,550 | 92,746 | 94.96% |
| 99% | 206,000 | 204,844 | 99.04% | 125,500 | 126,098 | 98.97% |
| 99.5% | 224,800 | 223,766 | 99.51% | 139,000 | 139,307 | 99.49% |

Every share is within three standard errors of its percentile. An excess
of loss layer is checked by its expected loss: the 20,000 of each claim
above the first 10,000, against 20 claims a year times the difference of
two of actuar’s capped means.

``` r

layer <- simulate_claims(years, "Poisson", 20, "LogNormal", c(8, 1), seed = 3, eel_layer = "limited",
                         eel_deductible = 1e4, eel_limit = 2e4)$total_claims
expected <- 20 * (levlnorm(3e4, 8, 1) - levlnorm(1e4, 8, 1))
stopifnot(abs(mean(layer) - expected) < 3 * sd(layer) / sqrt(years))
c(simulated = mean(layer), expected = expected, simulation_error = sd(layer) / sqrt(years))
```

    ##        simulated         expected simulation_error 
    ##       15257.2582       15263.7034          30.8543

``` r

record("Simulation", "Expected loss of a layer, 20,000 xs 10,000", "actuar", mean(layer), expected, 0.01)
```

[`aggregate_distribution()`](https://netsimr.netsimanalytics.com/reference/aggregate_distribution.md)
gives such a distribution without simulating it, with a Fourier
transform in place of the recursion. Its percentiles are compared with
the exact ones above, each to within the steps of the two grids, and its
expected loss of the layer with actuar’s capped means:

``` r

transformed <- list(aggregate_distribution("Poisson", 20, "LogNormal", c(8, 1)),
                    aggregate_distribution("Negative Binomial", c(4, 2.5), "Gamma", c(0.8, 5000)))
record("Simulation", "Percentiles of both models without simulation", "actuar", lapply(transformed, quantile, probs = percentiles),
       list(poisson$exact, negative_binomial$exact), 0.001)
record("Simulation", "Expected loss of the layer without simulation", "actuar",
       aggregate_distribution("Poisson", 20, "LogNormal", c(8, 1), deductible = 1e4, limit = 2e4)$mean, expected)
```

## 6. Credibility and Tweedie models

Hachemeister’s bodily injury data, the usual example for credibility,
against actuar’s [`cm()`](https://rdrr.io/r/grDevices/cm.html):

``` r

data("hachemeister", package = "actuar")
data <- as.data.frame(hachemeister)
credibility <- buhlmann_straub(unlist(data[paste0("ratio.", 1:12)]), unlist(data[paste0("weight.", 1:12)]),
                               rep(data$state, 12))
reference <- cm(~state, data, ratios = ratio.1:ratio.12, weights = weight.1:weight.12)
record("Pricing", "Bühlmann-Straub premiums and credibilities", "actuar",
       c(credibility$by_group$estimate, credibility$by_group$credibility, credibility$collective_mean),
       c(predict(reference), reference$cred, reference$means[[1]]))
```

[`tweedie_family()`](https://netsimr.netsimanalytics.com/reference/tweedie_family.md)
against [statmod](https://cran.r-project.org/package=statmod), for a
model of the loss cost of the package’s 10,000 motor policies:

``` r

tight <- glm.control(epsilon = 1e-12, maxit = 100)
model <- claim_cost / exposure ~ age + region + vehicle
ours <- glm(model, family = tweedie_family(1.6), data = motor_policies, weights = exposure, control = tight)
reference <- glm(model, family = statmod::tweedie(var.power = 1.6, link.power = 0), data = motor_policies,
                 weights = exposure, control = tight)
record("Pricing", "Tweedie coefficients", "statmod", coef(ours), coef(reference), 1e-5)
record("Pricing", "Their standard errors", "statmod", sqrt(diag(vcov(ours))), sqrt(diag(vcov(reference))), 1e-5)
```

## 7. Where the results differ, and why

**1. A fitted tail when the claims have stopped developing.** Both
packages set the tail to 1 when two late factors multiply to 1.0001 or
less. NetSimR looks at the last two; `MackChainLadder(tail = TRUE)`
looks at the two before the last one. When the claims stop developing
only at the very end, ChainLadder can still add a tail. NetSimR also
extrapolates the curve from the end of the triangle, and ChainLadder
from the last factor above 1. On the incurred triangle of Quarg and
Mack:

``` r

round(chain_ladder(MCLincurred)$factors, 4)
```

    ##    1-2    2-3    3-4    4-5    5-6    6-7 
    ## 1.6521 1.0186 0.9999 1.0111 0.9902 0.9963

``` r

c(NetSimR = chain_ladder(MCLincurred, tail = "exponential")$tail,
  ChainLadder = tail(MackChainLadder(MCLincurred, tail = TRUE)$f, 1)[[1]])
```

    ##     NetSimR ChainLadder 
    ##     1.00000     1.00297

**2. Curves found by an optimiser.** For Clark’s growth curves, NetSimR
gets nearer to the maximum of the likelihood, as shown
[above](#clarks-growth-curves). The reserves and their standard errors
differ by at most 0.3%. The fitted property curves of [section
4](#reinsurance) differ for the same reason.

**3. The bootstrap.** NetSimR leaves out the two residuals that are
always zero, so its standard error is about 2% higher, as shown
[above](#the-bootstrap).

**4. A Pareto capped mean below the smallest claim.** When every claim
is above the cap, the capped mean is the cap itself. NetSimR gives that;
actuar’s
[`levpareto1()`](https://rdrr.io/pkg/actuar/man/SingleParameterPareto.html)
gives 0. It matters for a layer that starts below the Pareto’s
threshold.

``` r

c(NetSimR = pareto_capped_mean(500, 1000, 1.5), actuar = levpareto1(500, 1.5, min = 1000))
```

    ## NetSimR  actuar 
    ##     500       0

**5. The Pareto alpha of the large losses.** The maximum likelihood
estimate, n / sum(log(x / threshold)), is too high on average in a small
sample.
[`pareto_rating()`](https://netsimr.netsimanalytics.com/reference/pareto_rating.md)
uses n - 1 in place of n, which removes the bias. With few losses the
difference is noticeable:

``` r

c(losses = length(large), NetSimR = pareto$alpha, maximum_likelihood = length(large) / sum(log(large / 7.5e5)))
```

    ##             losses            NetSimR maximum_likelihood 
    ##          34.000000           1.566718           1.614195

``` r

record("Reinsurance", "Pareto alpha, as (n - 1) / n of the maximum likelihood", "Closed formula", pareto$alpha,
       (length(large) - 1) / sum(log(large / 7.5e5)))
```

A price from the right alpha on average is still too high on average, as
a layer gains more from an alpha that is too low than it loses from one
that is too high. So with an estimated alpha
[`pareto_rating()`](https://netsimr.netsimanalytics.com/reference/pareto_rating.md)
takes the share of losses above an amount as (1 - log(amount /
threshold) / sum(log(x / threshold)))^(n - 1), the estimate that is
right on average whatever the true alpha. The price from the estimated
alpha alone would be higher:

``` r

c(NetSimR = pareto$rate, from_the_alpha_alone = pareto_price(alpha = pareto$alpha)$rate)
```

    ##              NetSimR from_the_alpha_alone 
    ##           0.04526718           0.04730471

## 8. What this page doesn’t cover

- **Methods without a counterpart in these packages**, such as the
  Bornhuetter-Ferguson and Cape Cod methods, the Berquist-Sherman
  adjustments, the case outstanding method, the IFRS 17 claims
  development table and risk adjustment, the Solvency II premium and
  reserve risk, on-level premiums, the burning cost, the average cost
  method, large losses net of reinsurance, catastrophe loss tables,
  refined relativities and the portfolio’s copulas. The [package’s
  tests](https://github.com/NetSimAnalytics/NetSimR/tree/main/tests/testthat)
  check these, and they run on Windows, macOS and Linux for every
  change. They are the package’s own checks, not a comparison with
  someone else’s.
- **The Shiny tools’ screens.** The tools use the functions compared
  here, and the package’s tests cover the tools too.
- **Whether a method suits your data.** Two packages that agree have
  applied the same method in the same way. The choice of method, the
  assumptions and the judgements remain to be justified, and so does the
  use of a model for a given purpose. [Mack’s tests and the
  back-tests](https://netsimr.netsimanalytics.com/articles/Reserving.md)
  help with that for reserving.

If you find a difference that isn’t explained here, please [report
it](https://github.com/NetSimAnalytics/NetSimR/issues).

## 9. Every comparison in one table

| Area | Compared | Against | Figures | Largest relative difference |
|:---|:---|:---|---:|---:|
| Reserving | Chain ladder ultimates, 17 triangles | ChainLadder | 358 | 1e-15 |
| Reserving | Mack standard errors, 17 triangles | ChainLadder | 392 | 3e-10 |
| Reserving | One-year standard errors, 17 triangles | ChainLadder | 392 | 3e-10 |
| Reserving | Mack’s two tests, 17 triangles | ChainLadder | 68 | 0 |
| Reserving | Simple averages of the link ratios | ChainLadder | 21 | 1e-14 |
| Reserving | Regression through the origin | ChainLadder | 21 | 3e-15 |
| Reserving | A tail factor of 1.05 | ChainLadder | 21 | 1e-15 |
| Reserving | A fitted exponential tail | ChainLadder | 21 | 2e-15 |
| Reserving | Two link ratios left out | ChainLadder | 21 | 2e-15 |
| Reserving | Munich chain ladder ultimates | ChainLadder | 14 | 8e-16 |
| Reserving | Clark’s reserve and standard error, three fits | ChainLadder | 6 | 0.30% |
| Reserving | Bootstrap mean | ChainLadder | 1 | 0.12% |
| Reserving | Bootstrap standard error, with the zero residuals | ChainLadder | 1 | 0.23% |
| Reserving | Reserves and standard errors, as printed | Mack (1993) | 20 | 0 |
| Reserving | Reserves and standard errors, as printed | Mack (1994) | 20 | 0 |
| Reserving | One-year and ultimate standard errors | Merz and Wüthrich (2008) | 18 | 0.15% |
| Reserving | Growth curve, reserve and standard error | Clark (2003) | 10 | 0.97% |
| Severity | LogNormal capped means | actuar | 36 | 9e-16 |
| Severity | Gamma capped means | actuar | 36 | 2e-16 |
| Severity | Pareto capped means | actuar | 18 | 3e-16 |
| Severity | LogNormal increased limit factor | actuar | 1 | 4e-16 |
| Severity | LogNormal exposure curve | actuar | 1 | 4e-16 |
| Severity | Sliced LogNormal-Pareto capped means | Numerical integration | 3 | 2e-14 |
| Severity | Sliced Gamma-Pareto capped means | Numerical integration | 3 | 2e-16 |
| Severity | Negative Binomial fit to 10,000 counts | fitdistrplus | 2 | 6e-07 |
| Severity | Its log-likelihood | fitdistrplus | 1 | 2e-15 |
| Severity | Gamma fit to the claim costs | fitdistrplus | 2 | 9e-08 |
| Severity | Weibull fit to the claim costs | fitdistrplus | 2 | 4e-08 |
| Severity | Log-likelihood of the Burr fit | fitdistrplus | 1 | 7e-09 |
| Reinsurance | Parameters of the Swiss Re curves | mbbefd | 10 | 0 |
| Reinsurance | MBBEFD exposure curves, five curves | mbbefd | 35 | 0 |
| Reinsurance | Log-likelihood of a fitted curve, 2,000 losses | mbbefd | 1 | 2e-06 |
| Reinsurance | The fitted exposure curve | mbbefd | 7 | 0.45% |
| Reinsurance | Pareto rating of 4m xs 1m, given alpha | actuar | 1 | 2e-16 |
| Reinsurance | Pareto rating of 4m xs 1m, estimated alpha | Integration | 1 | 8e-15 |
| Reinsurance | Casualty exposure rating of 4m xs 1m | actuar | 1 | 1e-16 |
| Reinsurance | Pareto alpha, as (n - 1) / n of the maximum likelihood | Closed formula | 1 | 0 |
| Simulation | Share of Poisson-LogNormal years below each percentile | actuar | 6 | 0.17% |
| Simulation | Share of Negative Binomial-Gamma years below each percentile | actuar | 6 | 0.15% |
| Simulation | Expected loss of a layer, 20,000 xs 10,000 | actuar | 1 | 0.04% |
| Simulation | Percentiles of both models without simulation | actuar | 12 | 0.05% |
| Simulation | Expected loss of the layer without simulation | actuar | 1 | 7e-10 |
| Pricing | Bühlmann-Straub premiums and credibilities | actuar | 11 | 0 |
| Pricing | Tweedie coefficients | statmod | 7 | 1e-06 |
| Pricing | Their standard errors | statmod | 7 | 6e-08 |

That is 45 comparisons of 1,619 figures. 29 of them agree to better than
one part in 100 million.

### Versions

| Software     | Version    |
|:-------------|:-----------|
| R            | 4.6.2      |
| NetSimR      | 0.4.0.9000 |
| ChainLadder  | 0.2.21     |
| actuar       | 3.3.7      |
| mbbefd       | 0.8.14     |
| fitdistrplus | 1.2.6      |
| statmod      | 1.5.3      |

Built on 28 December 2026. The [source of this
page](https://github.com/NetSimAnalytics/NetSimR/blob/main/vignettes/articles/validation.Rmd)
has all the code, including that of the tables.

## References

- Bernegger, S. (1997). The Swiss Re exposure curves and the MBBEFD
  distribution class. *ASTIN Bulletin*, 27(1), 99-111.
- Clark, D. R. (2003). LDF curve-fitting and stochastic reserving: a
  maximum likelihood approach. *Casualty Actuarial Society Forum*, Fall
  2003, 41-92.
- Mack, T. (1993). Distribution-free calculation of the standard error
  of chain ladder reserve estimates. *ASTIN Bulletin*, 23(2), 213-225.
- Mack, T. (1994). Measuring the variability of chain ladder reserve
  estimates. *Casualty Actuarial Society Forum*, Spring 1994, 101-182.
- Merz, M. and Wüthrich, M. V. (2008). Modelling the claims development
  result for solvency purposes. *Casualty Actuarial Society E-Forum*,
  Fall 2008, 542-568.
- Quarg, G. and Mack, T. (2004). Munich chain ladder. *Blätter der
  DGVFM*, 26, 597-630.
