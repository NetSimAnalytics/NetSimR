# NetSimR <img src="man/figures/logo.png" align="right" height="139" alt="NetSimR logo" />

[![R-CMD-check](https://github.com/NetSimAnalytics/NetSimR/actions/workflows/R-CMD-check.yaml/badge.svg)](https://github.com/NetSimAnalytics/NetSimR/actions/workflows/R-CMD-check.yaml)
[![CRAN status](https://www.r-pkg.org/badges/version/NetSimR)](https://CRAN.R-project.org/package=NetSimR)
[![CRAN downloads](https://cranlogs.r-pkg.org/badges/NetSimR)](https://cranlogs.r-pkg.org/badges/NetSimR)
[![Codecov test coverage](https://codecov.io/gh/NetSimAnalytics/NetSimR/graph/badge.svg)](https://app.codecov.io/gh/NetSimAnalytics/NetSimR)

NetSimR is an R package of actuarial functions for non-life insurance and
reinsurance pricing, reserving and capital modelling, with nine Shiny tools
for simulating claims, fitting distributions and GLMs, reserving, pricing
excess of loss reinsurance, the capital of a portfolio and monitoring rates. Its
website, with every help page and the vignettes, is <https://netsimr.netsimanalytics.com/>,
where the tools can also be [tried in the browser](https://netsimr.netsimanalytics.com/articles/try-online.html),
with nothing to install.

**Your data stays on your computer.** The tools run on your own machine: in R or, on the
website, in an R that runs inside your browser. A file you open in a tool is read there and is
not sent anywhere. [How this works](https://netsimr.netsimanalytics.com/articles/try-online.html#your-data-stays-on-your-computer).
For your IT, security and legal teams, there is a [fact sheet](https://netsimr.netsimanalytics.com/articles/it-security.html).

**The results are checked** against ChainLadder, actuar, mbbefd and other packages, and against the
tables of the papers the methods come from. [See the comparisons](https://netsimr.netsimanalytics.com/articles/validation.html).

<p align="center">
<a class="netsimr-try" href="https://netsimr.netsimanalytics.com/articles/try-online.html" aria-label="Try the Shiny apps in your browser, nothing to install"><img src="https://img.shields.io/badge/%E2%96%B6%20Try%20the%20Shiny%20apps-in%20your%20browser%2C%20nothing%20to%20install-2563eb?style=for-the-badge" alt="Try the Shiny apps in your browser, nothing to install" width="683" height="40"></a>
</p>

## Installation

```r
# the released version from CRAN
install.packages("NetSimR")

# the development version from GitHub
# install.packages("remotes")
remotes::install_github("NetSimAnalytics/NetSimR")
```

## What it does

- **Capped means, exposure curves and increased limit factors (ILFs)** for
  LogNormal, Gamma, Pareto, sliced LogNormal-Pareto and sliced Gamma-Pareto
  claim sizes.
- **Sliced distributions**: mean, density, cdf, quantile function and random draws of the
  sliced LogNormal-Pareto and Gamma-Pareto distributions.
- **Pure IBNR exposure** from a LogNormal or Gamma reporting delay.
- **Claims simulation** with a frequency-severity model, Pareto tail slices,
  a severity cap, each-and-every-loss layers with reinstatements and their
  premiums, aggregate layers, and each period's largest claim (OEP), run in
  parallel when that is faster; portfolios of several lines joined by a
  Gaussian, t, Gumbel or survival Clayton copula, with VaR, TVaR, diversification
  and capital allocation; and the exact distribution of a year's claims to a layer,
  with no simulation error.
- **Claims reserving**: the chain ladder with Mack's standard errors and tail
  factors, Bornhuetter-Ferguson, Benktander and Cape Cod, a bootstrap of the
  reserves' distribution, the one-year view (Merz-Wuthrich), the Munich
  chain ladder of paid and incurred claims, Clark's growth curves, a chain
  ladder for claims inflation, actual against expected development, the
  roll-forward from the previous valuation, step by step, the average cost per
  claim, and large losses reserved net of their reinsurance layers; and claims
  simulated from loss to last payment, to check the methods where the true reserve
  is known.
- **IFRS 17 and Solvency II**: reserves discounted with a yield curve, the
  risk adjustment by percentile or cost of capital, and the standard formula's
  non-life premium and reserve risk.
- **Pricing models and rate reviews**: a Tweedie family for GLMs of the loss
  cost, on-level premiums by the parallelogram method, the indicated rate
  change, relativities smoothed or grouped into a tariff, the impact of new rates on
  each policy with caps and floors, and Buhlmann-Straub credibility.
- **Rate monitoring**: the risk-adjusted rate change (RARC) of a book of
  renewals, with changes of share, exposure, limit and deductible taken out, the
  rate index over the years, the price adequacy against the technical premium, and
  the plan against actual.
- **Claims inflation**: the change of the average cost of a claim split into
  inflation, the mix of the claims and the large losses, with the trends of
  frequency and severity and the claims cost of the periods to come.
- **Claims data**: a listing checked for claims that are there twice, dates that
  cannot be right, amounts that do not add up and classes written in several ways,
  and fixed with a record of every change.
- **Reinsurance programmes** compared by their cost and the capital they save, with
  sliding and profit commissions, loss corridors and reinstatements by time.
- **Increased limits factors** and limited expected values of a claim size
  distribution, and the **capital of a portfolio** shared between its lines by five
  methods.
- **Excess of loss pricing**: the burning cost with indexation, development
  and aggregate terms, a Pareto model of the large losses, exposure rating
  with the Swiss Re and Lloyd's (MBBEFD) curves or a claim size distribution,
  credibility blending, the technical premium with reinstatements, and several
  reinsurers' quotes compared.
- **Catastrophe model output**: event and year loss tables, their exceedance curves
  (OEP and AEP), and an occurrence layer priced on them.
- **Nine Shiny tools**: NetSimulator, a claims simulator with reports and run
  comparison; NetDisFit, a distribution fitting tool for claim counts and
  sizes, including claims reported only above a threshold or capped at policy
  limits, with Q-Q and P-P plots, Anderson-Darling tests and the conditional
  tail expectations of each fit, whose fits it saves as simulator settings;
  NetGLM, a GLM fitting tool with a Tweedie family, splines and bands,
  variable selection (stepwise, lasso, elastic net, ridge), validation on
  held-out rows (Gini, lift and double lift), a rate table, scoring of new
  data and the impact of new rates on the policies in force; NetReserve, a
  reserving tool with a report; NetTreaty, a reinsurance pricing tool; NetCapital,
  a portfolio capital tool with copulas, capital allocation and the return on
  capital by line; NetRateChange, a
  rate monitoring tool; NetInflation, a claims inflation tool that tells the
  inflation from the mix of claims and the large losses; and NetDataCheck, which
  checks and cleans a listing of claims before any of them. Each records who prepared and reviewed the work, and its
  report holds the settings and the data's fingerprint, to give it again.

## Examples

```r
library(NetSimR)

# mean claim size capped at 600 for a Pareto with scale 200 and shape 1.2
# (the older CamelCase names, such as ParetoCappedMean(), still work)
pareto_capped_mean(600, 200, 1.2)

# increased limit factor from 700 to 1,000 for Gamma claim sizes
ilf_gamma(700, 1000, 1, 0.0005)

# Gamma body sliced at 3,000 with a Pareto tail of shape 1.4
psliced_gamma_pareto(5000, 1.2, 0.0004, 3000, 1.4)

# pure IBNR exposure (in days) of three periods, with a Gamma reporting delay
pure_ibnr_gamma(
  as.Date(c("2006-01-01", "2006-07-01", "2007-01-01")),
  as.Date(c("2006-12-31", "2007-06-30", "2007-12-31")),
  as.Date("2007-10-30"),
  shape = 7, rate = 0.15
)

# 10,000 years of Poisson claim counts with LogNormal claim sizes, a Pareto tail
# above 100,000, and a layer of 50,000 excess of 20,000 on each claim with two
# reinstatements at 100% of an upfront premium of 10,000
ceded <- simulate_claims(
  10000, "Poisson", 3, "LogNormal", c(meanlog = 8, sdlog = 1.5), seed = 1,
  pareto_thresholds = 100000, pareto_alphas = 1.5,
  eel_layer = "limited", eel_deductible = 20000, eel_limit = 50000,
  eel_reinstatements = 2, eel_premium = 10000
)
mean(ceded$total_claims)
mean(ceded$reinstatement_premium)

# chain ladder reserves of the RAA triangle with Mack's standard errors and a
# fitted tail, then the 99.5th percentile of the bootstrapped total reserve
chain_ladder(raa_triangle, tail = "exponential")
bootstrap_chain_ladder(raa_triangle, n = 10000, seed = 1)$total[["p99.5"]]

# the one-year view of the same reserves, and paid and incurred claims projected together
merz_wuthrich(raa_triangle)$total
munich_chain_ladder(quarg_mack_paid, quarg_mack_incurred)$total

# a layer of 4m excess of 1m priced on its experience and on a property risk
# profile with the Swiss Re Y3 exposure curve
burning_cost(xl_large_losses, xl_premium[, c("year", "premium")], 1e6, 4e6,
             inflation = 0.04, rating_premium = 60e6)
property_exposure_rating(xl_property_profile, 1e6, 4e6, curve = "Y3", loss_ratio = 0.55)
```

## Shiny tools

```r
run_shiny_simulator()                  # NetSimulator: claims simulation
run_shiny_distribution_fitting_tool()  # NetDisFit: frequency and severity fits
run_shiny_glm_fitting_tool()           # NetGLM: generalised linear models
run_shiny_reserving_tool()             # NetReserve: claims reserving
run_shiny_reinsurance_pricing_tool()   # NetTreaty: reinsurance pricing
run_shiny_portfolio_tool()             # NetCapital: portfolio capital
run_shiny_rate_change_tool()           # NetRateChange: rate monitoring
run_shiny_claims_inflation_tool()      # NetInflation: claims inflation and trends
run_shiny_data_check_tool()            # NetDataCheck: errors in claims data
```

Problems and ideas are welcome as [GitHub issues](https://github.com/NetSimAnalytics/NetSimR/issues/new/choose);
each tool's About card links to them.

## Vignettes

Eight vignettes set out the theory behind the functions and work through
examples:

- *From pricing to capital and reserves: a motor portfolio*, which follows one
  portfolio through the package
- *Rate reviews: on-level premiums, the indicated rate change and credibility*
- *Capped means, exposure curves and increased limit factors*
- *Sliced LogNormal-Pareto and Gamma-Pareto distributions*
- *Pure IBNR exposure from a reporting delay distribution*
- *Simulating claims with simulate_claims()*
- *Claims reserving with the chain ladder and its relatives*
- *Pricing an excess of loss layer*

They are on the package's [CRAN page](https://CRAN.R-project.org/package=NetSimR),
and `browseVignettes("NetSimR")` opens the copies installed with the package
(a development version installed from GitHub has them only when installed with
`build_vignettes = TRUE`).

## References

The methods are described in articles by Yiannis Parizas in *The Actuary*:
[Free for All](https://www.theactuary.com/2023/03/02/free-all) (2023),
[Escaping the triangle](https://www.theactuary.com/features/2019/06/2019/06/05/escaping-triangle)
(2019) and
[Taken to excess](https://www.theactuary.com/features/2019/03/2019/03/06/taken-excess)
(2019).

## How to cite

If NetSimR helps your work, please cite it; `citation("NetSimR")` gives the
reference for the version installed, and a BibTeX entry:

> Parizas, Y. (2026). NetSimR: Non-Life Actuarial Pricing, Reserving, Reinsurance
> and Capital. R package version 0.4.0. <https://doi.org/10.32614/CRAN.package.NetSimR>

A star on [GitHub](https://github.com/NetSimAnalytics/NetSimR) or a mention to
a colleague also helps others find it.
