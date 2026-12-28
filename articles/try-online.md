# Try the Shiny tools in your browser

[![CRAN
downloads](https://cranlogs.r-pkg.org/badges/NetSimR)](https://cran.r-project.org/package=NetSimR)
[![Total
downloads](https://cranlogs.r-pkg.org/badges/grand-total/NetSimR)](https://cran.r-project.org/package=NetSimR)

The nine Shiny tools of NetSimR run right here, in your browser, with
[webR](https://docs.r-wasm.org/webr/latest/), R compiled to WebAssembly,
and [shinylive](https://posit-dev.github.io/r-shinylive/). Nothing to
install.

## Your data never leaves your computer

The tools run inside your browser: R itself is downloaded to the page
and does the work there. A file you open in a tool is read by that R, on
your computer, and is not sent to us or to anyone else. This website is
a set of static pages: there is no server behind it that could receive
your data. [How this works, and how it was
checked](#your-data-stays-on-your-computer).

## The nine Shiny tools

### NetSimulator Claims & reinsurance simulator

Frequency-severity simulation with Pareto tails, caps and reinsurance
layers, with return periods, run comparison and a report. It also
simulates claims from their loss to their last payment, for triangles
whose true reserve is known.

[Open NetSimulator](https://netsimr.netsimanalytics.com/apps/simulator/)

Example: a motor excess of loss layer, 1m xs 1m with two reinstatements.
[Watch it priced in two
minutes](https://www.youtube.com/watch?v=7emgGps20Eo), or [download its
settings](https://netsimr.netsimanalytics.com/examples/motor-xol-layer-settings.txt)
and open them with Load settings.

### NetDisFit Distribution fitting

Fit claim counts and sizes, including claims above a reporting threshold
or at their policy limits; compare the fits with Q-Q, P-P and Hill plots
and their tail expectations, and send them to the simulator and the
reinsurance pricing tool, with a report. Fit an exposure curve to
property losses too.

[Open NetDisFit](https://netsimr.netsimanalytics.com/apps/distribution/)

### NetGLM GLM fitting

Fit generalised linear models to a CSV or Excel file, with splines and
bands; let stepwise selection or the lasso suggest the terms, test them
on held-out rows, smooth or limit the relativities, see what the new
rates do to each policy, and download the rate table and a report.

[Open NetGLM](https://netsimr.netsimanalytics.com/apps/glm/)

### NetReserve Claims reserving

The chain ladder with Mack's standard errors, Bornhuetter-Ferguson, Cape
Cod, the bootstrap and the Munich chain ladder, large losses net of
their reinsurance and the change since the last valuation, with
discounting and the risk adjustment for IFRS 17 and Solvency II, and a
report.

[Open NetReserve](https://netsimr.netsimanalytics.com/apps/reserving/)

### NetTreaty Reinsurance pricing

Price an excess of loss layer with the burning cost, a Pareto model and
exposure curves, blend them, and compare quota share, surplus, excess of
loss and stop loss programmes by their cost and the capital they save,
with a report. Price a catastrophe layer on a model's loss table, and
set the quotes of a renewal against their technical premiums.

[Open NetTreaty](https://netsimr.netsimanalytics.com/apps/reinsurance/)

### NetCapital Portfolio capital

Join lines of business with a Gaussian, t, Gumbel or survival Clayton
copula: VaR, TVaR, diversification, each line's capital and its return
on it, beside the Solvency II standard formula.

[Open NetCapital](https://netsimr.netsimanalytics.com/apps/portfolio/)

### NetRateChange Rate monitoring

Split the premium change of a book of renewals into exposure, limits,
deductibles and the rate itself (RARC), by class or underwriter; compare
the premium with the technical premium and the plan with what happened,
with a report.

[Open
NetRateChange](https://netsimr.netsimanalytics.com/apps/rate-change/)

### NetInflation Claims inflation

Split the change of the average cost of your claims into inflation, the
mix of claims and large losses; measure the trends of frequency and
severity by type and size, with their intervals; and project the claims
cost, with a report. The trends go to NetReserve, NetTreaty and
NetRateChange.

[Open
NetInflation](https://netsimr.netsimanalytics.com/apps/claims-inflation/)

### NetDataCheck Claims data checks

Check a listing of claims before you use it: claims there twice, dates
that cannot be right, amounts that do not add up, a class written in
several ways. Choose the fix for each, compare the totals with the
ledger's, and save a clean file with a record of every change, and a
report.

[Open
NetDataCheck](https://netsimr.netsimanalytics.com/apps/data-check/)

New to the tools? [A worked
example](https://netsimr.netsimanalytics.com/articles/worked-example.md)
runs each of them on the package’s example data, with the report it
writes.

## Gallery

[![The claims simulator's report of a run with an excess of loss
layer](../screenshots/simulator.png)](https://netsimr.netsimanalytics.com/screenshots/simulator.png)

NetSimulator: the report of a run with an excess of loss layer.

[![Severity fits of claims at their policy
limits](../screenshots/distribution.png)](https://netsimr.netsimanalytics.com/screenshots/distribution.png)

NetDisFit: claim sizes fitted with their policy limits.

[![The rate table of a GLM with a spline of
age](../screenshots/glm-rates.png)](https://netsimr.netsimanalytics.com/screenshots/glm-rates.png)

NetGLM: the rate table of a model with a spline of age.

[![Ultimates of each reserving method by
origin](../screenshots/reserving.png)](https://netsimr.netsimanalytics.com/screenshots/reserving.png)

NetReserve: the ultimates of each method, origin by origin.

[![Discounted reserves and cash flows for IFRS
17](../screenshots/reserving-ifrs17.png)](https://netsimr.netsimanalytics.com/screenshots/reserving-ifrs17.png)

NetReserve: discounted reserves and the risk adjustment for IFRS 17.

[![The technical premium of an excess of loss layer by
method](../screenshots/reinsurance.png)](https://netsimr.netsimanalytics.com/screenshots/reinsurance.png)

NetTreaty: the layer priced by experience and exposure.

[![Reinsurance programmes compared by cost and
capital](../screenshots/reinsurance-programmes.png)](https://netsimr.netsimanalytics.com/screenshots/reinsurance-programmes.png)

NetTreaty: programmes compared by their cost and the capital they save.

[![The capital of a portfolio of three lines joined by a
copula](../screenshots/portfolio.png)](https://netsimr.netsimanalytics.com/screenshots/portfolio.png)

NetCapital: VaR, TVaR and each line's capital.

[![The Solvency II standard formula by
segment](../screenshots/portfolio-standard-formula.png)](https://netsimr.netsimanalytics.com/screenshots/portfolio-standard-formula.png)

NetCapital: the Solvency II standard formula by segment.

[![The change of a book's premium split into exposure, limit,
deductible, other terms and
rate](../screenshots/rate-change.png)](https://netsimr.netsimanalytics.com/screenshots/rate-change.png)

NetRateChange: what changed the premium of a book of renewals.

[![Planned and actual loss ratios by underwriting
year](../screenshots/rate-change-plan.png)](https://netsimr.netsimanalytics.com/screenshots/rate-change-plan.png)

NetRateChange: the planned loss ratios against the actual ones.

[![The change of the average cost of a claim split into inflation, the
mix of claims and large
losses](../screenshots/claims-inflation.png)](https://netsimr.netsimanalytics.com/screenshots/claims-inflation.png)

NetInflation: what changed the average cost of a claim.

[![The problems found in a listing of claims, each with its fix and a
reason](../screenshots/data-check.png)](https://netsimr.netsimanalytics.com/screenshots/data-check.png)

NetDataCheck: the problems of a claims listing, with their fixes.

[![The report of the distribution fitting
tool](../screenshots/report-netdisfit.png)](https://netsimr.netsimanalytics.com/reports/netdisfit-report.md)

NetDisFit: the report of the fits, [to
open](https://netsimr.netsimanalytics.com/reports/netdisfit-report.md).

[![The report of the reinsurance pricing
tool](../screenshots/report-nettreaty.png)](https://netsimr.netsimanalytics.com/reports/nettreaty-report.md)

NetTreaty: the report of the layer's pricing, [to
open](https://netsimr.netsimanalytics.com/reports/nettreaty-report.md).

[![The report of the reserving
tool](../screenshots/report-netreserve.png)](https://netsimr.netsimanalytics.com/reports/netreserve-report.md)

NetReserve: the reserving report, [to
open](https://netsimr.netsimanalytics.com/reports/netreserve-report.md).

Need a tool like these built around your own data and methods? See
[Custom
tools](https://netsimr.netsimanalytics.com/articles/custom-tools.md).

## Your data stays on your computer

Claims, policies and triangles are confidential, so this is worth being
exact about.

- **Where the work is done.** A tool’s page downloads R and the packages
  it needs, and runs them in your browser. The file you choose is handed
  by the browser to that R, in the page’s memory. The fits, simulations
  and charts are made there.
- **What is sent: nothing of yours.** The website is static pages on
  GitHub Pages. There is no server behind it that runs code or could
  keep a file, so there is nowhere for a file to go.
- **What the page does fetch.** Downloads only: R, its packages and
  their files, from this website and from [the repository of
  webR](https://repo.r-wasm.org/). None of these requests carries
  anything from your files or your results. The tools bring their own
  fonts and icons, so a page asks no other server for anything.
- **What is reported: that a page was visited and a tool used.** The
  website counts page visits with
  [GoatCounter](https://www.goatcounter.com/): the address of the page,
  where the visit came from, the kind of browser, the size of its screen
  and the country, without cookies or personal data. In a tool it also
  counts, in the same way, that the example was loaded, an analysis run,
  a report downloaded, or a contact link or the link to custom tools
  clicked: only that it happened, and in which tool. Nothing you upload,
  type or compute is part of it. NetSimR installed in R counts nothing.
- **What you save stays with you.** Reports, settings files and CSV or
  Excel downloads are written by your browser to your own computer.
  Closing the tab ends the session and clears its memory.
- **How it was checked.** In November 2026 a file of claims with marked
  values was opened and fitted in NetDisFit on this website, while the
  browser logged every request it made to the network. The file’s name
  and its values were in none of them.
- **In R, the same holds.** Installed from CRAN, the tools run in R on
  your own computer, need no internet connection and make no request to
  any other server, and count nothing. The GLM tool’s database source
  connects only to the database you name. If your company’s rules
  exclude any web tool, this is the way to use them.

If your IT, security or legal team has to approve the tools, send them
the [fact
sheet](https://netsimr.netsimanalytics.com/articles/it-security.md):
what is installed, what connects to the network, and what the licence
means for a company.

The package’s code, and the workflow that builds this website from it,
are public on [GitHub](https://github.com/NetSimAnalytics/NetSimR).

## Good to know

- **The first start takes a little while**: the browser downloads R and
  the packages, a few tens of megabytes. Later starts are quicker, as
  the browser keeps them.
- **Closing the tab ends the session**: save the settings of a tool to
  come back to it.
- **Some things need R on your computer**: the parallel workers of the
  long calculations, and the GLM tool’s database connections, are not
  available in the browser. Large simulations also run faster in R.
- A recent version of Chrome, Edge, Firefox or Safari is needed.

## In R

The same tools run from R, after installing the package from CRAN or,
for the newest version, from GitHub:

``` r

install.packages("NetSimR")
# or: remotes::install_github("NetSimAnalytics/NetSimR")
library(NetSimR)
run_shiny_simulator()
run_shiny_distribution_fitting_tool()
run_shiny_glm_fitting_tool()
run_shiny_reserving_tool()
run_shiny_reinsurance_pricing_tool()
run_shiny_portfolio_tool()
run_shiny_rate_change_tool()
run_shiny_claims_inflation_tool()
run_shiny_data_check_tool()
```
