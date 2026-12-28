# A worked example: the nine tools and their reports

The nine tools of NetSimR, each run on the example data that comes with
the package, with the report it writes. Every step can be repeated in a
few clicks, in your browser on the [Try
online](https://netsimr.netsimanalytics.com/articles/try-online.md) page
or in R, and every report below is the tool’s own: a single HTML file
that opens anywhere, with its charts in a light and a dark theme, to
send to a colleague or file with the work.

The reports on this page are written again each time the website is
built, by the tools as they are now.

## 1. Pricing the policies: NetGLM

The example is 10,000 motor policies with their age, region, vehicle and
vehicle value, their exposure and their claims. A Poisson model of the
claim counts, with the exposure as an offset and a spline of age, is
fitted to four policies in five; the fifth is held out to test it.

The report has the coefficients, the rate table with a chart for each
rating factor, and the validation on the policies held out: the lift
chart and the Lorenz curve, with its Gini coefficient.

To repeat it: open the tool, click **Try an example**, choose to hold
out 20% of the rows, then click **Fit model**.

[Open the
report](https://netsimr.netsimanalytics.com/reports/netglm-report.md)
[Open NetGLM](https://netsimr.netsimanalytics.com/apps/glm/)

[![The top of the GLM report: the model, its observations, AIC and Gini
coefficient](../screenshots/report-netglm.png)](https://netsimr.netsimanalytics.com/reports/netglm-report.md)

The GLM report.

## 2. Fitting the claim sizes: NetDisFit

The example is 2,500 liability claims, of which 204 were paid at their
policy limit. A claim at its limit says only that the loss was at least
that large, so the tool fits the loss before the limits: eight
distributions by maximum likelihood, compared with the Kaplan-Meier
estimate of the claim sizes.

The Log-Normal has the lowest AIC, which the report marks, and the Burr
is the closest by the Kolmogorov-Smirnov distance; the choice between
them is the actuary's. The next step uses the Burr. The report has the
table of fits, the cumulative distributions, the Q-Q and P-P plots, and
the conditional tail expectation of each fit.

To repeat it: open the tool, click **Try an example**, then **Run
analysis**. On the Export tab, save the report, and the fitted Burr as a
settings file for the next step.

[Open the
report](https://netsimr.netsimanalytics.com/reports/netdisfit-report.md)
[Open NetDisFit](https://netsimr.netsimanalytics.com/apps/distribution/)

[![The top of the distribution fitting report: the data, the suggested
fit and the
settings](../screenshots/report-netdisfit.png)](https://netsimr.netsimanalytics.com/reports/netdisfit-report.md)

The distribution fitting report.

## 3. Simulating the book and a layer: NetSimulator

The simulator loads the fitted Burr from the file of step 2. The
question here is what the book would cost if every policy were written
at the highest limit, 1,000,000: each claim is capped there, the claims
of a year are a Poisson with a mean of 625 (the 2,500 claims came in
four years), and an excess of loss layer of 750,000 excess of 250,000
takes the large ones.

Over 20,000 simulated years the gross claims average about 47 million a
year, of which the layer takes a little over a quarter; it brings the 1
in 200 year down from about 59 million to about 40 million. The report
sets gross, ceded and net side by side, with the layer's metrics and the
return periods.

To repeat it: in the tool, **Load settings** with the file of step 2,
set the claim count, the severity cap and the layer, and click **Run
Simulations**.

[Open the
report](https://netsimr.netsimanalytics.com/reports/netsimulator-report.md)
[Open NetSimulator](https://netsimr.netsimanalytics.com/apps/simulator/)

[![The top of the simulation report: the mean, the percentiles and the
tail of the ceded
losses](../screenshots/report-netsimulator.png)](https://netsimr.netsimanalytics.com/reports/netsimulator-report.md)

The simulation report.

## 4. Pricing a treaty and choosing a programme: NetTreaty

The example is a property book: ten years of large losses and premiums,
and a risk profile by band of sum insured. The layer of 4,000,000 excess
of 1,000,000 is rated on the experience (the burning cost and a Pareto
fitted to the losses) and on the exposure (an exposure curve on the risk
profile), and the two are blended into the technical premium, with its
reinstatement premiums.

The Programmes tab then compares five programmes on simulated years (a
quota share, the layer, a stop loss, a quota share with the layer, and a
surplus treaty) by what each costs and the capital it saves. It can load
a model fitted in NetDisFit, such as the file of step 2, as the claims
the programmes are compared on.

To repeat it: open the tool, which starts with the example; click
**Compare** on the Programmes tab, and save the report on the Pricing
tab.

[Open the
report](https://netsimr.netsimanalytics.com/reports/nettreaty-report.md)
[Open NetTreaty](https://netsimr.netsimanalytics.com/apps/reinsurance/)

[![The top of the reinsurance pricing report: the layer, its technical
premium, rate on line and the best value
programme](../screenshots/report-nettreaty.png)](https://netsimr.netsimanalytics.com/reports/nettreaty-report.md)

The reinsurance pricing report.

## 5. The capital of the portfolio: NetCapital

Three lines of business (motor, property and liability), each with its
claim count and claim size distributions, are simulated together: a
Gaussian copula with a correlation of 0.25 between each pair makes their
bad years tend to coincide.

The report has each line's and the portfolio's VaR and TVaR at 99.5%,
the diversification benefit (here nearly a quarter of the lines' own
VaR), the capital each line contributes to the total, and charts of the
total losses and of the dependence between two lines.

To repeat it: open the tool, which starts with the three lines, and
click **Run** on the Capital tab.

[Open the
report](https://netsimr.netsimanalytics.com/reports/netcapital-report.md)
[Open NetCapital](https://netsimr.netsimanalytics.com/apps/portfolio/)

[![The top of the portfolio capital report: the mean total loss, VaR,
TVaR and the diversification
benefit](../screenshots/report-netcapital.png)](https://netsimr.netsimanalytics.com/reports/netcapital-report.md)

The portfolio capital report.

## 6. Reserving the claims: NetReserve

The example is a motor triangle of paid and incurred claims, twelve
origin years by twelve development years, with premiums. The chain
ladder gives the ultimates and the IBNR, Mack's formula and a bootstrap
of 5,000 triangles their uncertainty, and the other methods
(Bornhuetter-Ferguson, Cape Cod, the Munich chain ladder) a second
opinion.

The report follows the tabs: the development factors with their tail,
the ultimates, the uncertainty of the reserves, and for IFRS 17 and
Solvency II the discounted reserves with the risk adjustment, here at
the 75th percentile of the bootstrap.

To repeat it: open the tool, choose the **Simulated motor** example on
the Data tab, run the bootstrap on the Uncertainty tab, and save the
report.

[Open the
report](https://netsimr.netsimanalytics.com/reports/netreserve-report.md)
[Open NetReserve](https://netsimr.netsimanalytics.com/apps/reserving/)

[![The top of the reserving report: the latest claims, the ultimate, the
IBNR and its
uncertainty](../screenshots/report-netreserve.png)](https://netsimr.netsimanalytics.com/reports/netreserve-report.md)

The reserving report.

## 7. Monitoring the rates: NetRateChange

The example is a year of renewals: 600 simulated policies of property,
liability and cyber business, with last year's and this year's premium,
exposure, limit and deductible, and the technical premium. The premium
of the policies renewed is up 2.8%, but their risks grew by more: once
the changes of exposure and cover are taken out, the rate is down 0.6%.
Liability is up 5.5%, cyber down 8.8%.

The report has the steps from the expiring to the renewing premium, the
rate change and the price adequacy by class, month, underwriter and
region, and nine years of planned loss ratios against the actual ones:
in seven of them the actual one was higher.

To repeat it: open the tool, click **Try the example**, and save the
report on the Rate change tab.

[Open the
report](https://netsimr.netsimanalytics.com/reports/netratechange-report.md)
[Open
NetRateChange](https://netsimr.netsimanalytics.com/apps/rate-change/)

[![The top of the rate monitoring report: the risk-adjusted rate change,
the premium change and the
retention](../screenshots/report-netratechange.png)](https://netsimr.netsimanalytics.com/reports/netratechange-report.md)

The rate monitoring report.

## 8. Measuring the claims inflation: NetInflation

The example is nine years of simulated motor claims, 5,490 of five
types, with the vehicle years and what is still to come of the latest
years. The average cost of a claim rose by 83%, from 1,715 to 3,142:
1,098 of it is inflation and 342 the mix, as there are fewer windscreen
claims and more thefts. The inflation is 6.2% a year, with a 90%
interval from 4.8% to 7.6%, and the frequency falls by 1.6% a year.

The report has the steps from the first year's average cost to the last,
the inflation by type and by size of claim, the trends on fewer of the
latest years, and the claims cost projected for three years. The trends
can be saved for NetReserve, NetTreaty and NetRateChange, which all ask
for one.

To repeat it: open the tool, click **Try the example**, and save the
report on the Projection tab.

[Open the
report](https://netsimr.netsimanalytics.com/reports/netinflation-report.md)
[Open
NetInflation](https://netsimr.netsimanalytics.com/apps/claims-inflation/)

[![The top of the claims inflation report: the inflation, the frequency
and the claims cost a
year](../screenshots/report-netinflation.png)](https://netsimr.netsimanalytics.com/reports/netinflation-report.md)

The claims inflation report.

## 9. Checking the claims first: NetDataCheck

On your own claims, this step comes before the others. The example is a
listing of 1,200 simulated motor claims with errors put in: 1,225 rows
and an incurred of 18.7 million, as the file ends in a row of totals.
The tool finds 20 kinds of problem, among them 18 rows that repeat
another, 60 causes of loss written in another way and 9 claims reported
before they happened.

Nothing changes until a fix is chosen. With the fixes of this report the
claims are 1,200, as the control total says, and their incurred is 9.3
million. The report has what was done about each problem, with the
reasons typed in, how it moved the total, each cell changed with what it
was, and the 5 problems left open.

To repeat it: open the tool, click **Try the example**, click **Use the
suggested fixes** on the Fixes tab, choose the others as in the report,
and save the report on the Clean data tab.

[Open the
report](https://netsimr.netsimanalytics.com/reports/netdatacheck-report.md)
[Open
NetDataCheck](https://netsimr.netsimanalytics.com/apps/data-check/)

[![The top of the data check report: the rows, the problems found, and
the claims after the
fixes](../screenshots/report-netdatacheck.png)](https://netsimr.netsimanalytics.com/reports/netdatacheck-report.md)

The data check report.

## The same in code

The vignette [From pricing to capital and
reserves](https://netsimr.netsimanalytics.com/articles/EndToEnd.md)
follows one portfolio through the same steps with the package’s
functions, for those who work in R.

## On your own data

Each tool reads CSV, text and Excel files, so the same steps run on your
own policies, claims and triangles, in the browser or in R. Either way
[the data never leaves your
computer](https://netsimr.netsimanalytics.com/articles/try-online.html#your-data-stays-on-your-computer).
For tools built around your own data, methods and reporting, see [Custom
tools](https://netsimr.netsimanalytics.com/articles/custom-tools.md).
