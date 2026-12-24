# Articles

### Articles

- [From pricing to capital and reserves: a motor
  portfolio](https://netsimr.netsimanalytics.com/articles/EndToEnd.md):

  A motor portfolio through a non-life actuary’s work in R: GLM pricing,
  claims simulation, excess of loss reinsurance, capital, reserves, IFRS
  17 and Solvency II.

- [Rate reviews: on-level premiums, the indicated rate change and
  credibility](https://netsimr.netsimanalytics.com/articles/PricingMonitoring.md):

  A rate review with the loss ratio method in R: on-level premiums by
  the parallelogram method, trended losses, the indicated rate change
  and credibility.

- [Simulating claims with
  simulate_claims()](https://netsimr.netsimanalytics.com/articles/SimulateClaims.md):

  Simulating insurance claims in R: frequency and severity
  distributions, Pareto tails, caps, and excess of loss layers with
  limited reinstatements.

- [Claims reserving with the chain ladder and its
  relatives](https://netsimr.netsimanalytics.com/articles/Reserving.md):

  Claims reserving in R: the chain ladder with Mack’s standard errors,
  Bornhuetter-Ferguson, Cape Cod, the bootstrap, the one-year view and
  the Munich chain ladder.

- [Pricing an excess of loss
  layer](https://netsimr.netsimanalytics.com/articles/ReinsurancePricing.md):

  Pricing an excess of loss layer in R: burning cost, Pareto rating,
  exposure rating with a risk profile, credibility and the technical
  premium.

- [Capped means, exposure curves and increased limit
  factors](https://netsimr.netsimanalytics.com/articles/CappedMean.md):

  Capped means, exposure curves and increased limit factors for
  LogNormal, Gamma, Pareto and sliced severities, with the theory and
  worked examples in R.

- [Sliced LogNormal-Pareto and Gamma-Pareto
  distributions](https://netsimr.netsimanalytics.com/articles/SlicedDistributions.md):

  Sliced LogNormal-Pareto and Gamma-Pareto distributions for claim
  severities with a heavy tail: densities, distribution functions,
  quantiles and means in R.

- [Pure IBNR exposure from a reporting delay
  distribution](https://netsimr.netsimanalytics.com/articles/PureIBNR.md):

  Pure IBNR claim counts and unearned exposure from a LogNormal or Gamma
  reporting delay distribution, with the theory and worked examples in
  R.

- [Validation: NetSimR against other packages and published
  results](https://netsimr.netsimanalytics.com/articles/validation.md):

  NetSimR’s reserving, severity, reinsurance and simulation results
  beside those of ChainLadder, actuar, mbbefd, fitdistrplus and statmod,
  and the tables of the papers the methods come from.

- [Validation evidence
  pack](https://netsimr.netsimanalytics.com/articles/validation-pack.md):

  For the model inventory and the validation file: what NetSimR was
  checked against, how changes are controlled, which fixes changed
  results, its known limitations, and a check of your own installation.

- [Using NetSimR with
  Excel](https://netsimr.netsimanalytics.com/articles/excel-guide.md):

  Three ways to use NetSimR’s methods with your workbooks: the browser
  tools, a short R script, and formulas to check by hand.

- [Using NetSimR from
  Python](https://netsimr.netsimanalytics.com/articles/python-guide.md):

  Call NetSimR’s actuarial methods from a Python script or notebook,
  with two short files and no bridge between the languages.

### Regulatory asks in 20 lines of R

Six questions from regulators, standards and auditors, each answered
with at most 20 lines of code.

- [What changed in the reserves since last year? In 20 lines of
  R](https://netsimr.netsimanalytics.com/articles/reserve-walk.md):

  Actual against expected development and a walk from last year’s
  reserves to this year’s, as Solvency II’s comparison against
  experience asks, in 20 lines of R.

- [The IFRS 17 claims development table in 20 lines of
  R](https://netsimr.netsimanalytics.com/articles/ifrs17-claims-development.md):

  The claims development disclosure of IFRS 17 paragraph 130, from a
  triangle of payments, reconciled to the liability for incurred claims,
  in 20 lines of R.

- [Which confidence level is your risk adjustment? In 20 lines of
  R](https://netsimr.netsimanalytics.com/articles/ifrs17-confidence-level.md):

  IFRS 17 paragraph 119 asks for the confidence level of the risk
  adjustment even when it comes from the cost of capital. How to find it
  from a bootstrap of the reserves, in 20 lines of R.

- [What the 2027 Solvency II rules do to the risk margin, in 20 lines of
  R](https://netsimr.netsimanalytics.com/articles/solvency2-risk-margin-2027.md):

  From 30 January 2027 the cost of capital rate falls to 4.75% and later
  years’ capital is tapered. The effect on the risk margin of short and
  long-tailed business, in 20 lines of R.

- [Three tests for claims inflation in your reserves, in 20 lines of
  R](https://netsimr.netsimanalytics.com/articles/claims-inflation-tests.md):

  Is there claims inflation in the triangle, how clearly does it show,
  and what is it worth in the reserve? Three tests, tried on a triangle
  where the answer is known, in 20 lines of R.

- [Lloyd's six loss ratio tests, and the ones 20 lines of R can
  do](https://netsimr.netsimanalytics.com/articles/lloyds-loss-ratio-tests.md):

  Lloyd’s asks every syndicate’s validation report for six tests of the
  modelled loss ratios. Three of them, plan against actual, on-level
  history and rate changes, in 20 lines of R.

### Shiny tools

- [Try the Shiny tools in your
  browser](https://netsimr.netsimanalytics.com/articles/try-online.md):

  The package’s seven Shiny tools, running in your browser with webR: no
  R to install, and your data never leaves your computer.

- [A worked example: the seven tools and their
  reports](https://netsimr.netsimanalytics.com/articles/worked-example.md):

  The seven Shiny tools of NetSimR run on the package’s example data,
  from pricing to rate monitoring, with the report each one writes.

- [IT and security fact
  sheet](https://netsimr.netsimanalytics.com/articles/it-security.md):

  For the IT, security and legal teams of insurers: what NetSimR
  installs, where data goes, what connects to the network, how it is
  tested and what its GPL-3 licence means for a company.

### Custom tools

- [Custom tools for insurers and
  reinsurers](https://netsimr.netsimanalytics.com/articles/custom-tools.md):

  Pricing, reserving, reinsurance and capital tools built around your
  data, methods and governance.

- [When a custom tool earns its place beside ResQ, Arius, Radar or
  Igloo](https://netsimr.netsimanalytics.com/articles/beside-your-software.md):

  The platforms do the core work well. Where a small tool of your own
  helps beside them, and where it doesn’t.

- [Hosting an actuarial tool on your own server: what it changes under
  DORA](https://netsimr.netsimanalytics.com/articles/own-server-dora.md):

  Running a tool on your own server doesn’t take it outside DORA. It
  does make several of the questions easier to answer.
