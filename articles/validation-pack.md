# Validation evidence pack

For actuaries who want to use NetSimR in work that is governed, reviewed
or audited. To attach it to a model inventory or a validation file,
[download it as a
PDF](https://netsimr.netsimanalytics.com/netsimr-validation-pack-0.4.0.9000.pdf).
A PDF is kept for each release.

This pack is for **NetSimR 0.4.0.9000**, the development version that
the website’s tools run. The last release is 0.4.0; [section 6](#fixes)
says what has been corrected since.

## 1. In short

|  |  |
|:---|:---|
| **Compared with other software and published tables** | 45 comparisons of 1,619 figures, all within tolerance; 29 agree to better than one part in 100 million |
| **Automated tests** | 1,236 tests with 8,004 checks written in them, run on Windows, macOS and Linux when the code changes |
| **Change control** | Every change to the code is public, with its date; the change log says what each version changed; a released version never changes |
| **Known limitations** | Listed in [section 7](#limitations) |
| **Independent validation** | **None yet.** The comparisons are the author’s own. Their code is public, so your validator can run them again |

## 2. What the standards ask, and what this gives

In the United Kingdom, Principle 5 of the Technical Actuarial Standard
TAS 100 covers the models used in technical actuarial work. The
Financial Reporting Council’s [guidance on
models](https://www.frc.org.uk/documents/2161/TAS_Guidance_Models_effective_1_July_2023.pdf)
says that open-source code falls within it, and that **the
responsibility for compliance rests with the actuary who uses it**
(paragraph 2.13). No pack from a software author can change that. It can
give you the evidence for the part that is about the software.

The guidance lists what is commonly done to verify a model (paragraph
4.26). The same list serves for other frameworks:

| Commonly done | In this pack | Left to you |
|:---|:---|:---|
| Test the model’s controls | How changes are made and tested ([section 5](#tests)) | Which version is approved, who may change it, who signs off |
| Assess the input data | The tools and functions refuse data they can’t read, and say why | Whether the data is complete, accurate and appropriate |
| Review the documentation | [Help pages](https://netsimr.netsimanalytics.com/reference/index.html) with formulas and sources, and articles | Your model’s purpose, use and assumptions |
| Check compliance with regulations | The article of each regulation implemented is in the function’s help | Your interpretation of it |
| Compare with other methods | Several methods for most problems, side by side | Which one you rely on, and why |
| Back-test and benchmark | [`backtest_development()`](https://netsimr.netsimanalytics.com/reference/backtest_development.md), [`actual_vs_expected()`](https://netsimr.netsimanalytics.com/reference/actual_vs_expected.md), [`plan_against_actual()`](https://netsimr.netsimanalytics.com/reference/plan_against_actual.md) | Running them on your data |
| Sensitivities and scenarios | The assumptions are arguments that can be varied | Which ones matter for your decision |
| Convergence | Simulations take a seed and a number of simulations | Whether your number is enough |
| Reproduce the output with another model | [Section 4](#comparisons) | Repeating it on a sample of your own figures |

### Where this fits in your governance

**Solvency II.** These articles are of [Delegated Regulation (EU)
2015/35](https://eur-lex.europa.eu/eli/reg_del/2015/35/oj/eng). In the
United Kingdom they were revoked on 31 December 2024: use the PRA
Rulebook there.

| It asks for | What NetSimR can give | What stays with you |
|:---|:---|:---|
| Technical provisions validated at least once a year, above all against experience (Article 264) | [`actual_vs_expected()`](https://netsimr.netsimanalytics.com/reference/actual_vs_expected.md), [`backtest_development()`](https://netsimr.netsimanalytics.com/reference/backtest_development.md) and [`roll_forward()`](https://netsimr.netsimanalytics.com/reference/roll_forward.md) | The validation itself, of your data, assumptions and results |
| Documentation of data, assumptions, methods and validation (Article 265) | Reports with the settings that made them, reasons for the choices, and a record of what changed | Why each choice is right for your business |
| The actuarial function’s view on whether the IT systems support the methods well enough (Article 272(3)) | [Section 4](#comparisons) and the [installation check](#installation) | The conclusion |
| Internal models: results tested against experience, their sensitivity and stability (Article 242) | Seeds, numbers of simulations, and copulas compared side by side | The model’s scope, tests and approval |
| Limitations of external models and data watched (Article 247) | [Section 7](#limitations) | Whether they matter to your use |

**SS1/23.** The Bank of England’s [model risk management
principles](https://www.bankofengland.co.uk/prudential-regulation/publication/2023/may/model-risk-management-principles-for-banks-ss)
are for banks, and say that **insurers are not in scope**. Some insurers
may still use them as a guide, or belong to a group that does:

| Principle | What it expects | In this pack |
|:---|:---|:---|
| 1.2 Model inventory | Purpose, assumptions, limitations, validation and who is responsible | The entry in [section 3](#inventory), to complete |
| 1.3 Model tiering | Models ranked by how much they matter | Yours to decide |
| 2.6 Vendor models | The same standard of validation as your own models, and a test of your own use | Sections [4](#comparisons) and [8](#installation), then your own tests |
| 3.5 Documentation | Enough for an independent expert to understand the model | The help pages with formulas and sources, and the code |
| 4.1 and 4.2 Independent validation | A review by people who didn’t build it | **Not given.** The comparisons are the author’s own |
| 4.4 Performance monitoring | Regular checks that it still works | [`backtest_development()`](https://netsimr.netsimanalytics.com/reference/backtest_development.md) and [`actual_vs_expected()`](https://netsimr.netsimanalytics.com/reference/actual_vs_expected.md), on your data |

No table makes a model compliant. These show where each piece of
evidence goes.

## 3. An entry for the model inventory

To copy and complete:

| Field | Entry |
|:---|:---|
| Name and version | NetSimR 0.4.0.9000 |
| Kind | Open-source R package of actuarial methods, with nine tools that open in a browser |
| Supplier | Yiannis Parizas, NetSim Analytics, Cyprus; no service agreement for the free package |
| Licence | GPL-3, free |
| Source and change log | [github.com/NetSimAnalytics/NetSimR](https://github.com/NetSimAnalytics/NetSimR), [change log](https://github.com/NetSimAnalytics/NetSimR/blob/main/NEWS) |
| Runs on | R 4.1.0 or later, on the user’s own computer or in the browser; see the [IT and security fact sheet](https://netsimr.netsimanalytics.com/articles/it-security.md) |
| Use of AI | None in the calculations. Much of the code since September 2026 was written with an AI assistant |
| Purpose here | *What you use it for, and the decisions it supports* |
| Methods used | *The functions or tools, and their settings* |
| Materiality | *Yours* |
| Owner, user, reviewer | *Yours* |
| Installation checked | *Date, and the record of [section 8](#installation)* |
| Next review | *Yours* |

## 4. The evidence

### Compared with other software and published results

These comparisons ran again when this document was made. The [validation
article](https://netsimr.netsimanalytics.com/articles/validation.md) has
their code, and explains the five cases where the packages differ.

| Area | Compared | Against | Figures | Largest difference | Allowed |
|:---|:---|:---|---:|---:|---:|
| Reserving | Chain ladder ultimates, 17 triangles | ChainLadder | 358 | 2e-15 | 1e-08 |
| Reserving | Mack standard errors, 17 triangles | ChainLadder | 392 | 3e-10 | 1e-08 |
| Reserving | One-year standard errors, 17 triangles | ChainLadder | 392 | 3e-10 | 1e-08 |
| Reserving | Mack’s two tests, 17 triangles | ChainLadder | 68 | 0 | 1e-08 |
| Reserving | Simple averages of the link ratios | ChainLadder | 21 | 1e-14 | 1e-08 |
| Reserving | Regression through the origin | ChainLadder | 21 | 3e-15 | 1e-08 |
| Reserving | A tail factor of 1.05 | ChainLadder | 21 | 4e-15 | 1e-08 |
| Reserving | A fitted exponential tail | ChainLadder | 21 | 2e-15 | 1e-08 |
| Reserving | Two link ratios left out | ChainLadder | 21 | 2e-15 | 1e-08 |
| Reserving | Munich chain ladder ultimates | ChainLadder | 14 | 8e-16 | 1e-08 |
| Reserving | Clark’s reserve and standard error, three fits | ChainLadder | 6 | 0.30% | 0.50% |
| Reserving | Bootstrap mean | ChainLadder | 1 | 0.12% | 1.00% |
| Reserving | Bootstrap standard error, with the zero residuals | ChainLadder | 1 | 0.23% | 2.00% |
| Reserving | Reserves and standard errors, as printed | Mack (1993) | 20 | 0 | 0 |
| Reserving | Reserves and standard errors, as printed | Mack (1994) | 20 | 0 | 0 |
| Reserving | One-year and ultimate standard errors | Merz and Wüthrich (2008) | 18 | 0.15% | 0.20% |
| Reserving | Growth curve, reserve and standard error | Clark (2003) | 10 | 0.97% | 1.20% |
| Severity | LogNormal capped means | actuar | 36 | 9e-16 | 1e-08 |
| Severity | Gamma capped means | actuar | 36 | 2e-16 | 1e-08 |
| Severity | Pareto capped means | actuar | 18 | 3e-16 | 1e-08 |
| Severity | LogNormal increased limit factor | actuar | 1 | 4e-16 | 1e-08 |
| Severity | LogNormal exposure curve | actuar | 1 | 4e-16 | 1e-08 |
| Severity | Sliced LogNormal-Pareto capped means | Numerical integration | 3 | 2e-14 | 1e-08 |
| Severity | Sliced Gamma-Pareto capped means | Numerical integration | 3 | 2e-16 | 1e-08 |
| Severity | Negative Binomial fit to 10,000 counts | fitdistrplus | 2 | 6e-07 | 0.10% |
| Severity | Its log-likelihood | fitdistrplus | 1 | 2e-15 | 1e-08 |
| Severity | Gamma fit to the claim costs | fitdistrplus | 2 | 9e-08 | 0.10% |
| Severity | Weibull fit to the claim costs | fitdistrplus | 2 | 4e-08 | 0.10% |
| Severity | Log-likelihood of the Burr fit | fitdistrplus | 1 | 7e-09 | 1e-06 |
| Reinsurance | Parameters of the Swiss Re curves | mbbefd | 10 | 0 | 1e-08 |
| Reinsurance | MBBEFD exposure curves, five curves | mbbefd | 35 | 0 | 1e-08 |
| Reinsurance | Log-likelihood of a fitted curve, 2,000 losses | mbbefd | 1 | 2e-06 | 1e-05 |
| Reinsurance | The fitted exposure curve | mbbefd | 7 | 0.45% | 1.00% |
| Reinsurance | Pareto rating of 4m xs 1m, given alpha | actuar | 1 | 2e-16 | 1e-08 |
| Reinsurance | Pareto rating of 4m xs 1m, estimated alpha | Integration | 1 | 8e-15 | 1e-08 |
| Reinsurance | Casualty exposure rating of 4m xs 1m | actuar | 1 | 1e-16 | 1e-08 |
| Reinsurance | Pareto alpha, as (n - 1) / n of the maximum likelihood | Closed formula | 1 | 0 | 1e-08 |
| Simulation | Share of Poisson-LogNormal years below each percentile | actuar | 6 | 0.17% | 0.50% |
| Simulation | Share of Negative Binomial-Gamma years below each percentile | actuar | 6 | 0.15% | 0.50% |
| Simulation | Expected loss of a layer, 20,000 xs 10,000 | actuar | 1 | 0.04% | 1.00% |
| Simulation | Percentiles of both models without simulation | actuar | 12 | 0.05% | 0.10% |
| Simulation | Expected loss of the layer without simulation | actuar | 1 | 7e-10 | 1e-08 |
| Pricing | Bühlmann-Straub premiums and credibilities | actuar | 11 | 0 | 1e-08 |
| Pricing | Tweedie coefficients | statmod | 7 | 1e-06 | 1e-05 |
| Pricing | Their standard errors | statmod | 7 | 6e-08 | 1e-05 |

Differences are relative. Those above a millionth come from simulation,
from fits found by an optimiser, or from the rounding of printed tables.

### Checked by the package’s tests only

No other package or published table is compared for these. The tests
check them against calculations made separately in the test, or against
properties that must hold.

| Method | Function | What the tests check |
|:---|:---|:---|
| Triangles from a claims listing | [`claims_triangle()`](https://netsimr.netsimanalytics.com/reference/claims_triangle.md) | The triangle of periods worked out by hand; the latest diagonal is every payment to date |
| Bornhuetter-Ferguson, Benktander, Cape Cod | [`bornhuetter_ferguson()`](https://netsimr.netsimanalytics.com/reference/bornhuetter_ferguson.md), [`cape_cod()`](https://netsimr.netsimanalytics.com/reference/cape_cod.md) | Their formulas |
| Berquist-Sherman, case outstanding, Bondy’s tail | [`berquist_sherman()`](https://netsimr.netsimanalytics.com/reference/berquist_sherman.md), [`case_outstanding()`](https://netsimr.netsimanalytics.com/reference/case_outstanding.md), `chain_ladder(tail = "bondy")` | Their formulas on small triangles |
| Inflation-adjusted chain ladder | [`inflation_adjusted_chain_ladder()`](https://netsimr.netsimanalytics.com/reference/inflation_adjusted_chain_ladder.md) | A small triangle by hand; no inflation gives the chain ladder. With a tail, the reserve of a triangle whose development follows the curve exactly |
| Average cost per claim | [`average_cost_reserve()`](https://netsimr.netsimanalytics.com/reference/average_cost_reserve.md) | Payments per claim by hand; with all claims known at once, the simple chain ladder |
| Large losses, gross and net | [`large_losses()`](https://netsimr.netsimanalytics.com/reference/large_losses.md), [`gross_to_net_reserve()`](https://netsimr.netsimanalytics.com/reference/gross_to_net_reserve.md) | Each claim ceded layer by layer; on simulated claims the reserve is on average the one needed |
| Simulated claim histories | [`simulate_claim_histories()`](https://netsimr.netsimanalytics.com/reference/simulate_claim_histories.md), [`compare_reserving_methods()`](https://netsimr.netsimanalytics.com/reference/compare_reserving_methods.md) | The triangles are those of the listing; every claim is paid in full |
| Back-test and roll-forward | [`backtest_development()`](https://netsimr.netsimanalytics.com/reference/backtest_development.md), [`roll_forward()`](https://netsimr.netsimanalytics.com/reference/roll_forward.md) | Figures worked by hand; the steps add up |
| IFRS 17 claims development | [`claims_development()`](https://netsimr.netsimanalytics.com/reference/claims_development.md) | Each past estimate refitted; the reconciliation adds up |
| Discounting and risk adjustment | [`discount_reserves()`](https://netsimr.netsimanalytics.com/reference/discount_reserves.md), [`risk_adjustment()`](https://netsimr.netsimanalytics.com/reference/risk_adjustment.md) | Discount factors, percentiles and cost of capital by hand |
| Risk adjustment by horizon | [`risk_adjustment_horizons()`](https://netsimr.netsimanalytics.com/reference/risk_adjustment_horizons.md) | The levels are those of the distributions; a level gives back its risk adjustment |
| Solvency II premium and reserve risk | [`sii_premium_reserve_risk()`](https://netsimr.netsimanalytics.com/reference/sii_premium_reserve_risk.md) | The formulas of Articles 115 to 117 and the regulation’s parameters |
| On-level premium, indicated rate change | [`on_level_premium()`](https://netsimr.netsimanalytics.com/reference/on_level_premium.md), [`indicated_rate_change()`](https://netsimr.netsimanalytics.com/reference/indicated_rate_change.md) | The areas of the parallelogram method |
| Burning cost, property exposure rating | [`burning_cost()`](https://netsimr.netsimanalytics.com/reference/burning_cost.md), [`property_exposure_rating()`](https://netsimr.netsimanalytics.com/reference/property_exposure_rating.md) | Their formulas |
| Annual terms of a layer | [`annual_layer_loss()`](https://netsimr.netsimanalytics.com/reference/annual_layer_loss.md) | The losses behind each curve add up to its rate; simulated years with the same terms |
| Limited expected values, increased limits | [`limited_expected_value()`](https://netsimr.netsimanalytics.com/reference/limited_expected_value.md), [`increased_limits_factors()`](https://netsimr.netsimanalytics.com/reference/limited_expected_value.md) | Numerical integration of each distribution; the factors’ formula |
| Reinsurance programmes | [`compare_reinsurance()`](https://netsimr.netsimanalytics.com/reference/compare_reinsurance.md) | What each treaty cedes of each claim; each year’s commissions, corridor and reinstatement premiums by their formulas |
| Search for a programme | [`optimise_reinsurance()`](https://netsimr.netsimanalytics.com/reference/optimise_reinsurance.md) | The figures of [`compare_reinsurance()`](https://netsimr.netsimanalytics.com/reference/compare_reinsurance.md) for the same programmes; the layer’s price by its formula on the same claims |
| Catastrophe tables | [`cat_loss_table()`](https://netsimr.netsimanalytics.com/reference/cat_loss_table.md), [`cat_exceedance()`](https://netsimr.netsimanalytics.com/reference/cat_exceedance.md), [`cat_layer()`](https://netsimr.netsimanalytics.com/reference/cat_layer.md) | Exceedance curves and reinstatements by hand; events sampled at their rates; the premium balances |
| Quotes | [`compare_quotes()`](https://netsimr.netsimanalytics.com/reference/compare_quotes.md) | The technical premium’s formula |
| Portfolio capital | [`simulate_portfolio()`](https://netsimr.netsimanalytics.com/reference/simulate_portfolio.md) | Each line keeps its distribution; the ranks follow the copula; losses kept as given stay in their order, and the correlation measured is the one they were made with; allocations add up |
| Allocation of capital | [`allocate_capital()`](https://netsimr.netsimanalytics.com/reference/allocate_capital.md) | Every method adds up to the capital; the Shapley value over every order of the lines; lines that move together share by size |
| Return on capital | [`return_on_capital()`](https://netsimr.netsimanalytics.com/reference/return_on_capital.md) | The return by hand; at the premium for the target the return is the target; a line above the total’s return raises it when it grows; the standard errors of the capital and of the expected loss against their spread over repeated runs; how often the 95% range holds the true return |
| Copulas compared | [`compare_copulas()`](https://netsimr.netsimanalytics.com/reference/compare_copulas.md), [`copula_tail_dependence()`](https://netsimr.netsimanalytics.com/reference/copula_tail_dependence.md) | The textbook formulas; the draws have the strength asked for |
| Rate change, rate index, plan against actual, rate impact | [`rate_change()`](https://netsimr.netsimanalytics.com/reference/rate_change.md), [`rate_index()`](https://netsimr.netsimanalytics.com/reference/rate_index.md), [`plan_against_actual()`](https://netsimr.netsimanalytics.com/reference/plan_against_actual.md), [`rate_impact()`](https://netsimr.netsimanalytics.com/reference/rate_impact.md) | An independent calculation; the parts add up |
| Claims inflation, trends, projection | [`claims_inflation()`](https://netsimr.netsimanalytics.com/reference/claims_inflation.md), [`project_claims()`](https://netsimr.netsimanalytics.com/reference/project_claims.md) | The two equations of the Geary-Khamis index; the lines and their standard errors against [`lm()`](https://rdrr.io/r/stats/lm.html); simulated claims with a known inflation, of which the 90% intervals held 90% and the 80% intervals of the next year’s cost 78% |
| Claims data checks and fixes | [`check_claims()`](https://netsimr.netsimanalytics.com/reference/check_claims.md), [`clean_claims()`](https://netsimr.netsimanalytics.com/reference/clean_claims.md) | A listing with 19 kinds of error put in known rows: every one found, and no other; each fix by hand; the record of the changes applied to the file gives the clean one, and adds up to the change of the totals |
| Refined relativities, bands | [`refine_relativities()`](https://netsimr.netsimanalytics.com/reference/refine_relativities.md), [`suggest_bands()`](https://netsimr.netsimanalytics.com/reference/suggest_bands.md) | A model with the relativity as an offset; the total is kept; the splits with the largest fall in deviance |
| Pure IBNR | [`pure_ibnr_lnorm()`](https://netsimr.netsimanalytics.com/reference/PureIBNRLNorm.md), [`pure_ibnr_gamma()`](https://netsimr.netsimanalytics.com/reference/PureIBNRGamma.md) | The capped mean of the reporting delay |

## 5. Tests, and how changes are controlled

| Area                                 | Tests | Checks written in them |
|:-------------------------------------|------:|-----------------------:|
| Reserving, IFRS 17 and Solvency II   |   196 |                  1,419 |
| Claim sizes and distribution fitting |   200 |                  1,414 |
| Simulation and capital               |   249 |                  1,466 |
| Pricing and rate monitoring          |   195 |                  1,280 |
| Reinsurance                          |    93 |                    708 |
| The tools in a browser               |    67 |                    350 |
| Reports, charts, settings and other  |   236 |                  1,367 |
| **In all**                           | 1,236 |                  8,004 |

- **Where they run**: on Windows, macOS and three versions of R on
  Linux, for each proposed change and again once it is accepted. The
  runs are [public](https://github.com/NetSimAnalytics/NetSimR/actions).
  The tests in a browser run on Linux only.
- **CRAN’s own checks**: the [results on CRAN’s
  computers](https://CRAN.R-project.org/web/checks/check_results_NetSimR.html)
  are for the released version.
- **How much of the code they run**: see the [coverage
  report](https://app.codecov.io/gh/NetSimAnalytics/NetSimR). Code that
  has run isn’t proof of a right result.
- **Versions**: a released version doesn’t change, and CRAN keeps the
  [old ones](https://CRAN.R-project.org/src/contrib/Archive/NetSimR/).
  You decide when to move to a new one.
- **Who reviews**: one author maintains the package. There is no second
  reviewer of each change, so the tests and comparisons carry that
  weight.

## 6. Fixes that changed results

If you used one of these versions for the case described, work the
figure out again. The [change
log](https://github.com/NetSimAnalytics/NetSimR/blob/main/NEWS) has
every change, including those that only affect the tools’ pages, and
covers versions before 0.3.1.

**Corrected after 0.4.0** (in the development version, and in 0.4.1 when
it is released):

| Where | Results were wrong when |
|:---|:---|
| [`as_triangle()`](https://netsimr.netsimanalytics.com/reference/as_triangle.md), NetReserve | Origins were labels or dates as text, such as “Q1 2024” or “30/06/2021”: they were sorted as text, which scrambled the triangle. Also when a period had no rows, some amounts had thousands separators, or development periods were a factor of numbers, read by their codes |
| [`as_triangle()`](https://netsimr.netsimanalytics.com/reference/as_triangle.md) | A wide table of incremental amounts had an empty cell on its latest diagonal |
| [`as_triangle()`](https://netsimr.netsimanalytics.com/reference/as_triangle.md), NetReserve | A table of incremental amounts had origins longer than its development periods, such as years developed by quarter: periods still to come were read as periods without claims, so reserves were too low |
| [`inflation_adjusted_chain_ladder()`](https://netsimr.netsimanalytics.com/reference/inflation_adjusted_chain_ladder.md) | The same triangles: payments were restated from the wrong calendar periods |
| [`chain_ladder()`](https://netsimr.netsimanalytics.com/reference/chain_ladder.md) | A fitted tail was asked for and the last two factors showed that development had stopped: the tail was above 1 |
| [`actual_vs_expected()`](https://netsimr.netsimanalytics.com/reference/actual_vs_expected.md) | The triangle had more origins than development periods |
| [`discount_reserves()`](https://netsimr.netsimanalytics.com/reference/discount_reserves.md) | A `tail` was given as a whole number, such as 2: it was left out. Any other tail stopped with an error |
| [`discount_reserves()`](https://netsimr.netsimanalytics.com/reference/discount_reserves.md), NetReserve | Reserves were given, and the payments that the triangle expects almost cancel with its recoveries: the cash flows were blown up, and could be many times the reserve |
| NetReserve, NetTreaty, NetSimulator | A list of numbers was typed with a decimal comma, such as a yield of 2,5: it was read as two numbers, 2 and 5. The tools now ask for it again |
| [`inflation_adjusted_chain_ladder()`](https://netsimr.netsimanalytics.com/reference/inflation_adjusted_chain_ladder.md) | There was a tail, and origins fully developed before the latest diagonal |
| [`munich_chain_ladder()`](https://netsimr.netsimanalytics.com/reference/munich_chain_ladder.md) | Paid equalled incurred for every origin in a development period: ultimates were missing |
| [`munich_chain_ladder()`](https://netsimr.netsimanalytics.com/reference/munich_chain_ladder.md), NetReserve | Every origin was settled in some development periods, with paid and incurred that differed by rounding only: the rounding was taken for a spread, and the ultimates could be many times too large, or missing |
| [`chain_ladder()`](https://netsimr.netsimanalytics.com/reference/chain_ladder.md), NetReserve | The last link ratios were equal but for rounding: the extrapolated sigma came from the rounding. The standard error of the one triangle tried moved by 0.03% |
| [`chain_ladder()`](https://netsimr.netsimanalytics.com/reference/chain_ladder.md), NetReserve | The first development period had a single link ratio, as after link ratios were left out: its sigma was 0, and so could be that of a later period with a single one. The standard errors were too low |
| [`clark_growth()`](https://netsimr.netsimanalytics.com/reference/clark_growth.md) | The origins were longer than the development periods, such as years developed by quarter: the first periods of an origin, when part of its claims are still to happen, were taken as full ones |
| [`clark_growth()`](https://netsimr.netsimanalytics.com/reference/clark_growth.md) | The truncation was between the last two development periods, such as 9.5 for a triangle of 10: the oldest origin had a negative reserve |
| [`simulate_portfolio()`](https://netsimr.netsimanalytics.com/reference/simulate_portfolio.md), NetCapital | A line had losses in fewer years than the level leaves, such as 1 in 200 at 99.5%, so that its VaR was 0: its TVaR was its mean. Its share of the capital was right. Also when a named correlation matrix was in another order than the lines |
| [`simulate_portfolio()`](https://netsimr.netsimanalytics.com/reference/simulate_portfolio.md), NetCapital | A line was called “total”: the figures shown for it were those of the portfolio |
| [`simulate_portfolio()`](https://netsimr.netsimanalytics.com/reference/simulate_portfolio.md), NetCapital | The lines’ value at risk added up to 0 or less: the diversification benefit was given as a share of it, which says nothing |
| [`aggregate_distribution()`](https://netsimr.netsimanalytics.com/reference/aggregate_distribution.md), NetTreaty’s layer without simulation | On the website or in a development version before 25 December 2026: only part of the claims reached the layer. Its expected loss and its percentiles were too low, more so for a high layer and for many claims |
| [`aggregate_distribution()`](https://netsimr.netsimanalytics.com/reference/aggregate_distribution.md), NetTreaty’s layer without simulation | On the website or in a development version before 26 December 2026: the annual deductible was a whole number of limits, so the years without a loss were too few. Also with a very heavy tail, or a limit very far above the claims, for which the steps were too wide: the percentiles were wrong |
| [`aggregate_distribution()`](https://netsimr.netsimanalytics.com/reference/aggregate_distribution.md) | On the website or in a development version before 29 December 2026: more than about 10,000 claims a year reached the layer: the standard deviation was up to 4% too high |
| [`compare_reserving_methods()`](https://netsimr.netsimanalytics.com/reference/compare_reserving_methods.md), NetSimulator’s Claim histories | On the website or in a development version before 29 December 2026: there was claims inflation and large claims took longer to settle: the premium, and so the Bornhuetter-Ferguson reserve, was 2% to 10% too high |
| [`risk_adjustment_horizons()`](https://netsimr.netsimanalytics.com/reference/risk_adjustment_horizons.md), NetReserve’s confidence level by horizon | On the website or in a development version before 25 December 2026, for a triangle developed by quarter or by month: the row “One year” was over the next development period only, so its confidence level was too high for a year |
| NetReserve’s one-year view | The triangle was developed by quarter or by month: the figures were over the next development period only, and were called one-year |
| [`discount_reserves()`](https://netsimr.netsimanalytics.com/reference/discount_reserves.md), NetReserve’s IFRS 17 tab | On the website or in a development version before 25 December 2026: a reserve was given for an origin without claims yet, such as a Bornhuetter-Ferguson one. It was discounted as if paid in the next period, so the discount was too low |
| [`risk_adjustment()`](https://netsimr.netsimanalytics.com/reference/risk_adjustment.md) | By the cost of capital, for a triangle whose later payments are negative (recoveries, or incurred claims that fall): the capital of those periods was below 0, so the risk adjustment was too low |
| NetReserve | A settings file with premiums, loss ratios or methods was loaded, and another triangle with the same origins was then chosen or uploaded: it kept those of the file instead of its own |
| NetReserve | Origins were months, quarters or half-years and the length of a development period was left at a year: the reserves were discounted over too long a time |
| NetReserve | Claims inflation was used with a fitted tail: the past inflation in the curve was counted twice, so the IBNR was too high. [`inflation_adjusted_chain_ladder()`](https://netsimr.netsimanalytics.com/reference/inflation_adjusted_chain_ladder.md) with the name of a curve was right |
| [`inflation_adjusted_chain_ladder()`](https://netsimr.netsimanalytics.com/reference/inflation_adjusted_chain_ladder.md), [`discount_reserves()`](https://netsimr.netsimanalytics.com/reference/discount_reserves.md), NetReserve | There was a tail: all of it was paid in the period after the triangle’s last. With future inflation the reserve was too low, and discounted it was too high, the more so the longer the tail. A tail whose payments inflation would make grow is still paid so, now with a warning |
| NetReserve, claims listing | On the website or in a development version before 26 December 2026: large claims were left out, with both paid and incurred amounts: each left out its own, and the claim counts none. Also in [`claims_triangle()`](https://netsimr.netsimanalytics.com/reference/claims_triangle.md), when claim numbers were blank in a text file: they were taken as one claim |
| NetReserve, claims listing | On the website or in a development version before 29 December 2026: the valuation date was inside the last year or quarter of loss: by quarter, the claims still to happen until its end were in the reserve; by year, the development of a full year was applied to a part of one. The page now says so, and a switch counts only the claims so far |
| [`sii_premium_reserve_risk()`](https://netsimr.netsimanalytics.com/reference/sii_premium_reserve_risk.md) | Geographical diversification was given for segments that can’t have it, or below 1/18: it was used. Also when undertaking-specific parameters had no names: they were left out |
| [`burning_cost()`](https://netsimr.netsimanalytics.com/reference/burning_cost.md), [`pareto_rating()`](https://netsimr.netsimanalytics.com/reference/pareto_rating.md) | Values by year had no names, and the premium’s years were not in order |
| [`pareto_rating()`](https://netsimr.netsimanalytics.com/reference/pareto_rating.md), NetTreaty | The alpha was estimated from the losses, and not given: the layer was priced as if the estimate were the true alpha, which is too high on average, the more so with few losses and for a high layer. On the package’s example, of 34 losses, the rate falls by 4%; for a high layer and 10 losses or fewer the price could be several times too high. The alpha itself was right |
| [`burning_cost()`](https://netsimr.netsimanalytics.com/reference/burning_cost.md), [`pareto_rating()`](https://netsimr.netsimanalytics.com/reference/pareto_rating.md), NetTreaty | The rating year was before the years of the last losses: those were brought back in time by the inflation without a word. There is now a warning |
| NetTreaty | On the website or in a development version before 29 December 2026: a file with later years than the one before was uploaded, or loaded after last year’s settings: the losses of the new years were left out, with only a small note |
| [`buhlmann_straub()`](https://netsimr.netsimanalytics.com/reference/buhlmann_straub.md) | A group had periods without weight: they were counted, so the variance within the groups was too low and the credibility too high |
| [`compare_reinsurance()`](https://netsimr.netsimanalytics.com/reference/compare_reinsurance.md) | Reinstatements were unlimited: they were not charged |
| [`compare_reinsurance()`](https://netsimr.netsimanalytics.com/reference/compare_reinsurance.md) | A part of a programme had a name the function does not know, such as `quotashare`: it was left out |
| [`burning_cost()`](https://netsimr.netsimanalytics.com/reference/burning_cost.md) | The losses had a column named `indexed`: the rate was 0 |
| [`PureIBNRGamma()`](https://netsimr.netsimanalytics.com/reference/PureIBNRGamma.md), [`PureIBNRLNorm()`](https://netsimr.netsimanalytics.com/reference/PureIBNRLNorm.md) | The expiry date was the last day of cover, as in the help’s example, and not the day after: the claims of that day were left out |
| NetReserve | The IFRS 17 tab discounted the chain ladder’s reserves even when other methods were selected |
| NetReserve | Premiums, loss ratios or methods were typed by origin, and a factor or an average was changed afterwards: the typed ones were replaced by the data’s. Also when the loss ratio or the method for all origins was changed after a settings file was loaded |
| NetReserve | Link ratios were left out: the actual against expected claims and the chain ladder with inflation still used them |
| NetReserve | The tail was changed after the bootstrap was run: the percentiles were still those with the old tail |
| NetReserve | The development year was before the accident year in the file, and the suggested columns were kept: the triangle was read the other way round |
| NetReserve | A table with a row per origin had a premium column before its periods, and the suggested columns were kept: the premium was read as the first development period |
| NetReserve | A settings file was loaded for the triangle already on the page: its link ratios left out, periods and start of the tail were not used |
| NetReserve, [`risk_adjustment()`](https://netsimr.netsimanalytics.com/reference/risk_adjustment.md) by the cost of capital | The triangle was by quarter or half year: the capital was charged by development period and not by year, so the risk adjustment was too low, by about a fifth for a quarterly triangle |
| NetReserve, [`discount_reserves()`](https://netsimr.netsimanalytics.com/reference/discount_reserves.md) | The latest value of an origin other than the newest was missing: its payments were discounted a period too far |
| NetGLM | The rate table had variables in an interaction, which were shown at another base than the one stated |
| NetGLM | Policies had the same prediction, as in a model of rating factors with few levels: the lift chart depended on the order of the file. With an exposure, the Gini coefficient was a little too high, and that of a model that cannot tell the policies apart was not 0 |
| NetGLM | The model used a number in bands, by [`cut()`](https://rdrr.io/r/base/cut.html): the rate table read between points across the limits of the bands. Also a number of a narrow range, such as a latitude, for which the table had only a few values. The predictions and scored files of a fitted model were right |
| NetGLM | The model had a curve, by `bs()` or `ns()`, above all in an interaction: the rate table, read in straight lines between its values, could be far from the model for the largest values. The predictions and scored files were right |
| NetGLM | Terms were selected by BIC for a Gamma or gaussian model: the BIC shown was not that of [`BIC()`](https://rdrr.io/r/stats/AIC.html). The terms selected were the same |
| NetGLM | Terms were selected with a penalty, for a model with `ns()`, `bs()` or [`poly()`](https://rdrr.io/r/stats/poly.html) and rows held out: the test deviance was of other curves than the model’s |
| NetGLM | Terms were suggested for a model with an [`offset()`](https://rdrr.io/r/stats/offset.html) written in its formula: the suggested formula did not have it. Also when a Tweedie power was not between 1 and 2: 1.5 was used |
| NetGLM | Two numbers with curves were in an interaction, such as `ns(age, 4) * ns(value, 3)`: the rate table could be tens of percent from the model. The predictions and scored files were right |
| NetGLM | A CSV file had empty cells in a text column: they were a level of their own, and in a workbook they were missing. They are now missing in both |
| NetGLM | A file had a column of percentages written with their sign, such as 5%: each percentage was a level of its own. They are now numbers, 0.05 for 5% |
| NetGLM’s pricing workbook, rate table as JSON and rate impact | On the website or in a development version before 25 December 2026. The workbook and the JSON: the offset was already a logarithm, and was multiplied instead of its exponential. The rate impact: the model was fitted again with an exposure in another place (weights or offset) after the policies were loaded |
| NetGLM’s pricing workbook and refined relativities | On the website or in a development version before 26 December 2026: two levels differed only by capitals, or had \* or ? in them: one had the relativity of the other. Also a code made levels by [`factor()`](https://rdrr.io/r/base/factor.html): a code the model had not seen was given a relativity between its neighbours’ |
| [`refine_relativities()`](https://netsimr.netsimanalytics.com/reference/refine_relativities.md) | On the website or in a development version before 27 December 2026: the model had its offset as an argument of [`glm()`](https://rdrr.io/r/stats/glm.html) and not in its formula: the tariff was fitted without it. Such a model is now refused |
| [`refine_relativities()`](https://netsimr.netsimanalytics.com/reference/refine_relativities.md), NetGLM | On the website or in a development version before 29 December 2026: a code made levels by [`factor()`](https://rdrr.io/r/base/factor.html) was a round number, such as 100,000: its policies had no price from the refined tariff |
| NetGLM, frequency and severity together | On the website or in a development version before 29 December 2026: the first model’s rate table was refined and kept: its list of refinements was applied to the second model too |
| NetDisFit, Sliced and Piecewise tabs | The claims had policy limits: those at a limit counted as losses of that size, so the Pareto tails were too light. On the Sliced tab the LogNormals and the layer between the slicing points were wrong too. The Severity tab allows for limits, and was right |
| NetDisFit | A file without a column of policy limits was used after the example with limits: its first column of numbers was taken for them. Also the BIC of a table of counts with weights, which took the rows as the number of observations |
| NetDisFit | A zero-inflated model was fitted to counts of which one was far above the mean: its AIC was 2e300. Also the mean claim above an amount very far above the scale of a Burr distribution, which was 0 |
| NetDisFit | The AIC of the Pareto above a threshold was 2 too high: it counted two parameters |
| NetDisFit | The counts had weights: the summary under the table, with the mean and the quartiles, was of the rows without them. The fits were right |
| NetDisFit | A column or an option was changed and the analysis not run again: the report gave the new choice in its settings beside the figures of the old one |
| NetDisFit, To the simulator | A Pareto or Generalised Pareto fitted above a threshold was sent with counts of all claims: every simulated claim is above the threshold, so there were too many. The page now says that the frequency must count only the claims above it |
| NetDisFit, Exposure curve tab | On the website or in a development version before 26 December 2026: the column of limits had 0 for no limit. Every such loss was taken as one at its limit |
| NetTreaty | Settings saved on the example were loaded and other losses then uploaded, or the other way round: they were priced on the premiums and factors by year of the first |
| NetTreaty | A settings file was loaded with its losses or profile already on the page: the columns and first year on the page stayed. Also when an amount in the programmes could not be read, such as 4m: it was taken as empty |
| NetTreaty | The first or last year of the experience was typed, such as one without a large loss, and the losses were then read again, with another column or option: the range of the losses replaced it, so the years without losses were left out and the burning cost was too high |
| NetTreaty | A profile’s column of the total sum insured, or of the lower end, of a band was suggested as the size of its risks when it came before the average; and the year a loss was reported in before that of the accident |
| NetTreaty | On the website or in a development version before 29 December 2026: settings saved with the first or last year of the experience left empty were loaded, and their losses uploaded after them: the page stopped |
| NetTreaty’s Renewal tab | On the website or in a development version before 26 December 2026: the history of a layer could show more than its cover |
| NetTreaty | The past years had different weights, such as their premiums: the reinstatement premium gave them equal weights, unlike the burning cost |
| NetTreaty | The layer had limited reinstatements or an annual aggregate deductible: the Pareto and exposure rates did not allow for them, as the page said. Those rates and the blended price were too high: on the example by 8% for the upfront premium |
| NetTreaty | A layer or stop loss of a programme had other figures but no limit: it was left out of the comparison. Also when an uploaded loss ratio was in percent: 55 was read as 5,500% |
| NetTreaty, [`compare_reinsurance()`](https://netsimr.netsimanalytics.com/reference/compare_reinsurance.md) | On the website or in a development version before 27 December 2026: a minimum rate on line was given with a layer without a limit, which stopped the comparison |
| NetCapital | A settings file was loaded after lines had been taken off the page: a line whose boxes had been there kept its old values. On the website or in a development version before 25 December 2026, also when the number of lines changed beside a catastrophe line, whose correlations moved to another line, or when a pasted correlation matrix was in another order than the lines |
| NetCapital | A column of uploaded losses was left out, added or moved after correlations were entered: they stayed with the place and not the line |
| NetCapital | The Standard formula tab was not used: the report, the workbook and the sign-off had the capital of the volumes it starts with, which are an example |
| NetCapital’s return periods | On the website or in a development version before 29 December 2026: a catastrophe table had fewer years than the simulations: the range of the VaR and the error of the TVaR were too narrow, as the simulations repeat its years |
| [`simulate_portfolio()`](https://netsimr.netsimanalytics.com/reference/simulate_portfolio.md), NetCapital | On the website or in a development version before 26 December 2026: lines had claims in few years. Years without claims counted as bad years of both lines, so the shared bad years were far too many |
| NetTreaty’s and NetCapital’s catastrophe tables | On the website or in a development version before 25 December 2026: the table’s column of years was not named as one, and the days or another column were taken for it |
| [`return_on_capital()`](https://netsimr.netsimanalytics.com/reference/return_on_capital.md), NetCapital | On the website or in a development version before 31 December 2026: the 95% range beside a return left out the doubt in the expected loss, so it was too narrow: in one test it held the true return 4 times in 5. The returns were right |
| NetTreaty’s and NetCapital’s catastrophe tables | On the website or in a development version before 26 December 2026: a table had more years than simulations were asked for. The largest years could be left out, so the mean and the TVaR were too low |
| NetRateChange | On the website or in a development version before 25 December 2026: the new business in the table of price adequacy included policies without a technical premium. Also a column set to None was chosen again when the file was read again |
| NetRateChange | On the website or in a development version before 26 December 2026: columns such as Client Country or Model Year were taken for a change of cover or the technical premium, renewals on the first of a month with the month first were all read as January, and a row of totals was counted as a policy |
| NetInflation, [`project_claims()`](https://netsimr.netsimanalytics.com/reference/project_claims.md) | On the website or in a development version before 27 December 2026: the last period was left out as unfinished and had its own exposure: the claims cost to come was projected from that part of a year’s exposure. Also a frequency trend typed in for claims without exposure did not count in the trend sent to the other tools |
| NetReserve, NetTreaty and NetRateChange | On the website or in a development version before 27 December 2026: settings from NetInflation, or NetDisFit’s exposure curve, were loaded with work already on the page: the choices they do not have, such as link ratios left out, went back to the defaults |
| NetInflation, [`claims_inflation()`](https://netsimr.netsimanalytics.com/reference/claims_inflation.md), [`project_claims()`](https://netsimr.netsimanalytics.com/reference/project_claims.md) | On the website or in a development version before 29 December 2026: there were few claims a period, up to some tens: the frequency’s trend and level were fitted to logarithms weighted by the claims, and left out periods without claims, so the claims projected were too many, by up to a quarter at three claims a period |
| NetInflation, [`project_claims()`](https://netsimr.netsimanalytics.com/reference/project_claims.md) | On the website or in a development version before 29 December 2026: the periods were quarters or half-years, and the mix of the types changes with the season: every season was projected with the last period’s mix, up to a third too low or a quarter too high. Also when an inflation of your own was entered: it was applied to the past too, and so started from another level than the claims show. It is now of the periods to come only |
| NetInflation, [`claims_inflation()`](https://netsimr.netsimanalytics.com/reference/claims_inflation.md), [`project_claims()`](https://netsimr.netsimanalytics.com/reference/project_claims.md) | On the website or in a development version before 29 December 2026: the first or last periods had exposure but no claims: they were left out, so the frequency was too high. Also when the claims were few and very skewed: the projected average cost was too low |
| NetDataCheck, [`check_claims()`](https://netsimr.netsimanalytics.com/reference/check_claims.md), [`clean_claims()`](https://netsimr.netsimanalytics.com/reference/clean_claims.md) | On the website or in a development version before 29 December 2026: a column with one date for the whole file was suggested as the valuation date, so one row of each claim was counted; an amount such as 30.000 among thousands was not reported; policy numbers such as 2024.10 lost their last zero; and rows such as Total GBP were not taken for totals |
| NetInflation | On the website or in a development version before 29 December 2026: exposures were typed for the example or for a file and the other was then chosen: those of the first were used for it |
| NetDataCheck, [`check_claims()`](https://netsimr.netsimanalytics.com/reference/check_claims.md) | On the website or in a development version before 29 December 2026: the rows were several valuations of each claim: their totals were added up, and now with the column of the valuation date the latest counts. Also types that differ by a sign only, such as “Aged \<25” and “Aged \>25”, were suggested to be made one |
| NetRateChange | On the website or in a development version before 29 December 2026: the policies had several currencies: the downloads had each policy’s own amounts beside figures in one currency, without saying which |
| [`simulate_claim_histories()`](https://netsimr.netsimanalytics.com/reference/simulate_claim_histories.md), [`compare_reserving_methods()`](https://netsimr.netsimanalytics.com/reference/compare_reserving_methods.md), the Claims Simulator’s histories | On the website or in a development version before 26 December 2026: there was claims inflation, or claim sizes were Normal: the premiums were too low for the loss ratio stated. When the inflation differed by year, the average cost methods took it half a year out |
| The Claims Simulator’s report | There were fewer than 768 simulations: the 95% range of the 99.5% value at risk ended at the largest total, which is too low |
| Every tool that reads files | A column of an Excel file was blank for its first 1,000 rows: its later amounts were read as 1. Also a number such as 0,653 was read as 653 with a decimal point chosen |
| Every tool that reads files | A text file had a quote mark that is never closed: rows were left out |
| Every tool that reads files | Claim or policy numbers had 16 digits or more: different ones could become the same. Also when a text file had two unclosed quote marks, such as 5” and 6”: the rows between them were read as one value |
| Every tool with a box for an amount | The amount was typed with a point between the thousands, such as 30.000 for 30,000: it was read as 30. It is now asked for again |
| NetReserve, a claims listing with large losses capped or left out | On the website or in a development version before 30 December 2026: the claim numbers had a point and differed in the zeros at their end only, such as 2024.01 and 2024.010, in a text file: they were taken as one claim |
| NetDataCheck | On the website or in a development version before 30 December 2026: the claim numbers were such numbers, which were taken as one claim, and the clean file had them without the zeros |
| Every tool with a list of numbers in one box | The list had decimal commas, such as “2,5; 3,0”: it was read as four numbers |
| Every tool | An amount such as 0,653 was typed or pasted: it was read as 653 |
| Every tool | An optional amount was typed in a form that can’t be read, such as “50k”: it was taken as none, or as 0 for a volume on NetCapital’s Standard formula tab |

**Corrected in 0.3.1:**

| Where | Results were wrong when |
|:---|:---|
| [`simulate_function()`](https://netsimr.netsimanalytics.com/reference/simulate_function.md), [`simulate_claims()`](https://netsimr.netsimanalytics.com/reference/simulate_claims.md) | Limited reinstatements were combined with an aggregate deductible. Totals were also rounded to two decimals |
| [`PureIBNRGamma()`](https://netsimr.netsimanalytics.com/reference/PureIBNRGamma.md), [`PureIBNRLNorm()`](https://netsimr.netsimanalytics.com/reference/PureIBNRLNorm.md) | The periods were short, such as a week |
| Sliced distributions | A quantile was asked for a probability above 1, or a capped mean at an infinite cap |

## 7. Known limitations

| Area | What it doesn’t do |
|:---|:---|
| Reserving | Mack’s and the one-year standard errors are the chain ladder’s, not those of the other methods. The bootstrap is of the over-dispersed Poisson model. No dependence between classes is modelled. When future claims inflation would make the payments of a slow tail grow, such as an inverse power curve’s, the tail is paid in the period after the triangle’s last, and the reserve may be too low: a warning says when, and gives the reserve with the curve followed |
| IFRS 17 | One class at a time, and only the liability for incurred claims. Past estimates are rebuilt unless you supply those on record. There is no measurement of the liability for remaining coverage |
| Solvency II | Premium and reserve risk of the standard formula only: no catastrophe, lapse, market or counterparty risk. The risk margin runs the capital off in proportion to the reserves |
| Simulation | Claim numbers and sizes are independent. Results carry simulation error: compare several seeds before relying on a high percentile |
| Portfolio capital | Gaussian, t, Gumbel and survival Clayton copulas only. The t has one number of degrees of freedom, and the Gumbel and the survival Clayton one strength, for all lines |
| Claim sizes | A good fit within the data says little beyond it. The tail is a judgement |
| Reinsurance | Excess of loss layers priced from claims, Pareto or exposure curves. The annual terms of a Pareto or exposure rate take the losses to come one by one at a constant rate. Programmes are compared over one year: a profit commission carries no loss forward. Large losses are taken net claim by claim, without aggregate limits or events of several claims. An event or year loss table from a catastrophe model is taken as it is: the package has no catastrophe model of its own |
| Pricing models | GLMs without automatic checks for fairness or proxy discrimination |
| Rate change | The rate change depends on how each class’s limits and deductibles are valued. The split of the rest between share and term, exposure, limit and deductible depends on the order of the steps |
| Claims inflation | Without a type of claim, a change of the mix passes for inflation. The latest periods rest on the claims and cost factors entered. The projection carries the trends on: its intervals do not allow for a trend that changes |
| Claims data | The checks find what contradicts itself or cannot be. A wrong amount or date that looks right, or a claim that is missing from the file, is not found: compare with control totals |
| The tools | No sign-in, and the names in a sign-off are as typed: nothing verifies them. Results aren’t kept unless saved |

## 8. Check your own installation

This script compares NetSimR, as installed on your computer, with
figures from the papers and with formulas worked out in base R. It takes
a few seconds and writes a dated record, with the versions of R and its
packages, for your file. [Read it
first](https://netsimr.netsimanalytics.com/check-installation.R), then
run:

``` r

source("https://netsimr.netsimanalytics.com/check-installation.R")
```

It works with NetSimR 0.4.0 or later. For this version it gives:

     check                                       against               difference allowed passed
     RAA reserve and standard error              Mack (1994)             0         0      TRUE  
     Taylor and Ashe reserves by year, thousands Mack (1993)             0         0      TRUE  
     LogNormal capped mean                       Numerical integration 2.9e-14    1e-06   TRUE  
     Gamma capped mean                           Numerical integration 2.3e-16    1e-06   TRUE  
     Pareto capped mean                          Numerical integration   0        1e-06   TRUE  
     Swiss Re exposure curve, c = 3              Bernegger (1997)        0        1e-10   TRUE  
     Mean of 100,000 simulated years             Closed formula        0.00022    0.007   TRUE  
     Their standard deviation                    Closed formula        0.0018     0.02    TRUE  
     Premium and reserve risk of one segment     Regulation 2015/35    1.6e-16    1e-10   TRUE  
     Tweedie model of one factor                 The averages by level 3.1e-14    1e-06   TRUE  

    All 10 checks passed.

## 9. Versions

| R     | NetSimR    | ChainLadder | actuar | mbbefd | fitdistrplus | statmod |
|:------|:-----------|:------------|:-------|:-------|:-------------|:--------|
| 4.6.2 | 0.4.0.9000 | 0.2.21      | 3.3.7  | 0.8.14 | 1.2.6        | 1.5.3   |

Made on 30 December 2026 from the package’s source. General information,
not legal or regulatory advice. The current pack is at
[netsimr.netsimanalytics.com/articles/validation-pack.html](https://netsimr.netsimanalytics.com/articles/validation-pack.html).
Found something wrong or missing? [Tell
us](https://github.com/NetSimAnalytics/NetSimR/issues).
