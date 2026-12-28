# Package index

## Shiny tools

Applications that run the package’s models without writing code.

- [`run_shiny_simulator()`](https://netsimr.netsimanalytics.com/reference/run_shiny_simulator.md)
  : Run the claims simulator application
- [`run_shiny_distribution_fitting_tool()`](https://netsimr.netsimanalytics.com/reference/run_shiny_distribution_fitting_tool.md)
  : Run the distribution fitting application
- [`run_shiny_glm_fitting_tool()`](https://netsimr.netsimanalytics.com/reference/run_shiny_glm_fitting_tool.md)
  : Run the generalised linear model fitting application
- [`run_shiny_reserving_tool()`](https://netsimr.netsimanalytics.com/reference/run_shiny_reserving_tool.md)
  : Run the claims reserving application
- [`run_shiny_reinsurance_pricing_tool()`](https://netsimr.netsimanalytics.com/reference/run_shiny_reinsurance_pricing_tool.md)
  : Run the reinsurance pricing application
- [`run_shiny_portfolio_tool()`](https://netsimr.netsimanalytics.com/reference/run_shiny_portfolio_tool.md)
  : Run the portfolio capital application
- [`run_shiny_rate_change_tool()`](https://netsimr.netsimanalytics.com/reference/run_shiny_rate_change_tool.md)
  : Run the rate change monitoring application
- [`run_shiny_claims_inflation_tool()`](https://netsimr.netsimanalytics.com/reference/run_shiny_claims_inflation_tool.md)
  : Run the claims inflation application
- [`run_shiny_data_check_tool()`](https://netsimr.netsimanalytics.com/reference/run_shiny_data_check_tool.md)
  : Run the data check application

## Claims simulation and reinsurance

Frequency-severity simulation with Pareto tails, caps and layers,
portfolios of lines joined by a copula, reinsurance programmes compared,
and the exact distribution of the annual loss to a layer.

- [`simulate_claims()`](https://netsimr.netsimanalytics.com/reference/simulate_claims.md)
  : Simulate claims with a frequency-severity model
- [`simulate_function()`](https://netsimr.netsimanalytics.com/reference/simulate_function.md)
  : Simulate insurance claims with reinsurance structures
- [`simulate_portfolio()`](https://netsimr.netsimanalytics.com/reference/simulate_portfolio.md)
  : Simulate a portfolio of dependent lines
- [`copula_tail_dependence()`](https://netsimr.netsimanalytics.com/reference/copula_tail_dependence.md)
  : Tail dependence of a copula
- [`compare_copulas()`](https://netsimr.netsimanalytics.com/reference/compare_copulas.md)
  : The capital of a portfolio under different copulas
- [`apply_deductible_limit()`](https://netsimr.netsimanalytics.com/reference/apply_deductible_limit.md)
  : Apply a deductible and limit to claims
- [`reinstatement_premium()`](https://netsimr.netsimanalytics.com/reference/reinstatement_premium.md)
  : Reinstatement premiums of an excess of loss layer
- [`compare_reinsurance()`](https://netsimr.netsimanalytics.com/reference/compare_reinsurance.md)
  : Compare reinsurance programmes
- [`optimise_reinsurance()`](https://netsimr.netsimanalytics.com/reference/optimise_reinsurance.md)
  : Search for a reinsurance programme
- [`aggregate_distribution()`](https://netsimr.netsimanalytics.com/reference/aggregate_distribution.md)
  : The distribution of the total claims of a year, without simulation
- [`quantile(`*`<netsimr_aggregate>`*`)`](https://netsimr.netsimanalytics.com/reference/quantile.netsimr_aggregate.md)
  : Percentiles of the total claims of a year
- [`aggregate_tvar()`](https://netsimr.netsimanalytics.com/reference/aggregate_tvar.md)
  : The tail value at risk of the total claims of a year
- [`allocate_capital()`](https://netsimr.netsimanalytics.com/reference/allocate_capital.md)
  : Share a portfolio's capital between its lines
- [`return_on_capital()`](https://netsimr.netsimanalytics.com/reference/return_on_capital.md)
  : Return on capital by line of business

## Claims reserving

Chain ladder with Mack’s standard errors and tests, back-tests of the
factor choices, methods with premiums, the bootstrap, the one-year view,
the Munich chain ladder, case outstanding development, Berquist-Sherman
adjustments, Clark’s growth curves, inflation, actual vs expected, the
roll-forward from the previous valuation, average costs, large losses
net of reinsurance, and simulated claim histories whose true reserve is
known.

- [`chain_ladder()`](https://netsimr.netsimanalytics.com/reference/chain_ladder.md)
  : Chain ladder reserves with Mack's standard errors
- [`bornhuetter_ferguson()`](https://netsimr.netsimanalytics.com/reference/bornhuetter_ferguson.md)
  : Bornhuetter-Ferguson and Benktander reserves
- [`cape_cod()`](https://netsimr.netsimanalytics.com/reference/cape_cod.md)
  : Cape Cod reserves
- [`bootstrap_chain_ladder()`](https://netsimr.netsimanalytics.com/reference/bootstrap_chain_ladder.md)
  : Bootstrap of the chain ladder reserves
- [`merz_wuthrich()`](https://netsimr.netsimanalytics.com/reference/merz_wuthrich.md)
  : The one-year view of the reserves: Merz and Wuthrich's claims
  development result
- [`munich_chain_ladder()`](https://netsimr.netsimanalytics.com/reference/munich_chain_ladder.md)
  : Munich chain ladder of paid and incurred claims
- [`actual_vs_expected()`](https://netsimr.netsimanalytics.com/reference/actual_vs_expected.md)
  : Actual against expected development
- [`reserving_valuation()`](https://netsimr.netsimanalytics.com/reference/reserving_valuation.md)
  [`print(`*`<netsimr_valuation>`*`)`](https://netsimr.netsimanalytics.com/reference/reserving_valuation.md)
  : A reserving valuation
- [`roll_forward()`](https://netsimr.netsimanalytics.com/reference/roll_forward.md)
  [`print(`*`<netsimr_roll_forward>`*`)`](https://netsimr.netsimanalytics.com/reference/roll_forward.md)
  : Roll a reserving valuation forward
- [`clark_growth()`](https://netsimr.netsimanalytics.com/reference/clark_growth.md)
  : Clark's growth curve reserves
- [`inflation_adjusted_chain_ladder()`](https://netsimr.netsimanalytics.com/reference/inflation_adjusted_chain_ladder.md)
  : Chain ladder for claims inflation
- [`mack_tests()`](https://netsimr.netsimanalytics.com/reference/mack_tests.md)
  [`print(`*`<netsimr_mack_tests>`*`)`](https://netsimr.netsimanalytics.com/reference/mack_tests.md)
  : Mack's tests of the chain ladder's assumptions
- [`backtest_development()`](https://netsimr.netsimanalytics.com/reference/backtest_development.md)
  [`print(`*`<netsimr_backtest>`*`)`](https://netsimr.netsimanalytics.com/reference/backtest_development.md)
  : Back-test development factor selections
- [`berquist_sherman()`](https://netsimr.netsimanalytics.com/reference/berquist_sherman.md)
  [`print(`*`<netsimr_berquist_sherman>`*`)`](https://netsimr.netsimanalytics.com/reference/berquist_sherman.md)
  : Berquist-Sherman adjustments of paid and incurred triangles
- [`case_outstanding()`](https://netsimr.netsimanalytics.com/reference/case_outstanding.md)
  : Case outstanding development
- [`as_triangle()`](https://netsimr.netsimanalytics.com/reference/as_triangle.md)
  : Build a claims triangle from a table
- [`claims_triangle()`](https://netsimr.netsimanalytics.com/reference/claims_triangle.md)
  : Build claims triangles from a dated claims listing
- [`average_cost_reserve()`](https://netsimr.netsimanalytics.com/reference/average_cost_reserve.md)
  : Reserves from claim counts and average costs
- [`large_losses()`](https://netsimr.netsimanalytics.com/reference/large_losses.md)
  : Large losses and the rest of a claims listing
- [`gross_to_net_reserve()`](https://netsimr.netsimanalytics.com/reference/gross_to_net_reserve.md)
  : Reserves gross and net of reinsurance, with large losses on their
  own
- [`simulate_claim_histories()`](https://netsimr.netsimanalytics.com/reference/simulate_claim_histories.md)
  : Simulate claims from their loss to their last payment
- [`compare_reserving_methods()`](https://netsimr.netsimanalytics.com/reference/compare_reserving_methods.md)
  : How well each reserving method finds a known reserve

## IFRS 17 and Solvency II

Discounted reserves, the claims development table, the risk adjustment
(with the Solvency II and Solvency UK cost of capital rules, including
Solvency II’s from 30 January 2027), and the standard formula’s non-life
premium and reserve risk.

- [`discount_reserves()`](https://netsimr.netsimanalytics.com/reference/discount_reserves.md)
  : Discounted reserves from the chain ladder's payment pattern
- [`risk_adjustment()`](https://netsimr.netsimanalytics.com/reference/risk_adjustment.md)
  : Risk adjustment for non-financial risk
- [`risk_adjustment_horizons()`](https://netsimr.netsimanalytics.com/reference/risk_adjustment_horizons.md)
  : The confidence level of a risk adjustment over one year and until
  ultimate
- [`cost_of_capital_regimes`](https://netsimr.netsimanalytics.com/reference/cost_of_capital_regimes.md)
  : Cost of capital regimes
- [`claims_development()`](https://netsimr.netsimanalytics.com/reference/claims_development.md)
  [`print(`*`<netsimr_claims_development>`*`)`](https://netsimr.netsimanalytics.com/reference/claims_development.md)
  : IFRS 17 claims development table
- [`sii_premium_reserve_risk()`](https://netsimr.netsimanalytics.com/reference/sii_premium_reserve_risk.md)
  : Solvency II standard formula: non-life premium and reserve risk
- [`sii_nonlife_segments`](https://netsimr.netsimanalytics.com/reference/sii_nonlife_segments.md)
  [`sii_nonlife_correlation`](https://netsimr.netsimanalytics.com/reference/sii_nonlife_segments.md)
  : The Solvency II standard formula's non-life segments

## Excess of loss pricing

Burning cost, Pareto rating, exposure rating with MBBEFD curves (the
Swiss Re curves, or one fitted to the losses) or a claim size
distribution, the technical premium, and several reinsurers’ quotes
compared.

- [`burning_cost()`](https://netsimr.netsimanalytics.com/reference/burning_cost.md)
  : Burning cost of an excess of loss layer
- [`pareto_rating()`](https://netsimr.netsimanalytics.com/reference/pareto_rating.md)
  : Pareto rating of an excess of loss layer
- [`property_exposure_rating()`](https://netsimr.netsimanalytics.com/reference/property_exposure_rating.md)
  [`casualty_exposure_rating()`](https://netsimr.netsimanalytics.com/reference/property_exposure_rating.md)
  : Exposure rating of property and casualty excess of loss layers
- [`annual_layer_loss()`](https://netsimr.netsimanalytics.com/reference/annual_layer_loss.md)
  : The annual terms of a layer on its Pareto or exposure rating
- [`mbbefd_curve()`](https://netsimr.netsimanalytics.com/reference/mbbefd_curve.md)
  [`swiss_re_parameters()`](https://netsimr.netsimanalytics.com/reference/mbbefd_curve.md)
  [`swiss_re_curve()`](https://netsimr.netsimanalytics.com/reference/mbbefd_curve.md)
  : MBBEFD exposure curves
- [`fit_mbbefd()`](https://netsimr.netsimanalytics.com/reference/fit_mbbefd.md)
  [`print(`*`<netsimr_mbbefd_fit>`*`)`](https://netsimr.netsimanalytics.com/reference/fit_mbbefd.md)
  : Fit an MBBEFD exposure curve to losses
- [`simulate_destruction_rates()`](https://netsimr.netsimanalytics.com/reference/simulate_destruction_rates.md)
  : Simulate destruction rates
- [`technical_premium()`](https://netsimr.netsimanalytics.com/reference/technical_premium.md)
  : Technical premium of an excess of loss layer
- [`compare_quotes()`](https://netsimr.netsimanalytics.com/reference/compare_quotes.md)
  : Compare reinsurance quotes with technical prices
- [`credibility_weight()`](https://netsimr.netsimanalytics.com/reference/credibility_weight.md)
  : Credibility of the loss experience

## Catastrophe model output

A catastrophe model’s event or year loss table (ELT or YLT), its
exceedance curves, and an occurrence layer priced on it.

- [`cat_loss_table()`](https://netsimr.netsimanalytics.com/reference/cat_loss_table.md)
  : Read a catastrophe model's loss table
- [`cat_exceedance()`](https://netsimr.netsimanalytics.com/reference/cat_exceedance.md)
  : Exceedance curves of a catastrophe model
- [`cat_layer()`](https://netsimr.netsimanalytics.com/reference/cat_layer.md)
  : Price an occurrence layer on a catastrophe model's losses

## Pricing models and rate reviews

A Tweedie family for generalised linear models of the loss cost,
on-level premiums, the indicated rate change, relativities refined into
a tariff, the impact of new rates on each policy, Buhlmann-Straub
credibility, and the monitoring of the rate changes achieved, the price
adequacy and the plan.

- [`tweedie_family()`](https://netsimr.netsimanalytics.com/reference/tweedie_family.md)
  : Tweedie family for generalised linear models
- [`on_level_premium()`](https://netsimr.netsimanalytics.com/reference/on_level_premium.md)
  : Premiums at today's rates: the parallelogram method
- [`indicated_rate_change()`](https://netsimr.netsimanalytics.com/reference/indicated_rate_change.md)
  : The indicated rate change: the loss ratio method
- [`refine_relativities()`](https://netsimr.netsimanalytics.com/reference/refine_relativities.md)
  : Refine the relativities of a fitted model into a tariff
- [`suggest_bands()`](https://netsimr.netsimanalytics.com/reference/suggest_bands.md)
  : Suggest the bands of a number for a tariff
- [`rate_impact()`](https://netsimr.netsimanalytics.com/reference/rate_impact.md)
  [`print(`*`<netsimr_rate_impact>`*`)`](https://netsimr.netsimanalytics.com/reference/rate_impact.md)
  : The impact of new rates on a portfolio
- [`buhlmann_straub()`](https://netsimr.netsimanalytics.com/reference/buhlmann_straub.md)
  : Buhlmann-Straub credibility
- [`rate_change()`](https://netsimr.netsimanalytics.com/reference/rate_change.md)
  [`print(`*`<netsimr_rate_change>`*`)`](https://netsimr.netsimanalytics.com/reference/rate_change.md)
  : The risk-adjusted rate change and price adequacy of a book of
  renewals
- [`rate_index()`](https://netsimr.netsimanalytics.com/reference/rate_index.md)
  : The cumulative index of the rates
- [`plan_against_actual()`](https://netsimr.netsimanalytics.com/reference/plan_against_actual.md)
  [`print(`*`<netsimr_plan_actual>`*`)`](https://netsimr.netsimanalytics.com/reference/plan_against_actual.md)
  : Planned loss ratios and rate changes against what happened

## Claims data

The errors of a claims listing found, and fixed with a record of every
change.

- [`check_claims()`](https://netsimr.netsimanalytics.com/reference/check_claims.md)
  : Check a claims listing for errors
- [`clean_claims()`](https://netsimr.netsimanalytics.com/reference/clean_claims.md)
  : Fix the errors of a claims listing, with a record of every change

## Claims inflation

What changed the average cost of a claim, the trends of the frequency
and the severity, and the claims cost to come.

- [`claims_inflation()`](https://netsimr.netsimanalytics.com/reference/claims_inflation.md)
  : Claims inflation: what changed the average cost of a claim, and the
  trends
- [`project_claims()`](https://netsimr.netsimanalytics.com/reference/project_claims.md)
  : The cost of the claims of the periods to come

## Capped means

- [`GammaCappedMean()`](https://netsimr.netsimanalytics.com/reference/GammaCappedMean.md)
  [`gamma_capped_mean()`](https://netsimr.netsimanalytics.com/reference/GammaCappedMean.md)
  : Gamma capped mean
- [`LNormCappedMean()`](https://netsimr.netsimanalytics.com/reference/LNormCappedMean.md)
  [`lnorm_capped_mean()`](https://netsimr.netsimanalytics.com/reference/LNormCappedMean.md)
  : Lognormal capped mean
- [`ParetoCappedMean()`](https://netsimr.netsimanalytics.com/reference/ParetoCappedMean.md)
  [`pareto_capped_mean()`](https://netsimr.netsimanalytics.com/reference/ParetoCappedMean.md)
  : Pareto capped mean
- [`ParetoCappedMeanCalc()`](https://netsimr.netsimanalytics.com/reference/ParetoCappedMeanCalc.md)
  [`pareto_capped_mean_calc()`](https://netsimr.netsimanalytics.com/reference/ParetoCappedMeanCalc.md)
  : Pareto capped mean intermediary calculation
- [`SlicedGammaParetoCappedMean()`](https://netsimr.netsimanalytics.com/reference/SlicedGammaParetoCappedMean.md)
  [`sliced_gamma_pareto_capped_mean()`](https://netsimr.netsimanalytics.com/reference/SlicedGammaParetoCappedMean.md)
  : Sliced Gamma Pareto capped mean
- [`SlicedLNormParetoCappedMean()`](https://netsimr.netsimanalytics.com/reference/SlicedLNormParetoCappedMean.md)
  [`sliced_lnorm_pareto_capped_mean()`](https://netsimr.netsimanalytics.com/reference/SlicedLNormParetoCappedMean.md)
  : Sliced LogNormal Pareto capped mean

## Exposure curves and increased limit factors

- [`limited_expected_value()`](https://netsimr.netsimanalytics.com/reference/limited_expected_value.md)
  [`increased_limits_factors()`](https://netsimr.netsimanalytics.com/reference/limited_expected_value.md)
  : Limited expected values and increased limits factors
- [`ExposureCurveGamma()`](https://netsimr.netsimanalytics.com/reference/ExposureCurveGamma.md)
  [`exposure_curve_gamma()`](https://netsimr.netsimanalytics.com/reference/ExposureCurveGamma.md)
  : Exposure Curve from a Gamma severity distribution
- [`ExposureCurveLNorm()`](https://netsimr.netsimanalytics.com/reference/ExposureCurveLNorm.md)
  [`exposure_curve_lnorm()`](https://netsimr.netsimanalytics.com/reference/ExposureCurveLNorm.md)
  : Exposure Curve from a LogNormal severity distribution
- [`ExposureCurvePareto()`](https://netsimr.netsimanalytics.com/reference/ExposureCurvePareto.md)
  [`exposure_curve_pareto()`](https://netsimr.netsimanalytics.com/reference/ExposureCurvePareto.md)
  : Exposure Curve from a Pareto severity distribution
- [`ExposureCurveSlicedGammaPareto()`](https://netsimr.netsimanalytics.com/reference/ExposureCurveSlicedGammaPareto.md)
  [`exposure_curve_sliced_gamma_pareto()`](https://netsimr.netsimanalytics.com/reference/ExposureCurveSlicedGammaPareto.md)
  : Exposure Curve from a Sliced Gamma Pareto severity distribution
- [`ExposureCurveSlicedLNormPareto()`](https://netsimr.netsimanalytics.com/reference/ExposureCurveSlicedLNormPareto.md)
  [`exposure_curve_sliced_lnorm_pareto()`](https://netsimr.netsimanalytics.com/reference/ExposureCurveSlicedLNormPareto.md)
  : Exposure Curve from a Sliced LogNormal Pareto severity distribution
- [`ILFGamma()`](https://netsimr.netsimanalytics.com/reference/ILFGamma.md)
  [`ilf_gamma()`](https://netsimr.netsimanalytics.com/reference/ILFGamma.md)
  : Increased Limit Factor Curve from a Gamma severity distribution
- [`ILFLNorm()`](https://netsimr.netsimanalytics.com/reference/ILFLNorm.md)
  [`ilf_lnorm()`](https://netsimr.netsimanalytics.com/reference/ILFLNorm.md)
  : Increased Limit Factor Curve from a LogNormal severity distribution
- [`ILFPareto()`](https://netsimr.netsimanalytics.com/reference/ILFPareto.md)
  [`ilf_pareto()`](https://netsimr.netsimanalytics.com/reference/ILFPareto.md)
  : Increased Limit Factor Curve from a Pareto severity distribution
- [`ILFSlicedGammaPareto()`](https://netsimr.netsimanalytics.com/reference/ILFSlicedGammaPareto.md)
  [`ilf_sliced_gamma_pareto()`](https://netsimr.netsimanalytics.com/reference/ILFSlicedGammaPareto.md)
  : Increased Limit Factor Curve from a Sliced Gamma Pareto severity
  distribution
- [`ILFSlicedLNormPareto()`](https://netsimr.netsimanalytics.com/reference/ILFSlicedLNormPareto.md)
  [`ilf_sliced_lnorm_pareto()`](https://netsimr.netsimanalytics.com/reference/ILFSlicedLNormPareto.md)
  : Increased Limit Factor Curve from a Sliced LogNormal Pareto severity
  distribution

## Sliced distributions

LogNormal or Gamma bodies with a Pareto tail.

- [`SlicedGammaParetoMean()`](https://netsimr.netsimanalytics.com/reference/SlicedGammaParetoMean.md)
  [`sliced_gamma_pareto_mean()`](https://netsimr.netsimanalytics.com/reference/SlicedGammaParetoMean.md)
  : Sliced Gamma Pareto mean
- [`SlicedLNormParetoMean()`](https://netsimr.netsimanalytics.com/reference/SlicedLNormParetoMean.md)
  [`sliced_lnorm_pareto_mean()`](https://netsimr.netsimanalytics.com/reference/SlicedLNormParetoMean.md)
  : Sliced LogNormal Pareto mean
- [`dSlicedGammaPareto()`](https://netsimr.netsimanalytics.com/reference/dSlicedGammaPareto.md)
  [`dsliced_gamma_pareto()`](https://netsimr.netsimanalytics.com/reference/dSlicedGammaPareto.md)
  : The probability density function (pdf) of a Sliced Gamma Pareto
  severity distribution
- [`pSlicedGammaPareto()`](https://netsimr.netsimanalytics.com/reference/pSlicedGammaPareto.md)
  [`psliced_gamma_pareto()`](https://netsimr.netsimanalytics.com/reference/pSlicedGammaPareto.md)
  : The cumulative distribution function (cdf) of a Sliced Gamma-Pareto
  severity distribution
- [`qSlicedGammaPareto()`](https://netsimr.netsimanalytics.com/reference/qSlicedGammaPareto.md)
  [`qsliced_gamma_pareto()`](https://netsimr.netsimanalytics.com/reference/qSlicedGammaPareto.md)
  : The inverse cumulative distribution function of a Sliced Gamma
  Pareto severity distribution
- [`rSlicedGammaPareto()`](https://netsimr.netsimanalytics.com/reference/rSlicedGammaPareto.md)
  [`rsliced_gamma_pareto()`](https://netsimr.netsimanalytics.com/reference/rSlicedGammaPareto.md)
  : Random claim amounts from a Sliced Gamma Pareto severity
  distribution
- [`dSlicedLNormPareto()`](https://netsimr.netsimanalytics.com/reference/dSlicedLNormPareto.md)
  [`dsliced_lnorm_pareto()`](https://netsimr.netsimanalytics.com/reference/dSlicedLNormPareto.md)
  : The probability density function (pdf) of a Sliced LogNormal Pareto
  severity distribution
- [`pSlicedLNormPareto()`](https://netsimr.netsimanalytics.com/reference/pSlicedLNormPareto.md)
  [`psliced_lnorm_pareto()`](https://netsimr.netsimanalytics.com/reference/pSlicedLNormPareto.md)
  : The cumulative distribution function (cdf) of a Sliced LogNormal
  Pareto severity distribution
- [`qSlicedLNormPareto()`](https://netsimr.netsimanalytics.com/reference/qSlicedLNormPareto.md)
  [`qsliced_lnorm_pareto()`](https://netsimr.netsimanalytics.com/reference/qSlicedLNormPareto.md)
  : The inverse cumulative distribution function of a Sliced LogNormal
  Pareto severity distribution
- [`rSlicedLNormPareto()`](https://netsimr.netsimanalytics.com/reference/rSlicedLNormPareto.md)
  [`rsliced_lnorm_pareto()`](https://netsimr.netsimanalytics.com/reference/rSlicedLNormPareto.md)
  : Random claim amounts from a Sliced LogNormal Pareto severity
  distribution

## Pure IBNR and unearned premium

- [`PureIBNRGamma()`](https://netsimr.netsimanalytics.com/reference/PureIBNRGamma.md)
  [`pure_ibnr_gamma()`](https://netsimr.netsimanalytics.com/reference/PureIBNRGamma.md)
  : Pure IBNR exposure from a Gamma reporting delay distribution
- [`PureIBNRLNorm()`](https://netsimr.netsimanalytics.com/reference/PureIBNRLNorm.md)
  [`pure_ibnr_lnorm()`](https://netsimr.netsimanalytics.com/reference/PureIBNRLNorm.md)
  : Pure IBNR exposure from a LogNormal reporting delay distribution

## Special functions

- [`IGamma()`](https://netsimr.netsimanalytics.com/reference/IGamma.md)
  [`upper_incomplete_gamma()`](https://netsimr.netsimanalytics.com/reference/IGamma.md)
  : Upper incomplete gamma function
- [`erf()`](https://netsimr.netsimanalytics.com/reference/erf.md) :
  Error function

## Data sets

- [`raa_triangle`](https://netsimr.netsimanalytics.com/reference/raa_triangle.md)
  : RAA triangle of incurred claims
- [`taylor_ashe_triangle`](https://netsimr.netsimanalytics.com/reference/taylor_ashe_triangle.md)
  : Taylor and Ashe triangle of paid claims
- [`quarg_mack_paid`](https://netsimr.netsimanalytics.com/reference/quarg_mack.md)
  [`quarg_mack_incurred`](https://netsimr.netsimanalytics.com/reference/quarg_mack.md)
  : Paid and incurred triangles of the Munich chain ladder paper
- [`simulated_motor_claims`](https://netsimr.netsimanalytics.com/reference/simulated_motor_claims.md)
  : Simulated motor claims with premiums
- [`simulated_quarterly_claims`](https://netsimr.netsimanalytics.com/reference/simulated_quarterly_claims.md)
  : Simulated claims of accident years developed by quarter
- [`xl_large_losses`](https://netsimr.netsimanalytics.com/reference/xl_large_losses.md)
  : Simulated large losses of an excess of loss treaty
- [`xl_premium`](https://netsimr.netsimanalytics.com/reference/xl_premium.md)
  : Subject premiums of an excess of loss treaty
- [`xl_property_profile`](https://netsimr.netsimanalytics.com/reference/xl_property_profile.md)
  : Risk profile of a property portfolio
- [`xl_property_losses`](https://netsimr.netsimanalytics.com/reference/xl_property_losses.md)
  : Property losses with their sums insured
- [`xl_casualty_profile`](https://netsimr.netsimanalytics.com/reference/xl_casualty_profile.md)
  : Risk profile of a casualty portfolio
- [`motor_policies`](https://netsimr.netsimanalytics.com/reference/motor_policies.md)
  : Simulated motor policies
- [`liability_claims`](https://netsimr.netsimanalytics.com/reference/liability_claims.md)
  : Simulated liability claims at their policy limits
- [`renewal_book`](https://netsimr.netsimanalytics.com/reference/renewal_book.md)
  : A simulated book of renewals
- [`plan_history`](https://netsimr.netsimanalytics.com/reference/plan_history.md)
  : Planned and actual loss ratios of three classes
- [`motor_claims_history`](https://netsimr.netsimanalytics.com/reference/motor_claims_history.md)
  : Nine years of simulated motor claims
- [`messy_claims`](https://netsimr.netsimanalytics.com/reference/messy_claims.md)
  : A listing of motor claims with errors in it
- [`motor_exposure_history`](https://netsimr.netsimanalytics.com/reference/motor_exposure_history.md)
  : The exposure and the development of nine years of motor claims
