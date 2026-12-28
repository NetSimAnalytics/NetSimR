# NetSimR: Non-Life Actuarial Pricing, Reserving, Reinsurance and Capital

The NetSimR package provides these categories of functions:

1.  Capped means, Exposure and ILF curves from various severity
    distributions, and the special functions behind them

2.  Pure IBNR and UPR earned periods

3.  Sliced distributions

4.  Frequency-severity claims simulation, applying a reinsurance layer
    to simulated claims, the exact distribution of a year's claims, and
    portfolios of lines joined by a copula

5.  Claims reserving: chain ladder with Mack's standard errors,
    Bornhuetter-Ferguson, Benktander, Cape Cod, a bootstrap, Clark's
    growth curves, average costs and a chain ladder for claims
    inflation; checks of the methods on simulated claims; large losses
    and the net reserve; the roll-forward from the last valuation; IFRS
    17 discounting and risk adjustment, and the Solvency II standard
    formula's premium and reserve risk

6.  Pricing models: a Tweedie family for generalised linear models, and
    rate reviews: on-level premiums, the indicated rate change,
    Buhlmann-Straub credibility, refined relativities and the effect of
    new rates on a book

7.  Excess of loss pricing: burning cost, Pareto rating, exposure rating
    with MBBEFD curves, catastrophe model output, programmes compared
    and the technical premium

8.  Claims data: checks of a listing for errors, and fixes with a record
    of every change

9.  Shiny apps for simulating claims, fitting distributions, fitting
    GLMs, reserving, reinsurance pricing, portfolio capital, rate
    monitoring, claims inflation and checking claims data

## NetSimR special functions

[`IGamma`](https://netsimr.netsimanalytics.com/reference/IGamma.md)
[`erf`](https://netsimr.netsimanalytics.com/reference/erf.md)

## NetSimR mean functions

[`SlicedGammaParetoMean`](https://netsimr.netsimanalytics.com/reference/SlicedGammaParetoMean.md)
[`SlicedLNormParetoMean`](https://netsimr.netsimanalytics.com/reference/SlicedLNormParetoMean.md)

## NetSimR capped mean functions

[`GammaCappedMean`](https://netsimr.netsimanalytics.com/reference/GammaCappedMean.md)
[`LNormCappedMean`](https://netsimr.netsimanalytics.com/reference/LNormCappedMean.md)
[`ParetoCappedMean`](https://netsimr.netsimanalytics.com/reference/ParetoCappedMean.md)
[`ParetoCappedMeanCalc`](https://netsimr.netsimanalytics.com/reference/ParetoCappedMeanCalc.md)
[`SlicedGammaParetoCappedMean`](https://netsimr.netsimanalytics.com/reference/SlicedGammaParetoCappedMean.md)
[`SlicedLNormParetoCappedMean`](https://netsimr.netsimanalytics.com/reference/SlicedLNormParetoCappedMean.md)

## NetSimR exposure curve functions

[`ExposureCurveGamma`](https://netsimr.netsimanalytics.com/reference/ExposureCurveGamma.md)
[`ExposureCurveLNorm`](https://netsimr.netsimanalytics.com/reference/ExposureCurveLNorm.md)
[`ExposureCurvePareto`](https://netsimr.netsimanalytics.com/reference/ExposureCurvePareto.md)
[`ExposureCurveSlicedGammaPareto`](https://netsimr.netsimanalytics.com/reference/ExposureCurveSlicedGammaPareto.md)
[`ExposureCurveSlicedLNormPareto`](https://netsimr.netsimanalytics.com/reference/ExposureCurveSlicedLNormPareto.md)

## NetSimR ILF curve functions

[`ILFGamma`](https://netsimr.netsimanalytics.com/reference/ILFGamma.md)
[`ILFLNorm`](https://netsimr.netsimanalytics.com/reference/ILFLNorm.md)
[`ILFPareto`](https://netsimr.netsimanalytics.com/reference/ILFPareto.md)
[`ILFSlicedGammaPareto`](https://netsimr.netsimanalytics.com/reference/ILFSlicedGammaPareto.md)
[`ILFSlicedLNormPareto`](https://netsimr.netsimanalytics.com/reference/ILFSlicedLNormPareto.md)

## NetSimR pure IBNR functions

[`PureIBNRGamma`](https://netsimr.netsimanalytics.com/reference/PureIBNRGamma.md)
[`PureIBNRLNorm`](https://netsimr.netsimanalytics.com/reference/PureIBNRLNorm.md)

## NetSimR Sliced distribution functions

[`dSlicedGammaPareto`](https://netsimr.netsimanalytics.com/reference/dSlicedGammaPareto.md)
[`dSlicedLNormPareto`](https://netsimr.netsimanalytics.com/reference/dSlicedLNormPareto.md)
[`pSlicedGammaPareto`](https://netsimr.netsimanalytics.com/reference/pSlicedGammaPareto.md)
[`pSlicedLNormPareto`](https://netsimr.netsimanalytics.com/reference/pSlicedLNormPareto.md)
[`qSlicedGammaPareto`](https://netsimr.netsimanalytics.com/reference/qSlicedGammaPareto.md)
[`qSlicedLNormPareto`](https://netsimr.netsimanalytics.com/reference/qSlicedLNormPareto.md)
[`rSlicedGammaPareto`](https://netsimr.netsimanalytics.com/reference/rSlicedGammaPareto.md)
[`rSlicedLNormPareto`](https://netsimr.netsimanalytics.com/reference/rSlicedLNormPareto.md)

## NetSimR claims simulation functions

[`simulate_claims`](https://netsimr.netsimanalytics.com/reference/simulate_claims.md)
[`simulate_function`](https://netsimr.netsimanalytics.com/reference/simulate_function.md)
[`simulate_portfolio`](https://netsimr.netsimanalytics.com/reference/simulate_portfolio.md)
[`copula_tail_dependence`](https://netsimr.netsimanalytics.com/reference/copula_tail_dependence.md)
[`compare_copulas`](https://netsimr.netsimanalytics.com/reference/compare_copulas.md)
[`aggregate_distribution`](https://netsimr.netsimanalytics.com/reference/aggregate_distribution.md)
[`aggregate_tvar`](https://netsimr.netsimanalytics.com/reference/aggregate_tvar.md)
[`allocate_capital`](https://netsimr.netsimanalytics.com/reference/allocate_capital.md)
[`return_on_capital`](https://netsimr.netsimanalytics.com/reference/return_on_capital.md)
[`apply_deductible_limit`](https://netsimr.netsimanalytics.com/reference/apply_deductible_limit.md)

## NetSimR reserving functions

[`chain_ladder`](https://netsimr.netsimanalytics.com/reference/chain_ladder.md)
[`bornhuetter_ferguson`](https://netsimr.netsimanalytics.com/reference/bornhuetter_ferguson.md)
[`cape_cod`](https://netsimr.netsimanalytics.com/reference/cape_cod.md)
[`bootstrap_chain_ladder`](https://netsimr.netsimanalytics.com/reference/bootstrap_chain_ladder.md)
[`merz_wuthrich`](https://netsimr.netsimanalytics.com/reference/merz_wuthrich.md)
[`average_cost_reserve`](https://netsimr.netsimanalytics.com/reference/average_cost_reserve.md)
[`munich_chain_ladder`](https://netsimr.netsimanalytics.com/reference/munich_chain_ladder.md)
[`actual_vs_expected`](https://netsimr.netsimanalytics.com/reference/actual_vs_expected.md)
[`clark_growth`](https://netsimr.netsimanalytics.com/reference/clark_growth.md)
[`inflation_adjusted_chain_ladder`](https://netsimr.netsimanalytics.com/reference/inflation_adjusted_chain_ladder.md)
[`mack_tests`](https://netsimr.netsimanalytics.com/reference/mack_tests.md)
[`backtest_development`](https://netsimr.netsimanalytics.com/reference/backtest_development.md)
[`berquist_sherman`](https://netsimr.netsimanalytics.com/reference/berquist_sherman.md)
[`case_outstanding`](https://netsimr.netsimanalytics.com/reference/case_outstanding.md)
[`claims_development`](https://netsimr.netsimanalytics.com/reference/claims_development.md)
[`as_triangle`](https://netsimr.netsimanalytics.com/reference/as_triangle.md)
[`claims_triangle`](https://netsimr.netsimanalytics.com/reference/claims_triangle.md)
[`large_losses`](https://netsimr.netsimanalytics.com/reference/large_losses.md)
[`gross_to_net_reserve`](https://netsimr.netsimanalytics.com/reference/gross_to_net_reserve.md)
[`roll_forward`](https://netsimr.netsimanalytics.com/reference/roll_forward.md)
[`reserving_valuation`](https://netsimr.netsimanalytics.com/reference/reserving_valuation.md)
[`simulate_claim_histories`](https://netsimr.netsimanalytics.com/reference/simulate_claim_histories.md)
[`compare_reserving_methods`](https://netsimr.netsimanalytics.com/reference/compare_reserving_methods.md)
[`discount_reserves`](https://netsimr.netsimanalytics.com/reference/discount_reserves.md)
[`risk_adjustment`](https://netsimr.netsimanalytics.com/reference/risk_adjustment.md)
[`risk_adjustment_horizons`](https://netsimr.netsimanalytics.com/reference/risk_adjustment_horizons.md)
[`cost_of_capital_regimes`](https://netsimr.netsimanalytics.com/reference/cost_of_capital_regimes.md)
[`sii_premium_reserve_risk`](https://netsimr.netsimanalytics.com/reference/sii_premium_reserve_risk.md)
[`sii_nonlife_segments`](https://netsimr.netsimanalytics.com/reference/sii_nonlife_segments.md)

## NetSimR pricing model functions

[`tweedie_family`](https://netsimr.netsimanalytics.com/reference/tweedie_family.md)
[`refine_relativities`](https://netsimr.netsimanalytics.com/reference/refine_relativities.md)
[`suggest_bands`](https://netsimr.netsimanalytics.com/reference/suggest_bands.md)
[`rate_impact`](https://netsimr.netsimanalytics.com/reference/rate_impact.md)
[`on_level_premium`](https://netsimr.netsimanalytics.com/reference/on_level_premium.md)
[`indicated_rate_change`](https://netsimr.netsimanalytics.com/reference/indicated_rate_change.md)
[`buhlmann_straub`](https://netsimr.netsimanalytics.com/reference/buhlmann_straub.md)
[`rate_change`](https://netsimr.netsimanalytics.com/reference/rate_change.md)
[`plan_against_actual`](https://netsimr.netsimanalytics.com/reference/plan_against_actual.md)
[`rate_index`](https://netsimr.netsimanalytics.com/reference/rate_index.md)
[`claims_inflation`](https://netsimr.netsimanalytics.com/reference/claims_inflation.md)
[`project_claims`](https://netsimr.netsimanalytics.com/reference/project_claims.md)

## NetSimR claims data functions

[`check_claims`](https://netsimr.netsimanalytics.com/reference/check_claims.md)
[`clean_claims`](https://netsimr.netsimanalytics.com/reference/clean_claims.md)

## NetSimR reinsurance pricing functions

[`burning_cost`](https://netsimr.netsimanalytics.com/reference/burning_cost.md)
[`pareto_rating`](https://netsimr.netsimanalytics.com/reference/pareto_rating.md)
[`property_exposure_rating`](https://netsimr.netsimanalytics.com/reference/property_exposure_rating.md)
[`casualty_exposure_rating`](https://netsimr.netsimanalytics.com/reference/property_exposure_rating.md)
[`increased_limits_factors`](https://netsimr.netsimanalytics.com/reference/limited_expected_value.md)
[`limited_expected_value`](https://netsimr.netsimanalytics.com/reference/limited_expected_value.md)
[`annual_layer_loss`](https://netsimr.netsimanalytics.com/reference/annual_layer_loss.md)
[`mbbefd_curve`](https://netsimr.netsimanalytics.com/reference/mbbefd_curve.md)
[`swiss_re_curve`](https://netsimr.netsimanalytics.com/reference/mbbefd_curve.md)
[`fit_mbbefd`](https://netsimr.netsimanalytics.com/reference/fit_mbbefd.md)
[`simulate_destruction_rates`](https://netsimr.netsimanalytics.com/reference/simulate_destruction_rates.md)
[`cat_loss_table`](https://netsimr.netsimanalytics.com/reference/cat_loss_table.md)
[`cat_exceedance`](https://netsimr.netsimanalytics.com/reference/cat_exceedance.md)
[`cat_layer`](https://netsimr.netsimanalytics.com/reference/cat_layer.md)
[`compare_reinsurance`](https://netsimr.netsimanalytics.com/reference/compare_reinsurance.md)
[`optimise_reinsurance`](https://netsimr.netsimanalytics.com/reference/optimise_reinsurance.md)
[`compare_quotes`](https://netsimr.netsimanalytics.com/reference/compare_quotes.md)
[`reinstatement_premium`](https://netsimr.netsimanalytics.com/reference/reinstatement_premium.md)
[`technical_premium`](https://netsimr.netsimanalytics.com/reference/technical_premium.md)
[`credibility_weight`](https://netsimr.netsimanalytics.com/reference/credibility_weight.md)

## Function names

The older functions have CamelCase names (`ParetoCappedMean`); each also
has a snake_case name, the same function, as the newer functions are
named (`pareto_capped_mean`). Both work.

## NetSimR Shiny apps

[`run_shiny_simulator`](https://netsimr.netsimanalytics.com/reference/run_shiny_simulator.md)
[`run_shiny_distribution_fitting_tool`](https://netsimr.netsimanalytics.com/reference/run_shiny_distribution_fitting_tool.md)
[`run_shiny_glm_fitting_tool`](https://netsimr.netsimanalytics.com/reference/run_shiny_glm_fitting_tool.md)
[`run_shiny_reserving_tool`](https://netsimr.netsimanalytics.com/reference/run_shiny_reserving_tool.md)
[`run_shiny_reinsurance_pricing_tool`](https://netsimr.netsimanalytics.com/reference/run_shiny_reinsurance_pricing_tool.md)
[`run_shiny_portfolio_tool`](https://netsimr.netsimanalytics.com/reference/run_shiny_portfolio_tool.md)
[`run_shiny_rate_change_tool`](https://netsimr.netsimanalytics.com/reference/run_shiny_rate_change_tool.md)
[`run_shiny_claims_inflation_tool`](https://netsimr.netsimanalytics.com/reference/run_shiny_claims_inflation_tool.md)
[`run_shiny_data_check_tool`](https://netsimr.netsimanalytics.com/reference/run_shiny_data_check_tool.md)

## See also

Useful links:

- <https://netsimr.netsimanalytics.com/>

- <https://github.com/NetSimAnalytics/NetSimR>

- Report bugs at <https://github.com/NetSimAnalytics/NetSimR/issues>

## Author

**Maintainer**: Yiannis Parizas <yiannis.parizas@gmail.com>
([ORCID](https://orcid.org/0009-0000-0523-0751))

Authors:

- Yiannis Parizas <yiannis.parizas@gmail.com>
  ([ORCID](https://orcid.org/0009-0000-0523-0751))

Other contributors:

- The Inter Project Authors (The Inter font, in inst/fonts) \[copyright
  holder\]

- The JetBrains Mono Project Authors (The JetBrains Mono font, in
  inst/fonts) \[copyright holder\]
