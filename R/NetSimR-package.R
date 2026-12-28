#' @description The NetSimR package provides these categories of functions:
#' \enumerate{
#' \item Capped means, Exposure and ILF curves from various severity distributions, and the special functions behind them
#' \item Pure IBNR and UPR earned periods
#' \item Sliced distributions
#' \item Frequency-severity claims simulation, applying a reinsurance layer to simulated claims, the exact distribution of a year's claims, and portfolios of lines joined by a copula
#' \item Claims reserving: chain ladder with Mack's standard errors, Bornhuetter-Ferguson, Benktander, Cape Cod, a bootstrap, Clark's growth curves, average costs and a chain ladder for claims inflation; checks of the methods on simulated claims; large losses and the net reserve; the roll-forward from the last valuation; IFRS 17 discounting and risk adjustment, and the Solvency II standard formula's premium and reserve risk
#' \item Pricing models: a Tweedie family for generalised linear models, and rate reviews: on-level premiums, the indicated rate change, Buhlmann-Straub credibility, refined relativities and the effect of new rates on a book
#' \item Excess of loss pricing: burning cost, Pareto rating, exposure rating with MBBEFD curves, catastrophe model output, programmes compared and the technical premium
#' \item Claims data: checks of a listing for errors, and fixes with a record of every change
#' \item Shiny apps for simulating claims, fitting distributions, fitting GLMs, reserving, reinsurance pricing, portfolio capital, rate monitoring, claims inflation and checking claims data
#' }
#'
#' @section NetSimR special functions:
#' \code{\link{IGamma}}
#' \code{\link{erf}}
#'
#' @section NetSimR mean functions:
#' \code{\link{SlicedGammaParetoMean}}
#' \code{\link{SlicedLNormParetoMean}}
#'
#' @section NetSimR capped mean functions:
#' \code{\link{GammaCappedMean}}
#' \code{\link{LNormCappedMean}}
#' \code{\link{ParetoCappedMean}}
#' \code{\link{ParetoCappedMeanCalc}}
#' \code{\link{SlicedGammaParetoCappedMean}}
#' \code{\link{SlicedLNormParetoCappedMean}}
#'
#' @section NetSimR exposure curve functions:
#' \code{\link{ExposureCurveGamma}}
#' \code{\link{ExposureCurveLNorm}}
#' \code{\link{ExposureCurvePareto}}
#' \code{\link{ExposureCurveSlicedGammaPareto}}
#' \code{\link{ExposureCurveSlicedLNormPareto}}
#'
#' @section NetSimR ILF curve functions:
#' \code{\link{ILFGamma}}
#' \code{\link{ILFLNorm}}
#' \code{\link{ILFPareto}}
#' \code{\link{ILFSlicedGammaPareto}}
#' \code{\link{ILFSlicedLNormPareto}}
#'
#' @section NetSimR pure IBNR functions:
#' \code{\link{PureIBNRGamma}}
#' \code{\link{PureIBNRLNorm}}
#'
#' @section NetSimR Sliced distribution functions:
#' \code{\link{dSlicedGammaPareto}}
#' \code{\link{dSlicedLNormPareto}}
#' \code{\link{pSlicedGammaPareto}}
#' \code{\link{pSlicedLNormPareto}}
#' \code{\link{qSlicedGammaPareto}}
#' \code{\link{qSlicedLNormPareto}}
#' \code{\link{rSlicedGammaPareto}}
#' \code{\link{rSlicedLNormPareto}}
#'
#' @section NetSimR claims simulation functions:
#' \code{\link{simulate_claims}}
#' \code{\link{simulate_function}}
#' \code{\link{simulate_portfolio}}
#' \code{\link{copula_tail_dependence}}
#' \code{\link{compare_copulas}}
#' \code{\link{aggregate_distribution}}
#' \code{\link{aggregate_tvar}}
#' \code{\link{allocate_capital}}
#' \code{\link{return_on_capital}}
#' \code{\link{apply_deductible_limit}}
#'
#' @section NetSimR reserving functions:
#' \code{\link{chain_ladder}}
#' \code{\link{bornhuetter_ferguson}}
#' \code{\link{cape_cod}}
#' \code{\link{bootstrap_chain_ladder}}
#' \code{\link{merz_wuthrich}}
#' \code{\link{average_cost_reserve}}
#' \code{\link{munich_chain_ladder}}
#' \code{\link{actual_vs_expected}}
#' \code{\link{clark_growth}}
#' \code{\link{inflation_adjusted_chain_ladder}}
#' \code{\link{mack_tests}}
#' \code{\link{backtest_development}}
#' \code{\link{berquist_sherman}}
#' \code{\link{case_outstanding}}
#' \code{\link{claims_development}}
#' \code{\link{as_triangle}}
#' \code{\link{claims_triangle}}
#' \code{\link{large_losses}}
#' \code{\link{gross_to_net_reserve}}
#' \code{\link{roll_forward}}
#' \code{\link{reserving_valuation}}
#' \code{\link{simulate_claim_histories}}
#' \code{\link{compare_reserving_methods}}
#' \code{\link{discount_reserves}}
#' \code{\link{risk_adjustment}}
#' \code{\link{risk_adjustment_horizons}}
#' \code{\link{cost_of_capital_regimes}}
#' \code{\link{sii_premium_reserve_risk}}
#' \code{\link{sii_nonlife_segments}}
#'
#' @section NetSimR pricing model functions:
#' \code{\link{tweedie_family}}
#' \code{\link{refine_relativities}}
#' \code{\link{suggest_bands}}
#' \code{\link{rate_impact}}
#' \code{\link{on_level_premium}}
#' \code{\link{indicated_rate_change}}
#' \code{\link{buhlmann_straub}}
#' \code{\link{rate_change}}
#' \code{\link{plan_against_actual}}
#' \code{\link{rate_index}}
#' \code{\link{claims_inflation}}
#' \code{\link{project_claims}}
#'
#' @section NetSimR claims data functions:
#' \code{\link{check_claims}}
#' \code{\link{clean_claims}}
#'
#' @section NetSimR reinsurance pricing functions:
#' \code{\link{burning_cost}}
#' \code{\link{pareto_rating}}
#' \code{\link{property_exposure_rating}}
#' \code{\link{casualty_exposure_rating}}
#' \code{\link{increased_limits_factors}}
#' \code{\link{limited_expected_value}}
#' \code{\link{annual_layer_loss}}
#' \code{\link{mbbefd_curve}}
#' \code{\link{swiss_re_curve}}
#' \code{\link{fit_mbbefd}}
#' \code{\link{simulate_destruction_rates}}
#' \code{\link{cat_loss_table}}
#' \code{\link{cat_exceedance}}
#' \code{\link{cat_layer}}
#' \code{\link{compare_reinsurance}}
#' \code{\link{optimise_reinsurance}}
#' \code{\link{compare_quotes}}
#' \code{\link{reinstatement_premium}}
#' \code{\link{technical_premium}}
#' \code{\link{credibility_weight}}
#'
#' @section Function names:
#' The older functions have CamelCase names (\code{ParetoCappedMean}); each also has a
#' snake_case name, the same function, as the newer functions are named
#' (\code{pareto_capped_mean}). Both work.
#'
#' @section NetSimR Shiny apps:
#' \code{\link{run_shiny_simulator}}
#' \code{\link{run_shiny_distribution_fitting_tool}}
#' \code{\link{run_shiny_glm_fitting_tool}}
#' \code{\link{run_shiny_reserving_tool}}
#' \code{\link{run_shiny_reinsurance_pricing_tool}}
#' \code{\link{run_shiny_portfolio_tool}}
#' \code{\link{run_shiny_rate_change_tool}}
#' \code{\link{run_shiny_claims_inflation_tool}}
#' \code{\link{run_shiny_data_check_tool}}
#'
#' @keywords internal
"_PACKAGE"
