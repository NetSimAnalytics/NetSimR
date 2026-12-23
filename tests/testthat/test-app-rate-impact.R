#Browser test of the rate impact tab of the GLM fitting tool (helpers in helper-app.R)

test_that("the rate impact tab compares the example policies with the fitted model, within limits", {
  skip_if_no_app_browser()
  app <- start_netsimr_app("glm", "glm-impact")
  on.exit(app$stop(), add = TRUE)
  app_click(app, "try_example")
  app_wait_for_inputs(app, list(response_variable = "claim_count", offset = "exposure"), "the example's columns")
  app_click(app, "fit_model")
  app$wait_for_js("/AIC/.test((document.getElementById('model_stats') || {innerText: ''}).innerText)", timeout = 60 * 1000)

  app_goto(app, "impact")
  app_click(app, "impact_example")
  app_wait_for_inputs(app, list(impact_current = "current_premium", impact_segment = "age"), "the columns of the policies")
  stats_say <- function(text) {
    app$wait_for_js(sprintf("(document.getElementById('impact_stats') || {innerText: ''}).innerText.indexOf('%s') >= 0", text), timeout = 30 * 1000)
  }
  stats_say("10,000")
  #a change of the level and the limits, and another segment, each followed by the results
  app_set(app, impact_overall = 5, impact_cap = 20, impact_floor = 10, impact_rebalance = TRUE, impact_segment = "region")
  stats_say("+5.0%")
  app$run_js("document.querySelector('#impact_tabs a[data-value=\"By segment\"]').click()")
  app$wait_for_js("/North/.test((document.getElementById('impact_segment_table') || {innerText: ''}).innerText)", timeout = 30 * 1000)
  policies <- utils::read.csv(app_download(app, "download_impact"))
  expect_equal(sum(policies$premium_proposed) / sum(policies$premium_now), 1.05, tolerance = 1e-9)
  expect_equal(range(policies$premium_change), c(-0.1, 0.2), tolerance = 1e-9)
  expect_app_logs_clean(app)
})
