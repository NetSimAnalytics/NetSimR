#the confidence level of a risk adjustment over one year and until ultimate

test_that("the levels are those of the distributions, and a level gives back its risk adjustment", {
  mw <- merz_wuthrich(taylor_ashe_triangle)
  boot <- bootstrap_chain_ladder(taylor_ashe_triangle, n = 500, seed = 1)
  ra <- risk_adjustment("percentile", boot = boot, level = 0.75)
  for (distribution in c("lognormal", "normal")) {
    h <- risk_adjustment_horizons(ra, mw, boot = boot, distribution = distribution)
    expect_identical(h$horizons$horizon, c("One year", "Until ultimate", "Until ultimate"))
    expect_equal(h$horizons$se[1:2], unname(mw$total[c("one_year_se", "mack_se")]))
    expect_equal(h$horizons$confidence_level[3], 0.75, tolerance = 0.005)
    #the same amount covers more of a year than of the whole run-off
    expect_gt(h$horizons$confidence_level[1], h$horizons$confidence_level[2])
    for (k in 1:2) expect_equal(risk_adjustment_horizons(h$levels[[k + 1]][2], mw, distribution = distribution)$horizons$confidence_level[k], 0.75)
  }
  m <- mw$total[["ibnr"]]
  s <- sqrt(log(1 + (mw$total[["mack_se"]] / m)^2))
  h <- risk_adjustment_horizons(1e6, taylor_ashe_triangle)
  expect_equal(h$horizons$confidence_level[2], plnorm(m + 1e6, log(m) - s^2 / 2, s))
  #discounting scales the reserve and its errors alike
  d <- discount_reserves(taylor_ashe_triangle, yield_curve = 0.03)
  k <- d$total[["discounted"]] / d$total[["reserve"]]
  expect_equal(risk_adjustment_horizons(1e6 * k, mw, discounted = d)$horizons$confidence_level, h$horizons$confidence_level)
  expect_output(print(h), "Confidence level")
  expect_error(risk_adjustment_horizons("a", mw), "risk_adjustment must be")
  expect_error(risk_adjustment_horizons(1, mw, levels = 2), "levels")
})

test_that("the first horizon is named after the next development period when it is not a year", {
  paid <- as_triangle(simulated_quarterly_claims, "accident_year", "development_quarter", "paid", cumulative = FALSE)
  first <- function(h) h$horizons$horizon[1]
  expect_identical(first(risk_adjustment_horizons(3e5, paid)), "Next development period")
  by_quarter <- discount_reserves(paid, yield_curve = 0.03, period = 0.25)
  expect_identical(first(risk_adjustment_horizons(3e5, paid, discounted = by_quarter)), "Next quarter")
  expect_match(paste(rsv_horizon_note(risk_adjustment_horizons(3e5, paid)), collapse = " "), "over the next one only")
  #quarters by quarter, which only the discounting's period can tell from years by year
  by_month <- discount_reserves(taylor_ashe_triangle, yield_curve = 0.03, period = 1 / 12)
  expect_identical(first(risk_adjustment_horizons(3e5, taylor_ashe_triangle, discounted = by_month)), "Next month")
  yearly <- risk_adjustment_horizons(3e5, taylor_ashe_triangle)
  expect_identical(first(yearly), "One year")
  expect_no_match(paste(rsv_horizon_note(yearly), collapse = " "), "over the next one only")
})
