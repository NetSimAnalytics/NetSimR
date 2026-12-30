#discounted reserves, the risk adjustment and the Solvency II standard formula

motor_paid <- function() {
  as_triangle(simulated_motor_claims, "accident_year", "development_year", "paid", cumulative = FALSE)
}

test_that("the standard formula's parameters are those of the regulation", {
  expect_identical(nrow(sii_nonlife_segments), 12L)
  expect_equal(sii_nonlife_segments$premium_sd[c(6, 7, 8)], c(0.19, 0.083, 0.064))
  expect_equal(sii_nonlife_segments$reserve_sd[c(6, 7, 8)], c(0.172, 0.055, 0.22))
  expect_true(isSymmetric(unname(sii_nonlife_correlation)))
  expect_equal(unname(diag(sii_nonlife_correlation)), rep(1, 12))
  expect_equal(sii_nonlife_correlation[9, 11], 0.5)
  expect_equal(sii_nonlife_correlation[4, 12], 0.5)
  expect_true(all(sii_nonlife_correlation[upper.tri(sii_nonlife_correlation)] %in% c(0.25, 0.5)))
})

test_that("the standard formula combines premium and reserve risk, and the segments, as Articles 115 to 117 say", {
  one <- sii_premium_reserve_risk(data.frame(segment = 4, premium = 100, reserve = 50))
  expect_equal(one$total[["capital"]], 3 * sqrt((0.08 * 100)^2 + 0.08 * 0.10 * 100 * 50 + (0.10 * 50)^2))
  expect_equal(one$total[["diversification"]], 0)
  # two segments: 3 * sqrt(sum of CorrS sigma_s V_s sigma_t V_t)
  two <- sii_premium_reserve_risk(data.frame(segment = c(1, 2), premium = c(100, 60), reserve = c(80, 20)))
  sv <- two$by_segment$sd * two$by_segment$volume
  expect_equal(two$total[["capital"]], 3 * sqrt(sv[1]^2 + sv[2]^2 + 2 * 0.5 * sv[1] * sv[2]))
  expect_equal(two$total[["diversification"]], sum(3 * sv) - two$total[["capital"]])
  expect_equal(two$reserve_risk, 3 * sqrt((0.09 * 80)^2 + (0.08 * 20)^2 + 2 * 0.5 * 0.09 * 80 * 0.08 * 20))
  # the adjustment for non-proportional reinsurance, and geographical diversification
  np <- sii_premium_reserve_risk(data.frame(segment = 1, premium = 100, reserve = 0), np_adjustment = 1)
  expect_equal(np$total[["capital"]], 3 * 0.8 * 0.10 * 100)
  div <- sii_premium_reserve_risk(data.frame(segment = 1, premium = 100, reserve = 0, diversification = 0.6))
  expect_equal(div$total[["volume"]], 100 * (0.75 + 0.25 * 0.6))
  usp <- sii_premium_reserve_risk(data.frame(segment = 4, premium = 100, reserve = 0), premium_sd = c("4" = 0.05))
  expect_equal(usp$total[["capital"]], 3 * 0.05 * 100)
  expect_error(sii_premium_reserve_risk(data.frame(segment = 13, premium = 1, reserve = 1)), "1 to 12")
  expect_error(sii_premium_reserve_risk(data.frame(segment = 2, premium = 1, reserve = 1), np_adjustment = 2), "1, 4 and 5")
  expect_error(sii_premium_reserve_risk(data.frame(segment = 1, premium = -1, reserve = 1)), "at least 0")
})

test_that("the discounted reserves are the chain ladder's payments, discounted at their terms", {
  paid <- motor_paid()
  cl <- chain_ladder(paid)
  flat <- discount_reserves(paid, 0)
  expect_equal(flat$total[["reserve"]], cl$total[["ibnr"]])
  expect_equal(flat$total[["discounted"]], flat$total[["reserve"]])
  expect_equal(flat$by_origin$reserve, cl$by_origin$ibnr)
  be <- discount_reserves(cl, yield_curve = c(0.03, 0.04), timing = 0.5)
  cf <- be$cash_flows
  expect_equal(cf$term, seq_len(nrow(cf)) - 0.5)
  expect_equal(cf$spot_rate[1:3], c(0.03, 0.035, 0.04))
  expect_equal(cf$discount_factor, (1 + cf$spot_rate)^(-cf$term))
  expect_equal(be$total[["discounted"]], sum(cf$payments * cf$discount_factor))
  expect_equal(sum(cf$payments), cl$total[["ibnr"]])
  # payments at the end of each year are discounted more; quarterly periods less
  expect_lt(discount_reserves(cl, 0.03, timing = 1)$total[["discounted"]], discount_reserves(cl, 0.03, timing = 0)$total[["discounted"]])
  expect_gt(discount_reserves(cl, 0.03, period = 0.25)$total[["discounted"]], discount_reserves(cl, 0.03)$total[["discounted"]])
  # a tail is paid after the triangle
  tailed <- discount_reserves(paid, 0, tail = 1.05, tail_periods = 2)
  expect_equal(tailed$total[["reserve"]], chain_ladder(paid, tail = 1.05)$total[["ibnr"]])
  expect_output(print(be), "discounted")
  expect_error(discount_reserves(cl, -1), "above -1")
  expect_error(discount_reserves(cl, 0.03, timing = 2), "share of a period")
  # (an endless tail would spread its payments over infinitely many periods)
  expect_error(discount_reserves(paid, 0, tail = 1.05, tail_periods = Inf), "whole number of at least 1")
  expect_error(discount_reserves(paid, 0, tail = 1.05, tail_periods = 1.5), "whole number of at least 1")
  # a tail goes to the chain ladder without tail_periods, whole or not
  expect_equal(discount_reserves(raa_triangle, 0.03, tail = 2)$chain_ladder$tail, 2)
  expect_equal(discount_reserves(raa_triangle, 0, tail = 1.1)$total[["reserve"]], chain_ladder(raa_triangle, tail = 1.1)$total[["ibnr"]])
  # the period and the timing can be given by place, as in 0.4.0
  expect_identical(discount_reserves(cl, 0.03, 0.25, 1), discount_reserves(cl, 0.03, period = 0.25, timing = 1))
  # other reserves are paid in the chain ladder's proportions
  plain <- discount_reserves(cl, 0.03)
  doubled <- discount_reserves(cl, 0.03, reserves = 2 * plain$by_origin$reserve)
  expect_equal(doubled$total[["discounted"]], 2 * plain$total[["discounted"]])
  expect_equal(doubled$total[["mean_term"]], plain$total[["mean_term"]])
  settled <- c(100, rep(0, nrow(cl$triangle) - 1))
  expect_equal(discount_reserves(cl, 0, reserves = settled)$cash_flows$payments[1], 100)
  expect_error(discount_reserves(cl, 0.03, reserves = 1:2), "one per origin")
})

test_that("the risk adjustment is a percentile of the bootstrap, or the cost of capital over the run-off", {
  paid <- motor_paid()
  boot <- bootstrap_chain_ladder(paid, n = 1000, seed = 1)
  be <- discount_reserves(paid, 0.03)
  scale <- be$total[["discounted"]] / be$total[["reserve"]]
  p <- risk_adjustment("percentile", boot = boot, level = 0.75, discounted = be)
  expect_equal(p$risk_adjustment, (stats::quantile(boot$total_reserves, 0.75, names = FALSE) - mean(boot$total_reserves)) * scale)
  expect_equal(p$confidence_level, 0.75)
  # cost of capital, by hand: the capital runs off with the reserve still to pay at the start of each year
  cf <- be$cash_flows
  outstanding <- (sum(cf$payments) - c(0, cumsum(cf$payments)[-nrow(cf)])) / sum(cf$payments)
  years <- seq_len(nrow(cf))
  coc <- risk_adjustment("cost of capital", boot = boot, discounted = be, capital = 1e6, coc_rate = 0.06)
  expect_equal(coc$risk_adjustment, sum(0.06 * 1e6 * outstanding * 1.03^(-years)))
  expect_true(coc$confidence_level > 0.5 && coc$confidence_level < 1)
  expect_true(is.na(risk_adjustment("cost of capital", discounted = be, capital = 1e6)$confidence_level))
  expect_error(risk_adjustment("percentile"), "needs the bootstrap")
  expect_error(risk_adjustment("cost of capital", discounted = be), "capital")
})

test_that("the cost of capital regimes taper the capital of later years as the 2027 rules do", {
  paid <- motor_paid()
  be <- discount_reserves(paid, 0.03)
  cf <- be$cash_flows
  outstanding <- (sum(cf$payments) - c(0, cumsum(cf$payments)[-nrow(cf)])) / sum(cf$payments)
  years <- seq_len(nrow(cf))
  ra <- function(...) risk_adjustment("cost of capital", discounted = be, capital = 1e6, ...)
  # the default is the rules until 29 January 2027: 6%, no taper, as before the regimes
  expect_equal(ra()$risk_adjustment, ra(coc_rate = 0.06)$risk_adjustment)
  expect_identical(ra()$regime, "solvency_ii")
  expect_true(all(ra()$run_off$taper == 1))
  # from 30 January 2027: 4.75% of max(0.96^t, 50%) of the capital of year t + 1
  new <- ra(regime = "solvency_ii_2027")
  expect_equal(new$risk_adjustment, sum(0.0475 * 1e6 * outstanding * pmax(0.96^(years - 1), 0.5) * 1.03^(-years)))
  expect_equal(new$run_off$taper[1:3], c(1, 0.96, 0.9216))
  expect_lt(new$risk_adjustment, 0.0475 / 0.06 * ra()$risk_adjustment)
  # Solvency UK: 4%, tapered for long-term business only
  expect_equal(ra(regime = "solvency_uk")$risk_adjustment, 4 / 6 * ra()$risk_adjustment)
  expect_equal(ra(regime = "solvency_uk_life")$risk_adjustment,
               sum(0.04 * 1e6 * outstanding * pmax(0.9^(years - 1), 0.25) * 1.03^(-years)))
  # the floor binds once the taper is below it
  long <- ra(taper = 0.5, taper_floor = 0.2)$run_off$taper
  expect_equal(long[1:4], c(1, 0.5, 0.25, 0.2))
  # the rate, taper or floor given overrides the regime's
  expect_equal(ra(regime = "solvency_ii_2027", coc_rate = 0.06)$risk_adjustment, 0.06 / 0.0475 * new$risk_adjustment)
  expect_equal(ra(taper = 0.96, taper_floor = 0.5, coc_rate = 0.0475)$risk_adjustment, new$risk_adjustment)
  expect_identical(cost_of_capital_regimes$coc_rate, c(0.06, 0.0475, 0.04, 0.04))
  expect_error(ra(regime = "basel"), "regime must be one of")
  expect_error(ra(taper = 0), "taper must be")
  expect_error(ra(taper = 1.1), "taper must be")
  expect_error(ra(taper_floor = -0.1), "taper_floor")
  # the reserving tool's default regime is the one in force on the day
  expect_identical(rsv_default_coc_regime(as.Date("2027-01-29")), "solvency_ii")
  expect_identical(rsv_default_coc_regime(as.Date("2027-01-30")), "solvency_ii_2027")
  expect_true(all(setdiff(rsv_coc_regime_choices, "custom") %in% cost_of_capital_regimes$regime))
})

test_that("the standard formula checks diversification and undertaking-specific deviations as Annex III does", {
  v <- data.frame(segment = c(1, 4), premium = c(1e6, 2e6), reserve = c(1e6, 1e6))
  expect_error(sii_premium_reserve_risk(v, premium_sd = 0.06), "named by a segment")
  expect_error(sii_premium_reserve_risk(v, premium_sd = c(0.06, 0.07)), "named by a segment")
  expect_error(sii_premium_reserve_risk(v, premium_sd = c("4" = -1)), "above 0")
  expect_error(sii_premium_reserve_risk(v, premium_sd = c("4" = NA)), "above 0")
  expect_error(sii_premium_reserve_risk(v, reserve_sd = c("1" = "a")), "above 0")
  expect_equal(sii_premium_reserve_risk(v, premium_sd = c("4" = 0.05))$by_segment$premium_sd, c(0.1, 0.05))
  no_div <- data.frame(segment = c(6, 10, 12), premium = 1e7, reserve = 1e7, diversification = 0.2)
  expect_error(sii_premium_reserve_risk(no_div), "Segments 6, 10, 11 and 12")
  expect_error(sii_premium_reserve_risk(data.frame(segment = 1, premium = 1e7, reserve = 1e7, diversification = 0)), "1/18")
  expect_error(sii_premium_reserve_risk(data.frame(segment = 4, premium = 1e7, reserve = 1e7, diversification = 0.5),
                                        premium_sd = c("4" = 0.05)), "undertaking-specific")
  expect_silent(sii_premium_reserve_risk(data.frame(segment = 1, premium = 1e7, reserve = 1e7, diversification = 1 / 18)))
})

test_that("an origin with no claims yet pays its reserve as the development factors say", {
  none <- taylor_ashe_triangle
  none[10, 1] <- 0
  one <- none
  one[10, 1] <- 1
  for (tail in c(1, 1.05)) {
    reserves <- c(chain_ladder(none, tail = tail)$by_origin$ibnr[-10], 5e6)
    d <- discount_reserves(none, 0.04, tail = tail, tail_periods = 2, reserves = reserves)
    # the chain ladder's expected increments of 1 of claims, at the mid-point of each period
    cdf <- unname(chain_ladder(none, tail = tail)$cdf)
    increments <- c(diff(cdf[1] / cdf), rep((cdf[1] - cdf[1] / cdf[10]) / 2, 2))
    expect_equal(d$by_origin$mean_term[10], sum(increments * (seq_along(increments) - 0.5)) / sum(increments))
    expect_equal(d$by_origin$reserve, reserves)
    # and nearly those of an origin with claims of next to nothing
    near <- discount_reserves(one, 0.04, tail = tail, tail_periods = 2, reserves = reserves)
    expect_equal(d$by_origin$discounted[10], near$by_origin$discounted[10], tolerance = 1e-4)
  }
})

test_that("the capital of the cost of capital does not go below 0 when the last payments are recoveries", {
  factors <- c(1.5, 1.1, 0.97, 0.96, 0.98, 0.99)
  tri <- outer(1000 + 50 * (1:7), cumprod(c(1, factors)))
  tri[row(tri) + col(tri) > 8] <- NA
  be <- discount_reserves(tri, 0.03)
  payments <- be$cash_flows$payments
  expect_lt(min(payments), 0)
  left <- (sum(payments) - c(0, cumsum(payments)[-length(payments)])) / sum(payments)
  expect_lt(min(left), 0)
  ra <- risk_adjustment("cost of capital", discounted = be, capital = 100)
  expect_equal(ra$run_off$capital, 100 * pmax(left, 0))
  expect_gte(ra$risk_adjustment, 0)
})

test_that("the cost of capital of a quarterly triangle is that of the same claims by year", {
  quarterly <- as_triangle(simulated_quarterly_claims, "accident_year", "development_quarter", "paid", cumulative = FALSE)
  yearly <- quarterly[, seq(4, 32, 4)]
  ra <- function(tri, period, regime) {
    risk_adjustment("cost of capital", discounted = discount_reserves(tri, 0.03, period = period), capital = 1e6, regime = regime)
  }
  for (regime in c("solvency_ii", "solvency_ii_2027")) {
    a <- ra(quarterly, 0.25, regime)
    b <- ra(yearly, 1, regime)
    expect_equal(a$risk_adjustment, b$risk_adjustment)
    expect_equal(a$run_off, b$run_off)
    expect_true(a$years && b$years)
  }
  # (periods longer than a year are charged for their length)
  expect_false(ra(yearly, 2, "solvency_ii")$years)
})

test_that("a payment that was due in a period that has gone is discounted from the next one", {
  tri <- taylor_ashe_triangle
  tri[4, 7] <- NA
  cl <- chain_ladder(tri, tail = 1.05)
  discounted <- discount_reserves(cl, 0.05, timing = 1, tail_periods = 2)$by_origin
  expect_equal(discounted$reserve, cl$by_origin$ibnr)
  # the fourth origin's seventh period has gone, so it is paid with the eighth, a year from now
  f <- cl$full_triangle
  tail <- f[, 11] - f[, 10]
  expect_equal(discounted$discounted[4], sum(c(diff(f[4, 6:10]), tail[4] / 2, tail[4] / 2) * 1.05^-c(1, 1, 2, 3, 4, 5)))
  expect_equal(discounted$discounted[5], sum(c(diff(f[5, 6:10]), tail[5] / 2, tail[5] / 2) * 1.05^-(1:6)))
  expect_equal(discounted$discounted[1], sum(tail[1] / 2 * 1.05^-(1:2)))
})

test_that("payments that almost cancel with recoveries do not blow up the reserve's cash flows", {
  #large payments, then recoveries of nearly all of them
  C <- outer(c(100, 110, 120, 130), c(1, 2, 1.02, 1.01))
  C[row(C) + col(C) > 5] <- NA
  expect_warning(d <- discount_reserves(C, yield_curve = 0.03, reserves = c(0, -1, -100, 20)), "almost cancel")
  expect_equal(sum(d$cash_flows$payments), -81)
  expect_lt(max(abs(d$cash_flows$payments)), 150)
  expect_lt(abs(d$by_origin$discounted[4] / 20 - 1), 0.1)
})
