#comparing reinsurance programmes

test_that("every programme sees the same claims, and each structure cedes what it should", {
  programmes <- list(
    QS = list(quota_share = 0.3, commission = 0.25),
    XL = list(xl = list(deductible = 1e6, limit = 2e6, reinstatements = 1, premium = 1e6)),
    SL = list(stop_loss = list(attachment = 40e6, limit = 10e6, premium = 5e5))
  )
  set.seed(3)
  before <- .Random.seed
  cmp <- compare_reinsurance("Poisson", 200, "LogNormal", c(11, 1.5), programmes, premium = 60e6, n = 4000, seed = 1)
  expect_identical(.Random.seed, before)
  expect_s3_class(cmp, "netsimr_programmes")
  s <- cmp$summary
  expect_identical(s$programme, c("No reinsurance", "QS", "XL", "SL"))
  r <- cmp$results
  gross_result <- r[, "No reinsurance"]
  expect_equal(gross_result, 60e6 - cmp$gross)
  # a quota share scales the result, plus its commission
  expect_equal(r[, "QS"], 0.7 * gross_result + 0.25 * 0.3 * 60e6)
  # a stop loss caps the retained claims at its attachment, up to its limit
  sl_claims <- 60e6 - 5e5 - r[, "SL"]
  expect_equal(sl_claims, cmp$gross - pmin(pmax(cmp$gross - 40e6, 0), 10e6))
  # the layer's annual recoveries are at most two limits, and its reinstatement is paid pro rata
  ceded_xl <- s$expected_ceded[s$programme == "XL"]
  expect_lte(ceded_xl, 4e6)
  expect_equal(s$capital[1] - s$capital, s$capital_relief)
  expect_equal(s$value, 0.1 * s$capital_relief - s$margin)
  # the same seed, the same comparison
  expect_identical(compare_reinsurance("Poisson", 200, "LogNormal", c(11, 1.5), programmes, premium = 60e6, n = 4000,
                                       seed = 1)$results, r)
  expect_output(print(cmp), "Reinsurance programmes")
})

test_that("unpriced layers are priced at the loading, and the inputs are checked", {
  cmp <- compare_reinsurance("Negative Binomial", c(4, 25), "Pareto", c(1.6, 20000),
                             list(XL = list(xl = list(deductible = 2e5, limit = 1e6))), premium = 5e6, n = 3000,
                             loading = 0.2, seed = 2)
  s <- cmp$summary[2, ]
  expect_equal(s$reinsurance_premium, s$expected_ceded / 0.8)
  expect_error(compare_reinsurance("Poisson", 10, "Gamma", c(2, 1000), list(list(quota_share = 0.2)), premium = 1e5, n = 500),
               "named list")
  expect_error(compare_reinsurance("Poisson", 10, "Gamma", c(2, 1000), list(A = list(quota_share = 1.5)), premium = 1e5, n = 500),
               "at most 1")
  expect_error(compare_reinsurance("Poisson", 10, "Gamma", c(2, 1000), list(A = list(xl = list(deductible = 0, limit = 0))),
                                   premium = 1e5, n = 500), "above 0")
  expect_error(compare_reinsurance("Poisson", 10, "Gamma", c(2, 1000), list(`No reinsurance` = list()), premium = 1e5, n = 500),
               "own name")
})

test_that("a surplus treaty cedes of each claim the share of its risk above the retention", {
  si <- c(5e5, 1e6, 2e6, 5e6, 1e7)
  w <- c(20, 15, 12, 8, 5)
  # nothing within the retention, the part above it of a risk within the lines, the lines of a larger one
  share <- c(0, 0, 0.5, 0.8, 0.4)
  surplus <- list(retention = 1e6, lines = 4, sum_insured = si, weights = w, commission = 0.3)
  programmes <- list(QS = list(quota_share = 0.3, commission = 0.25), Surplus = list(surplus = surplus),
                     Both = list(surplus = surplus, quota_share = 0.2, commission = 0.25),
                     Given = list(surplus = c(surplus[1:4], list(premium = 1e7))),
                     Equal = list(surplus = surplus[1:3]),
                     All = list(surplus = list(retention = 1, lines = Inf, sum_insured = 1e6)))
  cmp <- compare_reinsurance("Poisson", 200, "LogNormal", c(11, 1.5), programmes, premium = 60e6, n = 4000, seed = 1)
  s <- cmp$summary
  r <- cmp$results
  # the claims of the seed are those of a comparison without a surplus treaty
  plain <- compare_reinsurance("Poisson", 200, "LogNormal", c(11, 1.5), programmes["QS"], premium = 60e6, n = 4000, seed = 1)
  expect_identical(cmp$gross, plain$gross)
  expect_identical(r[, "QS"], plain$results[, "QS"])

  # the premium ceded is the subject premium times the weighted ceded share, less the commission
  ceded_premium <- 60e6 * sum(w * share) / sum(w)
  at <- function(name) s[s$programme == name, ]
  expect_equal(at("Surplus")$reinsurance_premium, 0.7 * ceded_premium)
  # the claims fall on the risks by their weights, whatever their size: the expected ceded share
  expect_equal(at("Surplus")$expected_ceded / mean(cmp$gross), sum(w * share) / sum(w), tolerance = 0.03)
  net <- function(name, paid) 60e6 - paid - r[, name]
  left <- net("Surplus", 0.7 * ceded_premium)
  # (of a year's claims, at most the largest share of a risk)
  expect_true(all(left <= cmp$gross + 1e-6 & left >= 0.2 * cmp$gross - 1e-6))
  # a quota share takes its share of what the surplus leaves, of the claims and of the premium
  both_paid <- 0.7 * ceded_premium + 0.2 * (60e6 - ceded_premium) * 0.75
  expect_equal(at("Both")$reinsurance_premium, both_paid)
  expect_equal(net("Both", both_paid), 0.8 * left)
  # a given premium, without a commission; the same risks as the other programmes
  expect_equal(at("Given")$reinsurance_premium, 1e7)
  expect_equal(net("Given", 1e7), left)
  # equal weights without any
  expect_equal(at("Equal")$reinsurance_premium, 60e6 * mean(share))
  # a tiny retention with unlimited lines cedes nearly everything
  expect_equal(at("All")$expected_ceded, mean(cmp$gross) * (1 - 1e-6))
  expect_equal(at("All")$capital, s$capital[1] * 1e-6, tolerance = 1e-6)

  bad <- function(surplus, message) {
    expect_error(compare_reinsurance("Poisson", 10, "Gamma", c(2, 1000), list(A = list(surplus = surplus)), premium = 1e5, n = 500),
                 message)
  }
  bad(list(retention = 0, lines = 2, sum_insured = si), "surplus retention of 'A' must be above 0")
  bad(list(retention = 1e6, sum_insured = si), "surplus lines of 'A' must be above 0")
  bad(list(retention = 1e6, lines = 2), "needs sum_insured")
  bad(list(retention = 1e6, lines = 2, sum_insured = c(1e6, 0)), "needs sum_insured")
  bad(list(retention = 1e6, lines = 2, sum_insured = si, weights = 1:2), "surplus weights of 'A'")
  bad(list(retention = 1e6, lines = 2, sum_insured = si, weights = rep(0, 5)), "surplus weights of 'A'")
  bad(list(retention = 1e6, lines = 2, sum_insured = si, premium = -1), "surplus premium of 'A'")
  bad(list(retention = Inf, lines = 2, sum_insured = si), "must be finite")
})

test_that("a misspelled programme part is refused, and unlimited reinstatements are paid at the rate", {
  run <- function(programmes) compare_reinsurance("Poisson", 20, "LogNormal", c(10, 1.5), programmes, premium = 5e6, n = 2000, seed = 1)
  expect_error(run(list(QS = list(quotashare = 0.3))), "'quotashare'")
  expect_error(run(list(QS = list(quota_share = 0.3, comission = 0.25))), "'comission'")
  expect_error(run(list(XL = list(xl = list(deductible = 1e5, limit = 1e6, reinstatement = 1)))), "'reinstatement'")
  unlimited <- run(list(Paid = list(xl = list(deductible = 1e5, limit = 1e6, reinstatements = Inf, reinstatement_rate = 1)),
                        Free = list(xl = list(deductible = 1e5, limit = 1e6, reinstatements = Inf, reinstatement_rate = 0)),
                        Many = list(xl = list(deductible = 1e5, limit = 1e6, reinstatements = 1000, reinstatement_rate = 1))))
  s <- unlimited$summary
  # the same as many paid reinstatements; with free ones all the premium is upfront, so the
  # insurer's result varies less (it pays no reinstatement premium in its worst years)
  expect_equal(s$sd_result[s$programme == "Paid"], s$sd_result[s$programme == "Many"])
  expect_gt(s$sd_result[s$programme == "Paid"], s$sd_result[s$programme == "Free"])
})

test_that("a layer that uses every reinstatement in every year is priced, and so is one without a limit", {
  # the mean of the used reinstatements can be a rounding error above the most there are
  expect_equal(technical_premium(2.8, 0.7, reinstatements = 3, reinstatement_rate = 1, used = 3 * (1 + 2e-16 * 2)),
               technical_premium(2.8, 0.7, reinstatements = 3, reinstatement_rate = 1, used = 3))
  expect_error(technical_premium(2.8, 0.7, reinstatements = 3, used = 3.01), "used")
  # 100 claims of 5 in every year: a layer 0.7 xs 1 pays its 4 limits each year
  always <- compare_reinsurance("Poisson", 100, "LogNormal", c(log(5), 0.01), list(Layer = list(xl = list(deductible = 1, limit = 0.7, reinstatements = 3))), premium = 1e3, n = 1000, seed = 1)
  expect_equal(always$summary$expected_ceded[2], 2.8)
  # without a limit there is nothing to reinstate: the premium is the expected recovery over 1 less the loading
  unlimited <- compare_reinsurance("Poisson", 10, "LogNormal", c(1, 0.5), list(Layer = list(xl = list(deductible = 4, limit = Inf))), premium = 100, n = 1000, seed = 1, loading = 0.2)
  s <- unlimited$summary[2, ]
  expect_equal(s$reinsurance_premium, s$expected_ceded / 0.8)
  # the terms of a surplus treaty of one line are not "1 lines"
  one <- compare_reinsurance("Poisson", 10, "LogNormal", c(1, 0.5), list(S = list(surplus = list(retention = 4, lines = 1, sum_insured = 10))), premium = 100, n = 100, seed = 1)
  expect_match(xlp_programme_terms_table(one)$rows[[1]][[2]], "1 line above 4", fixed = TRUE)
})

test_that("a sliding commission, a profit commission, a loss corridor and a cap go by each year's loss ratio", {
  scale <- list(loss_ratio = c(0.5, 0.65), commission = c(0.35, 0.25))
  programmes <- list(
    Flat = list(quota_share = 0.3, commission = 0.3),
    Sliding = list(quota_share = 0.3, sliding_scale = scale),
    Profit = list(quota_share = 0.3, commission = 0.27, profit_commission = list(share = 0.2, expenses = 0.05)),
    Corridor = list(quota_share = 0.3, commission = 0.3, loss_corridor = list(from = 0.6, to = 0.8, share = 0.5)),
    Capped = list(quota_share = 0.3, sliding_scale = scale, loss_corridor = list(from = 0.6, to = 0.8), loss_ratio_cap = 0.9),
    Stopped = list(quota_share = 0.3, commission = 0.3, loss_ratio_cap = 0.6, stop_loss = list(attachment = 40e6, limit = 1e9, premium = 0))
  )
  run <- function(p) compare_reinsurance("Poisson", 200, "LogNormal", c(11, 1.5), p, premium = 60e6, n = 4000, seed = 1)
  cmp <- run(programmes)
  premium <- 18e6
  losses <- 0.3 * cmp$gross
  ratio <- losses / premium
  net <- function(commission, returned = 0) 60e6 - premium * (1 - commission) - 0.7 * cmp$gross - returned
  r <- cmp$results
  expect_equal(r[, "Flat"], net(0.3))
  slide <- function(x) 0.35 - 0.1 * pmin(pmax((x - 0.5) / 0.15, 0), 1)
  expect_equal(r[, "Sliding"], net(slide(ratio)))
  expect_equal(r[, "Profit"], net(0.27 + 0.2 * pmax(1 - 0.05 - 0.27 - ratio, 0)))
  corridor <- 0.5 * pmin(pmax(ratio - 0.6, 0), 0.2)
  expect_equal(r[, "Corridor"], net(0.3, corridor * premium))
  #the cedant keeps the whole corridor, then the reinsurer pays up to its cap: the scale goes by what it pays
  paid <- pmin(ratio - pmin(pmax(ratio - 0.6, 0), 0.2), 0.9)
  expect_gt(sum(ratio > 1.1), 0)
  expect_equal(r[, "Capped"], net(slide(paid), losses - paid * premium))
  #the stop loss covers what a cap returns
  retained <- 0.7 * cmp$gross + pmax(losses - 0.6 * premium, 0)
  expect_equal(r[, "Stopped"], 60e6 - 0.7 * premium - pmin(retained, 40e6))
  t <- cmp$treaties
  expect_equal(t$loss_ratio, rep(mean(ratio), 6))
  expect_equal(t$loss_ratio_paid[5], mean(paid))
  expect_equal(t$commission[2], mean(slide(ratio)))
  expect_equal(t$commission_high[2], 0.35)
  expect_equal(t$profit_commission[3], mean(0.2 * pmax(0.68 - ratio, 0)))
  #the same terms on a surplus treaty
  surplus <- list(retention = 1, lines = Inf, sum_insured = 1e6, sliding_scale = scale, premium = 60e6)
  whole <- run(list(S = list(surplus = surplus)))
  expect_equal(whole$results[, "S"], 60e6 * slide(cmp$gross / 60e6), tolerance = 1e-4)
  expect_identical(whole$treaties$treaty, "Surplus")
  expect_null(run(list(XL = list(xl = list(deductible = 1e6, limit = 1e6))))$treaties)

  bad <- function(...) compare_reinsurance("Poisson", 10, "Gamma", c(2, 1000), list(A = list(quota_share = 0.3, ...)), premium = 1e5, n = 500)
  expect_error(bad(commission = 0.2, sliding_scale = scale), "not both")
  expect_error(bad(sliding_scale = list(loss_ratio = c(0.6, 0.5), commission = c(0.3, 0.2))), "increasing loss ratios")
  expect_error(bad(sliding_scale = list(loss_ratio = c(0.5, 0.6), commission = c(0.2, 0.3))), "does not rise")
  expect_error(bad(loss_corridor = list(from = 0.8, to = 0.7)), "must end above its start")
  expect_error(bad(profit_commission = list(rate = 0.2)), "parts it does not know: 'rate'")
  expect_error(bad(loss_ratio_cap = 0), "above 0")
})

test_that("reinstatements are paid by the time left, at the rate of each, after an aggregate deductible", {
  skip_slow_on_cran()
  xl <- function(...) list(xl = list(deductible = 1e6, limit = 2e6, reinstatements = 2, ...))
  run <- function(p) compare_reinsurance("Poisson", 200, "LogNormal", c(11, 1.5), p, premium = 60e6, n = 20000, seed = 1)
  cmp <- run(list(Amount = xl(premium = 1e6), Time = xl(premium = 1e6, reinstatement_time = TRUE), Rates = xl(premium = 1e6, reinstatement_rate = c(1, 0.5)),
                  Free = xl(premium = 1e6, reinstatement_rate = 0), AAD = xl(premium = 1e6, aggregate_deductible = 1e6), Priced = xl(reinstatement_time = TRUE)))
  r <- cmp$results
  paid <- function(name) r[, "Free"] - r[, name]
  used <- paid("Amount") / 1e6
  expect_true(all(used > -1e-6 & used < 2 + 1e-6))
  expect_equal(paid("Rates"), 1e6 * (pmin(used, 1) + 0.5 * pmax(used - 1, 0)))
  #the time left lowers every year's premium, and by half where the cover is not used up
  expect_true(all(paid("Time") <= paid("Amount") + 1e-3))
  expect_true(all(paid("Time")[used > 0.01] > 0))
  once <- used > 0.01 & used < 1
  expect_equal(mean(paid("Time")[once]) / mean(paid("Amount")[once]), 0.5, tolerance = 0.03)
  #the losses to use the cover up come early: more than half is left
  spent <- used > 1.999
  expect_gt(mean(paid("Time")[spent]) / mean(paid("Amount")[spent]), 0.5)
  #the aggregate deductible comes off the recoveries first
  s <- cmp$summary
  at <- function(name) s[s$programme == name, ]
  expect_lt(at("AAD")$expected_ceded, at("Amount")$expected_ceded)
  expect_equal(at("Priced")$reinsurance_premium, at("Priced")$expected_ceded / 0.75)
  #the claims of a seed do not depend on the times
  expect_identical(cmp$gross, run(list(Amount = xl()))$gross)
  #one claim a year of a known size: half the premium on average, a claim at the end of the year pays next to nothing
  one <- compare_reinsurance("Fixed number of Counts", 1, "Fixed Severity", 2e6, list(T = list(xl = list(deductible = 1e6, limit = 1e6, reinstatements = 1, premium = 4e5, reinstatement_time = TRUE))),
                             premium = 4e6, n = 5000, seed = 2)
  charge <- 4e6 - 4e5 - 1e6 - one$results[, "T"]
  expect_equal(range(charge), c(0, 4e5), tolerance = 0.01)
  expect_equal(mean(charge), 2e5, tolerance = 0.03)
  expect_error(run(list(A = xl(reinstatement_rate = c(1, 0.5, 0.2)))), "one for each reinstatement")
  expect_error(run(list(A = xl(reinstatement_time = 0.5))), "TRUE or FALSE")
})

test_that("a quota share's terms without a quota share are refused", {
  run <- function(p) compare_reinsurance("Poisson", 3, "LogNormal", c(13, 1), list(A = p), premium = 6e7, n = 200, seed = 1)
  surplus <- list(retention = 1e6, lines = 4, sum_insured = c(1e6, 5e6))
  expect_error(run(list(loss_ratio_cap = 1.2)), "has loss_ratio_cap but no quota_share")
  expect_error(run(list(surplus = surplus, profit_commission = list(share = 0.2))), "those of a surplus treaty go in its own list")
  expect_s3_class(run(list(surplus = c(surplus, loss_ratio_cap = 1.2))), "netsimr_programmes")
})

test_that("a surplus treaty in one programme does not move the others", {
  run <- function(...) compare_reinsurance("Poisson", 30, "LogNormal", c(13, 1.5), list(...), premium = 60e6, n = 500, seed = 4)
  by_time <- list(xl = list(deductible = 1e6, limit = 2e6, reinstatements = 1, premium = 4e5, reinstatement_time = TRUE))
  beside <- run(T = by_time, S = list(surplus = list(retention = 1e6, lines = 4, sum_insured = c(2e6, 1e7), weights = c(1, 1))))
  expect_identical(beside$results[, "T"], run(T = by_time)$results[, "T"])
})
