#simulated claim histories: triangles whose true reserve is known

test_that("the triangles are those of the listing, and every claim is paid in full", {
  h <- simulate_claim_histories(years = 6, claims = 120, inflation = c(0.02, 0.1), size_effect = 0.3, seed = 3)
  expect_s3_class(h, "netsimr_claim_histories")
  from <- function(data, date, value) claims_triangle(data, "loss_date", date, value, valuation_date = h$valuation_date)
  expect_equal(c(from(h$transactions, "transaction_date", "paid")), c(h$paid), tolerance = 1e-6)
  expect_equal(c(from(h$transactions, "transaction_date", "incurred")), c(h$incurred), tolerance = 1e-6)
  reported <- h$claims[h$claims$reported, ]
  reported$one <- 1
  expect_equal(c(from(reported, "report_date", "one")), c(h$counts))
  #paid and incurred both end at the true cost, and incurred is never below paid
  all <- rbind(h$transactions, h$future)
  sums <- function(x) as.numeric(tapply(x, all$claim, sum)[h$claims$claim])
  expect_equal(sums(all$paid), h$claims$ultimate, tolerance = 1e-4)
  expect_equal(sums(all$incurred), h$claims$ultimate, tolerance = 1e-4)
  expect_true(all(h$incurred - h$paid > -1, na.rm = TRUE))
  expect_equal(sum(h$by_origin$ultimate), sum(h$claims$ultimate))
  expect_equal(h$by_origin$paid, unname(h$paid[cbind(1:6, 6:1)]))
  #the dates are in order, and nothing known is after the valuation
  expect_true(all(h$claims$loss_date <= h$claims$report_date & h$claims$report_date <= h$claims$settlement_date))
  expect_true(all(h$transactions$transaction_date <= h$valuation_date))
  expect_true(all(h$future$transaction_date > h$valuation_date))
  expect_output(print(h), "true ultimate")
})

test_that("the paid and the incurred of a settled claim agree to the cent in the listing", {
  # the movements were rounded one by one, which left half of the settled claims with a cent or two outstanding
  h <- simulate_claim_histories(years = 4, claims = 100, inflation = 0.05, seed = 2)
  left <- tapply(h$transactions$incurred - h$transactions$paid, h$transactions$claim, sum)
  settled <- h$claims$settlement_date[match(names(left), h$claims$claim)] <= h$valuation_date
  expect_gt(sum(settled), 100)
  expect_lt(max(abs(left[settled])), 0.001)
  all <- rbind(h$transactions, h$future)
  expect_equal(as.numeric(tapply(all$paid, all$claim, sum)[h$claims$claim]), round(h$claims$ultimate, 2))
})

test_that("a seed repeats the claims and leaves the caller's random numbers", {
  set.seed(5)
  before <- .Random.seed
  a <- simulate_claim_histories(years = 3, claims = 20, seed = 1)
  expect_identical(.Random.seed, before)
  expect_identical(a, simulate_claim_histories(years = 3, claims = 20, seed = 1))
})

test_that("the settings do what they say", {
  #fixed sizes: the inflation of each payment is all that moves the cost
  flat <- simulate_claim_histories(years = 4, claims = 100, severity = "Fixed_Severity", severity_params = 1000, seed = 1)
  expect_equal(flat$claims$ultimate, rep(1000, nrow(flat$claims)))
  grown <- simulate_claim_histories(years = 4, claims = 100, severity = "Fixed_Severity", severity_params = 1000, inflation = 0.1, payments = 1, seed = 1)
  years <- as.numeric(format(grown$claims$settlement_date, "%Y")) - 2016 + (as.numeric(format(grown$claims$settlement_date, "%j")) - 0.5) / 365
  expect_equal(grown$claims$ultimate, 1000 * 1.1^years, tolerance = 0.001)
  #no delays: everything is paid in its first year
  quick <- simulate_claim_histories(years = 4, claims = 50, report_delay = 0, settlement_delay = 0, seed = 1)
  expect_equal(quick$by_origin$paid, quick$by_origin$ultimate)
  #premiums are the expected claims over the loss ratio
  expect_equal(flat$by_origin$premium, rep(100 * 1000 / 0.7, 4))
  capped <- simulate_claim_histories(years = 4, claims = 100, severity = "Pareto", severity_params = c(1.5, 1000), severity_cap = 10000, seed = 1)
  expect_true(all(capped$claims$ultimate <= 10000))
  expect_equal(capped$by_origin$premium[1] * 0.7 / 100, pareto_capped_mean(10000, 1000, 1.5), tolerance = 1e-4)
  expect_error(simulate_claim_histories(claims = c(1, 2)), "one for each of the 10 years")
  expect_error(simulate_claim_histories(severity_params = c(8, -1)), "severity_params")
  expect_error(simulate_claim_histories(severity = "Pareto", severity_params = c(0.9, 1000)), "severity_cap")
  expect_error(simulate_claim_histories(payments = 0), "payments")
})

test_that("the methods are compared against the reserve needed", {
  r <- compare_reserving_methods(30, years = 7, claims = 150, seed = 1)
  expect_identical(nrow(r$summary), 6L)
  expect_true(all(r$summary$failed == 0))
  #each reserve of the run is the method's own on the same portfolio
  expect_equal(r$summary$bias, unname(colMeans(r$reserves[-1] - r$reserves$needed) / mean(r$reserves$needed)))
  expect_true(all(abs(r$summary$bias) < 0.25))
  #faster settlement misleads what is made of payments, not of incurred claims
  fast <- compare_reserving_methods(20, years = 7, claims = 150, seed = 1, settlement_speed = c(rep(1, 6), 3), methods = c("chain ladder paid", "chain ladder incurred"))
  expect_gt(fast$summary$bias[1], 0.5)
  expect_lt(abs(fast$summary$bias[2]), 0.25)
  expect_error(compare_reserving_methods(2, claim = 3), "by their names")
  expect_error(compare_reserving_methods(2, methods = "none"))
  expect_output(print(r), "Bias")
})

test_that("the premiums give their loss ratio, with the inflation up to the payments", {
  # it was 80% for a ratio of 70% (one late payment), which showed Bornhuetter-Ferguson 16% too low
  ratio <- function(...) {
    b <- simulate_claim_histories(years = 5, claims = 6000, ..., loss_ratio = 0.7, seed = 1)$by_origin
    sum(b$ultimate) / sum(b$premium)
  }
  expect_equal(ratio(severity = "Fixed_Severity", severity_params = 1000, settlement_delay = 3, payments = 1, inflation = 0.1), 0.7, tolerance = 0.01)
  expect_equal(ratio(severity = "Gamma", severity_params = c(2, 1000), settlement_delay = 2, size_effect = 1, inflation = c(0, 0.2, 0.1)), 0.7,
               tolerance = 0.02)
  # a claim size below zero counts as zero
  expect_equal(ratio(severity = "Normal", severity_params = c(1000, 1500)), 0.7, tolerance = 0.03)
})

test_that("the methods that allow for inflation follow one that changes", {
  # a change of rate counts from the year's start: payments per claim was 4% too low here, and 2.4% with noise
  r <- compare_reserving_methods(6, years = 6, claims = 4000, severity = "Fixed_Severity", severity_params = 1000, settlement_delay = 1,
                                 inflation = c(0, 0, 0, 0, 0.2), methods = "payments per claim", seed = 1)
  expect_lt(abs(r$summary$bias), 0.015)
})

test_that("portfolios that need no reserve have no bias or error", {
  # claims paid as they happen: what the sums left (1e-10) gave a bias of -100% and an error below zero
  s <- compare_reserving_methods(5, years = 4, claims = 50, report_delay = 0, settlement_delay = 0, seed = 1)
  expect_identical(s$needed, 0)
  expect_true(all(is.na(s$summary$bias)) && all(is.na(s$summary$error)))
  expect_equal(s$summary$too_low, rep(0, nrow(s$summary)))
})

test_that("the listing is in the order of its dates, then of its claims", {
  t <- simulate_claim_histories(years = 4, claims = 300, seed = 1)$transactions
  expect_identical(order(t$transaction_date, as.integer(sub("C", "", t$claim))), seq_len(nrow(t)))
})

test_that("the methods are compared the same way in the session and on worker processes", {
  skip_on_cran()
  cluster <- parallel::makePSOCKcluster(2)
  on.exit(parallel::stopCluster(cluster))
  done <- NULL
  test <- function(n = 30, ...) {
    done <<- NULL
    compare_reserving_methods(n, years = 5, claims = 40, inflation = c(0, 0.1), seed = 1, progress = function(x) done <<- c(done, x), ...)
  }
  set.seed(5)
  state <- .Random.seed
  here <- test(parallel = FALSE)
  # the caller's random numbers are untouched, and the progress goes up to the end
  expect_identical(.Random.seed, state)
  expect_true(length(done) > 10 && all(diff(done) > 0) && max(done) == 1)
  expect_identical(test(parallel = TRUE, workers = cluster), here)
  expect_true(netsimr_last_run$parallel)
  expect_identical(done, 1)
  # a portfolio does not depend on how many there are, or on the others
  expect_identical(test(7)$reserves, utils::head(here$reserves, 7))
  expect_gt(length(unique(here$reserves$needed)), 25)
  # without a seed it follows the caller's
  run <- function() {
    set.seed(5)
    compare_reserving_methods(2, years = 4, claims = 30)$reserves
  }
  first <- run()
  expect_identical(run(), first)
  expect_false(identical(compare_reserving_methods(2, years = 4, claims = 30)$reserves, first))
  expect_error(test(parallel = NA), 'TRUE or FALSE, or "auto"')
})

test_that("the premium foresees the inflation of slower large claims, and the payments after the last year are counted", {
  skip_slow_on_cran()
  arguments <- list(years = 4, claims = 60000, severity_params = c(8, 1.8), settlement_delay = 2, size_effect = 0.3, inflation = 0.08)
  h <- do.call(simulate_claim_histories, c(arguments, seed = 1))
  s <- do.call(claim_history_settings, utils::modifyList(lapply(formals(simulate_claim_histories)[names(formals(simulate_claim_histories)) != "seed"], eval), arguments))
  expect_equal(sum(h$by_origin$ultimate) / sum(claim_history_premium(s) * s$loss_ratio), 1, tolerance = 0.05)
  expect_equal(claim_history_after(s), 1 - h$by_origin$paid[1] / h$by_origin$ultimate[1], tolerance = 0.12)
  r <- compare_reserving_methods(4, years = 4, claims = 50, settlement_delay = 2, methods = "chain ladder paid", seed = 1)
  expect_output(print(r), "is paid after its last")
  expect_match(method_comparison_after(r), "no tail factor")
  expect_null(method_comparison_after(compare_reserving_methods(2, years = 6, claims = 20, report_delay = 0, settlement_delay = 0.1, methods = "cape cod", seed = 1)))
})
