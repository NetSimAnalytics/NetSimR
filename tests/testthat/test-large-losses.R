#large losses on their own, and the reserve net of reinsurance

listing <- data.frame(
  claim = c("a", "a", "b", "c", "c", "d", "e", "f"),
  loss = as.Date(c("2020-03-01", "2020-03-01", "2020-05-01", "2021-02-01", "2021-02-01", "2021-06-01", "2022-01-05", "2022-03-01")),
  date = as.Date(c("2020-06-01", "2021-06-01", "2020-07-01", "2021-05-01", "2022-05-01", "2021-08-01", "2022-02-01", "2022-04-01")),
  incurred = c(80, 170, 60, 150, -70, 40, 400, 30))

test_that("the listing is split at the threshold", {
  s <- large_losses(listing, "loss", "date", "incurred", "claim", threshold = 100, valuation_date = "2022-12-31")
  expect_identical(s$claims$claim, c("a", "e"))
  expect_equal(s$claims$amount, c(250, 400))
  expect_identical(s$claims$origin, c("2020", "2022"))
  #claim c rose above the threshold and fell back below it
  expect_equal(unname(s$numbers[, 1]), c(0, 1, 1))
  expect_equal(unname(s$numbers[1:2, 2]), c(1, 0))
  expect_equal(unname(s$capped[1, ]), c(140, 160, 160))
  #capped claims and the excess make the whole
  whole <- claims_triangle(listing, "loss", "date", "incurred", valuation_date = "2022-12-31")
  expect_equal(sum(s$capped[cbind(1:3, 3:1)]) + sum(s$claims$amount - 100), sum(whole[cbind(1:3, 3:1)]))
  expect_output(print(s), "2 claims above 100")
  #values at their dates give the same split
  snapshots <- transform(listing, incurred = ave(incurred, claim, FUN = cumsum))
  expect_equal(large_losses(snapshots, "loss", "date", "incurred", "claim", 100, valuation_date = "2022-12-31", values = "snapshots"), s)
  expect_error(large_losses(listing, "loss", "date", "incurred", "claim", threshold = 0), "threshold")
})

test_that("known large claims are ceded layer by layer, and gross less ceded is net", {
  s <- large_losses(listing, "loss", "date", "incurred", "claim", threshold = 100, valuation_date = "2022-12-31")
  r <- gross_to_net_reserve(s, retention = c(150, 250), limit = c(100, 500), share = c(1, 0.5), alpha = 2, severity_cap = 1000)
  #a: 250 is 100 in the first layer; e: 400 is 100 and half of 150
  expect_equal(r$claims$ceded, c(100, 175))
  t <- r$total
  expect_equal(t[["ultimate"]] - t[["ceded_ultimate"]], t[["net_ultimate"]])
  expect_equal(t[["latest"]] - t[["ceded_latest"]], t[["net_latest"]])
  expect_equal(t[["ibnr"]] - t[["ceded_ibnr"]], t[["net_ibnr"]])
  #the mean of a large claim above the threshold, and of the layers' part of it
  expect_equal(r$mean_excess, pareto_capped_mean(1000, 100, 2) - 100)
  layer <- function(from, to) pareto_capped_mean(to, 100, 2) - pareto_capped_mean(from, 100, 2)
  expect_equal(r$mean_ceded, layer(150, 250) + 0.5 * layer(250, 750))
  #without layers nothing is ceded
  none <- gross_to_net_reserve(s, alpha = 2, severity_cap = 1000)
  expect_equal(none$total[["net_ultimate"]], none$total[["ultimate"]])
  expect_equal(none$total[["ultimate"]], t[["ultimate"]])
  expect_error(gross_to_net_reserve(s, retention = 50, limit = 100), "at least the threshold")
  expect_error(gross_to_net_reserve(s, retention = c(150, 200), limit = 100), "overlap")
})

test_that("the large claims still to emerge follow their numbers, and an infinite mean is refused", {
  numbers <- rbind(c(2, 4, 4), c(1, 2, NA), c(1, NA, NA))
  expect_equal(large_numbers_developed(numbers, c(3, 2, 1)), c(0.5, 1, 1))
  expect_equal(large_numbers_developed(rbind(c(0, 4, 4), c(0, 2, NA), c(0, NA, NA)), c(3, 2, 1)), c(0, 1, 1))
  s <- structure(list(capped = rbind(c(100, 200, 200), c(100, 200, NA), c(100, NA, NA)), numbers = numbers,
                      claims = data.frame(claim = letters[1:7], origin = rep(c("1", "2", "3"), c(4, 2, 1)), amount = rep(20, 7)), threshold = 10), class = "netsimr_large_losses")
  dimnames(s$capped) <- dimnames(s$numbers) <- list(1:3, 1:3)
  r <- gross_to_net_reserve(s, alpha = 2, exposure = c(1, 1, 1))
  #7 known claims on 1 + 1 + 0.5 of exposure, half an exposure to come
  expect_equal(r$large$expected, c(0, 0, 7 / 2.5 * 0.5))
  expect_equal(r$mean_excess, 10)
  expect_equal(gross_to_net_reserve(s, exposure = c(1, 1, 1), severity_cap = 1e6)$alpha, 1 / log(2))
  expect_error(gross_to_net_reserve(s, alpha = 0.9, exposure = c(1, 1, 1)), "infinite")
})

test_that("on average the reserve is the one needed, gross and ceded", {
  skip_on_cran()
  set.seed(11)
  r <- t(replicate(60, {
    h <- simulate_claim_histories(years = 7, claims = 150, severity = "Pareto", severity_params = c(1.6, 5000), severity_cap = 5e6, report_delay = 0.8, case_error = 0.3)
    s <- suppressWarnings(large_losses(h$transactions, "loss_date", "transaction_date", "incurred", "claim", threshold = 5e4, valuation_date = h$valuation_date))
    g <- gross_to_net_reserve(s, retention = 1e5, limit = 4e5, severity_cap = 5e6)
    x <- h$claims$ultimate
    c(g$total[["ultimate"]] - sum(x), sum(x), g$total[["ceded_ultimate"]] - sum(pmin(pmax(x - 1e5, 0), 4e5)), sum(pmin(pmax(x - 1e5, 0), 4e5)))
  }))
  z <- function(x) mean(x) / (sd(x) / sqrt(length(x)))
  expect_lt(abs(mean(r[, 1])) / mean(r[, 2]), 0.05)
  expect_lt(abs(z(r[, 3])), 4)
})

test_that("a large Pareto parameter has a mean, and a small one with a largest claim too", {
  listing <- data.frame(claim = 1:3, loss = as.Date(c("2021-02-01", "2022-02-01", "2023-02-01")), paid = as.Date("2023-06-01"), amount = c(1e6, 2e6, 1.0001e6))
  s <- large_losses(listing, "loss", "paid", "amount", "claim", threshold = 1e6 - 1, valuation_date = "2023-12-31")
  mean_excess <- function(...) gross_to_net_reserve(s, rep(2e6, 3), ..., exposure = 1:3)$mean_excess
  # the mean above the threshold is threshold / (alpha - 1)
  expect_equal(mean_excess(alpha = 150), (1e6 - 1) / 149)
  expect_equal(mean_excess(alpha = 1e6, severity_cap = 3e6), 1, tolerance = 1e-5)
  expect_equal(mean_excess(alpha = 0.5, severity_cap = 4e6 - 4), 2 * sqrt(1e6 - 1) * (sqrt(4e6 - 4) - sqrt(1e6 - 1)))
})
