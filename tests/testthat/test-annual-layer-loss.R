#the annual terms of a layer on its Pareto and exposure ratings

test_that("the losses a year behind each rating add up to its expected loss", {
  integral <- function(losses) aggregate_partial_mean(losses$above, losses$top, 20000)
  for (curve in list("Y1", "Y3", "Lloyds", c(b = 1, g = 10), c(b = 0.1, g = 10), c(b = 0, g = 5), c(b = 2, g = 10))) {
    e <- property_exposure_rating(xl_property_profile, 1e6, 4e6, curve, loss_ratio = 0.5)
    expect_equal(integral(annual_exposure_losses(e, e$subject_premium)), e$expected_loss, tolerance = 2e-3, info = format(curve))
    if (is.numeric(curve)) {
      x <- c(0.1, 0.5, 0.9)
      numerical <- (mbbefd_curve(x + 1e-5, curve[["b"]], curve[["g"]]) - mbbefd_curve(x - 1e-5, curve[["b"]], curve[["g"]])) / 2e-5
      expect_equal(mbbefd_slope(x, curve[["b"]], curve[["g"]]), numerical, tolerance = 1e-5)
    }
  }
  casualty <- function(...) casualty_exposure_rating(xl_casualty_profile, 1e6, 4e6, ..., loss_ratio = 0.65)
  for (e in list(casualty("LogNormal", c(10, 2)), casualty("LogNormal", c(10, 2), pareto_thresholds = 5e5, pareto_alphas = 1.5),
                 casualty("Burr", c(2, 1.2, 2e5)), casualty("Riebesell", 0.2))) {
    expect_equal(integral(annual_exposure_losses(e, e$subject_premium)), e$expected_loss, tolerance = 2e-3, info = e$severity$id)
  }
  #a profile of many policies is added up on points across the layer
  many <- data.frame(sum_insured = seq(5e5, 2e7, length.out = 500), premium = 1e5)
  e <- property_exposure_rating(many, 1e6, 4e6, "Y3", loss_ratio = 0.5)
  expect_equal(integral(annual_exposure_losses(e, e$subject_premium)), e$expected_loss, tolerance = 2e-3)
})

test_that("the terms are those of a simulated year", {
  p <- pareto_rating(xl_large_losses, xl_premium[, c("year", "premium")], threshold = 7.5e5, deductible = 1e6, limit = 4e6, inflation = 0.04, rating_premium = 60e6)
  a <- annual_layer_loss(p, aggregate_deductible = 2e6, aggregate_limit = 8e6)
  expect_equal(a$rate_before, p$rate)
  expect_lt(a$rate, a$rate_before)
  #(the share above each amount that the price is the area of)
  expect_equal(stats::integrate(annual_pareto_losses(p, 60e6)$above, 0, 4e6, rel.tol = 1e-8)$value, p$expected_loss, tolerance = 1e-6)
  p <- pareto_rating(xl_large_losses, xl_premium[, c("year", "premium")], threshold = 7.5e5, deductible = 1e6, limit = 4e6, inflation = 0.04, rating_premium = 60e6, alpha = 1.6)
  a <- annual_layer_loss(p, aggregate_deductible = 2e6, aggregate_limit = 8e6)
  #the same as aggregate_distribution() of the Pareto and its Poisson count
  d <- aggregate_distribution("Poisson", p$expected_count, "Pareto", c(p$alpha, p$threshold), deductible = 1e6, limit = 4e6, reinstatements = 1, aggregate_deductible = 2e6)
  expect_equal(a$expected_loss, d$mean, tolerance = 1e-4)
  expect_equal(a$p_zero, d$p_zero, tolerance = 1e-3)
  set.seed(1)
  n <- 40000
  count <- stats::rpois(n, p$expected_count)
  loss <- p$threshold * stats::runif(sum(count))^(-1 / p$alpha)
  year <- tapply(pmin(pmax(loss - 1e6, 0), 4e6), factor(rep(seq_len(n), count), seq_len(n)), sum, default = 0)
  paid <- pmin(pmax(year - 2e6, 0), 8e6)
  expect_equal(a$expected_loss, mean(paid), tolerance = 0.03)
  expect_equal(a$reinstated, mean(pmin(paid, 4e6)) / 4e6, tolerance = 0.03)
  #an exposure rating: each band's losses, of its curve
  e <- property_exposure_rating(xl_property_profile, 1e6, 4e6, "Y3", loss_ratio = 0.55)
  a <- annual_layer_loss(e, aggregate_deductible = 1e6, aggregate_limit = 8e6)
  curve <- e$curve
  mean_rate <- 1 / mbbefd_slope(0, curve$b, curve$g)
  year <- numeric(n)
  for (i in seq_len(nrow(e$bands))) {
    size <- e$bands$sum_insured[i]
    if (size <= 1e6) next
    #(only those above the deductible, as most are below it)
    reach <- mbbefd_slope(1e6 / size, curve$b, curve$g) * mean_rate
    count <- stats::rpois(n, e$bands$expected_loss[i] / (size * mean_rate) * reach)
    if (sum(count) == 0) next
    u <- stats::runif(sum(count)) * reach
    grid <- seq(1e6 / size, 1, length.out = 4000)
    s <- mbbefd_slope(grid, curve$b, curve$g) * mean_rate
    rate <- ifelse(u < s[4000], 1, stats::approx(rev(s), rev(grid), u, rule = 2, ties = "ordered")$y)
    sums <- tapply(pmin(rate * size - 1e6, 4e6), factor(rep(seq_len(n), count), seq_len(n)), sum, default = 0)
    year <- year + as.numeric(sums)
  }
  expect_equal(mean(year), e$expected_loss, tolerance = 0.03)
  expect_equal(a$expected_loss, mean(pmin(pmax(year - 1e6, 0), 8e6)), tolerance = 0.04)
})

test_that("no terms leave the rate, and the edges are handled", {
  e <- property_exposure_rating(xl_property_profile, 1e6, 4e6, "Y3", loss_ratio = 0.55)
  a <- annual_layer_loss(e)
  expect_equal(a$rate, e$rate)
  expect_equal(a$reinstated, e$expected_loss / 4e6)
  expect_output(print(a), "Annual terms of 4,000,000 xs 1,000,000")
  #a layer that pays its whole cover nearly every year
  busy <- annual_layer_loss(e, aggregate_limit = 8e6, rating_premium = 100 * e$subject_premium)
  expect_equal(busy$expected_loss, 8e6, tolerance = 1e-6)
  #a layer above every sum insured
  none <- annual_layer_loss(property_exposure_rating(xl_property_profile, 1e9, 4e6, "Y3", loss_ratio = 0.55), aggregate_limit = 8e6)
  expect_equal(none$rate, 0)
  expect_equal(none$p_zero, 1)
  #so many losses that the total is Normal
  g <- casualty_exposure_rating(data.frame(policy_limit = 1e6, premium = 1e10), 0, 1e6, "Exponential", 1e-3, loss_ratio = 0.5)
  many <- annual_layer_loss(g, aggregate_deductible = 5e9)
  expect_equal(many$expected_count, 5e6)
  expect_equal(many$expected_loss, sqrt(5e6 * 2 * 1e6) * stats::dnorm(0), tolerance = 0.01)
  expect_error(annual_layer_loss(casualty_exposure_rating(xl_casualty_profile, 0, 1e6, "Riebesell", 0.2, loss_ratio = 0.5), aggregate_limit = 2e6), "give the layer one")
  expect_error(annual_layer_loss(list(rate = 1)), "must be the result of")
})
