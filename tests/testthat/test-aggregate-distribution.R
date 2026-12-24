test_that("the exact distribution has the exact mean and agrees with known cases", {
  a <- aggregate_distribution("Poisson", 3, "LogNormal", c(8, 1.5), deductible = 20000, limit = 50000)
  expect_equal(a$check[["mean"]], a$check[["exact"]], tolerance = 1e-6)
  expect_equal(round(a$mean, 1), 6352.7)
  expect_equal(sum(a$distribution$probability), 1)
  expect_equal(a$p_zero, exp(-3 * stats::plnorm(20000, 8, 1.5, lower.tail = FALSE)))

  # seven gamma claims add up to a gamma
  g <- aggregate_distribution("Fixed_number_of_Counts", 7, "Gamma", c(2, 100))
  expect_equal(unname(quantile(g, c(0.5, 0.9, 0.99))), stats::qgamma(c(0.5, 0.9, 0.99), 14, scale = 100), tolerance = 1e-3)
  tail <- stats::integrate(function(x) x * stats::dgamma(x, 14, scale = 100), stats::qgamma(0.99, 14, scale = 100), Inf)$value / 0.01
  expect_equal(aggregate_tvar(g, 0.99), tail, tolerance = 1e-4)

  # Poisson and exponential
  e <- aggregate_distribution("Poisson", 10, "Exponential", 0.001)
  q <- quantile(e, 0.995)
  expect_equal(sum(stats::dpois(0:200, 10) * c(1, stats::pgamma(q, 1:200, 0.001))), 0.995, tolerance = 1e-4)
})

test_that("every claim count's generating function gives its mean and its years without a claim", {
  cases <- list(Poisson = 4, Negative_Binomial = c(2, 3), Binomial = c(10, 0.1), Zero_Inflated_Poisson = c(5, 0.3),
                Zero_Inflated_Negative_Binomial = c(2, 3, 0.3), Fixed_number_of_Counts = 3)
  zero <- c(exp(-4), 4^-2, 0.9^10, 0.3 + 0.7 * exp(-5), 0.3 + 0.7 * 4^-2, 0)
  for (i in seq_along(cases)) {
    a <- aggregate_distribution(names(cases)[i], cases[[i]], "Gamma", c(2, 500))
    expect_equal(a$mean, a$check[["exact"]], tolerance = 1e-4, info = names(cases)[i])
    expect_equal(a$p_zero, zero[i], info = names(cases)[i])
  }
})

test_that("the annual terms agree with a simulation", {
  a <- aggregate_distribution("Negative_Binomial", c(2, 3), "Pareto", c(1.5, 1000), deductible = 5000, limit = 10000,
                              reinstatements = 1, aggregate_deductible = 5000)
  s <- simulate_claims(1e5, "Negative_Binomial", c(2, 3), "Pareto", c(1.5, 1000), eel_layer = "limited", eel_deductible = 5000,
                       eel_limit = 10000, seed = 1)$total_claims
  s <- pmin(pmax(s - 5000, 0), 20000)
  expect_lt(abs(a$mean - mean(s)), 4 * stats::sd(s) / sqrt(1e5))
  expect_lt(abs(a$p_zero - mean(s == 0)), 0.006)
  expect_lte(max(a$distribution$amount), 20000)
})

test_that("a heavy tail is reported in the check, and wrong inputs are refused", {
  heavy <- aggregate_distribution("Poisson", 5, "Pareto", c(1.5, 1000))
  expect_equal(heavy$check[["exact"]], 15000, tolerance = 1e-3)
  expect_lt(heavy$check[["mean"]], 15000)
  expect_identical(aggregate_distribution("Poisson", 5, "Pareto", c(0.9, 1000))$check[["exact"]], Inf)
  capped <- aggregate_distribution("Poisson", 5, "Pareto", c(0.9, 1000), severity_cap = 1e5)
  expect_equal(capped$check[["mean"]], capped$check[["exact"]], tolerance = 1e-5)
  expect_equal(aggregate_distribution("Poisson", 0.01, "Gamma", c(1, 1), deductible = 1e6, limit = 10)$mean, 0)
  expect_error(aggregate_distribution("Poisson", 5, "Normal", c(100, 10)), "Normal")
  expect_error(aggregate_distribution("Poisson", 5, "Gamma", c(2, 10), reinstatements = 1), "need a limit")
  expect_error(aggregate_distribution("Poisson", 5, "Gamma", c(2, 10), limit = 10, reinstatements = 1.5), "whole number")
  expect_error(quantile(heavy, 1.2), "from 0 to 1")
  expect_error(aggregate_tvar(1), "aggregate_distribution")
  expect_output(print(heavy), "Years without a loss")
})
