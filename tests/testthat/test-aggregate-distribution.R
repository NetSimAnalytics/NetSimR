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
  #a tail just light enough for a mean has a finite one
  expect_equal(aggregate_distribution("Poisson", 5, "Pareto", c(1.1, 1000))$check[["exact"]], 5 * 11000, tolerance = 1e-3)
  expect_output(print(aggregate_distribution("Poisson", 5, "Pareto", c(1.1, 1000))), "the exact mean is 55,000", fixed = TRUE)
  expect_output(print(aggregate_distribution("Poisson", 5, "Pareto", c(0.9, 1000))), "the exact mean is infinite", fixed = TRUE)
  expect_false(any(grepl("exact", utils::capture.output(print(heavy)))))
  expect_length(quantile(heavy, numeric(0)), 0)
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

test_that("a layer that few claims reach keeps its busy years", {
  #the exact mean and standard deviation of a Poisson year: the count times the first two moments of
  #what a claim costs the layer
  first <- function(d, l) lnorm_capped_mean(d + l, 9, 1.2) - lnorm_capped_mean(d, 9, 1.2)
  second <- function(d, l) stats::integrate(function(y) 2 * y * plnorm(d + y, 9, 1.2, lower.tail = FALSE), 0, l, rel.tol = 1e-9)$value
  for (claims in c(20, 1000, 20000)) for (d in c(2e4, 1e5, 3e5)) {
    x <- aggregate_distribution("Poisson", claims, "LogNormal", c(9, 1.2), deductible = d, limit = 4e5)
    expect_equal(x$mean, claims * first(d, 4e5), tolerance = 1e-3, label = paste("the mean of", claims, "claims above", d))
    expect_equal(x$sd, sqrt(claims * second(d, 4e5)), tolerance = 5e-3, label = paste("the sd of", claims, "claims above", d))
    expect_equal(unname(x$check[["mean"]] / x$check[["exact"]]), 1, tolerance = 1e-4)
  }
  #a deductible that no limit follows has the same range
  x <- aggregate_distribution("Poisson", 1000, "Pareto", c(3, 1e4), deductible = 5e4)
  expect_equal(x$mean, 1000 * (1e4 / 5e4)^3 * 5e4 / 2, tolerance = 5e-3)
})

test_that("the percentiles of a high layer agree with a simulation, with its reinstatements", {
  skip_slow_on_cran()
  set.seed(1)
  years <- 1e5
  for (severity in list(list("LogNormal", c(11, 1.5)), list("Pareto", c(2, 1e5)))) {
    number <- rpois(years, 200)
    claims <- if (severity[[1]] == "LogNormal") rlnorm(sum(number), 11, 1.5) else 1e5 * runif(sum(number))^(-1 / 2)
    year <- rep(seq_len(years), number)
    in_layer <- pmin(pmax(claims - 5e6, 0), 5e6)
    total <- numeric(years)
    sums <- rowsum(in_layer[in_layer > 0], year[in_layer > 0])
    total[as.integer(rownames(sums))] <- sums
    total <- pmin(total, 2 * 5e6)
    x <- aggregate_distribution("Poisson", 200, severity[[1]], severity[[2]], deductible = 5e6, limit = 5e6, reinstatements = 1)
    expect_equal(x$mean, mean(total), tolerance = 0.02, label = severity[[1]])
    #(as the years beyond an amount, which do not jump where the losses do)
    for (amount in c(1e6, 4e6, 6e6, 8e6)) {
      exact <- sum(x$distribution$probability[x$distribution$amount > amount])
      expect_lt(abs(exact - mean(total > amount)), 4 * sqrt(exact / years) + 1e-4)
    }
  }
})

test_that("more claims than the grid can hold are refused in words", {
  expect_error(aggregate_distribution("Poisson", 1e9, "LogNormal", c(9, 1.2), deductible = 1e5, limit = 4e5), "claims a year reach the layer")
  expect_error(aggregate_distribution("Negative Binomial", c(1e6, 2), "LogNormal", c(9, 1.2)), "50,000")
  #the claims that count are those in the layer
  expect_silent(aggregate_distribution("Poisson", 1e6, "Pareto", c(2, 1e4), deductible = 1e6, limit = 1e6))
})

test_that("a year of exactly the annual deductible is a year without a loss", {
  # the deductible is one limit, which a claim of the whole limit fills exactly: no loss when no claim
  # reaches the layer, one does, or several that together stay within the deductible
  layer <- aggregate_distribution("Poisson", 0.5, "Pareto", c(1.2, 5e5), deductible = 1e6, limit = 1e6, aggregate_deductible = 1e6)
  # (two within it by integration, and three or more add at most the last term)
  s <- function(x) (5e5 / x)^1.2
  reach <- 0.5 * s(1e6)
  within <- stats::integrate(function(y) 1.2 / (1e6 + y) * (1 - s(2e6 - y) / s(1e6)) * s(1e6 + y) / s(1e6), 0, 1e6)$value
  expect_gt(layer$p_zero, exp(-reach) * (1 + reach + reach^2 / 2 * within))
  expect_lt(layer$p_zero, exp(-reach) * (1 + reach + reach^2 / 2 * within + reach^3 / 6))
  expect_equal(layer$p_zero, layer$distribution$probability[1])
  expect_gt(layer$distribution$amount[2], 1)
})

test_that("claims of one size give the totals of the claim count", {
  year <- aggregate_distribution("Poisson", 3, "Fixed_Severity", 1000)
  p <- c(0.5, 0.9, 0.99)
  expect_equal(unname(quantile(year, p)), 1000 * stats::qpois(p, 3))
  expect_equal(year$sd, 1000 * sqrt(3), tolerance = 1e-6)
  # half of each claim is ceded, and three of them are the annual deductible
  layer <- aggregate_distribution("Negative_Binomial", c(0.5, 4), "Fixed_Severity", 1000, deductible = 500, aggregate_deductible = 1500)
  expect_equal(layer$p_zero, stats::pnbinom(3, 0.5, 1 / 5), tolerance = 1e-6)
  # a claim at the severity cap is at the cap, not shared with the step below it
  capped <- aggregate_distribution("Fixed_number_of_Counts", 2, "Pareto", c(1, 100), severity_cap = 200)
  expect_equal(utils::tail(capped$distribution$probability[capped$distribution$probability > 1e-9], 1), 0.25, tolerance = 1e-3)
  expect_equal(capped$check[["exact"]], 2 * ParetoCappedMean(200, 100, 1), tolerance = 1e-6)
})

test_that("a heavy tail or a very high limit does not leave the steps too coarse for the usual claims", {
  p <- c(0.5, 0.9, 0.99, 0.995)
  # one claim a year, so that the percentiles are those of the claim
  one <- aggregate_distribution("Fixed_number_of_Counts", 1, "Pareto", c(1, 1000))
  expect_equal(unname(quantile(one, p)), 1000 / (1 - p), tolerance = 0.03)
  # a limit that no claim reaches is no limit
  open <- aggregate_distribution("Poisson", 3, "LogNormal", c(8, 1))
  high <- aggregate_distribution("Poisson", 3, "LogNormal", c(8, 1), limit = 1e12)
  expect_equal(quantile(high, p), quantile(open, p), tolerance = 0.01)
  expect_equal(high$mean, 3 * exp(8.5), tolerance = 1e-4)
  expect_equal(high$check[["exact"]], 3 * exp(8.5), tolerance = 1e-4)
  # a layer above the claims' cap pays nothing
  expect_equal(aggregate_distribution("Poisson", 3, "LogNormal", c(8, 1), severity_cap = 1000, deductible = 1000)$mean, 0)
  # an ordinary grid keeps its points, and the points asked for are the points used
  expect_equal(nrow(open$distribution), 2^16)
  expect_equal(nrow(aggregate_distribution("Poisson", 3, "Pareto", c(1.1, 1000), points = 2^12)$distribution), 2^12)
})

test_that("the standard deviation is right with many claims a year", {
  for (n in c(20000, 49000)) {
    exact <- sqrt(n * exp(2 * 8 + 2 * 1^2))
    expect_equal(aggregate_distribution("Poisson", n, "LogNormal", c(8, 1))$sd / exact, 1, tolerance = 0.006)
  }
})
