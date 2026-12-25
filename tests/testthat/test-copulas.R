three <- function(n, seed = 2) {
  netsimr_local_seed(seed)
  list(a = stats::rnorm(n), b = stats::rnorm(n), c = stats::rnorm(n))
}

test_that("tail dependence is that of the textbook formulas", {
  expect_equal(copula_tail_dependence("gaussian", 0.9)$tail_dependence, 0)
  expect_equal(copula_tail_dependence("t", 0.5, 4)$tail_dependence, 0.2531, tolerance = 1e-3)
  g <- copula_tail_dependence("gumbel", 0.5)
  expect_equal(c(g$tau, g$theta, g$tail_dependence), c(1 / 3, 1.5, 2 - 2^(2 / 3)))
  s <- copula_tail_dependence("survival clayton", c(0, 0.5))
  expect_equal(s$theta, c(0, 1))
  expect_equal(s$tail_dependence, c(0, 0.5))
  expect_error(copula_tail_dependence("gumbel", -0.2), "at least 0")
  expect_error(copula_tail_dependence("t", 1), "below 1")
})

test_that("the draws have the strength asked for and share their worst years", {
  for (copula in c("gumbel", "survival clayton")) {
    p <- simulate_portfolio(three(20000), 0.5, copula, n = 20000, seed = 1)
    some <- 1:3000
    expect_equal(stats::cor(p$losses$a[some], p$losses$b[some], method = "kendall"), 1 / 3, tolerance = 0.12)
    expect_equal(mean(p$dependence$shared_99), p$dependence$tail_dependence[1], tolerance = 0.15)
    # the lines keep their own losses
    expect_equal(sort(p$losses$c), sort(three(20000)$c))
    expect_output(print(p), "copula")
  }
  # less dependent among the good years than the bad ones
  z <- (function() { netsimr_local_seed(3); copula_archimedean("survival clayton", 50000, 2, 1) })()
  expect_gt(mean(z[, 1] > 0.95 & z[, 2] > 0.95), 2 * mean(z[, 1] < 0.05 & z[, 2] < 0.05))
  expect_equal(colMeans(z), c(0.5, 0.5), tolerance = 0.02)
})

test_that("lines with losses in few years do not share the years without any as their worst", {
  netsimr_local_seed(4)
  n <- 20000
  rare <- function(p) ifelse(stats::runif(n) < p, stats::rexp(n), 0)
  p <- simulate_portfolio(list(a = rare(0.005), b = rare(0.01), c = stats::rexp(n)), 0, n = n, seed = 1)
  # (independent lines: 5% and 1%, where the order of the rows gave 80% and more for the first pair)
  expect_equal(p$dependence$shared_95, rep(0.05, 3), tolerance = 0.2)
  expect_lt(max(p$dependence$shared_99), 0.03)
  # and the same rare losses in both lines are shared
  same <- simulate_portfolio(list(a = 1:n, b = 1:n), 0.99999, n = n, seed = 1)
  expect_gt(same$dependence$shared_99, 0.98)
})

test_that("one strength is needed, and a correlation of 0 is independence", {
  R <- matrix(c(1, 0.5, 0.2, 0.5, 1, 0.3, 0.2, 0.3, 1), 3)
  expect_error(simulate_portfolio(three(1000), R, "gumbel", n = 1000), "one strength")
  expect_error(simulate_portfolio(three(1000), -0.1, "survival clayton", n = 1000), "one strength")
  p <- simulate_portfolio(three(5000), 0, "gumbel", n = 5000, seed = 1)
  expect_lt(abs(stats::cor(p$losses$a, p$losses$b)), 0.05)
})

test_that("copulas are compared on the same lines", {
  lines <- list(motor = list(frequency = "Poisson", frequency_params = 50, severity = "LogNormal", severity_params = c(8, 1)),
                property = list(frequency = "Poisson", frequency_params = 5, severity = "LogNormal", severity_params = c(10, 1)))
  cc <- compare_copulas(lines, 0.5, n = 20000, seed = 1)
  expect_identical(cc$summary$copula, c("gaussian", "t", "gumbel", "survival clayton"))
  expect_true(all(diff(cc$summary$tail_dependence) > 0))
  expect_gt(cc$summary$tvar[4], cc$summary$tvar[1])
  expect_equal(unname(colSums(cc$allocation[-1])), rep(1, 4))
  # the Gaussian row is simulate_portfolio()'s own up to the order of its draws
  R <- matrix(c(1, 0.5, 0.2, 0.5, 1, 0.3, 0.2, 0.3, 1), 3)
  some <- compare_copulas(three(2000), R, n = 2000, seed = 1)
  expect_identical(some$summary$copula, c("gaussian", "t"))
  expect_match(some$notes, "one strength")
  expect_output(print(cc), "Tail dependence")
})
