#the capital of a portfolio shared between its lines by each method

allocation_example <- function() {
  lines <- list(motor = list(frequency = "Poisson", frequency_params = 50, severity = "LogNormal", severity_params = c(8, 1)),
                property = list(frequency = "Poisson", frequency_params = 5, severity = "Pareto", severity_params = c(1.8, 20000)),
                liability = list(frequency = "Poisson", frequency_params = 8, severity = "LogNormal", severity_params = c(9, 1.5)))
  simulate_portfolio(lines, correlation = 0.3, n = 10000, seed = 1)
}

test_that("every method's amounts add up to the capital, and Euler's is the portfolio's own", {
  p <- allocation_example()
  s <- p$summary
  a <- allocate_capital(p)
  expect_equal(a$capital, s$tvar[4])
  expect_equal(a$amounts$stand_alone[1:3], s$tvar[1:3])
  expect_equal(a$amounts$euler, s$capital)
  for (method in a$methods) expect_equal(sum(a$amounts[[method]][1:3]), a$capital, info = method)
  expect_equal(a$shares$shapley, a$amounts$shapley / a$capital)
  losses <- p$losses[1:3]
  means <- colMeans(losses)
  expect_equal(a$amounts$covariance[1], means[[1]] + stats::cov(losses$motor, p$losses$total) / stats::var(p$losses$total) * (a$capital - sum(means)))
  tvar <- function(x) mean(sort(x, decreasing = TRUE)[1:50])
  last_in <- vapply(losses, function(x) tvar(p$losses$total) - tvar(p$losses$total - x), 1)
  expect_equal(a$marginal_sum, sum(last_in))
  expect_equal(a$amounts$marginal[1:3], unname(last_in) * a$capital / sum(last_in))
  #the Shapley value by its definition, over the six orders
  orders <- list(1:3, c(1, 3, 2), c(2, 1, 3), c(2, 3, 1), 3:1, c(3, 1, 2))
  added <- Reduce(`+`, lapply(orders, function(o) {
    level <- c(0, vapply(1:3, function(i) tvar(rowSums(losses[o[1:i]])), 1))
    diff(level)[order(o)]
  })) / 6
  expect_equal(a$amounts$shapley[1:3], added)
  expect_output(print(a), "Shapley")
})

test_that("known cases have the allocations they must", {
  #lines that move together share by size, whatever the method
  x <- seq_len(1000)
  same <- allocate_capital(data.frame(a = x, b = 3 * x), level = 0.99)
  for (method in same$methods) expect_equal(same$shares[[method]][1:2], c(0.25, 0.75), info = method)
  #a hedge takes capital away by the methods that see it, and in proportion it does not
  hedge <- allocate_capital(data.frame(a = x, b = -0.5 * x + 600), level = 0.99)
  expect_lt(hedge$shares$euler[2], 0.2)
  expect_gt(hedge$shares$proportional[2], 0.3)
  #the VaR, whose Euler allocation is of the years around it
  v <- allocate_capital(allocation_example(), "var")
  expect_equal(v$capital, stats::quantile(allocation_example()$losses$total, 0.995, names = FALSE))
  expect_equal(sum(v$amounts$euler[1:3]), v$capital)
  expect_lt(max(abs(v$shares$euler[1:3] - allocate_capital(allocation_example())$shares$euler[1:3])), 0.2)
  expect_error(allocate_capital(data.frame(a = 1:3)), "column per line")
  expect_error(allocate_capital(data.frame(a = 1:3, total = 1:3)), "none can be 'total'")
  many <- as.data.frame(matrix(stats::runif(13 * 100), 100))
  expect_error(allocate_capital(many), "at most 12 lines")
  expect_length(allocate_capital(many, methods = "euler")$amounts$line, 14)
})

test_that("the tool shows the methods beside each other, and leaves Shapley out where it would take long", {
  p <- allocation_example()
  expect_null(pfo_allocation(p)$left_out)
  p$n <- 1e8
  long <- pfo_allocation(p)
  expect_false("shapley" %in% long$methods)
  expect_match(paste(pfo_allocation_table(long)$note, collapse = " "), "Shapley method is left out")
  file <- tempfile(fileext = ".html")
  on.exit(unlink(file), add = TRUE)
  p <- allocation_example()
  spec <- list(lines = as.list(p$losses[1:3]), copula = "gaussian", source = "book.csv", seed = 1)
  write_portfolio_report(file, p, spec, allocation = pfo_allocation(p, "var"))
  html <- paste(readLines(file, warn = FALSE, encoding = "UTF-8"), collapse = " ")
  expect_match(html, "The capital shared by other methods")
  expect_match(html, "around the VaR")
})

test_that("the Shapley values are those of every order the lines can join in", {
  set.seed(1)
  m <- matrix(stats::rlnorm(4 * 200, 5), ncol = 4)
  risk <- function(x) max(x) + stats::sd(x)
  orders <- unique(t(replicate(400, sample(4))))
  expect_identical(nrow(orders), 24L)
  added <- apply(orders, 1, function(o) {
    value <- c(0, vapply(1:4, function(j) risk(rowSums(m[, o[1:j], drop = FALSE])), numeric(1)))
    diff(value)[order(o)]
  })
  expect_equal(allocation_shapley(m, risk), rowMeans(added))
})
