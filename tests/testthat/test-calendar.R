# Years developed by quarter: each origin starts four development periods after the one before
quarterly <- function(origins = 8, n = 32, f = c(rep(1.1, 12), rep(1, n - 13))) {
  cumulative <- 1000 * cumprod(c(1, f))
  out <- t(vapply(seq_len(origins), function(i) ifelse(seq_len(n) <= n - 4 * (i - 1), cumulative, NA), numeric(n)))
  dimnames(out) <- list(2015 + seq_len(origins), seq_len(n))
  out
}

test_that("the step from one origin to the next is found from the latest values", {
  expect_equal(reserving_origin_step(c(10, 9, 8, 7), 10), 1)
  expect_equal(reserving_origin_step(c(32, 28, 24, 20), 32), 4)
  expect_equal(reserving_origin_step(c(30, 28, 24, 20), 32), 4)
  expect_equal(reserving_origin_step(c(40, 40, 36, 32), 40), 4)
  #a year without a claim in its last periods, a rectangle, and one origin
  expect_equal(reserving_origin_step(c(4, 3, 1), 4), 1)
  expect_equal(reserving_origin_step(c(5, 5, 5), 5), 1)
  expect_equal(reserving_origin_step(5, 5), 1)
  #by year, the calendar is the diagonals
  calendar <- reserving_calendar(4:1, 4)
  expect_equal(calendar$cell, row(diag(4)) + col(diag(4)) - 1)
  expect_equal(calendar$newest, 4)
})

test_that("as_triangle leaves the future of years developed by quarter empty", {
  tri <- quarterly()
  incremental <- cbind(tri[, 1], t(apply(tri, 1, diff)))
  long <- data.frame(origin = rownames(tri)[row(tri)], development = as.vector(col(tri)), value = as.vector(incremental))
  long <- long[!is.na(long$value), ]
  latest <- 32 - 4 * (0:7)
  expect_equal(unname(rowSums(!is.na(as_triangle(long, cumulative = FALSE)))), latest)
  expect_equal(unname(as_triangle(long, cumulative = FALSE)), unname(tri))
  long$value <- as.vector(tri)[!is.na(as.vector(tri))]
  expect_equal(unname(as_triangle(long)), unname(tri))
  #a cell without claims in the past is still 0, and a wide file reads the same
  first <- incremental
  first[1, 32] <- NA
  wide <- data.frame(origin = rownames(tri), first, check.names = FALSE)
  expect_equal(unname(rowSums(!is.na(as_triangle(wide, development = NULL, value = NULL, cumulative = FALSE)))), latest)
})

test_that("the methods that follow the calendar take years developed by quarter", {
  tri <- quarterly()
  factors <- chain_ladder(tri, periods = 4)$factors
  expect_equal(unname(factors[1:12]), rep(1.1, 12))
  compared <- actual_vs_expected(tri)
  expect_equal(nrow(compared$by_origin), 8)
  expect_false(anyNA(compared$by_origin$actual))
  #a cut takes the same time from every origin
  expect_equal(unname(rowSums(!is.na(reserving_cut_triangle(tri, 4)))), 32 - 4 * (1:7))
  noise <- withr::with_seed(1, quarterly() * matrix(exp(stats::rnorm(256, sd = 0.02)), 8))
  expect_false(anyNA(backtest_development(noise)$cells$actual))
  #payments of 1,000 a quarter at the prices of the time, with no inflation left once restated
  latest <- rowSums(!is.na(tri))
  calendar <- reserving_calendar(latest, ncol(tri))
  payments <- 1000 * 1.02^(calendar$cell - calendar$newest)
  C <- t(apply(ifelse(is.na(tri), NA, payments), 1, cumsum))
  restated <- reserving_restate(C, latest, 0.02)$triangle
  expect_equal(unname(restated[1, 1:3]), c(1000, 2000, 3000))
  expect_equal(unname(restated[8, 1:4]), c(1000, 2000, 3000, 4000))
})

test_that("the inflation chain ladder finds the exact reserve of years developed by quarter", {
  #payments of 1,000 a quarter at the prices of the time, with 2% inflation a quarter before and after
  cell <- outer(4 * (0:7), 1:32, `+`)
  payments <- 1000 * 1.02^(cell - 32)
  payments[cell > 32] <- NA
  x <- inflation_adjusted_chain_ladder(t(apply(payments, 1, cumsum)), past = 0.02, future = 0.02)
  expect_equal(x$by_origin$ibnr, vapply(4 * (0:7), function(k) sum(1000 * 1.02^seq_len(k)), numeric(1)))
})
