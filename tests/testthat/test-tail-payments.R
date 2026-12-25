#When a tail is paid, for claims inflation and discounting

#A triangle whose development in today's money follows an exponential curve exactly, with 5% inflation to
#the latest diagonal and 8% after, and what is left to pay
exact_tail <- function(origins = 10, periods = 100) {
  growth <- c(1, cumprod(1 + exp(0.2 - 0.45 * seq_len(origins - 1 + periods))))
  real <- diff(c(0, growth))
  calendar <- outer(seq_len(origins), seq_along(real), `+`) - 1
  paid <- 1e6 * real[col(calendar)] * ifelse(calendar <= origins, 1.05^(calendar - 1), 1.05^(origins - 1) * 1.08^(calendar - origins))
  dim(paid) <- dim(calendar)
  C <- t(apply(paid[, seq_len(origins)], 1, cumsum))
  C[calendar[, seq_len(origins)] > origins] <- NA
  dimnames(C) <- list(2001:2010, seq_len(origins))
  list(triangle = C, reserve = sum(paid[calendar > origins]), by_period = as.vector(tapply(paid, calendar - origins, sum)[-seq_len(origins)]))
}

test_that("a tail paid as its curve falls gives the reserve that is needed", {
  x <- exact_tail()
  r <- inflation_adjusted_chain_ladder(x$triangle, 0.05, 0.08, tail = "exponential")
  expect_equal(r$total[["ibnr"]], x$reserve, tolerance = 1e-4)
  expect_length(r$notes, 0)
  # all of it in the next period leaves its later inflation out
  expect_lt(inflation_adjusted_chain_ladder(x$triangle, 0.05, 0.08, tail = "exponential", tail_payments = 1)$total[["ibnr"]], 0.985 * x$reserve)
  # the average cost methods, with a claim number that is known at once
  counts <- replace(x$triangle, !is.na(x$triangle), 50)
  for (method in c("payments per claim", "average cost")) {
    a <- average_cost_reserve(counts, x$triangle, method, past = 0.05, future = 0.08, tail = r$chain_ladder$tail)
    expect_equal(a$total[["ibnr"]], x$reserve, tolerance = 1e-4, label = method)
  }
  # and the discounting pays the same periods
  payments <- discount_reserves(inflation_adjusted_chain_ladder(x$triangle, 0.05, tail = "exponential")$chain_ladder, 0.03)$cash_flows$payments
  today <- exact_tail()$by_period / 1.08^seq_along(x$by_period)
  expect_equal(payments[1:12], today[1:12], tolerance = 1e-4)
})

test_that("the shares of a tail sum to 1 and follow the curve, an entered factor or the choice", {
  for (tail in list("exponential", "inverse power", "bondy", 1.05, 0.98)) {
    shares <- reserving_tail_shares(chain_ladder(taylor_ashe_triangle, tail = tail))
    expect_equal(sum(shares), 1)
    expect_true(all(shares > 0))
    expect_gt(length(shares), 5)
  }
  cl <- chain_ladder(taylor_ashe_triangle, tail = "exponential", tail_periods = 4)
  f <- cl$tail_curve$fitted(10:13)
  expect_equal(reserving_tail_shares(cl), c(f[1] - 1, f[1] * (f[2] - 1), f[1] * f[2] * (f[3] - 1), prod(f[1:3]) * (f[4] - 1)) / (prod(f) - 1))
  expect_identical(reserving_tail_shares(chain_ladder(taylor_ashe_triangle)), 1)
  expect_equal(reserving_tail_shares(cl, 4), rep(0.25, 4))
  expect_equal(reserving_tail_shares(cl, c(0.7, 0.3)), c(0.7, 0.3))
  for (bad in list(0, 1.5, Inf, c(0.5, 0.6), c(1.5, -0.5), "a", numeric(0))) {
    expect_error(inflation_adjusted_chain_ladder(raa_triangle, 0.05, tail = 1.05, tail_payments = bad), "tail_payments must be a whole number of at least 1")
  }
})

test_that("inflation that makes the payments of a tail grow is told, with the reserve of a tail paid at once", {
  expect_warning(r <- inflation_adjusted_chain_ladder(taylor_ashe_triangle, 0.05, 0.05, tail = "inverse power"), "grow again with time")
  at_once <- inflation_adjusted_chain_ladder(taylor_ashe_triangle, 0.05, 0.05, tail = "inverse power", tail_payments = 1)
  expect_match(r$notes, netsimr_amount(at_once$total[["ibnr"]]), fixed = TRUE)
  expect_match(r$notes, netsimr_amount(r$total[["ibnr"]]), fixed = TRUE)
  expect_no_warning(inflation_adjusted_chain_ladder(taylor_ashe_triangle, 0.05, 0, tail = "inverse power"))
  expect_no_warning(inflation_adjusted_chain_ladder(taylor_ashe_triangle, 0.05, 0.05, tail = "inverse power", tail_payments = 10))
})

test_that("a long tail's table has one row for its last periods", {
  d <- discount_reserves(taylor_ashe_triangle, 0.03, tail = "inverse power")$cash_flows
  short <- rsv_first_periods(d, c("payments", "present_value"))
  expect_equal(nrow(short), 31)
  expect_identical(short$period[31], paste("31 to", nrow(d)))
  expect_equal(colSums(short[c("payments", "present_value")]), colSums(d[c("payments", "present_value")]))
  expect_true(is.na(short$term[31]))
  expect_identical(rsv_first_periods(d[1:31, ], "payments"), d[1:31, ])
})

test_that("a settings file of before the choice has the tail paid as it was, and is the same work", {
  expect_identical(rsv_without_unused(list(tail_method = "factor", tail_payment = "even", tail_payment_periods = 1)), list(tail_method = "factor"))
  expect_identical(rsv_without_unused(list(tail_method = "none", tail_payment = "curve", tail_payment_periods = 5)), list(tail_method = "none"))
  expect_named(rsv_without_unused(list(tail_method = "factor", tail_payment = "curve", tail_payment_periods = 1)),
               c("tail_method", "tail_payment", "tail_payment_periods"))
})
