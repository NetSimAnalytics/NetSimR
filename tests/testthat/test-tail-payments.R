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
    expect_identical(attr(shares, "curve"), "falling")
    expect_true(all(shares > 0))
    expect_gt(length(shares), 5)
  }
  cl <- chain_ladder(taylor_ashe_triangle, tail = "exponential", tail_periods = 4)
  f <- cl$tail_curve$fitted(10:13)
  expect_equal(as.vector(reserving_tail_shares(cl)), c(f[1] - 1, f[1] * (f[2] - 1), f[1] * f[2] * (f[3] - 1), prod(f[1:3]) * (f[4] - 1)) / (prod(f) - 1))
  expect_identical(reserving_tail_shares(chain_ladder(taylor_ashe_triangle)), 1)
  expect_equal(reserving_tail_shares(cl, 4), rep(0.25, 4))
  expect_equal(reserving_tail_shares(cl, c(0.7, 0.3)), c(0.7, 0.3))
  # always along the curve, and shares given again as they are
  always <- reserving_tail_shares(cl, "curve")
  expect_identical(attr(always, "curve"), "always")
  expect_equal(as.vector(always), as.vector(reserving_tail_shares(cl)))
  expect_equal(reserving_tail_shares(NULL, always), always)
  expect_identical(discount_reserves(cl, 0.03, tail_periods = "curve")$total, discount_reserves(cl, 0.03)$total)
  for (bad in list(0, 1.5, Inf, c(0.5, 0.6), c(1.5, -0.5), "a", numeric(0))) {
    expect_error(inflation_adjusted_chain_ladder(raa_triangle, 0.05, tail = 1.05, tail_payments = bad), "tail_payments must be a whole number of at least 1")
  }
})

test_that("a tail whose payments inflation would make grow is paid at once, with a warning, unless its curve is always followed", {
  inflated <- function(future = 0.05, ...) inflation_adjusted_chain_ladder(taylor_ashe_triangle, 0.05, future, tail = "inverse power", ...)
  expect_warning(r <- inflated(), "would grow with time. The tail is therefore paid in the period after")
  expect_warning(always <- inflated(tail_payments = "curve"), "they grow with time")
  expect_no_warning(at_once <- inflated(tail_payments = 1))
  expect_equal(r$by_origin, at_once$by_origin)
  expect_equal(r$total, at_once$total)
  expect_identical(r$tail_payments, 1)
  expect_gt(always$total[["ibnr"]], 2 * r$total[["ibnr"]])
  expect_gt(length(always$tail_payments), 50)
  for (notes in list(r$notes, always$notes)) for (x in list(at_once, always)) {
    expect_match(notes, netsimr_amount(x$total[["ibnr"]]), fixed = TRUE)
  }
  # the choice of the user is kept, and a curve whose payments fall, also after a year of high inflation
  expect_no_warning(inflated(tail_payments = 10))
  expect_no_warning(none <- inflated(0))
  expect_gt(length(none$tail_payments), 50)
  expect_no_warning(falls <- inflation_adjusted_chain_ladder(taylor_ashe_triangle, 0.05, c(rep(0.02, 10), 5, 0.02), tail = "exponential"))
  expect_gt(length(falls$tail_payments), 5)
  # the average cost methods, with the shares of another chain ladder
  counts <- replace(taylor_ashe_triangle, !is.na(taylor_ashe_triangle), 50)
  cost <- function(payments) {
    average_cost_reserve(counts, taylor_ashe_triangle, past = 0.05, tail = r$chain_ladder$tail, tail_payments = payments)
  }
  expect_warning(a <- cost(reserving_tail_shares(r$chain_ladder)), "would grow with time")
  expect_equal(a$total, cost(1)$total)
  expect_identical(a$tail_payments, 1)
  expect_warning(b <- cost(reserving_tail_shares(r$chain_ladder, "curve")), "they grow with time")
  expect_gt(b$total[["ibnr"]], 2 * a$total[["ibnr"]])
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
