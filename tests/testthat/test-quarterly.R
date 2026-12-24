# Every reserving method on years developed by quarter: on a triangle whose answer is exact, on the
# example data, whose true reserve is known, and in NetReserve

quarterly_example <- function(value) {
  as_triangle(simulated_quarterly_claims, "accident_year", "development_quarter", value, cumulative = FALSE)
}
quarterly_premium <- unique(simulated_quarterly_claims[c("accident_year", "earned_premium")])$earned_premium
true_reserve <- 6043904

#each origin follows one pattern, so that its ultimate is known
latest <- 32 - 4 * (0:7)
past <- function(x) {
  x[outer(4 * (0:7), 1:32, `+`) > 32] <- NA
  dimnames(x) <- list(2018:2025, 1:32)
  x
}
to_ultimate <- function(ultimate, share) outer(ultimate, share / share[32])
ultimate <- 1e6 * 1.05^(0:7)
exact_paid <- past(to_ultimate(ultimate, 1 - exp(-(1:32) / 5)))
exact_incurred <- past(to_ultimate(ultimate, 1 - exp(-(1:32) / 2)))
exact_counts <- past(to_ultimate(100 * 1.02^(0:7), 1 - exp(-(1:32) / 1.5)))
exact_settled <- past(to_ultimate(100 * 1.02^(0:7), 1 - exp(-(1:32) / 5)))
exact_reserve <- ultimate - exact_paid[cbind(1:8, latest)]

test_that("the example has eight years developed by quarter, and the reserve its help gives", {
  paid <- quarterly_example("paid")
  expect_equal(unname(rowSums(!is.na(paid))), latest)
  expect_identical(is.na(paid), is.na(quarterly_example("incurred")))
  expect_identical(is.na(paid), is.na(quarterly_example("claims")))
  expect_equal(nrow(simulated_quarterly_claims), 144)
  true <- c(2597753, 2497620, 2985881, 3382681, 2829977, 3291141, 3087424, 3566431)
  expect_equal(sum(true) - sum(simulated_quarterly_claims$paid), true_reserve, tolerance = 1e-6)
})

test_that("the chain ladder and the methods with premiums are exact", {
  for (average in c("volume", "simple", "regression")) for (periods in list(NULL, 5)) {
    x <- suppressWarnings(chain_ladder(exact_paid, average = average, periods = periods))
    expect_equal(x$by_origin$ibnr, unname(exact_reserve), label = paste(average, periods))
  }
  premium <- ultimate / 0.7
  expect_equal(bornhuetter_ferguson(exact_paid, premium, 0.7)$by_origin$ibnr, unname(exact_reserve))
  expect_equal(bornhuetter_ferguson(exact_paid, premium, 0.7, iterations = 2)$by_origin$ibnr, unname(exact_reserve))
  for (decay in c(1, 0.8)) expect_equal(cape_cod(exact_paid, premium, decay = decay)$by_origin$ibnr, unname(exact_reserve))
})

test_that("the methods with paid and incurred claims, or claim counts, are exact", {
  munich <- munich_chain_ladder(exact_paid, exact_incurred)$by_origin
  expect_equal(munich$ultimate_paid, ultimate, tolerance = 1e-3)
  expect_equal(munich$ultimate_incurred, ultimate, tolerance = 1e-3)
  expect_equal(case_outstanding(exact_paid, exact_incurred)$by_origin$ultimate, ultimate, tolerance = 1e-6)
  #the same strength of case estimates and speed of settlement in every year: nothing to adjust
  adjusted <- berquist_sherman(exact_paid, exact_incurred, exact_counts, exact_settled, trend = 1.05 / 1.02 - 1)
  expect_equal(unname(adjusted$paid), unname(exact_paid), tolerance = 1e-6)
  expect_equal(unname(adjusted$incurred), unname(exact_incurred), tolerance = 1e-6)
  #payments per claim that rise by 2% a quarter
  number <- 100 * 1.02^(0:7)
  payment <- outer(number, diff(c(0, 1 - exp(-(1:32) / 5)))) * 1000 * 1.02^(outer(4 * (0:7), 1:32, `+`) - 32)
  amounts <- past(t(apply(payment, 1, cumsum)))
  needed <- rowSums(payment) - amounts[cbind(1:8, latest)]
  counts <- past(outer(number, rep(1, 32)))
  for (method in c("payments per claim", "average cost")) {
    expect_equal(average_cost_reserve(counts, amounts, method, past = 0.02)$by_origin$ibnr, unname(needed), label = method)
  }
  expect_equal(inflation_adjusted_chain_ladder(amounts, past = 0.02)$by_origin$ibnr, unname(needed))
})

test_that("Clark's curves allow for the part of a year that has passed", {
  #claims spread evenly over the year: a share of them, at their average age, in its first quarters
  quarter <- 1:32
  for (curve in c("loglogistic", "weibull")) {
    share <- function(age) if (curve == "weibull") 1 - exp(-(age / 7)^1.4) else age^1.4 / (age^1.4 + 7^1.4)
    developed <- ifelse(quarter <= 4, quarter / 4 * share(quarter / 2), share(quarter - 2))
    triangle <- past(outer(ultimate, developed))
    needed <- ultimate * (1 - developed[latest])
    for (method in c("ldf", "cape cod")) {
      x <- clark_growth(triangle, curve, premium = ultimate / 0.7, method = method)
      expect_equal(unname(x$parameters[c("omega", "theta")]), c(1.4, 7), tolerance = 1e-4)
      expect_equal(x$by_origin$ibnr, needed, tolerance = 1e-4)
    }
    expect_equal(x$growth(c(2, 4, 20)), developed[c(2, 4, 20)], tolerance = 1e-4)
  }
  #the example's reserve is near that of the same claims by year, whose fit agrees with other software
  paid <- quarterly_example("paid")
  yearly <- paid[, 4 * (1:8)]
  colnames(yearly) <- 1:8
  for (curve in c("loglogistic", "weibull")) {
    expect_equal(clark_growth(paid, curve)$total[["ibnr"]], clark_growth(yearly, curve)$total[["ibnr"]], tolerance = 0.02)
  }
  #a year without claims does not change how long the others are
  empty <- rbind(paid, `2026` = NA)[1:8, ]
  empty[4, !is.na(empty[4, ])] <- 0
  x <- clark_growth(empty, "weibull")
  expect_equal(x$by_origin$ibnr[4], 0)
  expect_equal(x$total[["ibnr"]], clark_growth_fit(paid[-4, ], "weibull", NULL, "ldf", Inf, 0.5, step = 4)$total[["ibnr"]])
})

test_that("Clark's exposure is that of policies written over a year, by numerical integration", {
  #a year's policies written evenly, each with its claims spread evenly over a year: the share of the
  #claims that have happened by u years, and the time since their average date
  happened <- function(u) stats::integrate(function(w) pmin(pmax(u - w, 0), 1), 0, 1, subdivisions = 1000)$value
  for (u in c(0.25, 0.5, 1, 1.25, 1.75, 2, 3)) {
    claims_at <- function(v) ifelse(v < 1, v, 2 - v)
    age <- stats::integrate(function(v) (u - v) * claims_at(v), 0, min(u, 2), subdivisions = 1000)$value / happened(u)
    x <- clark_exposure(4 * u, 4, 0.5, "underwriting")
    expect_equal(x$share, happened(u), tolerance = 1e-4, label = paste("share at", u))
    expect_equal(x$age, 4 * age, tolerance = 1e-4, label = paste("age at", u))
  }
  #accident years: t / 12 and t / 2 in the first twelve months, then all of it and t - 6
  x <- clark_exposure(c(3, 9, 12, 30), 12, 0.5, "accident")
  expect_equal(x$share, c(0.25, 0.75, 1, 1))
  expect_equal(x$age, c(1.5, 4.5, 6, 24))
  expect_identical(clark_exposure(0:2, 1, 0, "accident"), list(share = c(0, 1, 1), age = c(0, 1, 2)))
})

test_that("Clark's curves are exact for underwriting years, by year and by quarter", {
  share <- list(weibull = function(age) 1 - exp(-(age / 1.75)^1.4), loglogistic = function(age) age^1.4 / (age^1.4 + 1.75^1.4))
  for (step in c(1, 4)) for (curve in names(share)) {
    period <- seq_len(8 * step)
    x <- clark_exposure(period, step, 0.5, "underwriting")
    developed <- x$share * share[[curve]](x$age / step)
    reached <- step * (8:1)
    triangle <- outer(ultimate, developed)
    triangle[col(triangle) > reached] <- NA
    needed <- ultimate * (1 - developed[reached])
    for (method in c("ldf", "cape cod")) {
      fit <- clark_growth(triangle, curve, premium = ultimate / 0.7, method = method, origins = "underwriting")
      expect_equal(unname(fit$parameters[c("omega", "theta")]), c(1.4, 1.75 * step), tolerance = 1e-4)
      expect_equal(fit$by_origin$ibnr, needed, tolerance = 1e-4)
      expect_equal(fit$growth(period), developed, tolerance = 1e-4)
    }
  }
  expect_match(fit$method, "underwriting periods")
  expect_error(clark_growth(raa_triangle, origins = "underwriting", offset = 0.5), "leave it out")
  #an origin without claims keeps the kind of the origins
  empty <- raa_triangle
  empty[10, 1] <- 0
  expect_equal(clark_growth(empty, origins = "underwriting")$total[["ibnr"]],
               clark_growth(raa_triangle[1:9, ], origins = "underwriting")$total[["ibnr"]])
})

test_that("the errors, tests and comparisons follow the calendar", {
  paid <- quarterly_example("paid")
  incurred <- quarterly_example("incurred")
  cl <- chain_ladder(paid)
  #(within two standard errors of the reserve that was needed)
  expect_lt(abs(cl$total[["ibnr"]] - true_reserve), 2 * cl$total[["se"]])
  one_year <- merz_wuthrich(paid)
  expect_equal(one_year$total[["mack_se"]], cl$total[["se"]])
  expect_true(all(one_year$by_origin$one_year_se <= one_year$by_origin$mack_se + 1e-6))
  boot <- bootstrap_chain_ladder(paid, n = 400, seed = 1)
  expect_equal(mean(boot$total_reserves), cl$total[["ibnr"]], tolerance = 0.05)
  #each calendar period of Mack's test holds the ratios that end in one quarter
  table <- mack_tests(paid)$calendar$table
  expect_false(anyNA(table$z))
  expect_lte(nrow(table), 31)
  expect_false(anyNA(backtest_development(paid)$cells$actual))
  #a quarter of the exact triangle goes as expected (the oldest year had no factor for its last), and
  #a year leaves nothing in the walk
  moved <- actual_vs_expected(exact_paid)$by_origin
  expect_equal(moved$actual[-1], moved$expected[-1])
  walk <- roll_forward(reserving_valuation(exact_paid), 4)
  expect_equal(sum(walk$current$by_origin$ultimate), sum(ultimate))
  expect_equal(walk$total[["expected"]], walk$total[["actual"]])
  #the table of IFRS 17 is by the same periods both ways, and says so
  expect_error(claims_development(paid), "same length")
  #munich and case outstanding are near the reserve that was needed
  latest_paid <- sum(cl$by_origin$latest)
  expect_equal(sum(munich_chain_ladder(paid, incurred)$by_origin$ultimate_paid) - latest_paid, true_reserve, tolerance = 0.1)
  expect_equal(sum(case_outstanding(paid, incurred)$by_origin$ultimate) - latest_paid, true_reserve, tolerance = 0.1)
})

test_that("payments are discounted from the quarter they fall in", {
  x <- discount_reserves(exact_paid, yield_curve = 0.03, period = 0.25)
  full <- to_ultimate(ultimate, 1 - exp(-(1:32) / 5))
  value <- 0
  for (i in 2:8) for (k in (latest[i] + 1):32) value <- value + (full[i, k] - full[i, k - 1]) / 1.03^((k - latest[i] - 0.5) / 4)
  expect_equal(x$total[["discounted"]], value)
  expect_null(rsv_period_note(exact_paid, 0.25))
  expect_null(rsv_period_note(raa_triangle, 1))
  expect_match(rsv_period_note(exact_paid, 1), "4 development periods long, which is 4 years")
})

test_that("large losses by quarter leave the reserve by year", {
  claims <- simulate_claim_histories(years = 6, claims = 150, severity_params = c(8, 1.5), seed = 4)
  net <- lapply(c("quarter", "year"), function(period) {
    split <- large_losses(claims$transactions, "loss_date", "transaction_date", "incurred", "claim", threshold = 4e4, development_period = period,
                          valuation_date = claims$valuation_date)
    gross_to_net_reserve(split, capped_ultimate = rep(5e5, 6), retention = 1e5, limit = 4e5, severity_cap = 5e6)$total
  })
  expect_equal(net[[1]], net[[2]], tolerance = 1e-6)
})

test_that("every function that takes a triangle is tested on years developed by quarter", {
  exported <- getNamespaceExports("NetSimR")
  takes <- vapply(exported, function(name) {
    f <- get(name, asNamespace("NetSimR"))
    is.function(f) && any(names(formals(f))[1:2] %in% c("triangle", "paid", "counts", "split"))
  }, logical(1))
  file <- paste(readLines(testthat::test_path("test-quarterly.R")), collapse = "\n")
  used <- vapply(exported[takes], function(name) grepl(paste0(name, "("), file, fixed = TRUE), logical(1))
  expect_gt(sum(takes), 14)
  expect_identical(sort(exported[takes][!used]), character(0))
})

test_that("NetReserve works through the quarterly example", {
  skip_server_on_cran()
  shiny::testServer(reserving_tool_Server, {
    session$setInputs(data_source = "example", example = "quarterly", average = "volume", periods = "4", tail_method = "none", sigma = "log-linear",
                      prior_loss_ratio = 70, decay = 1, method_all = "cl", yield_curve = "3", period_length = "1", payment_timing = "0.5",
                      clark_curve = "weibull", clark_method = "ldf", clark_truncation = NA, inflation_past = 1, inflation_future = 1)
    session$flushReact()
    expect_equal(cl()$total[["ibnr"]], chain_ladder(quarterly_example("paid"), periods = 4)$total[["ibnr"]])
    expect_match(output$one_year_table$html, "the next year is the next development period")
    expect_match(output$clark_table$html, "Total")
    expect_match(output$ifrs_table$html, "Check the length of a development period")
    expect_match(paste(readLines(output$download_report, warn = FALSE), collapse = " "), "Check the length of a development period")
    session$setInputs(period_length = "0.25")
    expect_no_match(output$ifrs_table$html, "Check the length of a development period")
    expect_false(is.null(data_input()$counts))
  })
})

test_that("the smallest triangles give figures, or an error that says what they lack", {
  one <- matrix(c(500, 760, 880, 945, 970, 985), 1, dimnames = list(2021, 1:6))
  fit <- clark_growth(one)
  expect_true(all(is.finite(fit$total)))
  expect_gt(fit$total[["ultimate"]], 985)
  # a second origin of the same pattern has the same expected ultimate
  two <- rbind(`2021` = one[1, ], `2022` = c(one[1, 1:5], NA))
  expect_equal(clark_growth(two)$by_origin$ultimate[1], fit$total[["ultimate"]], tolerance = 0.05)
  for (diagonals in 2:4) expect_error(backtest_development(rbind(c(1, 2), c(1, NA)), diagonals), "too few values")
})
