#the confidence level of a risk adjustment over one year and until ultimate

test_that("the levels are those of the distributions, and a level gives back its risk adjustment", {
  mw <- merz_wuthrich(taylor_ashe_triangle)
  boot <- bootstrap_chain_ladder(taylor_ashe_triangle, n = 500, seed = 1)
  ra <- risk_adjustment("percentile", boot = boot, level = 0.75)
  for (distribution in c("lognormal", "normal")) {
    h <- risk_adjustment_horizons(ra, mw, boot = boot, distribution = distribution)
    expect_identical(h$horizons$horizon, c("One year", "Until ultimate", "Until ultimate"))
    expect_equal(h$horizons$se[1:2], unname(mw$total[c("one_year_se", "mack_se")]))
    expect_equal(h$horizons$confidence_level[3], 0.75, tolerance = 0.005)
    #the same amount covers more of a year than of the whole run-off
    expect_gt(h$horizons$confidence_level[1], h$horizons$confidence_level[2])
    for (k in 1:2) expect_equal(risk_adjustment_horizons(h$levels[[k + 1]][2], mw, distribution = distribution)$horizons$confidence_level[k], 0.75)
  }
  m <- mw$total[["ibnr"]]
  s <- sqrt(log(1 + (mw$total[["mack_se"]] / m)^2))
  h <- risk_adjustment_horizons(1e6, taylor_ashe_triangle)
  expect_equal(h$horizons$confidence_level[2], plnorm(m + 1e6, log(m) - s^2 / 2, s))
  #discounting scales the reserve and its errors alike
  d <- discount_reserves(taylor_ashe_triangle, yield_curve = 0.03)
  k <- d$total[["discounted"]] / d$total[["reserve"]]
  expect_equal(risk_adjustment_horizons(1e6 * k, mw, discounted = d)$horizons$confidence_level, h$horizons$confidence_level)
  expect_output(print(h), "Confidence level")
  expect_error(risk_adjustment_horizons("a", mw), "risk_adjustment must be")
  expect_error(risk_adjustment_horizons(1, mw, levels = 2), "levels")
})

test_that("the first horizon is named after the next development period when it is not a year", {
  paid <- as_triangle(simulated_quarterly_claims, "accident_year", "development_quarter", "paid", cumulative = FALSE)
  first <- function(h) h$horizons$horizon[1]
  expect_identical(first(risk_adjustment_horizons(3e5, paid)), "Next development period")
  by_quarter <- discount_reserves(paid, yield_curve = 0.03, period = 0.25)
  expect_identical(first(risk_adjustment_horizons(3e5, paid, discounted = by_quarter)), "Next quarter")
  expect_match(paste(rsv_horizon_note(risk_adjustment_horizons(3e5, paid)), collapse = " "), "over the next one only")
  #quarters by quarter, which only the discounting's period can tell from years by year
  by_month <- discount_reserves(taylor_ashe_triangle, yield_curve = 0.03, period = 1 / 12)
  expect_identical(first(risk_adjustment_horizons(3e5, taylor_ashe_triangle, discounted = by_month)), "Next month")
  yearly <- risk_adjustment_horizons(3e5, taylor_ashe_triangle)
  expect_identical(first(yearly), "One year")
  expect_no_match(paste(rsv_horizon_note(yearly), collapse = " "), "over the next one only")
})

#a square triangle of `labels`, developed a period at a time
labelled_triangle <- function(labels) {
  n <- length(labels)
  tri <- outer(1000 + 10 * seq_len(n) + 60 * (seq_len(n) %% 3), cumprod(c(1, 1 + 0.9^seq_len(n - 1) / 2)))
  tri <- tri * (1 + 0.02 * sin(row(tri) * col(tri)))
  tri[row(tri) + col(tri) > n + 1] <- NA
  dimnames(tri) <- list(labels, seq_len(n))
  tri
}

test_that("months by month and quarters by quarter are known by the names of the origins, without a discounting", {
  first <- function(labels, ...) risk_adjustment_horizons(750, merz_wuthrich(labelled_triangle(labels)), ...)
  months <- first(sprintf("2024-%02d", 1:12))
  expect_identical(months$horizons$horizon[1], "Next month")
  expect_match(paste(rsv_horizon_note(months), collapse = " "), "over the next one only")
  expect_identical(first(paste(month.abb, 2024))$horizons$horizon[1], "Next month")
  quarters <- paste0(rep(2022:2024, each = 4), " Q", 1:4)
  expect_identical(first(quarters)$horizons$horizon[1], "Next quarter")
  expect_identical(first(sub("(.*) (.*)", "\\2 \\1", quarters))$horizons$horizon[1], "Next quarter")
  expect_identical(first(paste0(rep(2021:2024, each = 2), " H", 1:2))$horizons$horizon[1], "Next half-year")
  #years, also those written over two or as their first month, and names that do not say
  for (labels in list(2013:2024, sprintf("20%02d-%02d", 8:14, 9:15), sprintf("%d-01", 2017:2024), 1:8)) {
    expect_identical(first(labels)$horizons$horizon[1], "One year")
  }
  #the period of a discounting is what counts when there is one
  tri <- labelled_triangle(quarters)
  expect_identical(next_period_name(merz_wuthrich(tri), discount_reserves(tri, 0.03, period = 1)), "One year")
  #quarters developed by month, three periods an origin
  by_month <- labelled_triangle(1:12)[c(1, 4, 7, 10), ]
  rownames(by_month) <- paste0("2024 Q", 1:4)
  expect_equal(reserving_label_period(by_month), 1 / 12)
})

test_that("a chain ladder without standard errors says so", {
  tri <- taylor_ashe_triangle
  tri[9, 1:2] <- c(1000, -5000)
  one_year <- suppressWarnings(merz_wuthrich(tri))
  expect_true(is.na(one_year$total[["mack_se"]]))
  expect_error(risk_adjustment_horizons(1e6, one_year), "need standard errors")
  skip_server_on_cran()
  file <- tempfile(fileext = ".csv")
  on.exit(unlink(file))
  utils::write.csv(data.frame(origin = 1:10, unname(tri)), file, row.names = FALSE, na = "")
  shiny::testServer(reserving_tool_Server, {
    session$setInputs(data_source = "upload", data_includes_header = TRUE, sep = ",", dec = ".", quote = "\"", layout = "wide", cumulative = "cumulative",
                      file1 = list(datapath = file, name = "negative.csv"), origin_col = "origin")
    expect_match(output$one_year_table$html, "Total")
  })
})

test_that("months as a spreadsheet shows them set the length of a period", {
  tri <- unclass(raa_triangle)
  rownames(tri) <- c("Nov-23", "Dec-23", paste0(month.abb[1:8], "-24"))
  expect_equal(reserving_label_period(tri), 1 / 12)
  rownames(tri) <- paste0("Dec-", 14:23)
  expect_null(reserving_label_period(tri))
})
