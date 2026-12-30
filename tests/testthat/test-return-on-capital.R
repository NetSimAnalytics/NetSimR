#the return each line of a portfolio earns on its share of the capital

roc_example <- function() {
  set.seed(3)
  shock <- stats::rnorm(20000)
  data.frame(motor = 1000 + 100 * (shock + stats::rnorm(20000)), property = 500 + 200 * (0.5 * shock + stats::rnorm(20000)), marine = 100 * stats::rexp(20000))
}

test_that("the return is the expected result over the capital beyond the expected loss", {
  x <- roc_example()
  premium <- c(1500, 1000, 200)
  r <- return_on_capital(x, premium, c(0.2, 0.3, 0.1), target = 0.08, level = 0.99)
  b <- r$by_line
  m <- colMeans(x)
  worst <- order(rowSums(x), decreasing = TRUE)[1:200]
  k <- colMeans(x[worst, ]) - m
  result <- premium * c(0.8, 0.7, 0.9) - m
  expect_equal(b$capital, c(unname(k), sum(k)))
  expect_equal(b$return_on_capital, unname(c(result / k, sum(result) / sum(k))))
  expect_equal(b$expected_result[4], sum(result))
  #with the premium for the target the return is the target, for each line and the total
  again <- return_on_capital(x, b$premium_for_target[1:3], c(0.2, 0.3, 0.1), level = 0.99)
  expect_equal(again$by_line$return_on_capital, rep(0.08, 4))
  #every method shares the same capital, so the total's return is the same
  expect_equal(unlist(r$returns[4, -1], use.names = FALSE), rep(b$return_on_capital[4], 5))
  expect_equal(return_on_capital(x, premium, methods = "covariance", level = 0.99)$by_line$return_low, rep(NA_real_, 4))
  expect_output(print(r), "Premium for 8%")
})

test_that("a line above the total's return raises it when it grows, under Euler's method", {
  x <- roc_example()
  premium <- c(1300, 800, 180)
  r <- return_on_capital(x, premium)$by_line$return_on_capital
  grown <- vapply(1:3, function(i) {
    w <- replace(rep(1, 3), i, 1.001)
    return_on_capital(as.data.frame(Map(`*`, x, w)), premium * w, methods = "proportional")$by_line$return_on_capital[4]
  }, numeric(1))
  expect_identical(grown > r[4], r[1:3] > r[4])
})

test_that("the simulation error of the capital and the expected loss is that of their spread over runs", {
  skip_on_cran()
  set.seed(11)
  runs <- replicate(150, {
    z <- stats::rnorm(5000)
    x <- data.frame(a = 5 * z + 5 * stats::rnorm(5000), b = 4 * stats::rexp(5000))
    b <- return_on_capital(x, level = 0.99, methods = "euler")$by_line
    c(b$capital, b$expected_loss, unlist(roc_capital_error(x, 0.99)))
  })
  expect_equal(sqrt(rowMeans(runs[7:9, ])), apply(runs[1:3, ], 1, stats::sd), tolerance = 0.2, ignore_attr = TRUE)
  expect_equal(sqrt(rowMeans(runs[10:12, ])), apply(runs[4:6, ], 1, stats::sd), tolerance = 0.2, ignore_attr = TRUE)
  #a catastrophe table of fewer years than the simulations leaves a wider range
  x <- roc_example()
  expect_equal(roc_capital_error(x, 0.99, 5000), 4 * roc_capital_error(x, 0.99))
  expect_null(roc_capital_error(x[1:200, ], 0.995))
})

test_that("the 95% range of a return holds the true return nearly that often", {
  skip_on_cran()
  #a thin result, most of whose doubt is in the expected loss: with the doubt in the capital alone, 4 in 5 ranges held it
  draw <- function(n) data.frame(a = stats::rgamma(n, 4, 1e-4), b = stats::rlnorm(n, 9.5, 1))
  priced <- function(x) return_on_capital(x, c(60000, 33000), 0.2, level = 0.99, methods = "euler")$by_line
  set.seed(5)
  truth <- rowMeans(replicate(4, priced(draw(500000))$return_on_capital))
  held <- rowMeans(replicate(300, {
    b <- priced(draw(5000))
    b$return_low <= truth & truth <= b$return_high
  }))
  expect_true(all(held > 0.88))
})

test_that("a range has no end where the capital could be as good as 0", {
  error <- data.frame(capital = 1, mean = 0.01, both = 0)
  expect_equal(roc_range(10, 100, error)$low, 0.1, tolerance = 0.05)
  expect_identical(roc_range(10, 1, error)$high, Inf)
  expect_gt(roc_range(10, 1, error)$low, 0)
  expect_identical(roc_range(-10, 1, error)$low, -Inf)
  expect_lt(roc_range(-10, 1, error)$high, 0)
  expect_identical(roc_range(0, 1, error), list(low = -Inf, high = Inf))
  expect_identical(roc_range(c(1, NA), c(-1, 1), rbind(error, error)), list(low = c(NA_real_, NA_real_), high = c(NA_real_, NA_real_)))
  expect_identical(roc_range(1, 1, NULL), list(low = NA_real_, high = NA_real_))
})

test_that("premiums and expenses go by the lines' names, and lines without a premium have no return", {
  x <- roc_example()
  a <- return_on_capital(x, c(marine = 200, motor = 1500), c(marine = 0.1, property = 0.3, motor = 0.2))
  expect_equal(a$by_line$premium, c(1500, NA, 200, NA))
  expect_equal(is.na(a$by_line$return_on_capital), c(FALSE, TRUE, FALSE, TRUE))
  expect_equal(a$by_line$premium_for_target, return_on_capital(x, expenses = c(0.2, 0.3, 0.1))$by_line$premium_for_target)
  #a line that offsets the others needs no capital of its own
  x$hedge <- 1000 - x$motor
  h <- return_on_capital(x, c(1500, 1000, 200, 10))$by_line
  expect_lt(h$capital[4], 0)
  expect_true(is.na(h$return_on_capital[4]) && is.na(h$return_low[4]))
  expect_error(return_on_capital(x, c(1, 2)), "4 lines and 2 numbers")
  expect_error(return_on_capital(x, c(fire = 1)), "'fire', which is not a line")
  expect_error(return_on_capital(x, 1, c(motor = 0.1)), "not given for the line 'property'")
  expect_error(return_on_capital(x, 1, 30), "0.3 for 30%", fixed = TRUE)
  expect_error(return_on_capital(x, -1), "at least 0")
  expect_error(return_on_capital(x, 1, target = NA), "target must be")
  expect_error(return_on_capital(list(1, 2)), "column per line")
})

test_that("the tool gives the return of the function, and keeps the premiums by line", {
  skip_server_on_cran()
  settings <- tempfile()
  testServer(portfolio_tool_Server, {
    session$setInputs(line_source = "model", n_lines = 3, copula = "gaussian", corr_mode = "all", corr_all = 0.3, n_sims = 5000, level = "0.99", seed = 1,
                      roc_target = 10, roc_method = "euler", roc_measure = "tvar", run = 1)
    #without a premium: what each line has to charge, and nothing in the downloads
    expect_match(output$roc_table$html, "Enter the premiums")
    expect_match(output$roc_table$html, "Premium for a 10% return")
    expect_null(return_part())
    before <- sign_off$now()$fingerprint
    session$setInputs(roc_premium_1 = 400000, roc_premium_2 = 700000, roc_premium_3 = 500000, roc_expenses_1 = 25, roc_expenses_2 = 30)
    p <- current()$portfolio
    r <- return_on_capital(p, c(400000, 700000, 500000), c(0.25, 0.3, 0))
    expect_equal(returns()$by_line, r$by_line)
    expect_equal(returns()$returns, r$returns)
    expect_match(output$roc_table$html, netsimr_percent(r$by_line$return_on_capital[4]), fixed = TRUE)
    session$setInputs(roc_method = "shapley")
    expect_equal(returns()$by_line$capital, return_on_capital(p, methods = "shapley")$by_line$capital)
    expect_match(output$roc_methods_table$html, "Covariance")
    html <- paste(readLines(output$download_report, warn = FALSE), collapse = "\n")
    expect_match(html, "Return on capital by line", fixed = TRUE)
    if (requireNamespace("writexl", quietly = TRUE) && requireNamespace("readxl", quietly = TRUE)) {
      sheet <- readxl::read_excel(output$download_excel, "Return on capital")
      expect_equal(sheet$premium, c(400000, 700000, 500000, 1600000))
    }
    #what cannot be used is said
    session$setInputs(roc_expenses_1 = 100)
    expect_error(returns(), "below 100%")
    session$setInputs(roc_expenses_1 = 25, roc_premium_1_unread = TRUE)
    expect_error(returns(), "the premium of Motor")
    session$setInputs(roc_premium_1_unread = FALSE)
    file.copy(output$save_settings, settings)
    values <- read_settings_file(settings, pfo_settings_tool)$values
    expect_identical(values$roc_lines, c("Motor", "Property", "Liability"))
    expect_equal(values$roc_premium, c(400000, 700000, 500000))
    expect_equal(values$roc_expenses, c(25, 30, NA))
  })
  testServer(portfolio_tool_Server, {
    session$setInputs(line_source = "model", n_lines = 2, copula = "gaussian", corr_mode = "all", corr_all = 0.3, n_sims = 1000, level = "0.99", seed = 1,
                      roc_target = 10, roc_method = "euler", roc_measure = "tvar", roc_premium_1 = 1)
    session$setInputs(load_settings = list(datapath = settings, name = "s.txt"))
    session$setInputs(n_lines = 3, run = 1)
    expect_equal(returns()$by_line$premium, c(400000, 700000, 500000, 1600000))
    #a file from before the return on capital has no premiums, and they are cleared
    old <- tempfile()
    lines <- readLines(settings)
    writeLines(lines[!grepl("^roc_", lines)], old)
    session$setInputs(load_settings = list(datapath = old, name = "old.txt"), run = 2)
    expect_true(all(is.na(returns()$by_line$premium)))
  })
})

test_that("uploaded lines and the catastrophe line keep their own premiums", {
  skip_server_on_cran()
  path <- tempfile(fileext = ".csv")
  utils::write.csv(roc_example()[1:2000, ], path, row.names = FALSE)
  testServer(portfolio_tool_Server, {
    session$setInputs(line_source = "upload", upload_file = list(datapath = path, name = "sims.csv"), upload_header = TRUE, upload_sep = ",", upload_dec = ".",
                      corr_mode = "all", corr_all = 0.2, copula = "gaussian", level = "0.99", seed = 2, cat_source = "example", cat_name = "Storm",
                      roc_target = 10, roc_method = "euler", roc_measure = "tvar")
    session$setInputs(upload_columns = c("motor", "property", "marine"), run = 1)
    keys <- current()$spec$keys
    expect_identical(names(keys), c("motor", "property", "marine", "Storm"))
    do.call(session$setInputs, stats::setNames(list(1, 2, 3, 4), paste0("roc_premium_", keys)))
    saved <- read_settings_file(output$save_settings, pfo_settings_tool)$values
    session$setInputs(upload_columns = c("marine", "motor"), run = 2)
    expect_equal(returns()$by_line$premium[1:3], c(3, 1, 4))
    expect_identical(saved$roc_lines, names(keys))
  })
})
