#claims_inflation() and project_claims()

listing_of <- function(...) {
  # each argument: year, type, and the amounts of its claims
  do.call(rbind, lapply(list(...), function(x) data.frame(date = x[[1]], type = x[[2]], amount = x[[3]])))
}

test_that("with the same rise for every type, a change of the mix is not inflation", {
  # 10% a year on both types, and more and more of the dear one
  claims <- listing_of(list(2021, "a", rep(100, 8)), list(2021, "b", rep(1000, 2)), list(2022, "a", rep(110, 6)), list(2022, "b", rep(1100, 4)),
                       list(2023, "a", rep(121, 4)), list(2023, "b", rep(1210, 6)))
  x <- claims_inflation(claims)
  expect_equal(x$periods$index, c(1 / 1.21, 1 / 1.1, 1))
  expect_equal(x$periods$mix, c((8 * 121 + 2 * 1210) / 10, (6 * 121 + 4 * 1210) / 10, (4 * 121 + 6 * 1210) / 10))
  expect_equal(x$periods$inflation, c(NA, 0.1, 0.1))
  expect_equal(x$trends$trend[x$trends$measure == "Inflation"], 0.1)
  # the average cost rises much faster
  expect_equal(x$periods$average_cost, c(280, 506, 774.4))
  expect_equal(x$types$trend, c(0.1, 0.1))
  # and the parts add up, period by period and in all
  expect_equal(x$steps$from + x$steps$inflation + x$steps$mix + x$steps$large_losses, x$steps$to)
  total <- inflation_total(x)
  expect_equal(total$from + total$inflation + total$mix + total$large, total$to)
  expect_equal(total$inflation, (1 - 1 / 1.21) * mean(x$periods$mix[c(1, 3)]))
})

test_that("the index is that of Geary and Khamis, by its two equations", {
  set.seed(4)
  n <- matrix(c(5, 0, 8, 3, 9, 4, 0, 6, 7, 2, 5, 5), 4)
  cost <- n * matrix(stats::runif(12, 50, 500), 4)
  f <- inflation_index(n, cost, 1:4)
  expect_equal(f$index[4], 1)
  expect_equal(unname(f$index), unname(rowSums(cost) / as.numeric(n %*% f$price)))
  expect_equal(unname(f$price), unname(colSums(cost / f$index) / colSums(n)), tolerance = 1e-9)
  expect_error(inflation_index(matrix(c(5, 5, 0, 0, 0, 0, 4, 4), 4), matrix(1, 4, 2), 2021:2024), "up to 2022 share no period with those of 2023")
})

test_that("large losses are kept apart, at an amount that follows the prices", {
  claims <- listing_of(list(2022, "a", rep(100, 10)), list(2023, "a", c(rep(110, 9), 5000)))
  x <- claims_inflation(claims, large_loss = 1100, threshold_trend = 0.1)
  expect_equal(x$periods$large_losses, c(0, 390))
  expect_equal(x$periods$large_claims, c(0, 1))
  expect_equal(x$steps$inflation, (9 * 110 + 1100) / 10 - 100)
  expect_equal(x$steps$large_losses, 390)
  # the amount of an earlier period is lower by its trend
  y <- claims_inflation(listing_of(list(2022, "a", c(100, 2000)), list(2023, "a", c(110, 200))), large_loss = 1100, threshold_trend = 0.1)
  expect_equal(y$periods$large_losses, c((2000 - 1000) / 2, 0))
})

test_that("the exposure and the factors of the periods are used", {
  claims <- listing_of(list(2021, "a", rep(100, 10)), list(2022, "a", rep(100, 10)), list(2023, "a", rep(100, 5)))
  x <- claims_inflation(claims, data.frame(period = 2021:2023, exposure = c(100, 100, 110), count_factor = c(NA, 1, 2.2), amount_factor = c(1, 1, 1.21)))
  p <- x$periods
  expect_equal(p$ultimate_claims, c(10, 10, 11))
  expect_equal(p$frequency, c(0.1, 0.1, 0.1))
  expect_equal(p$average_cost, c(100, 100, 121))
  expect_equal(p$claims_cost, c(10, 10, 12.1))
  expect_error(claims_inflation(claims, data.frame(period = 2021, exposure = 0)), "exposure of 2021 must be above 0")
  expect_error(claims_inflation(claims, data.frame(period = 1990, exposure = 1)), "none of the periods of the claims")
  expect_error(claims_inflation(claims, data.frame(period = c(2021, 2021), exposure = 1)), "2021 twice")
})

test_that("a trend is the weighted line through the logs", {
  y <- c(100, 112, 109, 131, 140)
  time <- -4:0
  n <- c(10, 20, 15, 30, 40)
  fit <- inflation_fit(y, time, n)
  line <- stats::lm(log(y) ~ time, weights = n)
  expect_equal(fit$slope, unname(stats::coef(line)[2]))
  expect_equal(fit$se, summary(line)$coefficients[2, 2])
  at <- inflation_at(fit, 1, weight = 25)
  wanted <- stats::predict(line, data.frame(time = 1), se.fit = TRUE)
  expect_equal(at$log, unname(wanted$fit))
  expect_equal(at$line, unname(wanted$se.fit)^2)
  expect_equal(at$period, wanted$residual.scale^2 / 25)
  # with the seasons of the quarters
  time <- (-11:0) / 4
  season <- rep(0:3, 3)
  y <- exp(0.06 * time + c(0, 0.2, -0.1, 0.05)[season + 1])
  fit <- inflation_fit(y, time, rep(1, 12), season)
  expect_equal(fit$slope, 0.06)
  expect_equal(inflation_at(fit, c(0.25, 0.5), c(0, 1))$log, 0.06 * c(0.25, 0.5) + c(0, 0.2))
  # a slope of one's own keeps the level of the line
  own <- inflation_fit(c(1, 2, 4), -2:0, rep(1, 3), slope = 0)
  expect_equal(own$b[[1]], log(2))
  expect_equal(own$se, 0)
  expect_null(inflation_fit(c(1, NA), 0:1, c(1, 1)))
})

test_that("halves and quarters, dates and what cannot be used", {
  claims <- data.frame(date = c("2023-02-01", "2023-05-01", "2023-08-01", "2024-02-01", "2024-02-02", "", "2024-03-01", "2023-11-05"),
                       amount = c(100, 100, 110, 120, 0, 50, NA, -5))
  x <- claims_inflation(claims, period = "quarter")
  expect_identical(x$periods$period, c("2023 Q1", "2023 Q2", "2023 Q3", "2023 Q4", "2024 Q1"))
  expect_equal(x$periods$claims, c(1, 1, 1, 0, 1))
  expect_true(is.na(x$periods$index[4]))
  expect_false(x$periods$used[4])
  expect_equal(unname(x$left_out), c(1, 1, 2))
  expect_identical(claims_inflation(claims, period = "half")$periods$period, c("2023 H1", "2023 H2", "2024 H1"))
  expect_output(print(x), "Left out: 1 without a date, 1 without an amount, 2 of 0 or less")
  expect_error(claims_inflation(data.frame(date = 45000, amount = 1)), "whole years")
  expect_error(claims_inflation(data.frame(date = 2020:2021, amount = 1), period = "half"), "periods of a year")
  expect_error(claims_inflation(data.frame(date = 2020, amount = 1)), "all of one period")
  expect_error(claims_inflation(data.frame(when = 2020, amount = 1)), "columns date and amount")
  expect_error(claims_inflation(claims, exclude = "2022"), "no claims of 2022")
  expect_error(claims_inflation(data.frame(date = 2020:2021, amount = 1), exclude = "2020"), "at least two periods")
  expect_error(claims_inflation(claims, large_loss = 0), "large_loss must be one number above 0")
})

test_that("the periods left out do not move the trends", {
  claims <- listing_of(list(2020, "a", rep(100, 10)), list(2021, "a", rep(900, 10)), list(2022, "a", rep(121, 10)), list(2023, "a", rep(133.1, 10)))
  x <- claims_inflation(claims, exclude = 2021)
  expect_equal(x$trends$trend[2], 0.1)
  expect_identical(x$periods$used, c(TRUE, FALSE, TRUE, TRUE))
  expect_identical(claims_inflation(claims, trend_periods = 2)$periods$used, c(FALSE, FALSE, TRUE, TRUE))
  expect_equal(claims_inflation(claims, trend_periods = 2)$trends$trend[2], 0.1)
})

test_that("a projection continues the lines", {
  years <- 2019:2023
  claims <- do.call(rbind, lapply(years, function(y) data.frame(date = y, amount = rep(100 * 1.05^(y - 2019), 50))))
  x <- claims_inflation(claims, data.frame(period = years, exposure = 1000 * 1.02^(0:4)))
  p <- project_claims(x, 2, exposure_growth = 0.02)
  f <- p$projection
  expect_identical(f$period, c("2024", "2025"))
  expect_equal(f$average_cost, 100 * 1.05^(5:6))
  expect_equal(f$frequency, 0.05 / 1.02^(5:6))
  expect_equal(f$claims, c(50, 50))
  expect_equal(f$claims_cost, 50 * 100 * 1.05^(5:6))
  expect_equal(f$cost_per_exposure, f$claims_cost / f$exposure)
  own <- project_claims(x, 1, frequency_trend = 0, inflation = 0.1)
  expect_equal(own$inflation, 0.1)
  expect_identical(own$own, c(frequency = TRUE, inflation = TRUE))
  # without exposure there is an average cost only
  only <- project_claims(claims_inflation(claims), 1)$projection
  expect_named(only, c("period", "average_cost", "average_cost_lower", "average_cost_upper"))
  expect_output(print(project_claims(claims_inflation(claims), 1)), "interval of the average cost")
  # the large losses are their average at the latest prices, inflated
  big <- rbind(claims, data.frame(date = c(2020, 2022), amount = c(2000, 3000)))
  z <- claims_inflation(big, large_loss = 1000)
  q <- project_claims(z, 1, inflation = 0)
  # (an inflation of one's own starts from the level measured for the latest period, and leaves the past as it was)
  s <- q$measured[["inflation"]]
  expect_equal(s, z$trends$trend[z$trends$measure == "Inflation"])
  mean_large <- sum(z$periods$claims * z$periods$large_losses * (1 + s)^(4:0)) / sum(z$periods$claims)
  line <- lm(log(index) ~ time, data.frame(index = z$periods$index, time = -4:0), weights = z$periods$claims)
  smear <- weighted.mean(exp(residuals(line) * sqrt(5 / 3)), z$periods$claims)
  expect_equal(q$projection$average_cost, z$periods$mix[5] * exp(coef(line)[[1]]) * smear + mean_large)
  # the mix goes on changing only when asked
  mixed <- listing_of(list(2021, "a", rep(100, 8)), list(2021, "b", rep(1000, 2)), list(2022, "a", rep(100, 7)), list(2022, "b", rep(1000, 3)),
                      list(2023, "a", rep(100, 6)), list(2023, "b", rep(1000, 4)))
  m <- claims_inflation(mixed)
  expect_equal(project_claims(m, 1)$projection$average_cost, 460)
  expect_gt(project_claims(m, 1, mix_trend = TRUE)$projection$average_cost, 500)
  expect_error(project_claims(1), "result of claims_inflation")
  expect_error(project_claims(x, 0), "periods must be one number of at least 1")
})

test_that("known trends are found, and the intervals hold them about as often as they say", {
  skip_on_cran()
  set.seed(11)
  found <- t(vapply(1:60, function(i) {
    rows <- do.call(rbind, lapply(0:7, function(t) {
      n <- stats::rpois(2, c(200, 40) * c(0.94, 1.05)^t)
      data.frame(date = 2018 + t, type = rep(c("a", "b"), n), amount = c(stats::rlnorm(n[1], 5 + 0.06 * t, 0.5), stats::rlnorm(n[2], 8 + 0.06 * t, 1)))
    }))
    x <- claims_inflation(rows)$trends[2, ]
    c(x$trend, x$lower <= expm1(0.06) && x$upper >= expm1(0.06))
  }, numeric(2)))
  expect_lt(abs(mean(found[, 1]) - expm1(0.06)), 4 * stats::sd(found[, 1]) / sqrt(60))
  expect_gt(mean(found[, 2]), 0.75)
})

test_that("the projection does not grow from the exposure of a period left out", {
  claims <- data.frame(date = c(rep(2021:2023, each = 4), 2024), amount = 100)
  periods <- data.frame(period = 2021:2024, exposure = c(1000, 1000, 1000, 250))
  x <- claims_inflation(claims, periods, exclude = "2024")
  p <- project_claims(x, periods = 2, exposure_growth = 0.1)$projection
  # 2023's exposure, two and three years on
  expect_equal(p$exposure, 1000 * 1.1^(2:3))
  # one period with exposure is enough for a frequency trend that is given
  periods$exposure[c(1, 2, 4)] <- NA
  expect_null(project_claims(x = claims_inflation(claims, periods, exclude = "2024"))$projection$claims)
  one <- project_claims(claims_inflation(claims, periods, exclude = "2024"), periods = 2, frequency_trend = -0.5)$projection
  expect_equal(one$claims, 4 * 0.5^(2:3))
  expect_true(all(is.na(one$claims_cost_lower)))
})

test_that("the report has a dash for the factor of a period without claims", {
  claims <- data.frame(date = c(2020, 2020, 2022, 2022), amount = 100)
  file <- tempfile(fileext = ".html")
  on.exit(unlink(file))
  write_claims_inflation_report(file, claims_inflation(claims))
  expect_false(any(grepl(">NaN<", readLines(file, encoding = "UTF-8", warn = FALSE), fixed = TRUE)))
})

test_that("a frequency trend of one's own starts at the level of the counts, also with few claims a period", {
  counts <- c(1, 5, 1, 5, 0, 6)
  claims <- data.frame(date = rep(2019:2024, counts), amount = 100)
  x <- claims_inflation(claims, data.frame(period = 2019:2024, exposure = 1000))
  p <- project_claims(x, 2, frequency_trend = 0)
  poisson <- stats::glm(counts ~ I(2019:2024 - 2024), family = stats::quasipoisson(), offset = rep(log(1000), 6))
  expect_equal(p$projection$frequency, rep(exp(stats::coef(poisson)[[1]]), 2), tolerance = 1e-6)
  #the trend is that of the claims as counts
  fit <- inflation_count_fit(counts, rep(1000, 6), 2019:2024, rep(TRUE, 6))
  direct <- stats::glm(counts ~ I(2019:2024), family = stats::quasipoisson(), offset = rep(log(1000), 6))
  expect_equal(fit$slope, unname(stats::coef(direct)[2]), tolerance = 1e-6)
  expect_equal(fit$se, summary(direct)$coefficients[2, 2], tolerance = 1e-5)
})

test_that("quarters keep their own mix, and add up to the year", {
  growth <- 1.05
  share <- c(15, 20, 20, 30)
  claims <- do.call(rbind, lapply(0:23, function(q) {
    dear <- share[q %% 4 + 1]
    data.frame(date = as.Date(sprintf("%d-%02d-15", 2019 + q %/% 4, q %% 4 * 3 + 1)), type = rep(c("a", "b"), c(100 - dear, dear)),
               amount = rep(c(1000, 10000), c(100 - dear, dear)) * growth^((q - 23) / 4))
  }))
  x <- claims_inflation(claims, period = "quarter")
  expect_equal(project_claims(x, 4)$projection$average_cost, (1000 * (100 - share) + 10000 * share) / 100 * growth^(1:4 / 4))
})

test_that("periods without claims count when they are given, and are named when they are not", {
  claims <- data.frame(date = rep(2018:2021, each = 10), amount = 100)
  exposure <- data.frame(period = 2016:2025, exposure = 1000)
  expect_warning(x <- claims_inflation(claims, exposure), "no claims of 2016, 2017, 2022, 2023, 2024, 2025", fixed = TRUE)
  expect_equal(x$periods$period, as.character(2018:2021))
  x <- claims_inflation(claims, exposure, span = c("2016", "2025"))
  expect_equal(x$periods$frequency, c(0, 0, rep(0.01, 4), rep(0, 4)))
  expect_equal(project_claims(x, 1)$projection$period, "2026")
  expect_equal(claims_inflation(claims, span = c(NA, "2022"))$periods$period, as.character(2018:2022))
  expect_error(claims_inflation(claims, span = c("2019", "2025")), "There are claims before 2019")
  expect_error(claims_inflation(claims, span = c("2016 Q1", "2025")), "is not written as the others are: 2018")
})

test_that("a last period that has only begun is pointed out", {
  day <- function(from, to, n) seq(as.Date(from), as.Date(to), length.out = n)
  whole <- c(day("2023-01-05", "2023-12-28", 40), day("2024-01-05", "2024-12-20", 40))
  half <- c(whole, day("2025-01-05", "2025-06-28", 20))
  expect_null(claims_inflation(data.frame(date = whole, amount = 100))$unfinished)
  x <- claims_inflation(data.frame(date = half, amount = 100))
  expect_identical(x$unfinished$period, "2025")
  expect_output(print(x), "The last claim of 2025 is of 2025-06-28", fixed = TRUE)
  expect_null(claims_inflation(data.frame(date = half, amount = 100), exclude = "2025")$unfinished)
})

test_that("the average of few uneven claims is not projected at its middle", {
  skip_slow_on_cran()
  set.seed(3)
  ratio <- replicate(120, {
    year <- rep(1:8, pmax(rpois(8, 20), 1))
    x <- claims_inflation(data.frame(date = 2017 + year, amount = rlnorm(length(year), 8 - 1.5^2 / 2, 1.5)))
    project_claims(x, 1, inflation = 0)$projection$average_cost / exp(8)
  })
  expect_gt(median(ratio), 0.93)
  expect_lt(median(ratio), 1.12)
})
