#the GLM fitting tool's rate table, its scoring of new data, and splines and bands in its formulas

rating_data <- function(n = 3000) {
  set.seed(2)
  d <- data.frame(age = sample(18:80, n, TRUE), region = sample(c("N", "S", "E"), n, TRUE),
                  exposure = round(stats::runif(n, 0.2, 1), 3), van = sample(c(TRUE, FALSE), n, TRUE),
                  stringsAsFactors = FALSE)
  d$claims <- stats::rpois(n, d$exposure * exp(-2 + 0.01 * (d$age - 45) + 0.3 * (d$region == "N")))
  d
}

test_that("the base rate times the relativities reproduces every prediction, splines, bands and interactions included", {
  d <- rating_data()
  f <- stats::as.formula("claims ~ offset(log(exposure)) + ns(age, 3) + region * van + cut(age, c(17, 25, 81))",
                         env = glm_formula_env())
  m <- stats::glm(f, stats::poisson(), d)
  rates <- glm_rate_table(m, d)
  expect_identical(names(rates$factors), c("age", "region", "van", "region × van"))
  expect_true(rates$exact)
  expect_identical(attr(rates$factors$age, "terms"), c("ns(age, 3)", "cut(age, c(17, 25, 81))"))
  #each factor's base value has relativity 1: the most common level, the value nearest the median
  for (f in rates$factors) expect_equal(f$relativity[f$base], 1)
  expect_lte(abs(rates$base$age - stats::median(d$age)), 0.5)
  expect_identical(rates$base$region, names(which.max(table(d$region))))
  #the rows of each level add up to the data's
  expect_equal(sum(rates$factors$region$rows), nrow(d))
  product <- rates$base_rate * d$exposure
  for (f in rates$factors) {
    vars <- setdiff(names(f), c("effect", "relativity", "base", "rows"))
    key <- do.call(paste, c(lapply(vars, function(v) as.character(f[[v]])), sep = "|"))
    row_key <- do.call(paste, c(lapply(vars, function(v) as.character(d[[v]])), sep = "|"))
    product <- product * f$relativity[match(row_key, key)]
  }
  expect_equal(unname(product), unname(stats::predict(m, d, type = "response")), tolerance = 1e-10)
  #the CSV: the base rate first, then a row per value of each factor
  long <- glm_rate_table_long(rates)
  expect_identical(long$rating_factor[1], "Base rate")
  expect_equal(long$relativity[1], rates$base_rate)
  expect_equal(nrow(long), 1 + sum(vapply(rates$factors, nrow, integer(1))))
  expect_true(all(grepl("^region = ", long$level[long$rating_factor == "region × van"])))
})

test_that("the report, rate table and lift chart are worded for the model's link and exposure", {
  skip_server_on_cran()
  d <- rating_data()
  d$any <- as.integer(d$claims > 0)
  path <- tempfile(fileext = ".csv")
  on.exit(unlink(path), add = TRUE)
  utils::write.csv(d, path, row.names = FALSE)
  report <- function(output) paste(readLines(output$download_glm_report, warn = FALSE), collapse = "\n")
  testServer(GLMFittingToolServer, {
    session$setInputs(data_source = "CSV File", csv_file = list(datapath = path, name = "policies.csv"), submit = 1)
    #a logit model of 0/1 rows: odds ratios, and no exposure to sort or band by
    session$setInputs(response_variable = "any", glm_distribution = "binomial", link_function = "logit", offset = "None",
                      weights = "None", formula = "age + region", holdout_share = "0", fit_model = 1)
    html <- report(output)
    expect_match(html, "every policy's odds as the base odds times an odds ratio", fixed = TRUE)
    expect_no_match(html, "as a base rate times a relativity", fixed = TRUE)
    expect_match(html, "sorted by their prediction, in bands of about the same number of rows", fixed = TRUE)
    expect_match(output$lift_note$html, "cut into bands of about the same number of rows", fixed = TRUE)
    #a link with no relativities: effects on its scale, and a base prediction
    session$setInputs(link_function = "cloglog", fit_model = 2)
    expect_match(report(output), "effect on the scale of the link", fixed = TRUE)
    expect_identical(utils::read.csv(output$download_rate_table)$rating_factor[1], "Base prediction")
    #relativities without an offset: nothing to multiply by an exposure
    session$setInputs(response_variable = "claims", glm_distribution = "poisson", link_function = "log", fit_model = 3)
    html <- report(output)
    expect_match(html, "its relativity in every rating factor.", fixed = TRUE)
    expect_no_match(html, "times its exposure", fixed = TRUE)
    #with the exposure offset, as before
    session$setInputs(offset = "exposure", offset_log = TRUE, fit_model = 4)
    html <- report(output)
    expect_match(html, "every rating factor (times its exposure).", fixed = TRUE)
    expect_match(html, "sorted by their predicted rate, in bands of about the same exposure", fixed = TRUE)
  })
})

test_that("the rate table takes a text column whose name is not syntactic beside a number", {
  d <- rating_data()
  names(d)[names(d) == "region"] <- "home region"
  fit <- glm_fit_model(list(response = "claims", family = "poisson", link = "log", power = 1.5, formula = "age + `home region`",
                            offset = "exposure", offset_log = TRUE, weights = "None", holdout = "0", seed = 1L), d)
  rates <- glm_rate_table(fit$model, fit$data)
  expect_identical(sort(rates$factors[["home region"]][["home region"]]), c("E", "N", "S"))
  expect_true("age" %in% names(rates$factors))
})

test_that("numbers with many values are shown at quantiles, and other links have no relativity", {
  d <- rating_data()
  d$value <- stats::runif(nrow(d), 1000, 50000)
  m <- stats::glm(claims ~ offset(log(exposure)) + value, stats::poisson(), d)
  rates <- glm_rate_table(m, d, max_values = 20)
  expect_false(rates$exact)
  expect_lte(nrow(rates$factors$value), 20)
  expect_true(all(is.na(rates$factors$value$rows)))
  gaussian <- stats::glm(claims ~ region, stats::gaussian(), d)
  g <- glm_rate_table(gaussian, d)
  expect_true(is.na(g$relativity))
  expect_true(all(is.na(g$factors$region$relativity)))
  expect_identical(names(glm_rate_table_long(g))[4], "relativity")
  logit <- stats::glm(I(claims > 0) ~ region, stats::binomial(), d)
  expect_identical(glm_rate_table(logit, d)$relativity, "odds ratio")
  expect_identical(names(glm_rate_table_long(glm_rate_table(logit, d)))[4], "odds_ratio")
  #an intercept-only model is its base rate
  only <- glm_rate_table(stats::glm(claims ~ offset(log(exposure)), stats::poisson(), d), d)
  expect_length(only$factors, 0)
  expect_equal(only$base_rate, sum(d$claims) / sum(d$exposure))
})

test_that("a new file is scored, with NA for unseen levels and missing values", {
  d <- rating_data()
  m <- stats::glm(claims ~ offset(log(exposure)) + age + region, stats::poisson(), d)
  new <- d[1:6, c("age", "region", "exposure")]
  new$region[2] <- "W"
  new$age[3] <- NA
  new$prediction <- 1
  s <- glm_score(m, new, response = "claims")
  expect_identical(s$column, "model_prediction")
  expect_equal(s$predicted, 4)
  expect_equal(s$unseen, 1)
  expect_equal(s$incomplete, 1)
  expect_true(all(is.na(s$data$model_prediction[2:3])))
  expect_equal(s$data$model_prediction[1], unname(stats::predict(m, d[1, ], type = "response")))
  expect_error(glm_score(m, new[c("age", "region")], response = "claims"), "no column 'exposure'")
})

test_that("the tool fits splines and bands, shows the rate table and scores a file", {
  skip_server_on_cran()
  d <- rating_data(1500)
  path <- tempfile(fileext = ".csv")
  utils::write.csv(d, path, row.names = FALSE)
  score_path <- tempfile(fileext = ".csv")
  utils::write.csv(d[1:20, c("age", "region", "exposure", "van")], score_path, row.names = FALSE)
  testServer(GLMFittingToolServer, {
    session$setInputs(data_source = "CSV File", csv_file = list(datapath = path, name = "policies.csv"), submit = 1)
    session$setInputs(response_variable = "claims", glm_distribution = "poisson", link_function = "log", offset = "exposure",
                      offset_log = TRUE, weights = "None", formula = "ns(age, df = 3) + cut(age, c(17, 30, 50, 81)) + region",
                      holdout_share = "0", fit_model = 1)
    expect_null(fit_result()$error)
    #the model keeps the spline basis, so it predicts in a session without the splines package attached
    model <- fitted_model()
    expect_true(exists("ns", envir = environment(stats::formula(model)), inherits = FALSE))
    rates <- rate_table()
    expect_identical(names(rates$factors), c("age", "region"))
    expect_match(output$rate_stats$html, "Base rate")
    session$setInputs(rate_factor = "region")
    expect_match(output$rate_table_ui$html, "Relativity")
    expect_match(output$rate_table_ui$html, "Base")
    csv <- utils::read.csv(output$download_rate_table)
    expect_identical(csv$rating_factor[1], "Base rate")
    session$setInputs(score_file = list(datapath = score_path, name = "new.csv"))
    expect_equal(scored()$predicted, 20)
    scored_csv <- utils::read.csv(output$download_scored)
    expect_equal(scored_csv$prediction, unname(stats::predict(model, d[1:20, ], type = "response")))
    #a file without the model's columns is refused
    bad <- tempfile(fileext = ".csv")
    utils::write.csv(d[1:5, c("age", "exposure")], bad, row.names = FALSE)
    session$setInputs(score_file = list(datapath = bad, name = "bad.csv"))
    expect_null(scored())
  })
})

test_that("the rate table of an interaction is measured at its base, and the tables multiply back to every prediction", {
  d <- motor_policies
  rebuilt <- function(model, rates) {
    eta <- rates$constant
    for (f in rates$factors) {
      vars <- setdiff(names(f), c("effect", "relativity", "base", "rows"))
      key <- do.call(paste, c(lapply(vars, function(v) as.character(f[[v]])), sep = "|"))
      eta <- eta + f$effect[match(do.call(paste, c(lapply(vars, function(v) as.character(d[[v]])), sep = "|")), key)]
    }
    eta
  }
  m <- stats::glm(claim_count ~ offset(log(exposure)) + region * vehicle, stats::poisson(), d)
  r <- glm_rate_table(m, d)
  expect_identical(c(r$base$region, r$base$vehicle), c("North", "car"))
  p <- stats::predict(m, data.frame(region = "North", vehicle = c("car", "motorcycle", "van"), exposure = 1), type = "response")
  expect_equal(r$factors$vehicle$relativity, unname(p / p[1]))
  inter <- r$factors[[3]]
  expect_true(all(inter$relativity[inter$region == "North" | inter$vehicle == "car"] == 1))
  expect_equal(rebuilt(m, r), unname(stats::predict(m, d) - log(d$exposure)))
  # an interaction without its main effects still gets a table for each variable
  only <- stats::glm(claim_count ~ offset(log(exposure)) + region:vehicle, stats::poisson(), d)
  r_only <- glm_rate_table(only, d)
  expect_length(r_only$factors, 3)
  expect_equal(rebuilt(only, r_only), unname(stats::predict(only, d) - log(d$exposure)))
  # a number in an interaction: the region table is at the base age, not age 0
  m2 <- stats::glm(claim_count ~ offset(log(exposure)) + age * region, stats::poisson(), d)
  r2 <- glm_rate_table(m2, d)
  q <- stats::predict(m2, data.frame(age = r2$base$age, region = c("East", "North"), exposure = 1), type = "response")
  expect_equal(r2$factors$region$relativity[r2$factors$region$region == "East"], unname(q[1] / q[2]))
})

test_that("a number made a factor shows every level, and the logit table starts from the base odds", {
  d <- motor_policies
  m <- stats::glm(claim_count ~ offset(log(exposure)) + factor(age) + region, stats::poisson(), d)
  r <- glm_rate_table(m, d, 20)
  expect_equal(nrow(r$factors$age), length(unique(d$age)))
  expect_true(r$exact)
  d$any_claim <- as.integer(d$claim_count > 0)
  logit <- glm_rate_table(stats::glm(any_claim ~ age + region, stats::binomial(), d), d)
  expect_equal(logit$base_odds, exp(logit$constant))
  long <- glm_rate_table_long(logit)
  expect_identical(long$rating_factor[1], "Base odds")
  expect_equal(long$odds_ratio[1], logit$base_odds)
})

#the predictions a rate table gives for the rows of d, by its values, its bands and the lines between numbers
rates_price <- function(rates, d) {
  eta <- rates$constant
  for (f in rates$factors) {
    vars <- glm_factor_variables(f)
    if (length(vars) == 1) {
      eta <- eta + refined_effect(f, vars, d[[vars]], rates$bands[[vars]])
    } else {
      at <- lapply(vars, function(v) if (is.null(rates$bands[[v]])) as.character(d[[v]]) else glm_band_text(rates$bands[[v]], d[[v]]))
      eta <- eta + f$effect[match(do.call(paste, at), do.call(paste, lapply(vars, function(v) as.character(f[[v]]))))]
    }
  }
  exp(eta) * d$exposure
}

test_that("a number used only in bands has a row per band, which gives every prediction", {
  d <- motor_policies
  fit <- function(terms) stats::glm(stats::as.formula(paste("claim_count ~ offset(log(exposure)) +", terms)), stats::poisson(), d)
  for (terms in c("region + cut(vehicle_value, c(-Inf, 15200, 23500, Inf))", "region * cut(vehicle_value, c(-Inf, 15200, 23500, Inf))",
                  "cut(age, c(17, 25, 40, 85)) + cut(age, c(17, 30, 85))", "cut(age, c(18, 25, 40, 85), include.lowest = TRUE)",
                  "cut(age, c(18, 25, 40, 85), right = FALSE, include.lowest = TRUE)")) {
    m <- fit(terms)
    rates <- glm_rate_table(m, d)
    expect_true(rates$exact)
    expect_equal(rates_price(rates, d), unname(stats::fitted(m)), tolerance = 1e-10)
    for (f in rates$factors) expect_equal(sum(f$rows), nrow(d))
  }
  values <- glm_rate_table(fit("cut(vehicle_value, c(-Inf, 15200, 23500, Inf))"), d)
  expect_identical(values$factors$vehicle_value$vehicle_value, c("Up to 15200", "Over 15200 to 23500", "Over 23500"))
  expect_identical(values$base$vehicle_value, "Over 15200 to 23500")
  #a curve beside the bands is a number at its values, as before
  expect_type(glm_rate_table(fit("age + cut(age, c(17, 40, 85))"), d)$factors$age$age, "integer")
  #the texts of the bands read back as their limits
  limits <- glm_band_limits(glm_bands_text(c(-Inf, -1.5, 2, Inf), big.mark = ""))
  expect_equal(limits$from, c(-Inf, -1.5, 2))
  expect_equal(limits$to, c(-1.5, 2, Inf))
  other_end <- glm_band_limits(glm_bands_text(c(1, 2, 3), right = FALSE, lowest = TRUE, big.mark = ""))
  expect_identical(other_end$from_included, c(TRUE, TRUE))
  expect_identical(other_end$to_included, c(FALSE, TRUE))
  expect_null(glm_band_limits(c("Up to 5", "North")))
})

test_that("the values shown of a number in a narrow range stay apart", {
  latitude <- seq(51.2, 51.8, length.out = 5000)
  shown <- glm_rating_values(latitude)$values
  expect_length(shown, 100)
  expect_lt(max(diff(shown)), 0.01)
  #three digits where they are enough
  expect_equal(glm_rating_values(seq(1000, 50000, length.out = 5000), 20)$values, signif(seq(1000, 50000, length.out = 20), 3))
})

test_that("a column with a name of the rate table's own, or a level with no rows, is an error that says what to do", {
  d <- rating_data(500)
  d$base <- d$region
  expect_error(glm_rate_table(stats::glm(claims ~ base, stats::poisson(), d), d), "the column 'base' has the name of a column of the table itself")
  d <- d[!(d$region == "E" & d$van), ]
  expect_error(glm_rate_table(stats::glm(claims ~ interaction(region, van), stats::poisson(), d), d), "no row the model was fitted to is at E.TRUE")
})

test_that("a file whose columns read as another type is scored, or refused in plain words", {
  d <- rating_data(1000)
  d$code <- c(N = "A", S = "2", E = "100000")[d$region]
  m <- stats::glm(claims ~ offset(log(exposure)) + code, stats::poisson(), d)
  s <- glm_score(m, data.frame(code = c(2, 100000, 3), exposure = 1))
  expect_equal(s$data$prediction, c(unname(stats::predict(m, data.frame(code = c("2", "100000"), exposure = 1), type = "response")), NA))
  expect_equal(s$unseen, 1)
  curve <- stats::glm(stats::as.formula("claims ~ offset(log(exposure)) + ns(age, 3) + region", env = glm_formula_env()), stats::poisson(), d)
  for (blank in c("age", "region")) {
    new <- d[1:3, ]
    new[[blank]] <- NA
    expect_identical(glm_score(curve, new)$incomplete, 3L)
    expect_identical(glm_score(curve, new)$data$prediction, rep(NA_real_, 3))
  }
  new$age <- c("40", "n/a", "50")
  expect_error(glm_score(curve, new), "the file's column 'age' has text, such as '40', where the model has numbers")
})

#the predictions of a rate table read as the JSON says: on the straight line between two values of a number
read_rate_table <- function(rates, d) {
  eta <- rep(rates$constant, nrow(d))
  for (f in rates$factors) {
    vars <- glm_factor_variables(f)
    number <- vars[vapply(vars, function(v) is.numeric(f[[v]]), logical(1))]
    others <- setdiff(vars, number)
    of <- function(x) if (length(others)) as.character(x[[others]]) else rep("", nrow(x))
    for (level in unique(of(f))) {
      row <- of(d) == level
      at <- of(f) == level
      eta[row] <- eta[row] + if (length(number)) stats::approx(f[[number]][at], f$effect[at], d[[number]][row], rule = 2)$y else f$effect[at]
    }
  }
  exp(eta)
}

test_that("a number shown at quantiles has more values where a straight line would misread its curve", {
  d <- rating_data()
  set.seed(3)
  d$value <- round(stats::rlnorm(nrow(d), 10, 0.6))
  fit <- function(terms) stats::glm(stats::as.formula(paste("claims ~", terms), env = glm_formula_env()), stats::poisson(), d)
  furthest <- function(terms) {
    m <- fit(terms)
    max(abs(read_rate_table(glm_rate_table(m, d), d) / stats::fitted(m) - 1))
  }
  # (up to 41% off for the few highest values, and 33% in the interaction, before)
  expect_lt(furthest("bs(value, df = 5)"), 0.006)
  expect_lt(furthest("bs(age, df = 8) * van"), 0.011)
  expect_lt(furthest("age + cut(age, c(17, 40, 60, 90)) * region"), 0.011)
  # the base is among the values of an interaction, and a straight line needs no more of them
  line <- glm_rate_table(fit("age * van"), d)
  crossed <- line$factors[[3]]
  expect_true(line$base$age %in% crossed$age)
  expect_true(all(crossed$effect[crossed$base] == 0) && any(crossed$base))
  expect_lte(nrow(crossed), 26)
  # a refined table keeps the values of the fitted one
  m <- fit("bs(value, df = 5) + region")
  tariff <- refine_relativities(m, d, list(region = list(max = 1.05)))
  expect_identical(tariff$rates$factors$value$value, glm_rate_table(m, d)$factors$value$value)
  expect_equal(read_rate_table(tariff$rates, d), predict(tariff, d), tolerance = 0.005)
})

test_that("a scored file says how many rows have a number outside the model's bands", {
  d <- rating_data()
  m <- stats::glm(claims ~ offset(log(exposure)) + cut(age, c(17, 40, 80)), stats::poisson(), d)
  new <- d[1:6, ]
  new$age <- c(18, 95, NA, 12, 40, 41)
  new$exposure[6] <- -1
  scored <- suppressWarnings(glm_score(m, new))
  expect_identical(c(scored$predicted, scored$incomplete, scored$outside), c(2L, 1L, 3L))
})

test_that("the report writes whole numbers in full and every coefficient, and a price takes the offset of the formula", {
  skip_server_on_cran()
  expect_identical(glm_shown_values(c(50000, 100000, 1234567)), c("50,000", "100,000", "1,234,567"))
  expect_identical(glm_shown_values(c(0.5, 1 / 3)), c("0.5", "0.333333"))
  spec <- function(formula, offset = "None") list(formula = formula, offset = offset, offset_log = TRUE)
  expect_identical(glm_times_exposure(spec("region + offset(log(exposure))")), " (times exposure)")
  expect_identical(glm_times_exposure(spec("offset(log(a) + b) + region", "exposure")), " (times exposure and exp(log(a) + b))")
  expect_identical(glm_times_exposure(spec("region", "exposure")), " (times its exposure)")
  expect_identical(glm_times_exposure(spec("region")), "")
  d <- rating_data()
  d$value <- sample(c(1e5, 2e5, 1e6), nrow(d), TRUE)
  d$twice <- 2 * d$value
  path <- tempfile(fileext = ".csv")
  utils::write.csv(d, path, row.names = FALSE)
  shiny::testServer(GLMFittingToolServer, {
    session$setInputs(data_source = "CSV File", csv_file = list(datapath = path, name = "claims.csv"), submit = 1)
    session$setInputs(response_variable = "claims", glm_distribution = "poisson", link_function = "log", offset = "None", weights = "None",
                      formula = "region + value + twice + offset(log(exposure))", holdout_share = "0", fit_model = 1)
    html <- paste(readLines(output$download_glm_report, warn = FALSE), collapse = " ")
    expect_match(html, ">100,000<", fixed = TRUE)
    expect_no_match(html, "1e+05", fixed = TRUE)
    expect_match(html, "<td[^>]*>twice</td>")
    expect_match(html, "A dash marks a term that is aliased", fixed = TRUE)
    expect_match(html, "in every rating factor (times exposure)", fixed = TRUE)
  })
})

test_that("a whole number made levels keeps its rates whatever its size, and dates are refused in plain words", {
  d <- rating_data()
  #100000 is the level "100000" of a whole number, and "1e+05" of another
  d$code <- c(100000L, 200000L, 350000L)[d$age %% 3 + 1]
  for (codes in list(d$code, as.numeric(d$code))) {
    d$code <- codes
    m <- stats::glm(claims ~ offset(log(exposure)) + factor(code) + region, stats::poisson(), d)
    f <- glm_rate_table(m, d)$factors$code
    expect_equal(f$code, c(100000, 200000, 350000))
    expect_equal(f$rows, as.numeric(table(d$code)))
    for (type in list(as.integer, as.numeric)) {
      scored <- glm_score(m, transform(d[1:50, ], code = type(code)))
      expect_equal(scored$data$prediction, unname(stats::predict(m, d[1:50, ], type = "response")))
    }
  }
  d$start <- as.Date("2025-01-01") + d$age
  expect_error(glm_rate_table(stats::glm(claims ~ start, stats::poisson(), d), d), "'start' has dates", fixed = TRUE)
})

test_that("a file whose rows are all F, or all codes with leading zeros, is scored as the model's levels", {
  d <- rating_data()
  d$gender <- ifelse(d$van, "F", "M")
  d$trade <- c("01", "02", "A1")[d$age %% 3 + 1]
  m <- stats::glm(claims ~ offset(log(exposure)) + gender * region + factor(trade) + age, stats::poisson(), d)
  tariff <- refine_relativities(m, d, list(age = list(max = 1.05), trade = list(max = 1.05)))
  path <- tempfile(fileext = ".csv")
  on.exit(unlink(path))
  rows <- which(d$gender == "F" & d$trade != "A1")[1:40]
  utils::write.csv(d[rows, ], path, row.names = FALSE)
  #(read.csv's rule takes F for FALSE)
  policies <- glm_read_policies(path, list())
  expect_type(policies$gender, "logical")
  scored <- glm_score(m, policies, "claims")
  expect_identical(c(scored$predicted, scored$unseen), c(40L, 0L))
  expect_equal(scored$data$prediction, unname(stats::predict(m, d[rows, ], type = "response")))
  expect_equal(predict(tariff, policies), predict(tariff, d[rows, ]))
  #a level the model does not know is still none of its own
  expect_identical(glm_file_levels(c(1, 7, NA), c("01", "02")), c("01", "7", NA))
})

test_that("the table of two curves crossed is near the model at every policy", {
  skip_slow_on_cran()
  library(splines)
  model <- glm(claim_count ~ ns(age, 4) * ns(vehicle_value, 3) + offset(log(exposure)), poisson, motor_policies)
  rates <- glm_rate_table(model, motor_policies)
  # (each effect read off the tables along both numbers)
  table <- rates$factors[[3]]
  expect_lt(nrow(table), 3000)
  at <- function(v) sort(unique(table[[v]]))
  cells <- matrix(table$effect, length(at("age")), length(at("vehicle_value")))
  one <- function(f, x) approx(f[[1]], f$effect, x, rule = 2)$y
  both <- function(x, y) {
    along <- vapply(seq_along(at("vehicle_value")), function(j) approx(at("age"), cells[, j], x, rule = 2)$y, numeric(length(x)))
    vapply(seq_along(x), function(i) approx(at("vehicle_value"), along[i, ], y[i], rule = 2)$y, numeric(1))
  }
  d <- motor_policies
  effect <- one(rates$factors[[1]], d$age) + one(rates$factors[[2]], d$vehicle_value) + both(d$age, d$vehicle_value)
  off <- exp(rates$constant + effect) * d$exposure / predict(model, d, type = "response") - 1
  expect_lt(max(abs(off)), 0.02)
})

test_that("the chart of a three-way interaction is where its table is not all 1", {
  f <- expand.grid(age = c(20, 40), value = seq(1, 20), region = c("East", "North"), stringsAsFactors = FALSE)
  f$base <- f$age == 40 & f$value == 1 & f$region == "East"
  f$effect <- ifelse(f$region == "East", 0, f$value / 100)
  f$relativity <- exp(f$effect)
  words <- unlist(glm_rate_chart(f, list(relativity = "Relativity", link = "log")))
  expect_true("age, region = North" %in% words)
  # eight lines spread over the values, the last with them
  expect_true("value = 20" %in% words)
})

test_that("the rate table's distance from the model is that of its predictions at the rows fitted", {
  library(splines)
  d <- motor_policies
  model <- glm(claim_count ~ ns(age, 4) + region + ns(vehicle_value, 3) + offset(log(exposure)), poisson, d)
  rates <- glm_rate_table(model, d, max_values = 10)
  off <- glm_table_error(rates, model, d)
  gap <- abs(read_rate_table(rates, d) * d$exposure / fitted(model) - 1)
  expect_false(off$exact)
  expect_equal(c(off$largest, off$average), c(max(gap), mean(gap)))
  expect_match(glm_table_error_value(off), "%$")
  expect_identical(glm_table_error_value(utils::modifyList(off, list(average = 2e-5)), "average"), "under 0.01%")
  # none where every value is in the table, odds with the logit link, and the prediction itself without a relativity
  exact <- glm(claim_count ~ region + offset(log(exposure)), poisson, d)
  none <- glm_table_error(glm_rate_table(exact, d), exact, d)
  expect_lt(none$largest, 1e-9)
  expect_identical(glm_table_error_value(none), "None")
  odds <- glm(as.numeric(claim_count > 0) ~ ns(vehicle_value, 3), binomial, d)
  expect_identical(glm_table_error(glm_rate_table(odds, d, 10), odds, d)$of, "odds")
  plain <- glm(claim_count ~ ns(vehicle_value, 3), gaussian, d)
  table <- glm_rate_table(plain, d, 10)
  off <- glm_table_error(table, plain, d)
  expect_false(off$relative)
  expect_equal(off$largest, max(abs(table$constant + approx(table$factors[[1]][[1]], table$factors[[1]]$effect, d$vehicle_value, rule = 2)$y - fitted(plain))))
  # a tariff against its own prediction
  tariff <- refine_relativities(model, d, list(region = list(max = 1.05)), max_values = 10)
  off <- glm_table_error(tariff$rates, tariff, glm_rows_used(model, d))
  expect_equal(off$largest, max(abs(read_rate_table(tariff$rates, d) * d$exposure / predict(tariff, d) - 1)), tolerance = 1e-6)
})
