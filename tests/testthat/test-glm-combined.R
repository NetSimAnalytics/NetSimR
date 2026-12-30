#the significance of a model's terms, and the rate table of a frequency and a severity model together

combined_data <- function() {
  d <- motor_policies[1:6000, ]
  #(ages that all have claims: the severity's table is flat beyond those of its own rows)
  d$age <- pmin(pmax(d$age, 20), 68)
  d$average_cost <- ifelse(d$claim_count > 0, d$claim_cost / d$claim_count, NA_real_)
  d
}
combined_spec <- function(...) {
  utils::modifyList(list(response = "claim_count", family = "poisson", link = "log", offset = "exposure", offset_log = TRUE, weights = "None",
                         formula = "age + region + vehicle"), list(...))
}
severity_spec <- function(formula) combined_spec(response = "average_cost", family = "Gamma", offset = "None", weights = "claim_count", formula = formula)
combined_fit <- function(spec, d) {
  fit <- glm_fit_model(spec, d)
  list(model = fit$model, rates = glm_rate_table(fit$model, glm_rows_used(fit$model, fit$data), 200))
}
#the price of each policy from the product's tables, as a rating engine reads them
combined_price <- function(rates, d) {
  total <- rep(rates$constant, nrow(d))
  for (name in names(rates$factors)) total <- total + glm_effect_at(rates, name, d)
  exp(total)
}

test_that("the test of each term is that of the model without it", {
  d <- combined_data()
  model <- glm_fit_model(combined_spec(formula = "age + region * vehicle"), d)$model
  tests <- glm_term_tests(model)
  expect_identical(tests$table$term, c("age", "region:vehicle"))
  expect_identical(tests$within, c("region", "vehicle"))
  without <- stats::glm(claim_count ~ offset(log(exposure)) + region * vehicle, stats::poisson(), d)
  expect_equal(tests$table$deviance[1], without$deviance - model$deviance, tolerance = 1e-8)
  expect_equal(tests$table$p_value[1], stats::anova(without, model, test = "Chisq")$`Pr(>Chi)`[2], tolerance = 1e-8)
  #allowing for a dispersion of 1 or more never makes a term more significant
  expect_true(all(tests$table$p_dispersed >= tests$table$p_value))
  #an F test where the dispersion is estimated
  gamma <- glm_fit_model(severity_spec("age + region"), d)$model
  without <- stats::update(gamma, . ~ . - region, data = d, family = stats::Gamma("log"))
  by_r <- stats::anova(without, gamma, test = "F")
  f <- glm_term_tests(gamma)
  expect_equal(f$table$statistic[2], by_r$F[2], tolerance = 1e-8)
  expect_equal(f$table$p_value[2], by_r$`Pr(>F)`[2], tolerance = 1e-8)
  expect_true(all(is.na(f$table$p_dispersed)))
  #a term that is another one again has no parameters of its own, and an empty model no terms
  d$twice <- 2 * d$age
  aliased <- glm_term_tests(glm_fit_model(combined_spec(formula = "age + twice + region"), d)$model)
  expect_identical(aliased$table$p_value[1:2], c(NA_real_, NA_real_))
  expect_match(glm_term_test_cells(aliased)$`p-value`[1], netsimr_dash, fixed = TRUE)
  expect_identical(nrow(glm_term_tests(glm_fit_model(combined_spec(formula = ""), d)$model)$table), 0L)
})

test_that("the product prices every policy at its frequency times its average claim", {
  skip_slow_on_cran()
  d <- combined_data()
  check <- function(first, second, tolerance = 1e-8) {
    a <- combined_fit(combined_spec(formula = first), d)
    b <- combined_fit(severity_spec(second), d)
    rates <- glm_combined_rates(a$rates, b$rates, c("claim_count", "average_cost"))
    known <- is.finite(combined_price(rates, d))
    expect_gt(mean(known), 0.98)
    one <- transform(d, exposure = 1)
    expected <- stats::predict(a$model, one, type = "response") * stats::predict(b$model, d, type = "response")
    expect_equal(combined_price(rates, d)[known], unname(expected)[known], tolerance = tolerance)
    for (f in rates$factors) {
      expect_equal(f$relativity[f$base], 1)
      expect_equal(f$relativity, attr(f, "parts")$first * attr(f, "parts")$second)
      expect_equal(unlist(attr(f, "parts")[f$base, ], use.names = FALSE), c(1, 1))
    }
    expect_equal(prod(rates$base_rates), rates$base_rate)
    rates
  }
  #the factors of either, at the first's base values
  rates <- check("age + region", "vehicle + age")
  expect_identical(names(rates$factors), c("age", "region", "vehicle"))
  #a curve, and the same number in bands
  check("ns(age, 3) + region", "cut(age, c(17, 30, 50, 90)) + region")
  #bands with other breaks: the bands between the breaks of both
  rates <- check("cut(age, c(17, 25, 40, 90))", "cut(age, c(17, 30, 40, 90)) + vehicle")
  expect_identical(rates$factors$age$age, c("Over 17 to 25", "Over 25 to 30", "Over 30 to 40", "Over 40 to 90"))
  #interactions, of one model and of both, with other base values
  check("region * vehicle + age", "region + age")
  check("region + age", "region * vehicle")
  check("region * vehicle", "vehicle * region + age")
  check("region * age", "vehicle * age + ns(age, 2)", tolerance = 1e-3)
  #a code has its own values
  d$code <- d$age %% 4
  rates <- check("factor(code) + region", "factor(code)")
  expect_identical(rates$codes, "code")
})

test_that("an interaction of a number has a rate at every value of it in the product", {
  d <- combined_data()
  a <- function(formula) combined_fit(combined_spec(formula = formula), d)$rates
  b <- function(formula) combined_fit(severity_spec(formula), d)$rates
  one <- transform(d, exposure = 1)
  #bands or a curve in one model's interaction, and the number a code in the other: every code has them
  for (first in c("cut(age, c(17, 30, 50, 90)) * region", "age * region")) {
    rates <- glm_combined_rates(a(first), b("factor(age)"), c("claim_count", "average_cost"))
    expect_identical(sort(unique(rates$factors[[grep("region", names(rates$factors), value = TRUE)[2]]]$age)), sort(rates$factors$age$age))
    known <- d$age %in% rates$factors$age$age
    expected <- stats::predict(glm_fit_model(combined_spec(formula = first), d)$model, one[known, ], type = "response") *
      stats::predict(glm_fit_model(severity_spec("factor(age)"), d)$model, d[known, ], type = "response")
    expect_equal(combined_price(rates, d[known, ]), unname(expected), tolerance = 1e-8)
  }
  #two numbers: on the lines between the values of both, and no value is said to have no rate
  d$score <- round(seq(0, 10, length.out = nrow(d)), 2)
  both <- glm_combined_rates(a("age * score + region"), b("vehicle + age"), c("claim_count", "average_cost"))
  expect_null(both$missing)
  expected <- stats::predict(glm_fit_model(combined_spec(formula = "age * score + region"), d)$model, transform(d, exposure = 1), type = "response") *
    stats::predict(glm_fit_model(severity_spec("vehicle + age"), d)$model, d, type = "response")
  expect_equal(combined_price(both, d), unname(expected), tolerance = 1e-6)
  #a code that is text in the other model's file, whatever its size
  d$code <- c(100000L, 200000L, 350000L)[d$age %% 3 + 1]
  first <- a("factor(code)")
  d$code <- as.character(d$code)
  d$code[which(d$claim_count > 0)[1:40]] <- "A1"
  mixed <- glm_combined_rates(first, b("code"), c("claim_count", "average_cost"))
  expect_identical(mixed$factors$code$code, c("100000", "200000", "350000"))
  expect_identical(mixed$missing$level, "A1")
})

test_that("a level that one model does not have is left out and named", {
  d <- combined_data()
  d$region[d$region == "West" & d$claim_count > 0] <- "North"
  a <- combined_fit(combined_spec(formula = "region + vehicle"), d)
  b <- combined_fit(severity_spec("region"), d)
  rates <- glm_combined_rates(a$rates, b$rates, c("claim_count", "average_cost"))
  expect_false("West" %in% rates$factors$region$region)
  expect_identical(rates$missing$level, "West")
  expect_match(glm_combined_missing(rates), "region = West (average_cost)", fixed = TRUE)
  #a logit, or two exposures, do not multiply
  logit <- combined_fit(combined_spec(response = "any", family = "binomial", link = "logit", offset = "None", formula = "region"), transform(d, any = as.numeric(claim_count > 0)))
  expect_error(glm_combined_rates(logit$rates, b$rates), "log link only")
  expect_error(glm_combined_spec(combined_spec(), combined_spec(response = "cost")), "exposure twice")
  spec <- glm_combined_spec(severity_spec("region"), combined_spec())
  expect_identical(glm_offset_words(spec), "exposure")
})

test_that("the tool keeps a rate table, multiplies the next by it and saves the product", {
  skip_server_on_cran()
  path <- tempfile(fileext = ".csv")
  on.exit(unlink(path), add = TRUE)
  utils::write.csv(combined_data(), path, row.names = FALSE, na = "")
  shiny::testServer(GLMFittingToolServer, {
    session$setInputs(data_source = "CSV File", csv_file = list(datapath = path, name = "policies.csv"), submit = 1)
    choose <- function(spec, click) {
      session$setInputs(response_variable = spec$response, glm_distribution = spec$family)
      session$setInputs(link_function = "identity")
      session$setInputs(link_function = "log", offset = spec$offset, offset_log = TRUE, weights = spec$weights, formula = spec$formula, holdout_share = "0",
                        fit_model = click)
    }
    sent <- list()
    session$sendInputMessage <- function(inputId, message) if (!is.null(message$value)) sent[[inputId]] <<- message$value
    choose(combined_spec(), 1)
    expect_match(output$term_tests_table$html, "dispersion allowed for")
    expect_null(output$combine_result)
    #a model whose rates cannot be made says why, not that there is none
    session$setInputs(refinements = "nothing: max 2", refine_refit = TRUE)
    notes <- character(0)
    testthat::with_mocked_bindings(session$setInputs(combine_keep = 0), showNotification = function(ui, ...) notes <<- c(notes, as.character(ui)))
    expect_match(notes, "no rating factor 'nothing'", fixed = TRUE)
    session$setInputs(refinements = "region: East = 1.25", refine_refit = TRUE)
    session$setInputs(combine_keep = 1)
    expect_match(output$combine_kept$html, "as refined")
    #(the list goes with the table: the box is emptied for the other model, and the list can still be read)
    expect_match(output$combine_kept$html, "region: East = 1.25", fixed = TRUE)
    expect_identical(sent$refinements, "")
    session$setInputs(refinements = "")
    #the kept model itself is not multiplied by itself
    expect_null(combined())
    choose(severity_spec("age + vehicle"), 2)
    rates <- combined()
    expect_identical(names(rates$factors), c("age", "region", "vehicle"))
    expect_equal(rates$factors$region$relativity[rates$factors$region$region == "East"], 1.25)
    session$setInputs(combine_factor = "vehicle")
    expect_match(output$combine_table$html, "Together")
    expect_no_match(output$combine_table$html, "outside a model")
    session$setInputs(combine_factor = "age")
    expect_match(output$combine_table$html, "At a value outside a model.*s own data, its relativity is that of the nearest value")
    session$setInputs(combine_factor = "vehicle")
    expect_match(output$combine_result$html, "times its exposure")
    long <- utils::read.csv(output$download_combined, check.names = FALSE, fileEncoding = "UTF-8-BOM")
    expect_equal(long$relativity, long$claim_count * long$average_cost, tolerance = 1e-8)
    json <- jsonlite::fromJSON(output$download_combined_json, simplifyVector = FALSE)
    expect_match(json$how_to_price, "x exposure", fixed = TRUE)
    expect_equal(json$tables$base, rates$base_rate)
    if (requireNamespace("writexl", quietly = TRUE)) expect_true(file.exists(output$download_combined_workbook))
    report <- paste(readLines(output$download_glm_report, warn = FALSE, encoding = "UTF-8"), collapse = " ")
    expect_match(report, "Frequency and severity together")
    expect_match(report, "Significance of each term")
    expect_match(report, "kept from a model of 'policies.csv'|kept from a model of &#39;policies.csv&#39;")
    #the kept table can go, and does not stay for the example
    session$setInputs(combine_remove = 1)
    expect_null(combined())
    session$setInputs(combine_keep = 2)
    expect_false(is.null(kept_rates()))
    session$setInputs(try_example = 1)
    expect_null(kept_rates())
  })
})

test_that("two models of the same response are not multiplied", {
  expect_error(glm_combined_spec(combined_spec(), combined_spec()), "both models predict claim_count")
  expect_no_error(glm_combined_spec(combined_spec(), severity_spec("age")))
  expect_error(glm_combined_spec(combined_spec(), combined_spec(response = "claim_cost", offset = "None"), c(TRUE, TRUE)), "the claims count twice")
  expect_no_error(glm_combined_spec(combined_spec(), severity_spec("age"), c(TRUE, FALSE)))
})

test_that("levels rated at next to nothing are named", {
  d <- data.frame(n = c(rpois(60, 3) + 1, rep(0, 20)), area = rep(c("a", "b", "c", "d"), each = 20), stringsAsFactors = TRUE)
  fit <- suppressWarnings(combined_fit(list(response = "n", family = "poisson", link = "log", offset = "None", offset_log = TRUE, weights = "None", formula = "area"), d))
  expect_match(glm_rates_of_nothing(fit$rates), "area = d (20 rows)", fixed = TRUE)
  fit <- combined_fit(list(response = "n", family = "poisson", link = "log", offset = "None", offset_log = TRUE, weights = "None", formula = "area"), droplevels(d[1:60, ]))
  expect_null(glm_rates_of_nothing(fit$rates))
})

test_that("levels are named also when the one with no claims is the base", {
  rates <- list(relativity = "relativity", factors = list(area = data.frame(area = c("a", "b"), effect = c(0, 18), relativity = c(1, exp(18)), base = c(TRUE, FALSE), rows = c(9, 90))))
  expect_match(glm_rates_of_nothing(rates), "area = a (9 rows)", fixed = TRUE)
  rates$factors$area$relativity <- c(1, 1.5)
  expect_null(glm_rates_of_nothing(rates))
})
