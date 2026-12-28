#refining a fitted GLM into a tariff, and the bands of a number

refine_data <- function(n = 4000) {
  set.seed(5)
  d <- data.frame(age = sample(18:70, n, TRUE), region = sample(c("N", "S", "E"), n, TRUE, c(5, 3, 2)), exposure = round(stats::runif(n, 0.2, 1), 3),
                  van = factor(sample(c("car", "van"), n, TRUE)), stringsAsFactors = FALSE)
  d$claims <- stats::rpois(n, d$exposure * exp(-1.2 + 0.0008 * (d$age - 45)^2 + 0.3 * (d$region == "N") + 0.2 * (d$van == "van")))
  d
}

refine_model <- function(d, terms = "ns(age, 6) + region + van") {
  stats::glm(stats::as.formula(paste("claims ~ offset(log(exposure)) +", terms), env = glm_formula_env()), stats::poisson(), d)
}

test_that("a relativity set by hand is a model with it as an offset, and the total is kept", {
  d <- refine_data()
  m <- refine_model(d)
  tariff <- refine_relativities(m, d, list(region = list(set = c(E = 1.25, S = 0.9))))
  base <- glm_rate_table(m, d)$base$region
  set <- log(c(N = 1, E = 1.25, S = 0.9))
  expect_identical(base, "N")
  d$by_hand <- unname(set[d$region])
  hand <- stats::glm(stats::as.formula("claims ~ offset(log(exposure) + by_hand) + ns(age, 6) + van", env = glm_formula_env()), stats::poisson(), d)
  expect_equal(predict(tariff, d), unname(stats::fitted(hand)), tolerance = 1e-8)
  expect_equal(sum(predict(tariff, d)), sum(d$claims), tolerance = 1e-8)
  expect_equal(tariff$deviance[["tariff"]], hand$deviance, tolerance = 1e-8)
  expect_gt(tariff$deviance[["tariff"]], tariff$deviance[["fitted"]])
  r <- tariff$relativities
  expect_equal(r$tariff[r$rating_factor == "region" & r$level %in% c("E", "S")][order(c("E", "S"))], c(1.25, 0.9))
  expect_identical(unique(r$rating_factor[r$refined]), "region")
  expect_output(print(tariff), "E set to 1.25, S set to 0.9")
})

test_that("the tariff's table gives every prediction, with and without fitting the others again", {
  d <- refine_data()
  m <- refine_model(d)
  changes <- list(age = list(smooth = 2, min = 0.8, max = 1.3))
  for (refit in c(TRUE, FALSE)) {
    tariff <- refine_relativities(m, d, changes, refit = refit)
    product <- tariff$rates$base_rate * d$exposure
    for (name in names(tariff$rates$factors)) {
      f <- tariff$rates$factors[[name]]
      expect_equal(f$relativity[f$base], 1)
      product <- product * f$relativity[match(as.character(d[[name]]), as.character(f[[name]]))]
    }
    expect_equal(unname(product), predict(tariff, d), tolerance = 1e-8)
    expect_equal(sum(predict(tariff, d)), sum(d$claims), tolerance = 1e-8)
    others <- tariff$relativities[tariff$relativities$rating_factor == "region", ]
    if (!refit) expect_equal(others$tariff, others$fitted) else expect_false(isTRUE(all.equal(others$tariff, others$fitted)))
  }
  age <- tariff$rates$factors$age
  expect_true(all(age$relativity >= 0.8 - 1e-12 & age$relativity <= 1.3 + 1e-12))
  expect_equal(max(age$relativity), 1.3)
})

test_that("smoothing gives back a curve that is already as smooth, and a line is a line", {
  d <- refine_data()
  linear <- refine_model(d, "age + region")
  same <- refine_relativities(linear, d, list(age = list(smooth = 1)))
  expect_equal(predict(same, d), unname(stats::fitted(linear)), tolerance = 1e-7)
  curved <- refine_relativities(refine_model(d), d, list(age = list(smooth = 1)))
  steps <- diff(curved$rates$factors$age$effect)
  expect_equal(steps, rep(steps[1], length(steps)), tolerance = 1e-8)
})

test_that("a number between its table's values is on the line between them, and beyond them flat", {
  d <- refine_data()
  tariff <- refine_relativities(refine_model(d), d, list(age = list(smooth = 3)), max_values = 10)
  f <- tariff$rates$factors$age
  new <- data.frame(age = c(f$age[2], (f$age[2] + f$age[3]) / 2, 5, 99), region = "N", van = "car", exposure = 1)
  p <- log(predict(tariff, new) / tariff$rates$base_rate)
  others <- vapply(c("region", "van"), function(v) tariff$rates$factors[[v]]$effect[match(as.character(new[[v]][1]), as.character(tariff$rates$factors[[v]][[v]]))], numeric(1))
  expect_equal(p - sum(others), c(f$effect[2], mean(f$effect[2:3]), f$effect[1], f$effect[nrow(f)]), tolerance = 1e-8)
  expect_true(is.na(predict(tariff, transform(new[1, ], region = "W"))))
  scored <- glm_score(tariff, transform(new, region = c("N", "W", "S", NA)), response = "claims")
  expect_identical(c(scored$predicted, scored$unseen, scored$incomplete), c(2L, 1L, 1L))
})

test_that("weights, a logit link and rows with missing values are taken as the model took them", {
  d <- refine_data()
  d$region[1:5] <- NA
  d$rate <- d$claims / d$exposure
  weighted <- stats::glm(rate ~ age + region + van, stats::quasipoisson(), d, weights = exposure, na.action = stats::na.exclude)
  t1 <- refine_relativities(weighted, d, list(region = list(set = c(S = 0.95))))
  used <- !is.na(d$region)
  expect_equal(sum(predict(t1, d)[used] * d$exposure[used]), sum(d$claims[used]), tolerance = 1e-7)
  expect_true(all(is.na(predict(t1, d)[!used])))
  d$any <- as.integer(d$claims > 0)
  odds <- stats::glm(any ~ age + region, stats::binomial(), d)
  t2 <- refine_relativities(odds, d, list(region = list(max = 1.05)))
  expect_lte(max(t2$rates$factors$region$relativity), 1.05 + 1e-12)
  expect_equal(sum(predict(t2, d), na.rm = TRUE), sum(d$any[used]), tolerance = 1e-7)
  expect_equal(t2$base_rate[["tariff"]], t2$rates$base_odds)
  expect_output(print(t2), "Base odds")
})

test_that("changes that cannot be made are errors that say why", {
  d <- refine_data(1500)
  m <- refine_model(d)
  expect_error(refine_relativities(m, d, list(colour = list(max = 2))), "no rating factor 'colour'")
  expect_error(refine_relativities(m, d, list(region = list(smooth = 2))), "levels, not numbers")
  expect_error(refine_relativities(m, d, list(region = list(set = stats::setNames(1.2, glm_rate_table(m, d)$base$region)))), "is the base")
  expect_error(refine_relativities(m, d, list(region = list(set = c(W = 1.2)))), "no value 'W'")
  expect_error(refine_relativities(m, d, list(region = list(max = 0.9))), "at least 1")
  expect_error(refine_relativities(m, d, list(region = list(cap = 2))), "not 'cap'")
  expect_error(refine_relativities(m, d, list(list(max = 2))), "named by rating factor")
  expect_error(refine_relativities(refine_model(d, "age * region"), d, list(age = list(max = 2))), "interaction")
  expect_error(refine_relativities(stats::glm(claims ~ age, data = d), d, list(age = list(max = 2))), "identity link")
  expect_error(refine_relativities(m, d[1:100, ], list(region = list(max = 2))), "not in it")
})

test_that("the bands are the splits with the largest fall in deviance", {
  x <- rep(1:10, each = 50)
  claims <- rep(c(3, 3, 3, 1, 1, 1, 1, 2, 2, 2), each = 50)
  b <- suggest_bands(x, claims, bands = 3)
  expect_equal(b$breaks, c(-Inf, 3, 7, Inf))
  expect_equal(b$table$claims, c(450, 200, 300))
  expect_equal(b$table$rate, c(3, 1, 2) / 1.9)
  expect_equal(b$explained, 1)
  #the first split alone, against every split tried by hand
  one <- suggest_bands(x, claims, bands = 2)$breaks[2]
  deviance <- vapply(1:9, function(k) sum(vapply(split(claims, x <= k), function(v) sum(v) * log(mean(v)), numeric(1))), numeric(1))
  expect_equal(one, which.max(deviance))
  #no band under the share asked for, and nothing to split is an error
  expect_true(all(suggest_bands(x, claims, bands = 10, min_share = 0.25)$table$exposure >= 125))
  expect_error(suggest_bands(rep(1, 5), 1:5), "single value")
  expect_error(suggest_bands(1:5, rep(0, 5)), "no claims")
  expect_equal(round_between(24, 25), 24)
  expect_equal(round_between(1234, 1310), 1300)
  expect_equal(round_between(0.123, 0.127), 0.123)
})

test_that("the list of changes reads as it is written, whatever the names", {
  changes <- list(age = list(smooth = 3, min = 0.7, max = 1.8, reason = "Fair | agreed: yes"),
                  `body, type` = list(set = c(`max 3` = 1.1, `a=b` = 0.9, `say "x"` = 1.25, North = 1)))
  text <- refinement_write(changes)
  expect_identical(refinement_read(text), changes)
  expect_identical(refinement_read(" \n"), list())
  expect_identical(refinement_read("age: Smooth 2,, MAX 1.5\n\n"), list(age = list(smooth = 2, max = 1.5)))
  for (bad in c("age", "age:", "age: smooth", "age: cap 2", "age: N = x", "age: N = 1, N = 2", "age: max 2\nage: min 0.5", "\"age: max 2", "age: ,", "age: 1 = 2 = 3")) {
    expect_error(refinement_read(bad), "the line '")
  }
})

test_that("the JSON has the whole tariff, and the price it describes is the prediction", {
  skip_if_not_installed("jsonlite")
  d <- refine_data(1500)
  m <- refine_model(d)
  tariff <- refine_relativities(m, d, list(age = list(smooth = 2)))
  spec <- list(response = "claims", family = "poisson", formula = "ns(age, 6) + region + van", offset = "exposure", weights = "None")
  json <- glm_rate_json(tariff$rates, spec, tariff)
  j <- jsonlite::fromJSON(json, simplifyVector = FALSE)
  expect_identical(j$refinements, list("age: smooth 2"))
  expect_identical(j$tables$base_is, "rate")
  row <- d[7, ]
  price <- j$tables$base * row$exposure
  for (f in j$tables$factors) {
    value <- row[[f$name]]
    k <- which(vapply(f$rows, function(r) if (is.numeric(value)) isTRUE(all.equal(r[[f$name]], value)) else r[[f$name]] == value, logical(1)))
    price <- price * f$rows[[k]]$relativity
  }
  expect_equal(price, predict(tariff, row), tolerance = 1e-9)
  #the fingerprint is of the tables alone, not of when or how they were written
  again <- jsonlite::fromJSON(glm_rate_json(tariff$rates, spec, created = as.POSIXct("2020-01-01", tz = "UTC")), simplifyVector = FALSE)
  expect_identical(again$fingerprint, j$fingerprint)
  expect_match(j$fingerprint, "^[0-9a-f]{64}$")
  other <- refine_relativities(m, d, list(age = list(smooth = 3)))
  expect_false(identical(jsonlite::fromJSON(glm_rate_json(other$rates, spec))$fingerprint, j$fingerprint))
})

refine_server_inputs <- function(session) {
  session$setInputs(data_source = "Example", submit = 1)
  session$setInputs(glm_distribution = "poisson", link_function = "log", response_variable = "claim_count", offset = "exposure", offset_log = TRUE,
                    weights = "None", formula = "ns(age, df = 4) + region + vehicle", holdout_share = "0.2", holdout_seed = 1, rate_values = 100,
                    refine_refit = TRUE, refinements = "", fit_model = 1)
}

test_that("the tool's rates, scores, rate impact and report follow the refinements", {
  skip_server_on_cran()
  shiny::testServer(GLMFittingToolServer, {
    refine_server_inputs(session)
    fitted_base <- rate_table()$base_rate
    expect_null(tariff())
    expect_null(output$refine_result)
    session$setInputs(refinements = "age: smooth 2, max 1.5 | Agreed\nregion: East = 0.8")
    result <- fit_result()
    by_hand <- refine_relativities(fitted_model(), result$data[!result$test, ], list(age = list(smooth = 2, max = 1.5), region = list(set = c(East = 0.8))))
    expect_equal(rate_table()$factors, by_hand$rates$factors)
    expect_false(isTRUE(all.equal(rate_table()$base_rate, fitted_base)))
    session$setInputs(rate_factor = "region")
    expect_match(output$rate_table_ui$html, "As fitted", fixed = TRUE)
    expect_match(output$refine_result$html, "Test rows", fixed = TRUE)
    #the scored file, the policies and the report are the tariff's
    path <- tempfile(fileext = ".csv")
    utils::write.csv(motor_policies[1:50, ], path, row.names = FALSE)
    session$setInputs(csv_header = TRUE, csv_sep = ",", csv_dec = ".", csv_quote = "\"")
    session$setInputs(score_file = list(datapath = path, name = "new.csv"))
    expect_equal(scored()$data[[scored()$column]], predict(by_hand, motor_policies[1:50, ]))
    session$setInputs(impact_source = "model", impact_basis = "overall", impact_overall = 0, impact_threshold = 10, impact_example = 1)
    policies <- glm_impact_example()
    expect_equal(impact()$policies, rate_impact(policies$current_premium, predict(by_hand, policies), overall = 0)$policies)
    expect_match(output$impact_plot_note$html, "tariff's predictions", fixed = TRUE)
    html <- paste(readLines(output$download_glm_report, warn = FALSE), collapse = "\n")
    expect_match(html, 'id="refinements"', fixed = TRUE)
    expect_match(html, "Agreed", fixed = TRUE)
    #the downloads
    expect_match(paste(readLines(output$download_rates_json), collapse = ""), "\"refinements\":[\"age: smooth 2, max 1.5 | Agreed\"", fixed = TRUE)
    #without the list, the model's again, and the file is scored again
    session$setInputs(refinements = "")
    expect_equal(rate_table()$base_rate, fitted_base)
    expect_equal(scored()$data[[scored()$column]], unname(stats::predict(fitted_model(), motor_policies[1:50, ], type = "response")))
    #a list that cannot be applied is said wherever its rates would be
    session$setInputs(refinements = "colour: max 2")
    expect_error(rate_table(), "The refinements cannot be applied: The model has no rating factor 'colour'", fixed = TRUE)
    expect_error(impact(), "cannot be applied", fixed = TRUE)
  })
})

test_that("the form puts its change on the list, and the bands go in the formula", {
  skip_server_on_cran()
  shiny::testServer(GLMFittingToolServer, {
    sent <- list()
    session$sendInputMessage <- function(inputId, message) sent[[inputId]] <<- message
    refine_server_inputs(session)
    session$setInputs(refinements = "region: East = 0.8", rate_factor = "age", refine_smooth = "3", refine_min = NA, refine_max = 1.6, refine_set = "",
                      refine_reason = "Too steep", refine_add = 1)
    expect_identical(sent$refinements$value, "region: East = 0.8\nage: smooth 3, max 1.6 | Too steep")
    #a change that cannot be made is not put on the list
    sent$refinements <- NULL
    session$setInputs(rate_factor = "region", refine_add = 2)
    expect_null(sent$refinements)
    session$setInputs(bands_column = "vehicle_value", bands_count = 4, suggest_bands = 1)
    b <- suggested_bands()
    expect_true(b$beyond)
    expect_match(b$term, "^cut\\(vehicle_value, c\\(-Inf, .*Inf\\)\\)$")
    expect_null(glm_formula_problem(b$term))
    session$setInputs(use_bands = 1)
    expect_identical(sent$formula$value, paste("ns(age, df = 4) + region + vehicle +", b$term))
    session$setInputs(bands_column = "nothing", suggest_bands = 2)
    expect_match(output$bands_result$html, "choose a column of numbers", fixed = TRUE)
  })
})

test_that("the bands take the place of their column's own terms, and read in words", {
  expect_identical(glm_formula_with_bands("ns(age, df = 4) + region + age:region + log(age)", "age", "cut(age, c(1, 2))"), "region + age:region + cut(age, c(1, 2))")
  expect_identical(glm_formula_with_bands("1", "age", "x"), "x")
  expect_identical(glm_formula_with_bands("", "age", "x"), "x")
  expect_identical(glm_formula_with_bands("`my age` + b", "my age", "x"), "b + x")
  expect_identical(glm_bands_text(c(-Inf, 15200, 23500, Inf)), c("Up to 15,200", "Over 15,200 to 23,500", "Over 23,500"))
  expect_identical(glm_bands_text(c(-Inf, 0.5, Inf)), c("Up to 0.5", "Over 0.5"))
})

test_that("a model without relativities is written as effects to add", {
  skip_if_not_installed("jsonlite")
  d <- refine_data(500)
  m <- stats::glm(claims ~ age + region, data = d)
  rates <- glm_rate_table(m, d)
  j <- jsonlite::fromJSON(glm_rate_json(rates, list(response = "claims", family = "gaussian", formula = "age + region", offset = "None", weights = "None")), simplifyVector = FALSE)
  expect_identical(j$tables$base_is, "prediction")
  expect_match(j$how_to_price, "Add the effects")
  region <- j$tables$factors[[2]]$rows
  effect <- vapply(region, function(r) r$effect, numeric(1))[vapply(region, function(r) r$region, character(1)) == "S"]
  expect_equal(j$tables$base + effect, unname(stats::predict(m, data.frame(age = rates$base$age, region = "S"))), tolerance = 1e-9)
})

test_that("the pricing workbook's sheets have a formula for every factor", {
  skip_if_not_installed("writexl")
  d <- refine_data(1500)
  spec <- list(response = "claims", family = "poisson", formula = "", offset = "exposure", weights = "None")
  m <- refine_model(d, "ns(age, 4) + region:van + region + van")
  sheets <- glm_pricing_workbook(glm_rate_table(m, d), spec)
  expect_identical(sheets$Price$Item, c("Base rate", "age", "region", "van", "region \u00d7 van", "Exposure: exposure", "Prediction"))
  expect_error(glm_pricing_workbook(glm_rate_table(refine_model(d, "age * region"), d), spec), "cannot look up an interaction with a number")
  expect_error(glm_pricing_workbook(glm_rate_table(stats::glm(claims ~ age, data = d), d), spec), "log or the logit")
})

#the price of a pricing workbook with these cells typed in, by working out its formulas in R
workbook_price <- function(sheets, typed) {
  records <- function(x) vapply(attr(x, "records"), function(r) r$formula, character(1))
  formulas <- list(B = records(sheets$Price$Value), C = records(sheets$Price[[3]]))
  for (item in names(typed)) {
    x <- typed[[item]]
    formulas$B[match(item, sheets$Price$Item)] <- paste0("=", if (is.character(x)) paste0("\"", x, "\"") else format(x, digits = 15))
  }
  column <- function(letters) Reduce(function(a, b) 26 * a + b, match(strsplit(letters, "")[[1]], LETTERS))
  env <- list(
    range = function(letters, from, to) sheets$Tables[[column(letters)]][from:to - 1],
    cell = function(letters, row) value(letters, row), rows = function(from, to) from:to,
    INDEX = function(x, i) x[i], IF = function(test, yes, no) if (test) yes else no, SUMPRODUCT = sum, EXP = exp, "NA" = function() NA,
    MATCH = function(x, table, type) if (type == 0) match(as.character(x), as.character(table)) else findInterval(x, table),
    EXACT = function(x, key) x == key, ISLOGICAL = is.logical,
    "%&%" = function(a, b) paste0(glm_level_text(a), b)
  )
  value <- function(letters, row) {
    x <- sub("^=", "", formulas[[letters]][row - 1])
    x <- gsub("ROW\\(Tables!\\$[A-Z]+\\$(\\d+):\\$[A-Z]+\\$(\\d+)\\)", "rows(\\1, \\2)", x)
    x <- gsub("Tables!\\$([A-Z]+)\\$(\\d+):\\$[A-Z]+\\$(\\d+)", "range('\\1', \\2, \\3)", x)
    x <- gsub("^PRODUCT\\(C(\\d+):C(\\d+)\\)", "prod(vapply(\\1:\\2, function(i) as.numeric(cell('C', i)), numeric(1)))", x)
    x <- gsub("\\$?\\b([BC])\\$?(\\d+)\\b", "cell('\\1', \\2)", x, perl = TRUE)
    x <- gsub("(?<![<>=])=(?!=)", "==", gsub("&", "%&%", x), perl = TRUE)
    x <- gsub("NA()", "NA", x, fixed = TRUE)
    eval(str2lang(x), env)
  }
  value("C", nrow(sheets$Price) + 1)
}

test_that("the pricing workbook takes an offset that is not logged as it is, on the scale of the link", {
  skip_if_not_installed("writexl")
  d <- motor_policies
  d$log_exposure <- log(d$exposure)
  fit <- glm_fit_model(list(response = "claim_count", family = "poisson", link = "log", formula = "region", offset = "log_exposure", offset_log = FALSE,
                            weights = "None", holdout = "0", seed = 1L), d)
  sheets <- glm_pricing_workbook(glm_rate_table(fit$model, d), fit$spec)
  offset <- grep("log_exposure", sheets$Price$Item, value = TRUE)
  price <- workbook_price(sheets, stats::setNames(list("North", log(0.5)), c("region", offset)))
  expect_equal(price, unname(stats::predict(fit$model, data.frame(region = "North", log_exposure = log(0.5)), type = "response")), tolerance = 1e-9)
})

test_that("the pricing workbook's formulas give the prediction, with bands and with either kind of offset", {
  skip_if_not_installed("writexl")
  d <- motor_policies
  d$log_exposure <- log(d$exposure)
  d$any <- as.integer(d$claim_count > 0)
  terms <- "region * cut(vehicle_value, c(-Inf, 15200, 23500, Inf)) + ns(age, df = 3)"
  spec <- function(...) utils::modifyList(list(response = "claim_count", family = "poisson", link = "log", formula = terms, offset = "exposure",
                                               offset_log = TRUE, weights = "None", holdout = "0", seed = 1L), list(...))
  #a value on the limit of two bands is in the lower
  rows <- c(7, which(d$vehicle_value == 23500)[1])
  for (s in list(spec(), spec(offset = "log_exposure", offset_log = FALSE),
                 spec(response = "any", family = "binomial", link = "logit", offset = "log_exposure", offset_log = FALSE))) {
    fit <- glm_fit_model(s, d)
    sheets <- glm_pricing_workbook(glm_rate_table(fit$model, d), fit$spec)
    offset <- grep("^(Exposure|Offset): ", sheets$Price$Item, value = TRUE)
    expect_length(offset, 1)
    typed_in <- function(i) c(as.list(d[i, c("region", "vehicle_value", "age")]), stats::setNames(list(d[[s$offset]][i]), offset))
    price <- vapply(rows, function(i) workbook_price(sheets, typed_in(i)), numeric(1))
    expect_equal(price, unname(stats::predict(fit$model, d[rows, ], type = "response")), tolerance = 1e-9)
    how <- glm_rate_json(glm_rate_table(fit$model, d), fit$spec)
    expect_match(how, if (s$offset_log) "every factor x exposure" else "every factor x exp(log_exposure)", fixed = TRUE)
  }
  typed <- glm_fit_model(spec(offset = "None", formula = "region + offset(log(exposure))"), d)
  expect_error(glm_pricing_workbook(glm_rate_table(typed$model, d), typed$spec), "does not price the formula's own offset(log(exposure))", fixed = TRUE)
})

test_that("a band's relativity can be set, by its name or by a value of an earlier version's list, and a curve goes through its values", {
  skip_if_not_installed("jsonlite")
  d <- motor_policies
  m <- stats::glm(claim_count ~ offset(log(exposure)) + region + cut(vehicle_value, c(-Inf, 15200, 23500, Inf)), stats::poisson(), d)
  #a limit that holds nothing changes no premium, for a band or for a number in a narrow range
  expect_equal(predict(refine_relativities(m, d, list(vehicle_value = list(max = 100))), d), unname(stats::fitted(m)), tolerance = 1e-9)
  by_name <- refine_relativities(m, d, list(vehicle_value = list(set = c("Over 23500" = 1.6))))
  over <- d$vehicle_value > 23500
  ratio <- predict(by_name, d) / unname(stats::fitted(refine_relativities(m, d, list(vehicle_value = list(set = c("Over 23500" = 1))))$model))
  expect_equal(max(ratio[over]) / min(ratio[!over & d$vehicle_value > 15200]), 1.6, tolerance = 0.02)
  by_value <- refine_relativities(m, d, list(vehicle_value = list(set = c("25400" = 1.6, "93100" = 1.6))))
  expect_equal(predict(by_value, d), predict(by_name, d))
  expect_error(refine_relativities(m, d, list(vehicle_value = list(set = c("25400" = 1.6, "93100" = 1.5)))), "twice")
  for (refit in c(TRUE, FALSE)) {
    curve <- refine_relativities(m, d, list(vehicle_value = list(smooth = 2)), refit = refit)
    expect_type(curve$rates$factors$vehicle_value$vehicle_value, "double")
    expect_equal(sum(predict(curve, d)), sum(d$claim_count), tolerance = 1e-7)
  }
  spec <- list(response = "claim_count", family = "poisson", formula = "", offset = "exposure", weights = "None")
  factor <- jsonlite::fromJSON(glm_rate_json(by_name$rates, spec), simplifyVector = FALSE)$tables$factors[[2]]
  expect_identical(factor$kind, "band")
  expect_identical(factor$bands$vehicle_value[[2]], list(band = "Over 15200 to 23500", from = 15200L, to = 23500L, from_included = FALSE, to_included = TRUE))
})

test_that("the report is written, and says so, when the refinements cannot be applied", {
  skip_server_on_cran()
  shiny::testServer(GLMFittingToolServer, {
    refine_server_inputs(session)
    session$setInputs(refinements = "colour: max 2")
    html <- paste(readLines(output$download_glm_report, warn = FALSE), collapse = "\n")
    expect_match(html, "The refinements cannot be applied: The model has no rating factor", fixed = TRUE)
    expect_match(html, "So this report has no rate table", fixed = TRUE)
  })
})

test_that("a refined code has a relativity at its own values only, as the model has", {
  d <- refine_data()
  set.seed(8)
  d$code <- sample(c(1, 2, 4, 7), nrow(d), TRUE)
  m <- refine_model(d, "factor(code) + region")
  new <- d[c(1, 1, 1, 1), ]
  new$code <- c(2, 3, 9, 7)
  capped <- refine_relativities(m, d, list(code = list(max = 1.5)))
  expect_identical(is.na(predict(capped, new)), c(FALSE, TRUE, TRUE, FALSE))
  expect_equal(predict(capped, new), glm_predict_all(m, new)$predicted, tolerance = 1e-9)
  scored <- glm_score(capped, new)
  expect_identical(c(scored$predicted, scored$unseen), c(2L, 2L))
  # a curve through the codes has a value between them, and then the row is not one without a rate
  curve <- refine_relativities(m, d, list(code = list(smooth = 2)))
  expect_true(all(is.finite(predict(curve, new))))
  expect_identical(glm_score(curve, new)$unseen, 0L)
  spec <- list(response = "claims", family = "poisson", formula = "factor(code) + region", offset = "exposure", weights = "None")
  kind <- function(rates) sub('.*"name":"code","variables":\\["code"\\],"kind":"([a-z]+)".*', "\\1", glm_rate_json(rates, spec))
  expect_identical(kind(glm_rate_table(m, d)), "level")
  expect_identical(kind(curve$rates), "number")
})

test_that("the pricing workbook tells apart levels that differ in their case or have a wildcard, and looks codes up", {
  skip_if_not_installed("writexl")
  d <- refine_data()
  set.seed(9)
  d$area <- sample(c("east", "East", "A*", "Ab"), nrow(d), TRUE)
  d$code <- sample(c(1, 2, 100000), nrow(d), TRUE)
  d$night <- sample(c(TRUE, FALSE), nrow(d), TRUE)
  m <- refine_model(d, "area + factor(code) * region + night")
  sheets <- glm_pricing_workbook(glm_rate_table(m, d), list(response = "claims", family = "poisson", formula = "", offset = "exposure", weights = "None"))
  item <- sheets$Price$Item
  formula_of <- function(name) attr(sheets$Price$Relativity, "records")[[match(name, item)]]$formula
  # (a MATCH would take "east" for "East" and "A*" for "Ab")
  expect_match(formula_of("area"), "EXACT(", fixed = TRUE)
  expect_match(formula_of("region"), "MATCH\\(\\$B\\$[0-9]+&\"\"")
  expect_match(formula_of("code"), ",0))$")
  expect_match(formula_of("night"), "ISLOGICAL", fixed = TRUE)
  rows <- match(c("east", "East", "A*", "Ab"), d$area)
  price <- vapply(rows, function(i) {
    workbook_price(sheets, c(as.list(d[i, c("area", "code", "region")]), night = as.character(d$night[i]), "Exposure: exposure" = d$exposure[i]))
  }, numeric(1))
  expect_equal(price, unname(stats::predict(m, d[rows, ], type = "response")), tolerance = 1e-9)
})

test_that("a model whose offset is glm()'s argument is refused, as its refit would lose it", {
  model <- glm(claim_count ~ age + region, poisson, motor_policies, offset = log(exposure))
  expect_error(refine_relativities(model, motor_policies, list(age = list(max = 100))), "offset in the formula")
  model <- glm(claim_count ~ age + region + offset(log(exposure)), poisson, motor_policies)
  tariff <- refine_relativities(model, motor_policies, list(age = list(max = 100)))
  expect_equal(predict(tariff, motor_policies), unname(predict(model, motor_policies, type = "response")), tolerance = 0.01, ignore_attr = TRUE)
})

test_that("bands go in a formula whose columns need quotes", {
  d <- data.frame(y = 1:6, `Driver Age` = 21:26, check.names = FALSE)
  f <- glm_formula_with_bands("`Driver Age` + z", "Driver Age", "cut(`Driver Age`, c(20, 23, 26))")
  expect_no_error(str2lang(f))
  expect_match(f, "cut(`Driver Age`", fixed = TRUE)
})

test_that("a code of 100,000 has its own rate in a refined tariff", {
  d <- refine_data()
  d$excess <- rep(c(0, 500, 100000, 200000), length.out = nrow(d))
  m <- refine_model(d, "factor(excess) + region")
  #(a change that changes nothing prices as the model does)
  tariff <- refine_relativities(m, d, list(excess = list(max = 50)))
  expect_equal(unname(predict(tariff, d)), unname(stats::fitted(m)), tolerance = 1e-6)
})
