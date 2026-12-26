#The GLM tool's fit, called as a function: what the tool's inputs describe, checked against the
#data, without a running tool

glm_spec <- function(...) {
  utils::modifyList(list(response = "claim_count", family = "poisson", link = "log", power = 1.5,
                         formula = "region + vehicle", offset = "exposure", offset_log = TRUE, weights = "None",
                         holdout = "0", seed = 1L), list(...))
}

test_that("the tool's fit is the glm() of its spec, on the rows not held out", {
  fit <- glm_fit_model(glm_spec(), motor_policies)
  direct <- stats::glm(claim_count ~ offset(log(exposure)) + region + vehicle, family = stats::poisson(),
                       data = motor_policies)
  expect_equal(unname(stats::coef(fit$model)), unname(stats::coef(direct)))
  expect_identical(fit$spec$link, "log")
  expect_false(any(fit$test))
  held <- glm_fit_model(glm_spec(holdout = "0.2"), motor_policies)
  expect_equal(sum(held$test), round(0.2 * nrow(motor_policies)))
  expect_equal(stats::nobs(held$model), nrow(motor_policies) - sum(held$test))
})

test_that("the tool's fit stops with a message the tool can show", {
  expect_error(glm_fit_model(glm_spec(), NULL), "import data")
  expect_error(glm_fit_model(glm_spec(response = "nothing"), motor_policies), "choose the response column")
  expect_error(glm_fit_model(glm_spec(formula = "claim_count ~ region"), motor_policies), "only the terms after ~")
  expect_error(glm_fit_model(glm_spec(formula = "system('x')"), motor_policies), "may only use")
  expect_error(glm_fit_model(glm_spec(offset = "region"), motor_policies), "offset column must be numeric")
  #what R says of these does not tell a user what to change
  d <- motor_policies[1:500, ]
  d$none <- 0
  d$from <- seq_len(nrow(d)) - 1
  expect_error(glm_fit_model(glm_spec(formula = "ns(log(from), 3)"), d), "'log(from)' is infinite in 1 row, as the logarithm of 0 is", fixed = TRUE)
  expect_error(glm_fit_model(glm_spec(formula = "log(from) + region"), d), "'log(from)' is infinite", fixed = TRUE)
  expect_no_error(glm_fit_model(glm_spec(formula = "pmax(log(from), 0) + region"), d))
  expect_error(glm_fit_model(glm_spec(formula = "claim_count + region"), d), "'claim_count' is in the formula too")
  expect_error(glm_fit_model(glm_spec(formula = "region = 1"), d), "could not be read: it has an =")
  expect_error(glm_fit_model(glm_spec(weights = "none"), d), "every weight in 'none' is 0")
  expect_error(glm_fit_model(glm_spec(response = "none"), d), "'none' is 0 in every row")
  spec <- glm_spec(response = "claim_cost", family = "gaussian", link = "log", offset = "None")
  message <- tryCatch(glm_fit_model(spec, d), error = conditionMessage)
  expect_match(glm_fit_error_hint(message, spec), "the gaussian family with the log link needs a response above 0")
  #a model without coefficients has an empty table of them
  expect_identical(nrow(glm_relativity_table(glm_fit_model(glm_spec(formula = "0"), d)$model)), 0L)
})

test_that("a column name that is not syntactic is quoted in a formula", {
  expect_identical(glm_term("age"), "age")
  expect_identical(glm_term("vehicle value"), "`vehicle value`")
  expect_identical(glm_offset_term("exposure", TRUE), "offset(log(exposure))")
  expect_null(glm_offset_term("None", TRUE))
})

test_that("no column name can close its backticks and add terms that run", {
  #a name ending in a backslash once closed the backticks: the rest of the name was code
  crafted <- "a\\` + I(stop(\"the column name ran\")) #"
  for (name in c(crafted, "a`b", "a\\", "x\ny", "Caf\u00e9 \U0001F600")) {
    expect_identical(as.character(str2lang(glm_term(name))), name)
  }
  set.seed(1)
  d <- data.frame(y = stats::rpois(60, 1), x = stats::runif(60))
  d[[crafted]] <- stats::runif(60)
  d[["a\\"]] <- stats::runif(60)
  fit <- glm_fit_model(glm_spec(response = "y", formula = "x", offset = "None"), d)
  #stepwise selection, which takes every column as a candidate unless some are chosen
  expect_no_error(glm_stepwise(fit$model, d, candidates = setdiff(names(d), "y")))
  expect_error(glm_stepwise(fit$model, d, candidates = "not_there"), "not a column")
  skip_if_not_installed("glmnet")
  expect_no_error(glm_penalised(fit$model, d, candidates = c(crafted, "a\\"), "lasso"))
})

test_that("Tweedie fits of high powers converge, and a fit that does not is refused", {
  cost <- glm_spec(response = "claim_cost", family = "tweedie", formula = "age + region + vehicle + log(vehicle_value)")
  for (p in c(1.8, 1.9)) {
    fit <- glm_fit_model(utils::modifyList(cost, list(power = p)), motor_policies)
    expect_true(fit$model$converged)
  }
  expect_error(glm_fit_model(utils::modifyList(cost, list(power = 2.5)), motor_policies), "between 1 and 2")
  expect_error(glm_fit_model(utils::modifyList(cost, list(power = 1)), motor_policies), "between 1 and 2")
  # a fit stopped before it converged
  expect_error(glm_fit_model(glm_spec(formula = "age + region + vehicle"),
                             transform(motor_policies, claim_count = claim_count * 0 + c(1, rep(0, 9999)))[1:200, ]),
               NA)
})

test_that("'.' leaves out a column that is part of the outcome, and a response with a space can be penalised", {
  fit <- glm_fit_model(glm_spec(formula = "."), motor_policies)
  expect_match(fit$left_out[["claim_cost"]], "part of the outcome")
  expect_false("claim_cost" %in% all.vars(stats::formula(fit$model)))
  expect_true(glm_leaks_response(motor_policies$claim_cost, motor_policies$claim_count))
  expect_false(glm_leaks_response(motor_policies$age, motor_policies$claim_count))
  skip_if_not_installed("glmnet")
  spaced <- motor_policies
  names(spaced)[names(spaced) == "claim_count"] <- "Claim Count"
  fit <- glm_fit_model(glm_spec(response = "Claim Count", holdout = "0.2"), spaced)
  training <- fit$data[!fit$test, , drop = FALSE]
  penalised <- glm_penalised(fit$model, training, c("age", "vehicle_value"), "lasso")
  # (it used to stop: the response was written into the formula without backticks)
  expect_identical(penalised$penalty, "lasso")
  expect_equal(nrow(penalised$summary), 2)
})

test_that("a text column named in the formula that is an identifier, or has too many values, is refused at once", {
  t0 <- Sys.time()
  expect_error(glm_fit_model(glm_spec(formula = "policy_id + age"), motor_policies),
               "'policy_id' has 10,000 different values, one per row: it looks like an identifier")
  expect_lt(as.numeric(difftime(Sys.time(), t0, units = "secs")), 5)
  #in an interaction, or written in backticks, it is caught too
  expect_error(glm_fit_model(glm_spec(formula = "region:policy_id"), motor_policies), "looks like an identifier")
  expect_error(glm_fit_model(glm_spec(formula = "`policy_id`"), motor_policies), "looks like an identifier")
  #a factor with more levels than the tool fits, though each repeats
  many <- motor_policies
  many$district <- factor(sprintf("D%04d", rep(seq_len(1200), length.out = nrow(many))))
  expect_error(glm_fit_model(glm_spec(formula = "district"), many), "1,200 different values, each a coefficient of its own: more than the 1,000")
  #fewer values are fitted as before, and numeric identifiers are one coefficient, not refused
  many$area <- factor(sprintf("A%02d", rep(seq_len(40), length.out = nrow(many))))
  expect_true(inherits(glm_fit_model(glm_spec(formula = "area + region"), many)$model, "glm"))
  many$row <- seq_len(nrow(many))
  expect_true(inherits(glm_fit_model(glm_spec(formula = "region + row"), many)$model, "glm"))
})

test_that("cut() with a number of bands is fitted with its breaks, so other rows fall in the same bands", {
  d <- motor_policies
  fit <- glm_fit_model(glm_spec(formula = "cut(age, 5) + region"), d)
  direct <- stats::glm(claim_count ~ offset(log(exposure)) + cut(age, 5) + region, stats::poisson(), d)
  expect_equal(unname(stats::fitted(fit$model)), unname(stats::fitted(direct)), tolerance = 1e-10)
  expect_identical(fit$spec$formula, "cut(age, 5) + region")
  young <- d$age < 60
  expect_equal(glm_predict_all(fit$model, d[young, ])$predicted, unname(stats::fitted(direct))[young], tolerance = 1e-10)
  expect_equal(nrow(glm_rate_table(fit$model, d)$factors$age), 5)
})

test_that("a column of poly() with missing values is an error that says what to use", {
  d <- motor_policies[1:1000, ]
  d$age[3] <- NA
  expect_error(glm_fit_model(glm_spec(formula = "poly(age, 2)"), d), "use ns() or bs() instead", fixed = TRUE)
  expect_equal(stats::nobs(glm_fit_model(glm_spec(formula = "ns(age, df = 2)"), d)$model), 999)
})

test_that("the outcome a binomial model predicts is said on the page and in the report", {
  d <- motor_policies[1:2000, ]
  d$had <- ifelse(d$claim_count > 0, "claim", "none")
  words <- "the probability that had is 'none', not 'claim'"
  spec <- glm_spec(response = "had", family = "binomial", link = "logit", offset = "None", formula = "region")
  fit <- glm_fit_model(spec, d)
  expect_identical(glm_outcome_words(fit$spec, fit$data), words)
  expect_equal(mean(stats::fitted(fit$model)), mean(d$had == "none"))
  expect_identical(glm_outcome_words(spec, data.frame(had = factor(c("a", "b", "c")))), "the probability that had is anything but 'a'")
  expect_identical(glm_outcome_words(spec, data.frame(had = c(TRUE, FALSE))), "the probability that had is TRUE")
  expect_null(glm_outcome_words(spec, data.frame(had = c(0, 1))))
  expect_null(glm_outcome_words(glm_spec(), d))
  skip_server_on_cran()
  path <- tempfile(fileext = ".csv")
  on.exit(unlink(path))
  utils::write.csv(d, path, row.names = FALSE)
  shiny::testServer(GLMFittingToolServer, {
    session$setInputs(data_source = "CSV File", csv_file = list(datapath = path, name = "claims.csv"), submit = 1)
    session$setInputs(response_variable = "had", glm_distribution = "binomial", link_function = "logit", offset = "None", weights = "None",
                      formula = "region", holdout_share = "0", refinements = "", fit_model = 1)
    said <- function(html) gsub("&#39;", "'", html, fixed = TRUE)
    expect_match(said(output$model_stats$html), words, fixed = TRUE)
    expect_match(said(output$coefficients_table$html), words, fixed = TRUE)
    expect_match(said(output$rate_stats$html), "that had is 'none', not 'claim'", fixed = TRUE)
    expect_match(said(paste(readLines(output$download_glm_report, warn = FALSE), collapse = "\n")), words, fixed = TRUE)
  })
})

test_that("a frequency weighted by its exposure warns once that it has no AIC, not once for every value", {
  d <- motor_policies
  d$frequency <- d$claim_count / d$exposure
  fit <- glm_fit_model(list(response = "frequency", family = "poisson", link = "log", formula = "region", offset = "None", offset_log = TRUE,
                            weights = "exposure", holdout = "0", seed = 1L), d)
  expect_identical(fit$warnings, "the response has values that are not whole numbers, so the model has no AIC")
  expect_equal(unname(coef(fit$model)), unname(coef(glm(claim_count ~ region + offset(log(exposure)), poisson(), d))), tolerance = 1e-6)
})

test_that("the import refuses statements that change the database, with or without a semicolon", {
  fine <- c("SELECT * FROM policies", "WITH c AS (SELECT * FROM p) SELECT * FROM c;", "SELECT 'a;b' AS x, [update], \"delete\", last_update FROM p -- drop it",
            "SELECT * FROM p WHERE note = 'please delete; it''s old' /* insert */")
  for (sql in fine) expect_true(glm_tool_check_select(sql))
  wrong <- c("SELECT 1 DELETE FROM policies", "SELECT * INTO copy FROM policies", "WITH c AS (SELECT * FROM p) DELETE FROM c", "SELECT 1 EXEC sp_x",
             "SELECT 1; SELECT 2", "UPDATE p SET a = 1", "SELECT '\\' , ' ; DELETE FROM x; -- '", "SELECT 1 -- '\nDELETE FROM p -- '", "SELECT /* ' */ 1 DROP TABLE p /* ' */")
  for (sql in wrong) expect_error(glm_tool_check_select(sql), "reads the")
})

test_that("a formula with too many levels or arithmetic outside I() is refused before it is fitted", {
  d <- data.frame(n = rep(0:1, 200), id = 1:400, year = rep(2020:2023, 100), a = sprintf("a%d", 1:400 %% 40), b = sprintf("b%d", 1:400 %% 30), x = 1:400 / 7)
  problem <- function(terms) glm_too_many_levels(stats::as.formula(paste("n ~", terms)), d, "n")
  expect_match(problem("factor(id)"), "looks like an identifier")
  expect_match(problem("a:b"), "1,200 combinations")
  expect_null(problem("factor(year) * a + x"))
  expect_null(problem("id + a + b"))
  arithmetic <- function(terms) glm_formula_arithmetic(stats::as.formula(paste("n ~", terms)))
  expect_match(arithmetic("x + x^2"), "write I(x^2)", fixed = TRUE)
  expect_match(arithmetic("x / 1000"), "write I(x/1000)", fixed = TRUE)
  for (fine in c("(a + b)^2", ".^2", "I(x^2) + log(x / 1000)", "a * b - 1", "1", "a / b")) expect_null(arithmetic(fine))
})

test_that("the term tests are drop1()'s", {
  d <- motor_policies
  model <- glm(claim_count ~ age * region + vehicle_value + offset(log(exposure)), poisson, d, na.action = stats::na.exclude)
  found <- glm_term_tests(model)$table
  known <- stats::drop1(model, test = "none")[-1, ]
  expect_equal(found$term, rownames(known))
  expect_equal(found$parameters, known$Df)
  expect_equal(found$deviance, known$Deviance - model$deviance, tolerance = 1e-6)
})

test_that("the page says when the choices have changed since the fit, and shows the data of an example", {
  skip_server_on_cran()
  set.seed(1)
  d <- data.frame(n = rpois(300, 1), x = rnorm(300), g = sample(c("a", "b"), 300, TRUE))
  file <- tempfile(fileext = ".csv")
  on.exit(unlink(file), add = TRUE)
  utils::write.csv(d, file, row.names = FALSE)
  shiny::testServer(GLMFittingToolServer, {
    expect_error(output$selected_input_data_table, "Import data to see a preview")
    session$setInputs(data_source = "CSV File", csv_file = list(datapath = file, name = "d.csv"), csv_header = TRUE, csv_sep = ",",
                      csv_quote = "\"", csv_dec = ".", submit = 1)
    session$setInputs(response_variable = "n", glm_distribution = "poisson", link_function = "log", offset = "None", weights = "None",
                      formula = "x", holdout_share = "0", holdout_seed = 1, tweedie_power = 1.5, fit_model = 1)
    expect_no_match(output$model_stats$html, "changed since")
    # a choice that this model does not use
    session$setInputs(tweedie_power = 1.7, holdout_seed = 2, offset_log = TRUE)
    expect_no_match(output$model_stats$html, "changed since")
    session$setInputs(formula = "x + g")
    expect_match(output$model_stats$html, "changed since this fit: click Fit model")
    expect_match(output$model_downloads$html, "changed since this fit")
    session$setInputs(fit_model = 2)
    expect_no_match(output$model_stats$html, "changed since")
  })
  shiny::testServer(GLMFittingToolServer, {
    session$setInputs(try_example = 1)
    expect_match(output$selected_input_data_table$html, "<table")
  })
})
