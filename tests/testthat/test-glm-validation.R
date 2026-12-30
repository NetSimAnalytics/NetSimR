#the GLM fitting tool's validation and variable selection: rows held out for testing, the
#deviance per row, the Gini coefficient, lift and double lift tables, and stepwise selection

#claims with two rating factors that matter (age, region, vehicle) and two that do not
glm_selection_data <- function(n = 4000) {
  set.seed(5)
  d <- data.frame(policy_id = sprintf("P%05d", seq_len(n)), age = sample(18:80, n, TRUE),
                  region = sample(c("North", "South", "East", "West"), n, TRUE),
                  vehicle = sample(c("car", "van", "bike"), n, TRUE), noise = round(rnorm(n), 3),
                  colour = sample(c("red", "blue", "green", "black", "white"), n, TRUE),
                  exposure = round(runif(n, 0.2, 1), 3), stringsAsFactors = FALSE)
  d$claim_count <- rpois(n, d$exposure * exp(-2 + 0.015 * d$age + 0.4 * (d$region == "North") + 0.6 * (d$vehicle == "bike")))
  d
}

#fits as the tool does: the call refers to model_data and family_object
glm_tool_style_fit <- function(formula, data, family = stats::poisson()) {
  env <- new.env(parent = globalenv())
  env$model_data <- data
  env$family_object <- family
  f <- stats::as.formula(formula, env = globalenv())
  model <- eval(bquote(stats::glm(.(f), family = family_object, data = model_data, na.action = stats::na.exclude)), env)
  model$call$family <- call(family$family, link = family$link)
  model
}

test_that("the rows held out are the same for a seed, and leave the caller's random numbers alone", {
  set.seed(99)
  before <- .Random.seed
  test <- glm_holdout_rows(1000, "0.2", 7)
  expect_identical(.Random.seed, before)
  expect_identical(sum(test), 200L)
  expect_identical(test, glm_holdout_rows(1000, 0.2, 7))
  expect_false(identical(test, glm_holdout_rows(1000, 0.2, 8)))
  #none, nonsense or too few rows hold nothing out; a share is at most a half, and one row stays
  expect_false(any(glm_holdout_rows(1000, "0", 1)))
  expect_false(any(glm_holdout_rows(1000, "lots", 1)))
  expect_false(any(glm_holdout_rows(1, 0.3, 1)))
  expect_identical(sum(glm_holdout_rows(10, 0.9, 1)), 5L)
  expect_identical(sum(glm_holdout_rows(2, 0.3, 1)), 1L)
  expect_identical(glm_holdout_seed("12"), 12L)
  expect_identical(glm_holdout_seed(NA), 1L)
  expect_identical(glm_holdout_seed(1e12), 1L)
})

test_that("rows the model was not fitted to are predicted, and new factor values are NA", {
  d <- glm_selection_data(600)
  model <- glm_tool_style_fit("claim_count ~ offset(log(exposure)) + age + factor(region)", d[1:500, ])
  newdata <- d[501:600, ]
  newdata$region[1:3] <- c("Mars", NA, "North")
  predicted <- glm_predict_all(model, newdata)
  expect_identical(predicted$unseen, 1L)
  expect_true(is.na(predicted$predicted[1]) && is.na(predicted$predicted[2]))
  expect_equal(predicted$predicted[-(1:2)], unname(predict(model, newdata[-(1:2), ], type = "response")))
  #a text response is coded as glm() codes it
  expect_identical(glm_response_coded(factor(c("no", "yes", NA, "yes"))), c(0, 1, NA, 1))
  expect_identical(glm_response_coded(c(TRUE, FALSE)), c(1, 0))
})

test_that("the deviance per row and the Gini coefficient measure the fit and the ranking", {
  d <- glm_selection_data(2000)
  model <- glm_tool_style_fit("claim_count ~ offset(log(exposure)) + age + region + vehicle", d)
  #on the rows a model was fitted to, the deviance per row is its deviance over its rows
  expect_equal(glm_unit_deviance(model$family, d$claim_count, fitted(model)), deviance(model) / nrow(d))
  expect_equal(glm_unit_deviance(stats::gaussian(), c(1, 3), c(2, 2), c(1, 3)), 1)
  expect_true(is.na(glm_unit_deviance(stats::poisson(), NA, 1)))
  #a perfect ranking has a higher Gini than the model's, and the model's is above chance
  model_gini <- glm_gini_curve(d$claim_count, fitted(model), d$exposure)
  expect_gt(model_gini$gini, 0.05)
  expect_gt(glm_gini_curve(d$claim_count, d$claim_count + 1e-9 * d$exposure, d$exposure)$gini, model_gini$gini)
  #a flat prediction is one step: no ranking at all
  expect_equal(glm_gini_curve(d$claim_count, rep(1, nrow(d)) * d$exposure, d$exposure)$gini, 0)
  expect_equal(c(head(model_gini$x, 1), tail(model_gini$x, 1), tail(model_gini$y, 1)), c(0, 1, 1))
  expect_null(glm_gini_curve(c(0, 0), c(1, 2)))
  thin <- glm_thin_curve(model_gini, 50)
  expect_lte(length(thin$x), 50)
  expect_equal(c(thin$x[1], tail(thin$x, 1)), c(0, 1))
})

test_that("a lift table cuts the sorted rows into bands of the same exposure", {
  actual <- c(0, 0, 1, 0, 1, 1, 2, 1, 3, 2)
  predicted <- c(0.1, 0.2, 0.3, 0.4, 0.5, 0.6, 0.7, 0.8, 0.9, 1)
  table <- glm_lift_table(actual, predicted, sort_by = predicted, bands = 5)
  expect_identical(table$band, 1:5)
  expect_identical(table$exposure, rep(2, 5))
  expect_equal(table$actual, c(0, 0.5, 1, 1.5, 2.5))
  expect_equal(table$predicted, c(0.15, 0.35, 0.55, 0.75, 0.95))
  #with weights the exposure of a row counts that many times; a second model is a column
  double <- glm_lift_table(actual, predicted, sort_by = rev(predicted), weight = 2, bands = 2, others = list(other = rev(predicted)))
  expect_identical(double$exposure, c(10, 10))
  expect_equal(double$other, c(0.3, 0.8))
  expect_null(glm_lift_table(NA, 1, 1))
})

test_that("stepwise selection adds the factors that matter and leaves out the noise", {
  d <- glm_selection_data()
  test <- glm_holdout_rows(nrow(d), 0.25, 1)
  start <- glm_tool_style_fit("claim_count ~ offset(log(exposure)) + age", d[!test, ])
  candidates <- glm_candidate_columns(d, c("claim_count", "exposure"))
  #the ID is not a candidate
  expect_setequal(candidates, c("age", "region", "vehicle", "noise", "colour"))
  for (criterion in c("AIC", "BIC")) {
    s <- glm_stepwise(start, d[!test, ], candidates, criterion, test = d[test, ])
    expect_setequal(strsplit(s$terms, " + ", fixed = TRUE)[[1]], c("age", "region", "vehicle"))
    expect_identical(s$path$change[1], "Start")
    expect_true(all(diff(s$path$criterion) < 0))
    #the test deviance falls as the factors that matter come in
    expect_true(all(is.finite(s$path$test_deviance)))
    expect_lt(tail(s$path$test_deviance, 1), s$path$test_deviance[1])
    expect_identical(s$criterion, criterion)
  }
  #the offset stays, and a term can be dropped
  start <- glm_tool_style_fit("claim_count ~ offset(log(exposure)) + age + noise + colour", d)
  s <- glm_stepwise(start, d, character(0), "BIC")
  expect_identical(s$terms, "age")
  expect_true(all(grepl("^- ", s$path$change[-1])))
  expect_true(all(is.na(s$path$test_deviance)))
  #rows with a candidate missing are left out of every step
  d$noise[1:10] <- NA
  start <- glm_tool_style_fit("claim_count ~ offset(log(exposure)) + age", d)
  s <- glm_stepwise(start, d, c("noise", "region"), "AIC")
  expect_identical(s$left_out, 10L)
  expect_identical(s$rows, nrow(d) - 10L)
})

test_that("the tool fits to the training rows, predicts the test rows and validates on them", {
  skip_server_on_cran()
  d <- glm_selection_data()
  path <- tempfile(fileext = ".csv")
  write.csv(d, path, row.names = FALSE)
  shiny::testServer(GLMFittingToolServer, {
    session$setInputs(data_source = "CSV File", csv_file = list(datapath = path, name = "claims.csv"), submit = 1)
    session$setInputs(response_variable = "claim_count", glm_distribution = "poisson", link_function = "log",
                      offset = "exposure", offset_log = TRUE, weights = "None", formula = "age",
                      holdout_share = "0.2", holdout_seed = 3, fit_model = 1)
    result <- fit_result()
    expect_identical(sum(result$test), 800L)
    expect_identical(stats::nobs(result$model), 3200L)
    expect_identical(result$test, glm_holdout_rows(4000, 0.2, 3))
    expect_match(output$model_stats$html, "800 rows held out for testing", fixed = TRUE)
    #every row has a prediction, the test rows too
    predicted <- shown_predictions()
    expect_length(predicted, 4000)
    expect_true(all(is.finite(predicted)))
    file <- output$download_data_with_predictions
    downloaded <- utils::read.csv(file)
    expect_identical(as.vector(table(downloaded$sample)[c("test", "training")]), c(800L, 3200L))
    #the validation tab's figures, for the training and the test rows
    stats_html <- output$validation_stats$html
    expect_match(stats_html, "3,200 / 800", fixed = TRUE)
    expect_match(stats_html, "Gini, training / test", fixed = TRUE)
    v <- validation_rows()
    expect_equal(validation_measures(v, !v$test)$deviance, deviance(result$model) / 3200)
    expect_identical(validation_set()$used, "test")
    expect_equal(sum(lift_table()$exposure), sum(d$exposure[result$test]))
    for (id in c("lift_plot", "lorenz_plot")) expect_equal(expect_chart(output[[id]])$ymin, 0)
    session$setInputs(validation_rows = "training", validation_bands = "5")
    expect_identical(nrow(lift_table()), 5L)
    expect_equal(sum(lift_table()$exposure), sum(d$exposure[!result$test]))
    #actual vs predicted on the test rows alone
    session$setInputs(visualize_variable = "region", avp_rows = "test", execute_visualization = 1)
    expect_equal(sum(fitness_data()$exposure), sum(d$exposure[result$test]))

    #the selection, from the fitted model, measured on the rows held out
    session$setInputs(select_criterion = "BIC", select_candidates = c("region", "vehicle", "noise", "colour"), run_selection = 1)
    s <- selection()
    expect_null(s$error)
    expect_setequal(strsplit(s$terms, " + ", fixed = TRUE)[[1]], c("age", "region", "vehicle"))
    expect_match(output$selection_result$html, "Test deviance per row", fixed = TRUE)
    session$setInputs(use_selection = 1)
    expect_identical(spec_value("formula"), s$terms)

    #a double lift of the selected model against the stored starting model, on the same rows
    session$setInputs(save_formula_1 = 1)
    session$setInputs(formula = s$terms, fit_model = 2)
    session$setInputs(validation_rows = "test", validation_compare = "1")
    table <- double_lift()$table
    expect_true(all(c("actual", "predicted", "other") %in% names(table)))
    expect_chart(output$double_lift_plot)
    expect_gt(validation_measures(validation_rows(), validation_rows()$test)$gini,
              glm_gini_curve(d$claim_count[result$test], predicted[result$test], d$exposure[result$test])$gini)
    #the stored model holds the split, and a model with other rows held out is not comparable
    expect_match(output$aic_output_1$html, "20% held out (seed 3)", fixed = TRUE)
    session$setInputs(save_formula_2 = 1)
    session$setInputs(holdout_seed = 4, fit_model = 3, save_formula_2 = 2)
    expect_match(output$aic_output_2$html, "rows held out", fixed = TRUE)
    expect_error(double_lift(), "other rows held out")
  })
})

test_that("without rows held out the validation is of the training rows, and the selection needs a model", {
  skip_server_on_cran()
  d <- glm_selection_data(1500)
  path <- tempfile(fileext = ".csv")
  write.csv(d, path, row.names = FALSE)
  shiny::testServer(GLMFittingToolServer, {
    session$setInputs(data_source = "CSV File", csv_file = list(datapath = path, name = "claims.csv"), submit = 1)
    session$setInputs(run_selection = 1)
    expect_match(selection()$error, "Fit a model first")
    session$setInputs(response_variable = "claim_count", glm_distribution = "poisson", link_function = "log",
                      offset = "exposure", offset_log = TRUE, weights = "None", formula = "age + region", fit_model = 1)
    expect_false(any(fit_result()$test))
    expect_match(output$validation_stats$html, "No rows were held out", fixed = TRUE)
    expect_identical(validation_set()$used, "training")
    expect_match(output$lift_note$html, "No rows were held out", fixed = TRUE)
    #the predictions are those of glm(), as before
    expect_equal(shown_predictions(), unname(fitted(fit_result()$model)))
    expect_false("sample" %in% names(utils::read.csv(output$download_data_with_predictions)))
    expect_error(double_lift(), "Choose a stored model")
    session$setInputs(validation_compare = "2")
    expect_error(double_lift(), "Model 2 is empty")
  })
})

test_that("the settings file keeps the rows held out, the seed and the criterion", {
  skip_server_on_cran()
  values <- glm_settings_values(list(holdout_share = "0.3", holdout_seed = 12, select_criterion = "BIC"))
  expect_identical(values, list(holdout_share = "0.3", holdout_seed = 12L, select_criterion = "BIC"))
  expect_null(glm_settings_values(list(holdout_share = "0.9", holdout_seed = "x", select_criterion = "Cp")))
  file <- tempfile(fileext = ".txt")
  write_settings_file(list(holdout_share = "0.2", holdout_seed = 5L, select_criterion = "BIC"), file,
                      glm_settings_tool, glm_settings_version)
  shiny::testServer(GLMFittingToolServer, {
    session$setInputs(load_config = list(datapath = file, name = "settings.txt"))
    expect_identical(spec_value("holdout_share"), "0.2")
    expect_identical(spec_value("holdout_seed"), 5L)
    expect_identical(current_spec()$holdout, "0.2")
    expect_identical(current_spec()$seed, 5L)
    session$setInputs(holdout_share = "0.2", holdout_seed = 5, select_criterion = "BIC")
    saved <- read_settings_file(output$DownloadDataHandlerConf, glm_settings_tool)$values
    expect_equal(saved[c("holdout_share", "holdout_seed", "select_criterion")],
                 list(holdout_share = "0.2", holdout_seed = 5, select_criterion = "BIC"))
  })
})

test_that("the lasso keeps the factors that matter, and ridge shrinks every term", {
  skip_slow_on_cran()
  skip_if_not_installed("glmnet")
  d <- glm_selection_data()
  test <- glm_holdout_rows(nrow(d), 0.2, 1)
  start <- glm_tool_style_fit("claim_count ~ offset(log(exposure)) + age", d[!test, ])
  set.seed(3)
  before <- .Random.seed
  lasso <- glm_penalised(start, d[!test, ], c("region", "vehicle", "noise", "colour"), "lasso", test = d[test, ])
  expect_identical(.Random.seed, before)
  expect_setequal(strsplit(lasso$terms, " + ", fixed = TRUE)[[1]], c("age", "region", "vehicle"))
  expect_true(all(c("noise", "colour") %in% lasso$dropped))
  expect_identical(lasso$summary$choice, c("Lowest CV deviance", "Within one standard error"))
  expect_true(lasso$lambda[["1se"]] >= lasso$lambda[["min"]])
  expect_true(all(lasso$summary$terms[2] <= lasso$summary$terms[1]))
  expect_true(all(is.finite(lasso$summary$test_deviance)))
  #the same seed draws the same folds
  again <- glm_penalised(start, d[!test, ], c("region", "vehicle", "noise", "colour"), "lasso", test = d[test, ])
  expect_identical(again$summary, lasso$summary)
  ridge <- glm_penalised(start, d[!test, ], c("region", "vehicle", "noise", "colour"), "ridge")
  expect_setequal(strsplit(ridge$terms, " + ", fixed = TRUE)[[1]], c("age", "region", "vehicle", "noise", "colour"))
  expect_true(all(is.na(ridge$summary$test_deviance)))
  #a Tweedie model is fitted through its family object
  d$loss <- d$claim_count * 1000
  tweedie <- glm_tool_style_fit("loss ~ offset(log(exposure)) + age", d[!test, ], tweedie_family(1.5))
  expect_true(nzchar(glm_penalised(tweedie, d[!test, ], c("region", "vehicle"), "elastic")$terms))
  expect_error(glm_penalised(glm_tool_style_fit("claim_count ~ 1", d), d, character(0)), "at least two terms")
})

test_that("the tool's selection card runs the lasso and puts its terms in the formula", {
  skip_server_on_cran()
  skip_if_not_installed("glmnet")
  d <- glm_selection_data(2500)
  path <- tempfile(fileext = ".csv")
  write.csv(d, path, row.names = FALSE)
  shiny::testServer(GLMFittingToolServer, {
    session$setInputs(data_source = "CSV File", csv_file = list(datapath = path, name = "claims.csv"), submit = 1)
    session$setInputs(response_variable = "claim_count", glm_distribution = "poisson", link_function = "log",
                      offset = "exposure", offset_log = TRUE, weights = "None", formula = "age",
                      holdout_share = "0.2", holdout_seed = 2, fit_model = 1)
    session$setInputs(select_criterion = "lasso", select_candidates = c("region", "vehicle", "noise"), run_selection = 1)
    s <- selection()
    expect_null(s$error)
    expect_identical(s$kind, "penalised")
    html <- output$selection_result$html
    expect_match(html, "Within one standard error", fixed = TRUE)
    expect_match(html, "selection_plot", fixed = TRUE)
    expect_chart(output$selection_plot)
    session$setInputs(use_selection = 1)
    expect_identical(spec_value("formula"), s$terms)
  })
})

test_that("the double lift refuses a model of another response, the report's lift uses the tab's bands, and newer settings are refused", {
  skip_server_on_cran()
  d <- glm_selection_data(1500)
  d$cost <- d$claim_count * round(stats::rgamma(1500, 2, 1 / 500))
  path <- tempfile(fileext = ".csv")
  write.csv(d, path, row.names = FALSE)
  newer <- tempfile(fileext = ".txt")
  write_settings_file(list(glm_distribution = "Gamma"), newer, glm_settings_tool, glm_settings_version + 1L)
  shiny::testServer(GLMFittingToolServer, {
    session$setInputs(data_source = "CSV File", csv_file = list(datapath = path, name = "claims.csv"), submit = 1)
    session$setInputs(response_variable = "claim_count", glm_distribution = "poisson", link_function = "log",
                      offset = "exposure", offset_log = TRUE, weights = "None", formula = "age", fit_model = 1)
    session$setInputs(save_formula_1 = 1)
    session$setInputs(response_variable = "cost", glm_distribution = "tweedie", tweedie_power = 1.5, fit_model = 2)
    session$setInputs(validation_rows = "all", validation_compare = "1", validation_bands = "5")
    expect_error(double_lift(), "another response or offset")
    # the report's lift chart has the tab's 5 bands
    html <- paste(readLines(output$download_glm_report, warn = FALSE), collapse = "\n")
    expect_match(html, "\"xcats\":[\"1\",\"2\",\"3\",\"4\",\"5\"]", fixed = TRUE)
    # a file of a newer version is not loaded
    session$setInputs(load_config = list(datapath = newer, name = "newer.txt"))
    expect_identical(input$glm_distribution, "tweedie")
  })
  # the Rates and Validation choices are kept
  expect_identical(glm_settings_values(list(rate_values = 50, validation_rows = "all", validation_bands = "5")),
                   list(rate_values = 50, validation_rows = "all", validation_bands = "5"))
})

test_that("a Gamma fit to rows with zero claims says how to fit claim sizes, and the lift's bands are consecutive", {
  expect_match(glm_fit_error_hint("non-positive values not allowed for the 'Gamma' family", list()), "claim rows only")
  expect_identical(glm_fit_error_hint("other", list()), "other")
  table <- glm_lift_table(1:7, 1:7, 1:7, bands = 20)
  expect_identical(table$band, 1:7)
})

test_that("rows with the same rate are one step of the Gini and share their rate in the lift table, whatever the order of the file", {
  d <- glm_selection_data(1000)
  flat <- glm_tool_style_fit("claim_count ~ offset(log(exposure))", d)
  expect_gt(length(unique(fitted(flat) / d$exposure)), 1)
  expect_equal(glm_gini_curve(d$claim_count, fitted(flat), d$exposure)$gini, 0)
  lift <- function(model, rows) glm_lift_table(d$claim_count[rows], fitted(model)[rows], (fitted(model) / d$exposure)[rows], d$exposure[rows])
  expect_equal(lift(flat, order(d$claim_count))$actual, rep(sum(d$claim_count) / sum(d$exposure), 10))
  by_vehicle <- glm_tool_style_fit("claim_count ~ offset(log(exposure)) + vehicle", d)
  sorted <- lift(by_vehicle, order(d$claim_count))
  expect_equal(sorted, lift(by_vehicle, seq_len(nrow(d))))
  expect_equal(sum(sorted$actual * sorted$exposure), sum(d$claim_count))
})

test_that("a penalised fit measures the test rows with the training rows' splines and polynomials", {
  skip_if_not_installed("glmnet")
  d <- glm_selection_data(2000)
  training <- d[1:1500, ]
  for (terms in c("poly(age, 2)", "ns(age, df = 3)")) {
    start <- glm_fit_model(list(response = "claim_count", family = "poisson", link = "log", formula = terms, offset = "exposure", offset_log = TRUE,
                                weights = "None", holdout = "0", seed = 1L), training)$model
    deviance <- function(rows) glm_penalised(start, training, "vehicle", "lasso", test = d[rows, ])$summary$test_deviance
    #the deviance per row of all the rows is the mean of the old's and the young's
    old <- which(d$age[1501:2000] > 45) + 1500
    young <- setdiff(1501:2000, old)
    expect_equal(deviance(1501:2000), (deviance(old) * length(old) + deviance(young) * length(young)) / 500)
  }
})

test_that("a model without an AIC says why", {
  d <- glm_selection_data(1000)
  d$frequency <- d$claim_count / d$exposure
  rate <- suppressWarnings(stats::glm(frequency ~ region, stats::poisson(), d, weights = exposure))
  expect_error(glm_stepwise(rate, d, "vehicle"), "is of whole numbers, and its response has others")
  expect_match(glm_no_aic_reason(stats::glm(claim_count ~ 1, tweedie_family(1.5), d)), "no closed form")
  skip_server_on_cran()
  path <- tempfile(fileext = ".csv")
  on.exit(unlink(path))
  write.csv(d, path, row.names = FALSE)
  shiny::testServer(GLMFittingToolServer, {
    session$setInputs(data_source = "CSV File", csv_file = list(datapath = path, name = "claims.csv"), submit = 1)
    session$setInputs(response_variable = "frequency", glm_distribution = "poisson", link_function = "log", offset = "None", weights = "exposure",
                      formula = "region", holdout_share = "0", fit_model = 1)
    expect_match(output$model_stats$html, "None: the likelihood of a poisson model is of whole numbers", fixed = TRUE)
  })
})

test_that("an offset typed in the formula stays in the suggested terms", {
  skip_server_on_cran()
  shiny::testServer(GLMFittingToolServer, {
    session$setInputs(data_source = "Example", submit = 1)
    session$setInputs(response_variable = "claim_count", glm_distribution = "poisson", link_function = "log", offset = "None", weights = "None",
                      formula = "region + offset(log(exposure))", holdout_share = "0", fit_model = 1)
    session$setInputs(select_criterion = "AIC", select_candidates = "vehicle", run_selection = 1)
    expect_match(selection()$terms, "vehicle", fixed = TRUE)
    expect_match(selection()$terms, "offset(log(exposure))", fixed = TRUE)
  })
  expect_identical(glm_typed_offsets("region + offset(log(exposure))"), "offset(log(exposure))")
  expect_null(glm_typed_offsets("region"))
  expect_null(glm_typed_offsets(""))
})

test_that("the BIC of the selection is BIC()'s for a family with a dispersion too", {
  d <- motor_policies[motor_policies$claim_count > 0, ]
  fit <- glm_fit_model(list(response = "claim_cost", family = "Gamma", link = "log", formula = "region + vehicle", offset = "None", offset_log = TRUE,
                            weights = "None", holdout = "0", seed = 1L), d)
  path <- glm_stepwise(fit$model, d, character(0), "BIC")$path
  expect_equal(path$criterion[1], stats::BIC(fit$model), tolerance = 1e-9)
  expect_equal(glm_stepwise(fit$model, d, character(0), "AIC")$path$criterion[1], stats::AIC(fit$model), tolerance = 1e-9)
})

test_that("a severity model predicts the policies without claims, with or without rows held out, and its rates count the claims it was fitted to", {
  skip_server_on_cran()
  d <- motor_policies[1:2000, ]
  d$severity <- ifelse(d$claim_count > 0, d$claim_cost / d$claim_count, NA)
  # (the commonest region of the policies is not the commonest of the claims)
  d$region <- ifelse(is.na(d$severity) | seq_len(2000) %% 5 == 0, "Calm", d$region)
  path <- tempfile(fileext = ".csv")
  utils::write.csv(d, path, row.names = FALSE)
  shiny::testServer(GLMFittingToolServer, {
    session$setInputs(data_source = "CSV File", csv_file = list(datapath = path, name = "claims.csv"), submit = 1)
    session$setInputs(response_variable = "severity", glm_distribution = "Gamma", link_function = "log", offset = "None", weights = "claim_count",
                      formula = "region", holdout_share = "0", refinements = "", fit_model = 1)
    predicted <- utils::read.csv(output$download_data_with_predictions)$prediction
    expect_equal(predicted, unname(stats::predict(fitted_model(), d, type = "response")))
    used <- !is.na(d$severity)
    region <- rate_table()$factors$region
    expect_equal(sum(region$rows), sum(used))
    expect_identical(rate_table()$base$region, names(which.max(table(d$region[used]))))
    # the refined rates are on the same base
    session$setInputs(refinements = "region: Calm = 1.1")
    expect_identical(rate_table()$base$region, names(which.max(table(d$region[used]))))
  })
})

test_that("the selection leaves out the columns of the claims, and one that has a single value in the rows it uses", {
  d <- motor_policies
  claim <- d$claim_count > 0
  d$claim_type <- ifelse(claim, "Collision", "None")
  d$claim_date <- ifelse(claim, "2024-05-01", NA)
  d$had_claim <- claim
  leaks <- vapply(d, function(x) glm_leaks_response(x, d$claim_count), logical(1))
  expect_setequal(names(which(leaks)), c("claim_cost", "claim_type", "claim_date", "had_claim"))
  # text with two values as the response, whose first level is the zero
  expect_true(glm_leaks_response(d$claim_date, ifelse(claim, "yes", "no")))
  expect_false(glm_leaks_response(d$region, ifelse(claim, "yes", "no")))
  expect_match(glm_leak_reason(d$claim_type, d$claim_count), "'None' exactly where the response is zero", fixed = TRUE)
  # one row at zero, with a value missing or a level of its own, says nothing
  expect_null(glm_leak_reason(c(NA, "a", "b", "a"), c(0, 3, 2, 5)))
  expect_null(glm_leak_reason(c("c", "a", "b", "a"), c(0, 3, 2, 5)))
  # these stopped both selections: a factor with one level has no contrasts
  d$scheme <- ifelse(seq_len(nrow(d)) %% 50 == 0, NA, "A")
  fit <- glm_fit_model(list(response = "claim_count", family = "poisson", link = "log", formula = "region", offset = "exposure", offset_log = TRUE,
                            weights = "None", holdout = "0", seed = 1L), d)
  path <- glm_stepwise(fit$model, d, c("age", "scheme"), "AIC")
  expect_match(path$warnings, "'scheme' was not tried", fixed = TRUE)
  expect_identical(path[c("terms", "rows", "left_out")], glm_stepwise(fit$model, d, "age", "AIC")[c("terms", "rows", "left_out")])
  # an offset of one value is no obstacle
  whole <- transform(d, exposure = 1)
  same <- glm_fit_model(list(response = "claim_count", family = "poisson", link = "log", formula = "region", offset = "exposure", offset_log = TRUE,
                             weights = "None", holdout = "0", seed = 1L), whole)
  expect_match(glm_stepwise(same$model, whole, "age", "AIC")$terms, "region")
  d$region[is.na(d$claim_date)] <- "North"
  d$region[claim] <- "South"
  fit$model <- stats::update(fit$model, data = d)
  expect_error(glm_stepwise(fit$model, d, "claim_date", "AIC"), "'region' has a single value in the", fixed = TRUE)
  skip_if_not_installed("glmnet")
  fit$model <- stats::glm(claim_count ~ age, stats::poisson(), d)
  expect_match(glm_penalised(fit$model, d, c("vehicle", "scheme"))$warnings, "'scheme' was not tried", fixed = TRUE)
})

test_that("the claims cost is part of the outcome of an average claim that is blank without claims", {
  cost <- c(rep(0, 20), 100, 250, 80)
  average <- c(rep(NA, 20), 100, 125, 80)
  expect_match(glm_leak_reason(cost, average), "zero exactly where the response is")
  expect_null(glm_leak_reason(seq_along(cost), average))
  expect_null(glm_leak_reason(cost, c(average[-1], 90)))
})
