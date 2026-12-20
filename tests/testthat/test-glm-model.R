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
