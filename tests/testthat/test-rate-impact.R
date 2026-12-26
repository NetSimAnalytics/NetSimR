#the impact of new rates: rate_impact(), and the rate impact tab of the GLM fitting tool

test_that("the changes, their total and the counts are those of the premiums", {
  current <- c(100, 200, 300, 400)
  proposed <- c(110, 180, 300, 500)
  r <- rate_impact(current, proposed)
  expect_s3_class(r, "netsimr_rate_impact")
  expect_equal(r$policies$change, c(0.1, -0.1, 0, 0.25))
  expect_equal(r$total$change, 1090 / 1000 - 1)
  expect_equal(r$scale, 1)
  #a change at the threshold is not above it
  expect_equal(c(r$total$share_above, r$total$share_below), c(0.25, 0))
  expect_equal(c(r$total$share_increase, r$total$share_decrease), c(0.5, 0.25))
  #a change on the edge of two bands is in the one nearer 0, and no change in the first band up
  d <- rate_impact(current, proposed, breaks = c(-0.1, 0, 0.1, 0.25))$distribution
  expect_identical(d$band, c("Below -10%", "-10% to 0%", "0% to +10%", "+10% to +25%", "Above +25%"))
  expect_identical(d$policies, c(0L, 1L, 2L, 1L, 0L))
  expect_equal(sum(d$current), 1000)
  expect_equal(sum(d$proposed), 1090)
  expect_equal(sum(d$share), 1)
})

test_that("the proposed premiums are scaled to the change wanted in the total", {
  current <- c(100, 200, 300)
  costs <- c(0.5, 0.4, 0.9)
  r <- rate_impact(current, costs, overall = 0.05)
  expect_equal(r$total$proposed, 630)
  expect_equal(r$policies$proposed, 630 * costs / sum(costs))
  #whatever the unit of the proposed premiums
  expect_equal(rate_impact(current, 1000 * costs, overall = 0.05)$policies, r$policies)
})

test_that("a cap and floor hold the changes, and the other policies make up for them exactly", {
  current <- c(100, 100, 100, 100)
  proposed <- c(200, 120, 100, 40)
  r <- rate_impact(current, proposed, cap = 0.25, floor = -0.1)
  expect_equal(r$policies$proposed, c(125, 120, 100, 90))
  expect_identical(r$policies$held, c("cap", "", "", "floor"))
  expect_equal(r$total$uncapped_change, 0.15)
  expect_equal(r$total$change, 435 / 400 - 1)
  #the total before capping is 460: the two policies free make up 25, until one reaches the cap
  b <- rate_impact(current, proposed, cap = 0.25, floor = -0.1, rebalance = TRUE)
  expect_equal(b$total$proposed, 460)
  expect_equal(b$policies$proposed, c(125, 125, 120, 90))
  #by hand: with one policy free, the scale is what it needs
  expect_equal(b$scale, 1.2)

  #random portfolios against another root finder
  set.seed(11)
  for (k in 1:25) {
    n <- sample(5:60, 1)
    current <- stats::rlnorm(n, 6, 1)
    proposed <- current * stats::rlnorm(n, 0.05, 0.4)
    if (k %% 5 == 0) proposed[1] <- 0
    r <- rate_impact(current, proposed, overall = 0.01, cap = 0.5, floor = -0.4, rebalance = TRUE)
    premium <- function(log_scale) current * pmin(pmax(exp(log_scale) * proposed / current, 0.6), 1.5)
    root <- stats::uniroot(function(x) sum(premium(x)) - 1.01 * sum(current), c(-10, 10), tol = 1e-13)$root
    expect_equal(r$total$change, 0.01, tolerance = 1e-9)
    expect_equal(r$policies$proposed, premium(root), tolerance = 1e-8)
  }
  #limits that no scale can meet
  expect_error(rate_impact(c(1, 1), c(3, 3), cap = 0.1, rebalance = TRUE), "allow the total premium to change by -100.0% to 10.0%, not by 200.0%",
               fixed = TRUE)
})

test_that("each segment's levels add up to the portfolio, and a policy without a premium is left out", {
  current <- c(100, 200, 300, 400, NA, 0)
  proposed <- c(110, 180, 300, 500, 100, 100)
  r <- rate_impact(current, proposed, data.frame(region = c("N", "S", "N", NA, "S", "N"), age = c(20, 30, 40, 50, 60, 70)))
  expect_identical(r$left_out, 2L)
  expect_identical(r$total$policies, 4L)
  expect_true(all(is.na(r$policies$change[5:6])))
  region <- r$by_segment[r$by_segment$segment == "region", ]
  expect_identical(region$level, c("N", "S", "Missing"))
  expect_equal(region$change, c(410 / 400, 180 / 200, 500 / 400) - 1)
  expect_equal(region$share_above, c(0, 0, 1))
  expect_identical(r$by_segment$level[r$by_segment$segment == "age"], c("20", "30", "40", "50"))
  #a number with many values in bands of about as many policies each
  many <- rate_impact(rep(100, 1000), rep(105, 1000), seq_len(1000), bands = 4)$by_segment
  expect_identical(many$policies, rep(250L, 4))
  expect_equal(many$change, rep(0.05, 4))
})

test_that("impossible arguments are errors that say what is wanted", {
  expect_error(rate_impact("a", 1), "current must be")
  expect_error(rate_impact(1:2, 1), "a premium for each policy")
  expect_error(rate_impact(1, 1, cap = -0.1), "cap must be")
  expect_error(rate_impact(1, 1, floor = 0.1), "floor must be")
  expect_error(rate_impact(1, 1, overall = -1), "overall must be")
  expect_error(rate_impact(1, 1, threshold = NULL), "threshold must be")
  expect_error(rate_impact(1, 1, breaks = c(0.1, 0)), "increasing order")
  expect_error(rate_impact(1, 1, segments = data.frame(a = 1:2)), "a row for each policy")
  expect_error(rate_impact(1, 1, rebalance = NA), "TRUE or FALSE")
  expect_error(rate_impact(0, 1), "no policy has both")
  expect_error(rate_impact(1, 0), "all 0")
})

test_that("it prints the headline figures", {
  text <- capture.output(print(rate_impact(c(100, 100, NA), c(130, 100, 1), cap = 0.2)))
  expect_match(text, "Premium: 200 now, 220 proposed (10.0%)", fixed = TRUE, all = FALSE)
  expect_match(text, "Before the cap and floor: 15.0%", fixed = TRUE, all = FALSE)
  expect_match(text, "1 policies without", fixed = TRUE, all = FALSE)
})

test_that("the likely columns of an in-force file are found", {
  d <- data.frame(id = 1:3, renewal_premium = 1:3, expiring_premium = 1:3)
  expect_identical(glm_impact_guess(d), "expiring_premium")
  expect_identical(glm_impact_guess(d, proposed = TRUE), "renewal_premium")
  expect_identical(glm_impact_guess(data.frame(age = 1:3)), "")
  expect_identical(glm_impact_guess(data.frame(new_premium = 1:3)), "")
  #a policy number is no segment, and the model's columns come first
  expect_identical(glm_impact_segments(motor_policies, "region")[1], "region")
  expect_false("policy_id" %in% glm_impact_segments(motor_policies))
})

#the inputs of the tab as the page starts with them
impact_inputs <- list(impact_source = "model", impact_basis = "overall", impact_overall = 0, impact_loss_ratio = 65, impact_cap = NA,
                      impact_floor = NA, impact_rebalance = FALSE, impact_threshold = 10)
fit_costs <- function(session, ...) {
  session$setInputs(data_source = "Example", submit = 1, response_variable = "claim_cost", glm_distribution = "tweedie", tweedie_power = 1.5,
                    link_function = "log", offset = "exposure", offset_log = TRUE, weights = "None", formula = "age + region + vehicle",
                    holdout_share = "0", rate_values = 100, validation_rows = "test", validation_bands = "10", validation_compare = "none")
  session$setInputs(fit_model = 1)
  do.call(session$setInputs, utils::modifyList(impact_inputs, list(...), keep.null = TRUE))
}

test_that("the tab compares the policies with the fitted model as rate_impact() does", {
  skip_server_on_cran()
  shiny::testServer(GLMFittingToolServer, {
    fit_costs(session)
    expect_error(impact(), "Upload the in-force policies")
    session$setInputs(impact_example = 1)
    policies <- glm_impact_example()
    predicted <- stats::predict(fitted_model(), policies, type = "response")
    expect_equal(impact()$policies, rate_impact(policies$current_premium, unname(predicted), overall = 0)$policies)
    expect_match(output$impact_stats$html, "Total premium", fixed = TRUE)
    #the first segment is a rating factor of the model, not its exposure
    expect_identical(impact_column("impact_segment"), "age")
    #the limits, in percent
    session$setInputs(impact_cap = 20, impact_floor = 15, impact_rebalance = TRUE, impact_overall = 3)
    expect_equal(impact()$total$change, 0.03)
    expect_equal(range(impact()$policies$change), c(-0.15, 0.2))
    #over the target loss ratio instead
    session$setInputs(impact_basis = "asis", impact_cap = NA, impact_floor = NA, impact_loss_ratio = 50)
    expect_equal(impact()$policies$proposed, unname(predicted) / 0.5)
    #limits that cannot be met are said, not an error of the page
    session$setInputs(impact_basis = "overall", impact_overall = 50, impact_cap = 10)
    expect_error(impact(), "No comparison: the cap and floor allow", fixed = TRUE)
    #every policy, with its columns
    session$setInputs(impact_overall = 0, impact_rebalance = FALSE)
    out <- utils::read.csv(output$download_impact)
    expect_identical(nrow(out), nrow(policies))
    expect_true(all(c(names(policies), "premium_proposed", "premium_change", "held_by") %in% names(out)))
    #and the report has the section
    html <- paste(readLines(output$download_glm_report, warn = FALSE), collapse = "\n")
    expect_match(html, 'id="rate-impact"', fixed = TRUE)
    expect_match(html, "By region", fixed = TRUE)
  })
})

test_that("a column of the file can be the proposed premium, without a model", {
  skip_server_on_cran()
  path <- tempfile(fileext = ".csv")
  on.exit(unlink(path))
  utils::write.csv(data.frame(expiring_premium = c(100, 200, 300), renewal_premium = c(110, 190, 330), area = c("a", "b", "a")), path, row.names = FALSE)
  shiny::testServer(GLMFittingToolServer, {
    do.call(session$setInputs, utils::modifyList(impact_inputs, list(impact_source = "file", impact_basis = "asis")))
    session$setInputs(impact_file = list(datapath = path, name = "inforce.csv"))
    expect_equal(impact()$policies$change, c(0.1, -0.05, 0.1))
    #a file that a model cannot price says which column is missing
    session$setInputs(impact_source = "model")
    expect_error(impact(), "Fit a model on the Model tab first", fixed = TRUE)
    fit_costs(session)
    expect_error(impact(), "the file has no column")
  })
})

test_that("a model of claim counts says what its changes assume, and weights multiply its predictions", {
  skip_server_on_cran()
  shiny::testServer(GLMFittingToolServer, {
    fit_costs(session)
    session$setInputs(glm_distribution = "poisson", link_function = "log", response_variable = "claim_count", fit_model = 2)
    session$setInputs(impact_example = 1)
    expect_match(output$impact_plot_note$html, "a number of claims, not a cost", fixed = TRUE)
  })
  shiny::testServer(GLMFittingToolServer, {
    fit_costs(session)
    session$setInputs(offset = "None", weights = "exposure", fit_model = 2)
    session$setInputs(impact_example = 1)
    expect_identical(impact_column("impact_exposure"), "exposure")
    policies <- glm_impact_example()
    predicted <- unname(stats::predict(fitted_model(), policies, type = "response")) * policies$exposure
    expect_equal(impact()$policies, rate_impact(policies$current_premium, predicted, overall = 0)$policies)
  })
})

test_that("the settings and the sign-off keep the rate impact, and an earlier work is unchanged by its inputs", {
  skip_server_on_cran()
  saved <- tempfile(fileext = ".txt")
  on.exit(unlink(saved))
  shiny::testServer(GLMFittingToolServer, {
    fit_costs(session)
    #without in-force policies the tab's inputs are not part of the work
    session$setInputs(sign_status = "draft")
    session$setInputs(sign_status = "approved")
    session$setInputs(impact_cap = 30)
    expect_null(sign_off$report()$changed)
    #with them they are
    session$setInputs(impact_example = 1, sign_status = "draft")
    session$setInputs(impact_segment = "region", sign_status = "approved")
    expect_null(sign_off$report()$changed)
    file.copy(output$DownloadDataHandlerConf, saved, overwrite = TRUE)
    html <- paste(readLines(output$download_glm_report, warn = FALSE), collapse = "\n")
    expect_match(html, "Example: motor policies with a simulated tariff", fixed = TRUE)
    expect_no_match(html, "Changed since the sign-off", fixed = TRUE)
    session$setInputs(impact_cap = 25)
    expect_identical(sign_off$report()$changed, "the settings")
  })
  shiny::testServer(GLMFittingToolServer, {
    session$setInputs(sign_status = "draft")
    session$setInputs(load_config = list(datapath = saved, name = "settings.txt"))
    #the columns wait for the policies, and are saved again meanwhile
    expect_identical(impact_column("impact_segment"), "region")
    expect_match(output$sign_note$html, "Upload its data file", fixed = TRUE)
    session$setInputs(data_source = "Example", submit = 1)
    session$setInputs(impact_example = 1)
    expect_identical(impact_column("impact_segment"), "region")
    expect_identical(impact_column("impact_current"), "current_premium")
  })
})

test_that("a model fitted since with other weights or offset has its exposure chosen again", {
  skip_server_on_cran()
  shiny::testServer(GLMFittingToolServer, {
    fit_costs(session)
    session$setInputs(impact_example = 1)
    with_offset <- impact()$total$median
    expect_identical(impact_column("impact_exposure"), "None")
    session$setInputs(offset = "None", weights = "exposure", fit_model = 2)
    expect_identical(impact_column("impact_exposure"), "exposure")
    policies <- glm_impact_example()
    predicted <- unname(stats::predict(fitted_model(), policies, type = "response")) * policies$exposure
    expect_equal(impact()$policies, rate_impact(policies$current_premium, predicted, overall = 0)$policies)
    #and back, with the select reporting what it shows
    session$setInputs(impact_exposure = "exposure", offset = "exposure", weights = "None", fit_model = 3)
    expect_identical(impact_column("impact_exposure"), "None")
    expect_equal(impact()$total$median, with_offset)
    #a choice of the user stays while the model's weights do
    session$setInputs(impact_exposure = "vehicle_value", formula = "region", fit_model = 4)
    expect_identical(impact_column("impact_exposure"), "vehicle_value")
  })
})

test_that("the claim counts that weigh a severity model are not taken for the exposure", {
  skip_server_on_cran()
  policies <- utils::head(motor_policies, 1500)
  policies$average <- ifelse(policies$claim_count > 0, policies$claim_cost / policies$claim_count, NA)
  policies$premium <- 300 * policies$exposure
  path <- tempfile(fileext = ".csv")
  on.exit(unlink(path))
  utils::write.csv(policies, path, row.names = FALSE)
  shiny::testServer(GLMFittingToolServer, {
    session$setInputs(data_source = "CSV File", csv_header = TRUE, csv_sep = ",", csv_quote = "\"", csv_dec = ".",
                      csv_file = list(datapath = path, name = "policies.csv"), submit = 1)
    session$setInputs(response_variable = "average", glm_distribution = "Gamma", offset = "None", offset_log = TRUE, weights = "claim_count",
                      holdout_share = "0.3", holdout_seed = 1, formula = "region", validation_rows = "test", validation_bands = "5", refine_refit = TRUE)
    session$setInputs(link_function = "log")
    session$setInputs(fit_model = 1)
    session$setInputs(impact_source = "model", impact_basis = "overall", impact_overall = 0, impact_threshold = 10)
    session$setInputs(impact_file = list(datapath = path, name = "policies.csv"))
    expect_identical(impact_column("impact_exposure"), "None")
    # the validation counts the rows with a claim, and not those without
    v <- validation_rows()
    measured <- validation_measures(v, v$test)$rows
    expect_equal(measured, sum(policies$claim_count[v$test] > 0))
    expect_lt(measured, sum(v$test))
  })
})
