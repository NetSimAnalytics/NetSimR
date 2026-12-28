#claim sizes censored at their policy limits

censored_claims <- function() {
  set.seed(3)
  loss <- stats::rlnorm(3000, 9, 1.4)
  limit <- sample(c(20000, 50000, 1e5), 3000, TRUE)
  list(paid = pmin(loss, limit), censored = loss >= limit)
}

test_that("the fits with censoring are the maximum likelihood fits of survival analysis", {
  x <- censored_claims()
  models <- dft_truncated_severity_models(x$paid, 0, x$censored)
  #the LogNormal and Weibull fits of survival::survreg() on the same claims (stored, so the
  #survival package is not needed)
  expect_equal(unname(models[[2]]$params), c(8.989224, 1.406001), tolerance = 1e-5)
  expect_equal(unname(models[[6]]$params), c(15000.37, 0.806079), tolerance = 1e-5)
  #ignoring the limits understates the tail
  naive <- c(mean(log(x$paid)), stats::sd(log(x$paid)))
  expect_lt(naive[2], models[[2]]$params[["sigma"]])
  #the Exponential and Pareto have closed forms: the claims below their limits over the exposure
  expect_equal(models[[3]]$params[["Mean"]], sum(x$paid) / sum(!x$censored))
  expect_equal(models[[5]]$params[["alpha"]], sum(!x$censored) / sum(log(x$paid / min(x$paid))))
  #without a threshold, the cdfs are of all claims
  expect_equal(models[[2]]$cdf(30000), stats::plnorm(30000, models[[2]]$params[[1]], models[[2]]$params[[2]]))
  expect_equal(models[[1]]$cdf(-1), stats::pnorm(-1, models[[1]]$params[[1]], models[[1]]$params[[2]]))
  #above a threshold too
  above <- x$paid > 5000
  both <- dft_truncated_severity_models(x$paid[above], 5000, x$censored[above])
  expect_equal(both[[2]]$cdf(5000), 0)
  expect_gt(both[[2]]$survival_at_threshold, 0)
  #without censoring, the threshold must still be positive
  expect_error(dft_truncated_severity_models(c(10, 20, 30), 0), "positive number")
  expect_error(dft_truncated_severity_models(c(10, 20, 30), 0, c(TRUE, TRUE, FALSE)), "below their policy limits")
})

test_that("the Kaplan-Meier estimate allows for the censored claims", {
  #four claims, the second censored at 2: at 1 one of four closes, at 3 one of the two still open
  km <- dft_kaplan_meier(c(1, 2, 3, 4), c(FALSE, TRUE, FALSE, FALSE))
  expect_equal(km$x, c(1, 3, 4))
  expect_equal(km$cdf, c(0.25, 1 - 0.75 * 0.5, 1))
  #without censoring it is the empirical cdf
  plain <- dft_kaplan_meier(c(5, 1, 3, 3), rep(FALSE, 4))
  expect_equal(plain$cdf, c(0.25, 0.75, 1))
  expect_equal(dft_km_quantiles(km, c(0.2, 0.5, 0.9)), c(1, 3, 4))
  #the largest gap is just before 3, where the estimate is still 0.25 and the uniform cdf 0.75
  expect_equal(dft_km_distance(km, function(q) stats::punif(q, 0, 4)), 0.5)
})

test_that("the Severity tab takes one limit or a column of limits", {
  skip_server_on_cran()
  x <- censored_claims()
  limits <- ifelse(x$censored, x$paid, 1e5)
  path <- tempfile(fileext = ".csv")
  utils::write.csv(data.frame(paid = round(x$paid, 2), policy_limit = limits), path, row.names = FALSE)
  testServer(distribution_fitting_tool_Server, {
    session$setInputs(file1 = list(datapath = path, name = "claims.csv"), data_includes_header = TRUE, sep = ",", quote = "\"",
                      dec = ".")
    session$setInputs(severity_var = "paid", sev_limit_source = "column", sev_limit_col = "policy_limit",
                      execute_sev_analysis = 1)
    expect_equal(sum(sev_censored()), sum(x$censored))
    expect_equal(unname(sev_models()[[2]]$params), c(8.989224, 1.406001), tolerance = 1e-3)
    html <- output$sev_param_summary$html
    expect_match(html, "Kaplan-Meier")
    expect_match(html, "policy limit")
    expect_match(output$sev_stats$html, "at their policy limits")
    expect_chart(output$sev_fit_plot)
    expect_chart(output$sev_qq_plot)
    #one limit for every claim
    session$setInputs(sev_limit_source = "value", sev_limit = 50000, execute_sev_analysis = 2)
    expect_equal(sum(sev_censored()), sum(round(x$paid, 2) >= 50000))
    #no limits: the plain fits, as before
    session$setInputs(sev_limit_source = "none", execute_sev_analysis = 3)
    expect_false(sev_has_censoring())
    expect_equal(unname(sev_models()[[2]]$params[[1]]), mean(log(round(x$paid, 2))))
  })
})

test_that("the Pareto alphas count the claims at their policy limits as censored", {
  #two layers: three claims above 100, one of them at its limit, and one of 50 at its limit
  x <- c(10, 20, 50, 200, 400, 300)
  censored <- c(FALSE, FALSE, TRUE, FALSE, FALSE, TRUE)
  expect_equal(dft_pareto_tail_alpha(x, 100, censored), 2 / sum(log(c(2, 4, 3))))
  expect_equal(dft_pareto_tail_alpha(x, 100), 3 / sum(log(c(2, 4, 3))))
  expect_equal(piecewise_pareto_alpha(x, c(10, 100), censored), c(2 / sum(log(c(1, 2, 5, 10, 10, 10))), 2 / sum(log(c(2, 4, 3)))))
  #the one layer is the Severity tab's Pareto with the limits
  pareto <- dft_truncated_severity_models(x, 0, censored)[[5]]
  expect_equal(piecewise_pareto_alpha(x, 10, censored), pareto$params[["alpha"]])
  #the maximum of the likelihood of a Pareto tail with limits
  claims <- censored_claims()
  above <- claims$paid > 15000
  nll <- function(a) -sum(ifelse(claims$censored[above], 0, log(a / claims$paid[above])) + a * log(15000 / claims$paid[above]))
  best <- stats::optimize(nll, c(0.01, 20), tol = 1e-10)$minimum
  expect_equal(dft_pareto_tail_alpha(claims$paid, 15000, claims$censored), best, tolerance = 1e-6)
  #the last layer needs a claim below its limit
  expect_warning(expect_true(all(is.nan(piecewise_pareto_alpha(c(10, 20, 300), c(10, 100), c(FALSE, FALSE, TRUE))))), "must be positive")
})

test_that("the Sliced severity and Piecewise Pareto tabs allow for the Severity tab's policy limits", {
  skip_server_on_cran()
  x <- liability_claims$amount
  censored <- x >= liability_claims$policy_limit
  points <- unname(stats::quantile(x, c(0.75, 0.95)))
  testServer(distribution_fitting_tool_Server, {
    session$setInputs(data_source = "example", example = "liability", dec = ".", sev_limit_source = "column",
                      sev_limit_col = "policy_limit", sliced_sev_var = "amount", execute_sliced_sev_analysis = 1)
    session$setInputs(slicing_point_left = points[1], slicing_point_right = points[2])
    #ignoring the limits gave 2.75, as if the claims at them had ended there
    expect_equal(paretoX2Alpha(), 1.386408, tolerance = 1e-6)
    expect_equal(paretoX1Alpha(), sum(x > points[1] & !censored) / sum(log(x[x > points[1]] / points[1])))
    note <- output$slc_sev_fitted_param_summary$html
    expect_match(note, "204 claims are at or above the policy limit")
    expect_match(note, "The fits allow for that (censored); the mean excess chart does not", fixed = TRUE)
    #the layer between the points too: taking each claim at its limit as the loss gave 1.31
    expect_equal(paretoX2AlphaMod(), 0.92905, tolerance = 1e-4)
    #and the LogNormal of the whole distribution is the Severity tab's with the limits
    session$setInputs(severity_var = "amount", execute_sev_analysis = 1)
    expect_equal(unname(slc_sev_lnorm_fit()$estimate), unname(sev_models()[[2]]$params), tolerance = 1e-5)
    expect_false(grepl("reporting threshold", note))
    expect_chart(output$sliced_sev_cdf_plot)
    expect_equal(sliced_km(), dft_kaplan_meier(x, censored))
    #the same alphas are sent to the simulator, and the report has them with the limits
    session$setInputs(export_severity = "LogNormal - Pareto - Pareto")
    expect_equal(export_values()$slice_pareto_param_3, paretoX2Alpha())
    session$setInputs(piecewise_pareto_var = "amount", num_pareto_slices = 1, execute_piecewise_sev_analysis = 1)
    session$setInputs(slider_1 = 50000)
    alpha <- piecewise_pareto_alpha(x, c(min(x), 50000), censored)
    expect_equal(piecwise_pareto_alpha(), alpha)
    expect_equal(alpha[2], sum(x >= 50000 & !censored) / sum(log(x[x >= 50000] / 50000)))
    expect_match(output$fitted_sliced_pareto$html, "Each alpha allows for that")
    expect_chart(output$piecewise_pareto_cdf_plot)
    session$setInputs(export_severity = "Piecewise Pareto")
    expect_equal(export_values()$slice_pareto_param_1, alpha[2])
    for (part in report_data()[c("sliced", "piecewise")]) {
      expect_equal(part$settings$`Policy limits`, "The column policy_limit")
      expect_equal(part$settings$`Claims at their limits`, "204")
      expect_match(part$table$note, "at or above the policy limit")
    }
    #a reporting threshold, which neither tab can allow for, is said; without limits the fits are as they were
    session$setInputs(sev_limit_source = "none", sev_threshold = 5000, execute_sliced_sev_analysis = 2, execute_piecewise_sev_analysis = 2)
    expect_equal(paretoX2Alpha(), sum(x > points[2]) / sum(log(x[x > points[2]] / points[2])))
    expect_match(output$slc_sev_fitted_param_summary$html, "do not allow for the reporting threshold of 5,000")
    expect_match(output$fitted_sliced_pareto$html, "does not allow for the reporting threshold of 5,000")
    expect_false(grepl("policy limit", output$slc_sev_fitted_param_summary$html))
    expect_null(report_data()$sliced$settings$`Policy limits`)
    #limits that cannot be read are explained with the tab they are on
    session$setInputs(sev_limit_source = "value", sev_limit = NA, execute_sliced_sev_analysis = 3)
    expect_error(sliced_input(), "Enter the policy limit on the Severity tab")
  })
})

test_that("policy limits are switched off for data without a column of them", {
  skip_server_on_cran()
  path <- tempfile(fileext = ".csv")
  set.seed(5)
  utils::write.csv(data.frame(claim_no = 1:200, amount = round(stats::rlnorm(200, 8, 1.2))), path, row.names = FALSE)
  sent <- new.env()
  testServer(distribution_fitting_tool_Server, {
    session$sendInputMessage <- function(inputId, message) sent[[inputId]] <- message
    #the example switches the limits on, and clears a threshold typed before
    session$setInputs(sev_threshold = 1000, sev_limit_source = "none", try_example = 1)
    expect_equal(sent$sev_limit_source$value, "column")
    expect_equal(sent$sev_threshold$value, "NA")
    session$setInputs(data_source = "example", example = "liability", dec = ".", sev_limit_source = "column")
    output$data_overview
    expect_equal(sent$sev_limit_col$value, "policy_limit")
    expect_equal(sent$sev_limit_source$value, "column")
    #a column of limits is chosen before the sums insured that stand in front of it
    session$setInputs(example = "property")
    output$data_overview
    expect_equal(sent$sev_limit_col$value, "limit")
    session$setInputs(example = "liability")
    #a file of the user's own: the claim number was taken for the limit, and nearly every claim was censored
    session$setInputs(sev_limit_col = "policy_limit", data_source = "upload", data_includes_header = TRUE, sep = ",", quote = "\"",
                      file1 = list(datapath = path, name = "claims.csv"))
    expect_equal(sent$sev_limit_col$value, "")
    expect_equal(sent$sev_limit_source$value, "none")
    #chosen again without a column, the tab asks for one
    session$setInputs(sev_limit_col = "", sev_limit_source = "column", severity_var = "amount", execute_sev_analysis = 1)
    expect_error(sev_input(), "Choose the policy limit column")
  })
})

test_that("a Sliced or Piecewise fit made with other policy limits asks to be run again", {
  skip_server_on_cran()
  points <- unname(stats::quantile(liability_claims$amount, c(0.75, 0.95)))
  testServer(distribution_fitting_tool_Server, {
    session$setInputs(data_source = "example", example = "liability", dec = ".", sev_limit_source = "none", severity_var = "amount",
                      sliced_sev_var = "amount", piecewise_pareto_var = "amount", num_pareto_slices = 1,
                      execute_sev_analysis = 1, execute_sliced_sev_analysis = 1, execute_piecewise_sev_analysis = 1)
    session$setInputs(slicing_point_left = points[1], slicing_point_right = points[2], slider_1 = 50000)
    without <- paretoX2Alpha()
    #a limit typed while the limits are off changes nothing
    session$setInputs(sev_limit = 30000)
    expect_match(output$slc_sev_fitted_param_summary$html, "LogNormal")
    #with the limits, the tabs went on showing, reporting and exporting the alphas without them
    session$setInputs(sev_limit_source = "column", sev_limit_col = "policy_limit")
    expect_error(output$slc_sev_fitted_param_summary, "The policy limits on the Severity tab have changed since the analysis was run")
    expect_error(output$sliced_sev_cdf_plot, "policy limits")
    expect_error(output$fitted_sliced_pareto, "policy limits")
    session$setInputs(export_severity = "Piecewise Pareto")
    expect_error(export_values(), "policy limits on the Severity tab have changed since the Piecewise Pareto tab was run")
    #the Severity tab's fit too: its report had the figures without limits beside settings with them
    expect_error(output$sev_param_summary, "policy limits on the Severity tab have changed")
    expect_length(intersect(names(report_data()), c("severity", "sliced", "piecewise")), 0)
    expect_match(output$report_download$html, "The policy limits have changed since the analyses were run", fixed = TRUE)
    #run again on the same claims, the points stay where they were put (they went back to the percentiles)
    moved <- character()
    session$sendInputMessage <- function(inputId, message) moved <<- c(moved, inputId)
    session$setInputs(execute_sliced_sev_analysis = 2)
    expect_false(any(grepl("slicing_point", moved)))
    expect_match(output$slc_sev_fitted_param_summary$html, "204 claims are at or above the policy limit")
    expect_lt(paretoX2Alpha(), without)
    #back as they were when the Piecewise Pareto tab was run
    session$setInputs(sev_limit_source = "none")
    expect_match(output$fitted_sliced_pareto$html, "Layer 2")
    #other claims start from their own percentiles again
    session$setInputs(example = "property", sliced_sev_var = "loss", execute_sliced_sev_analysis = 3)
    expect_true(all(c("slicing_point_left", "slicing_point_right") %in% moved))
    session$setInputs(example = "liability", sliced_sev_var = "amount")
    #the reporting threshold changes a note only, which names the one now on the Severity tab
    session$setInputs(sev_threshold = 7000)
    expect_match(output$fitted_sliced_pareto$html, "reporting threshold of 7,000")
  })
})

test_that("the least squares fits of the sliced models get a known distribution back from claims at their limits", {
  #without limits the probabilities are the ranks over n + 1, ties sharing theirs
  x <- c(5, 2, 2, 9, 7)
  expect_equal(dft_plotting_positions(x), rank(x) / 6)
  expect_equal(dft_plotting_positions(c(x, 10), c(rep(FALSE, 5), TRUE)), c(rank(x) / 7, 5 / 7))
  #the share of a claim of 4 at its limit is passed on to the two above it: 1 - 5/6 x 4/5 x 2/3, and so on
  expect_equal(dft_plotting_positions(c(1, 2, 4, 5, 6), c(FALSE, FALSE, TRUE, FALSE, FALSE)), 1 - c(5 / 6, 4 / 6, 4 / 6, 4 / 9, 2 / 9))
  set.seed(12)
  loss <- ifelse(stats::runif(20000) < 0.6, 10000 * stats::runif(20000)^0.5, 10000 / stats::runif(20000)^(1 / 1.2))
  limit <- sample(c(6000, 25000, 50000, 1e6), 20000, TRUE)
  paid <- pmin(loss, limit)
  at_limit <- loss >= limit
  expect_equal(dft_fit_sliced_layer(paid, 10000, 1e5, at_limit), 1.2, tolerance = 0.03)
  expect_gt(dft_fit_sliced_layer(paid, 10000, 1e5), 1.3)
  set.seed(13)
  loss <- stats::rlnorm(20000, 9, 1.2)
  limit <- sample(c(5000, 20000, 1e6), 20000, TRUE)
  paid <- pmin(loss, limit)
  expect_equal(dft_fit_sliced_body(paid, 15000, loss >= limit), c(9, 1.2), tolerance = 0.02)
  expect_equal(unname(dft_fit_lnorm(paid, loss >= limit)$estimate), c(9, 1.2), tolerance = 0.02)
})
