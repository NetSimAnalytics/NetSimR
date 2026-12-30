#limited expected values and increased limits factors

test_that("the limited expected value is the integral of the survival function, for every distribution", {
  cases <- list(
    list("LogNormal", c(8, 1.5)), list("Gamma", c(0.6, 9000)), list("Exponential", 1 / 5000), list("Pareto", c(1.4, 1000)),
    list("Weibull", c(0.6, 4000)), list("Weibull", c(1.8, 4000)), list("Burr", c(1.5, 1.2, 5000)), list("Burr", c(0.7, 1.1, 5000)),
    list("Burr", c(0.5, 2, 5000)), list("Generalised Pareto", c(1000, 4000, 0.4)), list("Generalised Pareto", c(0, 4000, 1)),
    list("Generalised Pareto", c(0, 4000, 1.3)), list("Generalised Pareto", c(500, 4000, 0)), list("Generalised Pareto", c(500, 4000, -0.3))
  )
  at <- c(300, 1000, 7000, 50000)
  for (case in cases) {
    survival <- pricing_lev(case[[1]], case[[2]])$survival
    by_hand <- vapply(at, function(x) {
      ends <- sort(unique(c(0, 100, 500, 1000, 5000, 20000, x)))
      ends <- ends[ends <= x]
      sum(vapply(seq_len(length(ends) - 1), function(i) stats::integrate(survival, ends[i], ends[i + 1], rel.tol = 1e-10)$value, numeric(1)))
    }, numeric(1))
    expect_equal(limited_expected_value(at, case[[1]], case[[2]]), by_hand, tolerance = 1e-6, info = paste(case[[1]], toString(case[[2]])))
  }
  #without a limit it is the mean
  expect_equal(limited_expected_value(Inf, "Weibull", c(0.6, 4000)), weibull_moments(0.6, 4000)[1])
  expect_equal(limited_expected_value(Inf, "Burr", c(1.5, 1.2, 5000)), burr_moments(1.5, 1.2, 5000)[1])
  expect_equal(limited_expected_value(1e12, "Burr", c(1.5, 1.2, 5000)), burr_moments(1.5, 1.2, 5000)[1], tolerance = 1e-5)
  expect_equal(limited_expected_value(c(0, Inf), "Generalised Pareto", c(1000, 4000, 0.4)), c(0, 1000 + 4000 / 0.6))
  expect_equal(limited_expected_value(Inf, "Burr", c(0.7, 1.1, 5000)), Inf)
  #with Pareto tails, and the probability of exceeding a limit within them
  tailed <- pricing_lev("Weibull", c(0.6, 4000), c(5000, 20000), c(1.2, 2))
  expect_equal(tailed$survival(c(2000, 5000, 20000, 40000)),
               stats::pweibull(c(2000, 5000, 5000, 5000), 0.6, 4000, lower.tail = FALSE) * c(1, 1, 0.25^1.2, 0.25^1.2 * 0.25))
  expect_equal(diff(tailed$fn(c(6000, 6001))), tailed$survival(6000.5), tolerance = 1e-4)
})

test_that("the factors are the limited expected values against the basic limit's", {
  f <- increased_limits_factors(c(5e6, 1e6, 2e6), 1e6, "LogNormal", c(10, 2))
  expect_equal(f$limit, c(1e6, 2e6, 5e6))
  expect_equal(f$factor, LNormCappedMean(c(1e6, 2e6, 5e6), 10, 2) / LNormCappedMean(1e6, 10, 2))
  expect_equal(sum(f$layer_factor), f$factor[3])
  expect_equal(f$share_above, stats::plnorm(f$limit, 10, 2, lower.tail = FALSE))
  #an expense a claim brings the factors closer to 1, and the basic limit need not be among them
  with <- increased_limits_factors(c(5e5, 2e6), 1e6, "LogNormal", c(10, 2), claim_expense = 5e4)
  expect_equal(with$factor, (LNormCappedMean(c(5e5, 2e6), 10, 2) + 5e4) / (LNormCappedMean(1e6, 10, 2) + 5e4))
  #each doubling of the limit costs the same share more
  r <- increased_limits_factors(1e6 * 2^(-1:3), 1e6, "Riebesell", 0.2)
  expect_equal(r$factor, 1.2^(-1:3))
  expect_true(all(is.na(r$share_above)))
  expect_error(increased_limits_factors(1e6, 1e6, "Riebesell", 1.2), "when the limit doubles")
  expect_error(limited_expected_value(1e6, "Riebesell", 0.2), "no claim size distribution")
  expect_error(increased_limits_factors(c(1e6, Inf), 1e6, "Pareto", c(0.9, 1000)), "infinite")
  expect_error(increased_limits_factors(-1, 1e6, "Pareto", c(2, 1000)), "above 0")
})

test_that("the casualty exposure rating takes the new curves", {
  layer <- function(...) casualty_exposure_rating(xl_casualty_profile, 1e6, 4e6, ..., loss_ratio = 0.65)
  r <- layer("Riebesell", 0.25)
  p <- pmin(xl_casualty_profile$policy_limit, 5e6)
  z <- log2(1.25)
  by_hand <- (p^z - pmin(p, 1e6)^z) / xl_casualty_profile$policy_limit^z
  expect_equal(r$bands$layer_share, by_hand)
  expect_output(print(r), "Riebesell curve")
  weibull <- layer("Weibull", c(1, 2e5))
  expect_equal(weibull$expected_loss, layer("Exponential", 1 / 2e5)$expected_loss)
  #a generalised Pareto from its scale over its shape is a Pareto
  expect_equal(layer("Generalised Pareto", c(5e4, 5e4 / 1.5, 1 / 1.5))$expected_loss, layer("Pareto", c(1.5, 5e4))$expected_loss)
  expect_error(layer("Riebesell", 0.25, pareto_thresholds = 1e6, pareto_alphas = 2), "no Pareto tails")
})

test_that("a list of limits is read with its thousands separators", {
  expect_equal(netsimr_amount_list("250,000; 1,000,000;500000")$values, c(250000, 500000, 1e6))
  expect_equal(netsimr_amount_list("250,000, 1,000,000")$values, c(250000, 1e6))
  expect_equal(netsimr_amount_list("1000000,250000")$values, c(250000, 1e6))
  expect_equal(netsimr_amount_list("1e6\n2000000.5")$values, c(1e6, 2000000.5))
  expect_identical(netsimr_amount_list("250,000; lots; -5")$bad, c("lots", "-5"))
  expect_length(netsimr_amount_list("")$values, 0)
  #250.000 could be 250 or 250,000
  expect_identical(netsimr_amount_list("250.000; 500000; 1.25")$bad, "250.000")
  expect_equal(netsimr_amount_list("250,000.000; 0.500")$values, c(0.5, 250000))
})

test_that("the claims' limited expected value allows for those at their policy limits", {
  x <- c(100, 200, 300, 400)
  expect_equal(dft_empirical_lev(c(150, 1000), x), c((100 + 3 * 150) / 4, 250))
  expect_equal(dft_empirical_above(c(150, 1000), x), c(0.75, 0))
  #with none censored the area under the Kaplan-Meier curve is the same mean
  km <- dft_kaplan_meier(x, rep(FALSE, 4))
  expect_equal(km$cdf, c(0.25, 0.5, 0.75, 1))
  set.seed(4)
  loss <- stats::rlnorm(20000, 9, 1)
  limit <- sample(c(1e4, 5e4), 20000, TRUE)
  paid <- pmin(loss, limit)
  at <- c(5000, 1e4, 4e4)
  expect_equal(dft_empirical_lev(at, paid, loss >= limit), vapply(at, function(l) mean(pmin(loss, l)), 1), tolerance = 0.02)
  expect_equal(dft_empirical_above(at, paid, loss >= limit), vapply(at, function(l) mean(loss > l), 1), tolerance = 0.05)
  expect_true(is.na(dft_empirical_lev(6e4, paid, loss >= limit)))
  #round amounts over the claims
  round <- dft_round_limits(loss)
  expect_true(all(signif(round, 2) == round) && length(round) <= 8 && max(round) > stats::quantile(loss, 0.998))
})

test_that("the tool's factors are those of the fitted model, for each kind of model", {
  skip_slow_on_cran()
  shiny::testServer(distribution_fitting_tool_Server, {
    session$setInputs(data_source = "example", example = "liability", dec = ".", severity_var = "amount", sev_limit_source = "column", sev_limit_col = "policy_limit",
                      ilf_model = "LogNormal", ilf_limits = "", ilf_basic = NA, ilf_expense = NA, sign_status = "draft")
    expect_error(ilf(), "Run the analysis on the Severity tab to use its LogNormal fit")
    session$setInputs(execute_sev_analysis = 1)
    p <- sev_models()[[2]]$params
    r <- ilf()
    expect_equal(r$table$factor, LNormCappedMean(r$table$limit, p[["mu"]], p[["sigma"]]) / LNormCappedMean(r$table$limit[1], p[["mu"]], p[["sigma"]]))
    #typed limits are in the report, those the tab starts with are not
    expect_null(report_data()$limits)
    session$setInputs(ilf_limits = "100,000; 500,000; 1,000,000", ilf_basic = 5e5, ilf_expense = 2e4)
    expect_equal(ilf()$table$factor[2], 1)
    expect_match(output$ilf_table$html, "expenses a claim", fixed = TRUE)
    expect_false(is.null(report_data()$limits))
    expect_equal(nrow(utils::read.csv(output$download_ilf)), 3)
    report <- paste(readLines(output$download_report, warn = FALSE, encoding = "UTF-8"), collapse = " ")
    expect_match(report, "Increased limits factors")
    for (model in c("Exponential", "Gamma", "Pareto", "Weibull", "Burr", "Generalised Pareto")) {
      session$setInputs(ilf_model = model)
      i <- match(model, vapply(sev_models(), `[[`, "", "name"))
      if (anyNA(sev_models()[[i]]$params)) next
      expect_equal(ilf()$table$share_above, 1 - sev_models()[[i]]$cdf(ilf()$table$limit), tolerance = 1e-6, info = model)
    }
    #the sliced and piecewise models, with their tails
    session$setInputs(sliced_sev_var = "amount", piecewise_pareto_var = "amount", num_pareto_slices = 2, execute_sliced_sev_analysis = 1, execute_piecewise_sev_analysis = 1)
    session$setInputs(slicing_point_left = 1e5, slicing_point_right = 3e5, slider_1 = 5e4, slider_2 = 2e5)
    session$setInputs(ilf_model = "LogNormal - Pareto - Pareto")
    expect_equal(ilf()$table$share_above, 1 - sliced_cdfs()$two(ilf()$table$limit), tolerance = 1e-6)
    session$setInputs(ilf_model = "Piecewise Pareto")
    expect_equal(ilf()$table$share_above, 1 - piecewise_pareto_cdf(ilf()$table$limit, piecwise_pareto_mu(), piecwise_pareto_alpha()), tolerance = 1e-6)
    session$setInputs(ilf_limits = "one million")
    expect_error(ilf(), "is not one")
  })
})
