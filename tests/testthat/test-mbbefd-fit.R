ec_text <- function(x) gsub("\\s+", " ", gsub("<[^>]+>", " ", as.character(x$html)))

test_that("the MBBEFD pieces agree with the curve and its distribution", {
  p <- swiss_re_parameters("Y3")
  # the density of each partial loss is what it adds to the likelihood
  mbbefd_log_density <- function(x, b, g) vapply(x, function(v) mbbefd_loglik(b, g, v, FALSE, FALSE, 0), numeric(1))
  # the density integrates to the probability of a partial loss, 1 - 1/g
  partial <- stats::integrate(function(x) exp(mbbefd_log_density(x, p$b, p$g)), 0, 1)$value
  expect_equal(partial, 1 - 1 / p$g, tolerance = 1e-6)
  # the survival function at 1 (just below) is the probability of a total loss
  expect_equal(exp(mbbefd_log_survival(1 - 1e-12, p$b, p$g)), 1 / p$g, tolerance = 1e-6)
  # the exposure curve is the limited mean over the mean: G(d) = E[min(X, d)] / E[X]
  survival <- function(x) exp(mbbefd_log_survival(x, p$b, p$g))
  mean_x <- stats::integrate(survival, 0, 1)$value
  expect_equal(stats::integrate(survival, 0, 0.2)$value / mean_x, mbbefd_curve(0.2, p$b, p$g), tolerance = 1e-6)
  # b = 1 is its own case, the limit of the general one
  expect_equal(exp(mbbefd_log_density(0.3, 1, 10)), exp(mbbefd_log_density(0.3, 1 + 1e-5, 10)), tolerance = 1e-3)
})

test_that("simulated destruction rates follow the curve", {
  set.seed(3)
  x <- simulate_destruction_rates(20000, "Y2")
  p <- swiss_re_parameters("Y2")
  expect_true(all(x > 0 & x <= 1))
  expect_equal(mean(x == 1), 1 / p$g, tolerance = 0.1)
  expect_equal(mean(pmin(x, 0.1)) / mean(x), mbbefd_curve(0.1, p$b, p$g), tolerance = 0.02)
  expect_length(simulate_destruction_rates(0), 0)
  expect_error(simulate_destruction_rates(-1), "whole number")
})

test_that("fit_mbbefd finds the curve the losses come from", {
  set.seed(1)
  x <- simulate_destruction_rates(2000, "Y3")
  fit <- fit_mbbefd(x)
  expect_s3_class(fit, "netsimr_mbbefd_fit")
  expect_true(fit$converged)
  expect_equal(fit$n, 2000)
  expect_equal(fit$total_losses, sum(x == 1))
  # the curve, not each parameter, is what the data pins down
  p <- swiss_re_parameters("Y3")
  expect_equal(fit$curve(c(0.05, 0.2, 0.5)), mbbefd_curve(c(0.05, 0.2, 0.5), p$b, p$g), tolerance = 0.03)
  expect_equal(fit$swiss_re$c, 3, tolerance = 0.05)
  expect_true(all(is.finite(fit$se)))
  # the maximum of the likelihood: no better nearby
  ll <- function(b, g) mbbefd_loglik(b, g, x, x == 1, rep(FALSE, length(x)), rep(0, length(x)))
  expect_equal(fit$loglik, ll(fit$b, fit$g))
  expect_true(fit$loglik >= ll(fit$b * 1.02, fit$g))
  expect_true(fit$loglik >= ll(fit$b, fit$g * 1.02))
  # the Swiss Re curve has one parameter, so a likelihood no higher
  expect_true(fit$swiss_re$loglik <= fit$loglik + 1e-6)
  expect_equal(fit$empirical(1), 1)
  expect_equal(fit$empirical(0.1), mean(pmin(x, 0.1)) / mean(x))
  expect_output(print(fit), "MBBEFD exposure curve fitted to 2000 losses")
})

test_that("fit_mbbefd allows for deductibles and limits", {
  d <- xl_property_losses
  x <- d$loss / d$sum_insured
  censored <- d$loss >= d$limit & d$limit < d$sum_insured
  fit <- fit_mbbefd(x, truncation = d$deductible / d$sum_insured, censored = censored)
  expect_equal(fit$truncated, nrow(d))
  expect_equal(fit$censored, sum(censored))
  # the losses come from Swiss Re c = 3.5: found when the deductibles are allowed for,
  # missed (the small losses left out make the curve look flatter) when they are not
  expect_equal(fit$swiss_re$c, 3.5, tolerance = 0.1)
  naive <- fit_mbbefd(x)
  expect_lt(naive$swiss_re$c, 3)
  # a censored loss counts by its survival, not its density
  ll <- function(b, g, cens) mbbefd_loglik(b, g, x, x >= 1, cens, d$deductible / d$sum_insured)
  some <- seq_along(x) == which(!censored & x < 1)[1]
  expect_false(isTRUE(all.equal(ll(fit$b, fit$g, censored), ll(fit$b, fit$g, censored | some))))
})

test_that("the bootstrap band holds the fitted curve and keeps the random state", {
  set.seed(2)
  x <- simulate_destruction_rates(300, "Y3")
  set.seed(99)
  before <- stats::runif(1)
  set.seed(99)
  fit <- fit_mbbefd(x, boot = 40, seed = 1)
  expect_identical(stats::runif(1), before)
  expect_equal(ncol(fit$boot), 2)
  expect_gt(nrow(fit$boot), 30)
  band <- fit$band(c(0.1, 0.5))
  expect_true(all(band$low <= fit$curve(c(0.1, 0.5)) + 0.01 & fit$curve(c(0.1, 0.5)) <= band$high + 0.01))
  expect_true(all(band$high - band$low > 0))
  # the same seed gives the same band
  expect_equal(fit_mbbefd(x, boot = 40, seed = 1)$boot, fit$boot)
  expect_error(fit_mbbefd(x)$band(0.1), "no bootstrap")
  expect_output(print(fit), "bootstrap band")
})

test_that("fit_mbbefd checks its inputs", {
  expect_error(fit_mbbefd("a"), "destruction rates")
  expect_error(fit_mbbefd(c(0.1, NA)), "destruction rates")
  expect_error(fit_mbbefd(c(0, 0.5)), "above 0")
  expect_error(fit_mbbefd(c(0.1, 0.2), truncation = 1), "truncation")
  expect_error(fit_mbbefd(c(0.1, 0.2), truncation = c(0.1, 0.1, 0.1)), "truncation")
  expect_error(fit_mbbefd(c(0.1, 0.2), censored = NA), "censored")
  expect_error(fit_mbbefd(c(0.1, 0.2), boot = 1.5), "boot")
  expect_error(fit_mbbefd(c(0.1, 0.2), truncation = 0.15), "above its truncation")
  expect_error(fit_mbbefd(c(0.1, 1, 1)), "two partial losses")
  expect_warning(f <- fit_mbbefd(c(0.05, 0.1, 0.3, 0.2, 1.4)), "1 destruction rate is above 1")
  expect_equal(f$total_losses, 1)
  # losses in thousands beside sums insured in units: "non-finite value supplied by optim", or a curve far from the best
  set.seed(3)
  small <- stats::rlnorm(300, -7, 0.5)
  for (x in list(small, small / 10)) expect_error(fit_mbbefd(x), "too small a share of their sums insured.*same units")
  # small losses still fit where the curve can hold them
  expect_equal(fit_mbbefd(stats::rlnorm(300, -4, 0.5))$curve(1), 1)
})

test_that("the exposure curve tab fits the property losses and sends the curve to NetTreaty", {
  skip_server_on_cran()
  shiny::testServer(distribution_fitting_tool_Server, {
    session$setInputs(data_source = "example", example = "property", dec = ".")
    session$setInputs(ec_loss_var = "loss", ec_si_var = "sum_insured", ec_deductible_var = "deductible",
                      ec_limit_var = "limit", ec_boot = 20, execute_exposure_analysis = 1)
    fit <- exposure_fit()
    expect_equal(fit$n, nrow(xl_property_losses))
    expect_equal(nrow(fit$boot), 20, tolerance = 2)
    expect_match(ec_text(output$exposure_table), "Fitted MBBEFD")
    expect_match(ec_text(output$exposure_table), "Swiss Re Y4")
    expect_match(ec_text(output$exposure_table), "empirical curve is left out")
    expect_match(ec_text(output$exposure_stats), "Nearest Swiss Re c")
    expect_chart(output$exposure_curve_plot)
    expect_chart(output$destruction_cdf_plot)
    # the curve file NetTreaty loads: its values are the ones NetTreaty's inputs take
    saved <- read_settings_file(output$download_treaty_curve, xlp_settings_tool)
    expect_identical(saved$values$curve, "bg")
    expect_equal(saved$values$curve_b, fit$b, tolerance = 1e-5)
    expect_equal(saved$values$curve_g, fit$g, tolerance = 1e-5)
    choices <- tool_input_choices("reinsurance", reinsurance_pricing_tool_UI)
    for (id in names(saved$values)) {
      expect_true(setting_usable(saved$values[[id]], xlp_settings_inputs[[id]], choices[[id]]), info = id)
    }
    # the report has the curve
    html <- paste(readLines(output$download_report, warn = FALSE), collapse = "\n")
    expect_match(html, "Exposure curve")
    expect_match(html, "Curves compared")
    # with destruction rates in the loss column and no sum insured
    session$setInputs(ec_si_var = "none", execute_exposure_analysis = 2)
    expect_error(exposure_fit(), "destruction rates, from 0 to 1")
  })
})

test_that("the exposure curve's report names the columns of its run, and its curve is not saved for other data", {
  skip_server_on_cran()
  shiny::testServer(distribution_fitting_tool_Server, {
    session$setInputs(data_source = "example", example = "property", dec = ".")
    session$setInputs(ec_loss_var = "loss", ec_si_var = "sum_insured", ec_deductible_var = "deductible",
                      ec_limit_var = "limit", ec_boot = 0, execute_exposure_analysis = 1)
    #other columns chosen since, without a run
    session$setInputs(ec_loss_var = "limit", ec_deductible_var = "none", ec_limit_var = "none")
    expect_null(report_data()$exposure)
    expect_error(output$exposure_table, "columns or options have changed")
    #and back again: the run is of these columns
    session$setInputs(ec_loss_var = "loss", ec_deductible_var = "deductible", ec_limit_var = "limit")
    settings <- report_data()$exposure$settings
    expect_equal(unlist(settings[c("Losses", "Sum insured", "Deductible", "Limit")], use.names = FALSE),
                 c("loss", "sum_insured", "deductible", "limit"))
    #with deductibles, the note says how the losses at their limits are drawn
    expect_match(ec_text(output$destruction_note), "drawn as losses of that size")
    expect_match(ec_text(output$exposure_download), "Curve for NetTreaty")
    session$setInputs(example = "liability")
    expect_null(output$exposure_download)
    expect_error(output$exposure_table, "data has changed")
  })
})

test_that("the destruction rates chart allows for the losses paid at a limit", {
  skip_server_on_cran()
  set.seed(2)
  rate <- simulate_destruction_rates(1000, "Y3")
  path <- tempfile(fileext = ".csv")
  utils::write.csv(data.frame(si = 1e6, loss = 1e6 * pmin(rate, 0.2), limit = 2e5), path, row.names = FALSE)
  shiny::testServer(distribution_fitting_tool_Server, {
    session$setInputs(file1 = list(datapath = path, name = "losses.csv"), data_includes_header = TRUE, sep = ",", quote = "\"", dec = ".")
    session$setInputs(ec_loss_var = "loss", ec_si_var = "si", ec_deductible_var = "none", ec_limit_var = "limit", ec_boot = 0,
                      execute_exposure_analysis = 1)
    losses <- charts$destruction_cdf_plot$draw(FALSE)$layers[[1]]
    #the line reached 100% at the limit, as if no loss were larger
    expect_equal(max(losses$y), mean(rate < 0.2), tolerance = 1e-8)
    expect_lt(abs(max(losses$y) - (1 - exp(mbbefd_log_survival(0.2, exposure_fit()$b, exposure_fit()$g)))), 0.03)
    expect_match(ec_text(output$destruction_note), "Kaplan-Meier")
  })
})

test_that("a limit of 0 is no limit, and a column of deductibles without numbers is not taken for none", {
  losses <- data.frame(loss = c(10, 50, 100, 30, 80), si = 100, limit = c(0, 50, -1, NA, 200), deductible = c(-5, 5, 0, NA, 0))
  rates <- dft_destruction_rates(losses, "loss", "si", "deductible", "limit")
  expect_identical(rates$censored, c(FALSE, TRUE, FALSE, FALSE, FALSE))
  expect_equal(rates$truncation, c(0, 0.05, 0, 0, 0))
  skip_server_on_cran()
  path <- tempfile(fileext = ".csv")
  on.exit(unlink(path))
  losses$text <- "5 percent"
  losses$empty <- NA
  utils::write.csv(losses, path, row.names = FALSE, na = "")
  shiny::testServer(distribution_fitting_tool_Server, {
    session$setInputs(file1 = list(datapath = path, name = "losses.csv"), data_includes_header = TRUE, sep = ",", quote = "\"", dec = ".", ec_boot = 0)
    session$setInputs(ec_loss_var = "loss", ec_si_var = "si", ec_deductible_var = "text", ec_limit_var = "none", execute_exposure_analysis = 1)
    expect_error(exposure_input(), "The column text has no numbers")
    session$setInputs(ec_deductible_var = "empty", execute_exposure_analysis = 2)
    expect_equal(exposure_input()$truncation, rep(0, 5))
  })
})

test_that("losses that count several times have the likelihood of their copies", {
  d <- xl_property_losses
  x <- pmin(d$loss / d$sum_insured, 1)
  total <- x >= 1
  censored <- d$loss >= d$limit & !total
  truncation <- d$deductible / d$sum_insured
  set.seed(1)
  times <- tabulate(sample.int(length(x), length(x), replace = TRUE), length(x))
  i <- rep(seq_along(x), times)
  for (b in c(3, 1, 0.01)) {
    expect_equal(mbbefd_loglik_of(b, 30, mbbefd_losses(x, total, censored, truncation, times)),
                 mbbefd_loglik(b, 30, x[i], total[i], censored[i], truncation[i]), tolerance = 1e-10)
  }
  # each part as it is written in the paper
  expect_equal(mbbefd_loglik(3, 30, 0.2, FALSE, FALSE, 0), log(2 * 29 * log(3) * 3^0.8 / (29 * 3^0.8 + 1 - 90)^2))
  expect_equal(mbbefd_loglik(3, 30, 1, TRUE, FALSE, 0.1), -log(30) - mbbefd_log_survival(0.1, 3, 30))
})

test_that("the bootstrap is the same in the session and on worker processes", {
  skip_on_cran()
  cluster <- parallel::makePSOCKcluster(2)
  on.exit(parallel::stopCluster(cluster))
  set.seed(1)
  x <- simulate_destruction_rates(200, "Y3")
  here <- fit_mbbefd(x, boot = 30, seed = 1, parallel = FALSE)$boot
  expect_false(netsimr_last_run$parallel)
  expect_identical(fit_mbbefd(x, boot = 30, seed = 1, parallel = TRUE, workers = cluster)$boot, here)
  expect_true(netsimr_last_run$parallel)
  # without a seed it draws from the session's random numbers, and leaves them as far on
  run <- function(...) {
    set.seed(5)
    list(fit_mbbefd(x, boot = 30, ...)$boot, stats::runif(1))
  }
  expect_identical(run(parallel = TRUE, workers = cluster), run(parallel = FALSE))
  set.seed(5)
  for (k in 1:30) sample.int(200, 200, replace = TRUE)
  after <- stats::runif(1)
  expect_identical(run(parallel = FALSE)[[2]], after)
  expect_error(fit_mbbefd(x, parallel = "yes"), 'TRUE or FALSE, or "auto"')
})

test_that("a fit that the losses do not determine says so", {
  set.seed(5)
  fits <- lapply(1:5, function(k) fit_mbbefd(pmin(simulate_destruction_rates(30, "Lloyds"), 0.999)))
  unsettled <- Filter(function(f) !is.null(mbbefd_unsettled(f)), fits)
  expect_gt(length(unsettled), 0)
  expect_output(print(unsettled[[1]]), "do not determine b and g")
  set.seed(1)
  expect_null(mbbefd_unsettled(fit_mbbefd(simulate_destruction_rates(2000, "Y3"))))
})
