# The low-severity findings of the QA review, one test (or a few) each.

test_that("a missing value in a severity function gives NA, also where an infinite amount gives 1", {
  expect_identical(ExposureCurveLNorm(Inf, NA, 1), NA_real_)
  expect_identical(ExposureCurveLNorm(c(Inf, NA), 5, 1), c(1, NA))
  # shape at most 1: Inf or 0 for real parameters, NA for missing ones
  expect_identical(SlicedLNormParetoMean(c(6, NA), 1, 1000, 0.8), c(Inf, NA))
  expect_identical(SlicedGammaParetoMean(NA, 1, 1000, 0.8), NA_real_)
  expect_identical(ExposureCurveSlicedLNormPareto(c(500, NA), 6, 1.5, 1000, 0.8), c(0, NA))
  expect_identical(ExposureCurvePareto(c(200, NA), 100, 0.8), c(0, NA))
  expect_identical(ExposureCurvePareto(200, NA, 1.5), NA_real_)
  expect_identical(pSlicedLNormPareto(2000, 6, 1, 1000, NA), NA_real_)
  expect_identical(qSlicedLNormPareto(0.99, 6, 1, 1000, NA), NA_real_)
  expect_identical(dSlicedGammaPareto(2000, 1, 0.001, 1000, NA), NA_real_)
})

test_that("an infinite amount takes the whole cost of a sliced curve, also when the LogNormal mean overflows", {
  expect_identical(ExposureCurveSlicedLNormPareto(Inf, 5, 40, Inf, 1.5), 1)
  expect_identical(ExposureCurveSlicedLNormPareto(Inf, 6, 1.5, 1000, 1.2), 1)
  expect_identical(ExposureCurveSlicedGammaPareto(Inf, 1, 0.0005, 1000, 1.2), 1)
  expect_equal(ExposureCurveSlicedLNormPareto(c(100, 5000), 6, 1.5, Inf, 1.5), ExposureCurveLNorm(c(100, 5000), 6, 1.5))
})

test_that("the sliced distributions have upper tails, logs and random draws", {
  x <- c(-1, 0, 500, 1000, 1500, 1e6, 1e12, Inf)
  for (f in list(function(...) pSlicedLNormPareto(x, 6, 1.5, 1000, 1.2, ...),
                 function(...) pSlicedGammaPareto(x, 1, 0.001, 1000, 1.2, ...))) {
    expect_equal(f() + f(lower.tail = FALSE), rep(1, length(x)))
    expect_equal(exp(f(log.p = TRUE)), f())
    expect_equal(exp(f(lower.tail = FALSE, log.p = TRUE)), f(lower.tail = FALSE))
  }
  # far in the tail the upper tail keeps its relative precision: 1000^1.2 / 1e12^1.2 * S(1000)
  expect_equal(pSlicedLNormPareto(1e12, 6, 1.5, 1000, 1.2, lower.tail = FALSE),
               plnorm(1000, 6, 1.5, lower.tail = FALSE) * 1e-9^1.2, tolerance = 1e-12)
  q <- c(0, 0.3, 0.9, 0.999, 1 - 1e-9, 1)
  amounts <- qSlicedLNormPareto(q, 6, 1.5, 1000, 1.2)
  expect_equal(pSlicedLNormPareto(amounts, 6, 1.5, 1000, 1.2), q)
  expect_equal(qSlicedLNormPareto(1 - q, 6, 1.5, 1000, 1.2, lower.tail = FALSE), amounts)
  expect_equal(qSlicedGammaPareto(log(q), 1, 0.001, 1000, 1.2, log.p = TRUE), qSlicedGammaPareto(q, 1, 0.001, 1000, 1.2))
  expect_equal(exp(dSlicedGammaPareto(c(500, 2000), 1, 0.001, 1000, 1.2, log = TRUE)), dSlicedGammaPareto(c(500, 2000), 1, 0.001, 1000, 1.2))
  expect_error(pSlicedLNormPareto(1, 6, 1, 1, 1, lower.tail = NA), "TRUE or FALSE")
  set.seed(1)
  draws <- rSlicedLNormPareto(2e4, 6, 1.5, 1000, 1.2)
  expect_length(draws, 2e4)
  expect_equal(mean(draws <= 5000), pSlicedLNormPareto(5000, 6, 1.5, 1000, 1.2), tolerance = 0.01)
  set.seed(1)
  expect_identical(rsliced_gamma_pareto(1:3, 1, 0.001, 1000, 1.2), {set.seed(1); qSlicedGammaPareto(runif(3), 1, 0.001, 1000, 1.2)})
  expect_identical(rSlicedGammaPareto(0, 1, 1, 1, 1), numeric(0))
  expect_error(rSlicedGammaPareto(-1, 1, 1, 1, 1), "non-negative")
})

test_that("an expiry on the day after the last day covered gives annual policies of 365 days", {
  out <- PureIBNRGamma(as.Date(c("2006-01-01", "2007-01-01")), as.Date(c("2007-01-01", "2008-01-01")), as.Date("2007-10-30"), 7, 0.15)
  expect_equal(out$UnearnedDuration + 0, c(0, 63))
})

test_that("a call by position written for 0.3.1 is refused rather than read differently", {
  expect_error(simulate_function(100, 2, c(1000, 200), TRUE, 1, "Poisson", "Normal", FALSE, NULL, NULL, NULL, FALSE, NULL,
                                 "No Reinsurance Structure", NULL, NULL, FALSE, NULL, "No Aggregate Reinsurance Structure",
                                 NULL, NULL, FALSE, TRUE), "0.3.1")
  expect_error(simulate_claims(10, "Poisson", 2, "LogNormal", c(5, 1), 1, FALSE, NULL, NULL, NULL, "none", NULL, NULL, NULL, "unlimited"),
               "0.3.1")
})

test_that("a casualty exposure rating takes Pareto tails, as the sliced fits and the simulator do", {
  x <- c(1e5, 5e5, 1e6, 5e6, Inf)
  expect_equal(pricing_lev("LogNormal", c(10, 2), 5e5, 1.5)$fn(x), SlicedLNormParetoCappedMean(x, 10, 2, 5e5, 1.5))
  expect_equal(pricing_lev("Gamma", c(0.5, 2e5), 3e5, 1.2)$fn(x), SlicedGammaParetoCappedMean(x, 0.5, 1 / 2e5, 3e5, 1.2))
  # two tails: the integral of the survival function, against a numerical integral
  lev <- pricing_lev("LogNormal", c(10, 2), c(3e5, 1e6), c(1.8, 1))
  s3 <- plnorm(3e5, 10, 2, lower.tail = FALSE)
  survival <- function(y) ifelse(y <= 3e5, plnorm(y, 10, 2, lower.tail = FALSE),
                                 ifelse(y <= 1e6, s3 * (3e5 / y)^1.8, s3 * (3e5 / 1e6)^1.8 * 1e6 / y))
  expect_equal(lev$fn(4e6), integrate(survival, 0, 3e5)$value + integrate(survival, 3e5, 1e6)$value + integrate(survival, 1e6, 4e6)$value,
               tolerance = 1e-8)
  r <- casualty_exposure_rating(xl_casualty_profile, 1e6, 4e6, "Gamma", c(shape = 0.7, scale = 123456), loss_ratio = 0.65,
                                pareto_thresholds = 5e5, pareto_alphas = 1.5)
  shares <- (SlicedGammaParetoCappedMean(pmin(r$bands$policy_limit, 5e6), 0.7, 1 / 123456, 5e5, 1.5) -
               SlicedGammaParetoCappedMean(pmin(r$bands$policy_limit, 1e6), 0.7, 1 / 123456, 5e5, 1.5)) /
    SlicedGammaParetoCappedMean(r$bands$policy_limit, 0.7, 1 / 123456, 5e5, 1.5)
  expect_equal(r$bands$layer_share, shares)
  expect_error(casualty_exposure_rating(xl_casualty_profile, 1e6, 4e6, "LogNormal", c(10, 2), 0.65, c(5e5, 4e5), c(1, 2)), "increase")
  expect_error(casualty_exposure_rating(xl_casualty_profile, 1e6, 4e6, "LogNormal", c(10, 2), 0.65, 5e5), "same length")
  # the printout shows the parameters as entered (finding 67)
  printed <- paste(capture.output(print(r)), collapse = "\n")
  expect_match(printed, "Gamma (shape = 0.7, scale = 123456) with a Pareto tail above 500,000 (alpha 1.5)", fixed = TRUE)
  expect_identical(property_exposure_rating(xl_property_profile, 2e6, 8e6, c(b = 3.6712, g = 30.6123), 0.55)$curve$label,
                   "MBBEFD (b = 3.6712, g = 30.6123)")
})

test_that("negative claims give an explained NA standard error, without bare warnings", {
  t <- raa_triangle
  t[10, 1] <- -t[10, 1]
  expect_no_warning(cl <- chain_ladder(t))
  expect_true(is.na(cl$total[["se"]]))
  expect_true(is.na(cl$by_origin$se[10]))
  expect_true(is.finite(cl$by_origin$se[9]))
  expect_match(paste(cl$notes, collapse = " "), "Origin 1990 has negative cumulative claims")
})

test_that("a development factor with no link ratio says why", {
  x <- raa_triangle
  x[, 1] <- 0
  expect_error(chain_ladder(x), "cannot be estimated: no origin has claims above 0 at development period 1")
  expect_error(bornhuetter_ferguson(x, premium = 1e4, loss_ratio = 0.6), "cannot be estimated")
  ratios <- chain_ladder(raa_triangle)$link_ratios
  expect_error(chain_ladder(raa_triangle, exclude = col(ratios) == 1), "include at least one")
  expect_error(chain_ladder(raa_triangle, periods = 1, exclude = row(ratios) == 1 & col(ratios) == 9), "has no link ratios")
  # factors of an unnamed triangle are named by position
  expect_identical(names(chain_ladder(unname(raa_triangle))$factors)[1:2], c("1-2", "2-3"))
})

test_that("tail_from is a whole number from 1 to the number of factors", {
  for (bad in list("3", NA, 0, 2.5, 1:2, 10)) {
    expect_error(chain_ladder(raa_triangle, tail = "exponential", tail_from = bad), "tail_from must be a whole number from 1 to 9")
  }
  expect_equal(chain_ladder(raa_triangle, tail = "exponential", tail_from = 3)$tail_curve$from, 3)
})

test_that("periods needs the origins oldest first", {
  expect_error(chain_ladder(raa_triangle[c(1, 2, 3, 5, 4, 6:10), ], periods = 5), "oldest first")
  expect_equal(chain_ladder(raa_triangle, periods = 5)$total, chain_ladder(raa_triangle, periods = 5)$total)
})

test_that("development settings given with a chain ladder are refused, not ignored", {
  cl <- chain_ladder(raa_triangle)
  expect_error(bornhuetter_ferguson(cl, premium = rep(1e4, 10), loss_ratio = 0.6, taill = 1.2), "taill would not be used")
  expect_error(cape_cod(cl, premium = rep(1e4, 10), tail = 1.1), "tail would not be used")
  expect_error(discount_reserves(cl, 0.03, average = "simple"), "average would not be used")
  expect_equal(bornhuetter_ferguson(cl, premium = rep(1e4, 10), loss_ratio = 0.6)$total,
               bornhuetter_ferguson(raa_triangle, premium = rep(1e4, 10), loss_ratio = 0.6)$total)
})

test_that("the one-year view of an origin with no claims yet adds no error", {
  t <- raa_triangle
  t[10, 1] <- 0
  mw <- merz_wuthrich(t)
  expect_identical(mw$by_origin$one_year_se[10], 0)
  expect_true(is.finite(mw$total[["one_year_se"]]))
})

test_that("Clark's LDF method gives an origin with no claims an ultimate of 0", {
  t <- raa_triangle
  t[10, 1] <- 0
  k <- clark_growth(t)
  expect_identical(k$by_origin$ultimate[10], 0)
  expect_identical(k$by_origin$origin, rownames(raa_triangle))
  expect_equal(k$by_origin$ultimate[1:9], clark_growth(raa_triangle[1:9, ])$by_origin$ultimate)
  expect_match(paste(k$notes, collapse = " "), "1990 has no claims yet")
  expect_true(all(is.na(k$fitted[10, ])))
  # a fit at the edge of the curve's range warns
  expect_warning(edge <- clark_growth(raa_triangle, offset = 0.99), "edge of its range")
  expect_match(edge$notes, "not reliable")
  expect_no_warning(clark_growth(raa_triangle))
})

test_that("Clark's growth is 1 from the truncation age on", {
  k <- clark_growth(raa_triangle, truncation = 12)
  expect_equal(k$growth(c(12, 14, 20)), c(1, 1, 1))
  expect_true(k$growth(11) < 1)
})

test_that("risk_adjustment() refuses a numeric boot and a level that makes it negative", {
  boot <- bootstrap_chain_ladder(raa_triangle, n = 300, seed = 1)
  expect_error(risk_adjustment("percentile", boot = 1:3), "boot must be a bootstrap_chain_ladder")
  expect_error(risk_adjustment("percentile", boot = boot, level = 0.3), "below the confidence level of the mean")
  expect_gte(risk_adjustment("percentile", boot = boot, level = 0.75)$risk_adjustment, 0)
})

test_that("compare_reinsurance() refuses commissions outside 0 to 1, fractional reinstatements and negative premiums", {
  base <- list(xl = list(deductible = 1e6, limit = 4e6))
  run <- function(p) compare_reinsurance("Poisson", 3, "LogNormal", c(13, 1), list(A = p), premium = 6e7, n = 200, seed = 1)
  expect_error(run(list(quota_share = 0.3, commission = 1.5)), "commission of 'A' must be a share from 0 to 1")
  expect_error(run(list(quota_share = 0.3, commission = -0.5)), "commission of 'A'")
  expect_error(run(list(surplus = list(retention = 1e6, lines = 4, sum_insured = c(1e6, 5e6), commission = 2))), "commission of the surplus treaty")
  expect_error(run(list(xl = list(deductible = 1e6, limit = 4e6, reinstatements = 0.5))), "whole number")
  expect_error(run(list(xl = list(deductible = 1e6, limit = 4e6, premium = -1))), "layer premium of 'A' must be at least 0")
  expect_error(run(list(xl = list(deductible = 1e6, limit = 4e6, reinstatement_rate = NA))), "reinstatement rate of 'A'")
  expect_error(run(list(stop_loss = list(attachment = 1e7, limit = 1e7, premium = "x"))), "stop loss premium of 'A'")
  expect_s3_class(run(list(xl = list(deductible = 1e6, limit = 4e6, reinstatements = Inf))), "netsimr_programmes")
})

test_that("loss ratios that look like percents warn, and an expected loss above the cover is refused", {
  expect_warning(casualty_exposure_rating(xl_casualty_profile, 1e6, 4e6, "LogNormal", c(10, 2), loss_ratio = 55), "shares, 0.65 for 65%")
  expect_no_warning(casualty_exposure_rating(xl_casualty_profile, 1e6, 4e6, "LogNormal", c(10, 2), loss_ratio = 0.55))
  expect_error(technical_premium(2e7, 4e6, reinstatements = 1), "whole cover")
  expect_equal(technical_premium(8e6, 4e6, reinstatements = 1)$expected_loss, 8e6)
  expect_equal(technical_premium(2e7, 4e6, reinstatements = Inf, used = 5)$expected_loss, 2e7)
})

test_that("a report leaves out a settings card with nothing in it", {
  html <- as.character(netsimr_report_settings(list(Layer = list(Limit = "4m"), Programmes = NULL, Blend = list(Rate = NULL))))
  expect_match(html, "Layer")
  expect_no_match(html, "Programmes")
  expect_no_match(html, "Blend")
})

test_that("a simulator file's truncation at zero is noted when NetTreaty compares programmes on it", {
  v <- list(freqDistr = "Poisson", lamda = 5, sevDistr = "Normal", normal_mean = 1000, normal_sd = 600, sevTruncateAtZero = TRUE)
  fit <- xlp_fit_from_settings(v)
  expect_identical(fit$severity$name, "Normal")
  expect_match(paste(fit$notes, collapse = "; "), "truncation at zero of the file is not applied")
  v$sevTruncateAtZero <- FALSE
  expect_length(xlp_fit_from_settings(v)$notes, 0)
})

test_that("simulate_portfolio() refuses a seed beyond the integer range with a clear message", {
  lines <- list(a = list(frequency = "Poisson", frequency_params = 2, severity = "LogNormal", severity_params = c(5, 1)),
                b = list(frequency = "Poisson", frequency_params = 2, severity = "LogNormal", severity_params = c(5, 1)))
  expect_error(simulate_portfolio(lines, n = 100, seed = 1e12), "whole number from -2,147,483,647 to 2,147,483,647")
  expect_identical(simulate_portfolio(lines, n = 1000, level = 0.999, seed = 1)$tail_years, 1L)
})

test_that("indicated_rate_change() checks its dates and lengths, and dates may be date-times or empty", {
  args <- list(losses = c(6e6, 6.5e6), premium = c(1e7, 1.05e7), years = 2023:2024, effective = as.Date("2026-01-01"))
  expect_error(do.call(indicated_rate_change, utils::modifyList(args, list(effective = as.Date(c("2026-01-01", "2027-01-01"))))),
               "effective must be one date")
  expect_error(do.call(indicated_rate_change, utils::modifyList(args, list(term = -1))), "term must be a length in years")
  expect_error(do.call(indicated_rate_change, utils::modifyList(args, list(rate_period = NA_real_))), "rate_period must be")
  expect_error(do.call(indicated_rate_change, utils::modifyList(args, list(expense_ratio = c(0.2, 0.3)))), "expense_ratio must be one number")
  expect_error(do.call(indicated_rate_change, utils::modifyList(args, list(losses = c(-1, 6e6)))), "losses must be at least 0")
  expect_error(do.call(indicated_rate_change, utils::modifyList(args, list(credibility = NA_real_))), "credibility must be from 0 to 1")
  expect_error(do.call(indicated_rate_change, utils::modifyList(args, list(credibility = 0.5, complement = -0.1))), "loss ratio of at least 0")
  # a date-time is taken as its date, as readxl gives Excel dates
  changes <- data.frame(date = as.Date(c("2021-07-01", "2023-01-01")), change = c(0.05, -0.02))
  as_time <- changes
  as_time$date <- as.POSIXct(c("2021-07-01", "2023-01-01"), tz = "UTC")
  expect_equal(on_level_premium(c(9e6, 1e7), 2022:2023, as_time), on_level_premium(c(9e6, 1e7), 2022:2023, changes))
  # no rate changes: factors of 1
  none <- changes[0, ]
  out <- on_level_premium(c(9e6, 1e7), 2022:2023, none)
  expect_equal(out$on_level_premium, c(9e6, 1e7))
  expect_error(on_level_premium(c(9e6, 1e7), 2022:2023, data.frame(date = as.Date(NA), change = 0.05)), "needs a date")
})

test_that("Excel sheet names stay apart ignoring case and when cut to 31 characters", {
  out <- netsimr_sheet_names(c("Coefficients", "coefficients", "policyholder_age_at_inception_years:region",
                               "policyholder_age_at_inception_years:vehicle"))
  expect_false(anyDuplicated(tolower(out)) > 0)
  expect_true(all(nchar(out) <= 31))
  expect_match(out[3], "region$")
  expect_match(out[4], "vehicle$")
})

test_that("mbbefd_curve() recycles like the other vectorised functions, keeps names and gives NA for NA", {
  expect_error(mbbefd_curve(c(0.1, 0.2), c(0.5, 0.6, 0.7), 10), "not multiples")
  out <- mbbefd_curve(c(a = 0.1, b = NA, c = 0.5), 0.5, 10)
  expect_identical(names(out), c("a", "b", "c"))
  expect_true(is.na(out[["b"]]))
  expect_equal(out[["c"]], mbbefd_curve(0.5, 0.5, 10))
  expect_error(mbbefd_curve(-1, 0.5, 10), "x must be numbers at least 0")
})

test_that("small checks give the package's own messages", {
  expect_error(erf(NULL), "x must be numeric")
  expect_true(is.na(reinstatement_premium(NA, 1e5)))
  expect_error(apply_deductible_limit("a", "Limited Layer", 1, 2), "gross_claims_data must be numeric")
  expect_error(apply_deductible_limit(1:3, "Limited Layer", "1", 2), "deductible must be a number")
  expect_error(munich_chain_ladder(raa_triangle, raa_triangle), "do not vary between origins")
})

test_that("uploads: a damaged workbook, UTF-16 text, a file without a final newline and a header with another separator", {
  skip_if_not_installed("readxl")
  bad <- tempfile(fileext = ".xlsx")
  writeBin(c(as.raw(c(0x50, 0x4b, 0x03, 0x04)), as.raw(1:50)), bad)
  e <- tryCatch(netsimr_read_data(bad), error = function(e) e)
  expect_s3_class(e, "netsimr_excel_error")
  expect_no_match(conditionMessage(e), "Temp|tmp|\\\\.xlsx", perl = TRUE)
  # Excel's Unicode Text: UTF-16LE with a byte order mark, tab-separated
  text <- "loss\tcount\r\n100\t1\r\n250\t2\r\n300\t3\r\n"
  u16 <- tempfile(fileext = ".txt")
  writeBin(c(as.raw(c(0xff, 0xfe)), iconv(text, "UTF-8", "UTF-16LE", toRaw = TRUE)[[1]]), u16)
  df <- netsimr_read_data(u16)
  expect_identical(names(df), c("loss", "count"))
  expect_equal(df$loss, c(100, 250, 300))
  # no warning for a last line without a line ending
  plain <- tempfile(fileext = ".csv")
  writeBin(charToRaw("sev,n\n100,1\n250,2"), plain)
  expect_no_warning(netsimr_read_data(plain))
  # a semicolon file read with commas: the tools say to change the separator
  semi <- tempfile(fileext = ".csv")
  writeLines(c("A;B", "12,5;13,42190", "11,2;14,1"), semi)
  skip_server_on_cran()
  shiny::testServer(portfolio_tool_Server, {
    session$setInputs(line_source = "upload", upload_header = TRUE, upload_sep = ",", upload_dec = ".",
                      upload_file = list(datapath = semi, name = "semi.csv"))
    expect_error(upload_data(), "seems to use it as its separator")
  })
})

test_that("the simulator: progress text, infinite Normal totals, wrong-type settings, the report and the Compare descriptions", {
  # the progress is formatted, and reported about 200 times
  seen <- character(0)
  simulate_function(numOfSimulations = 20000, chunk_size = 10, freqDistr = "Poisson", freq_params = list(1),
                    sevDistr = "Exponential", sev_params = list(1), seedValue = 1, multiprocessing = FALSE,
                    progress = function(value, detail) seen <<- c(seen, detail))
  expect_true(length(seen) <= 201)
  expect_identical(utils::tail(seen, 1), "Chunk 2,000 of 2,000")
  # counts too large to draw one by one give infinite totals, not an error
  totals <- sev_dist_options$Normal@sum_func(c(1e308, 3), c(10, 1))
  expect_identical(totals[1], Inf)
  expect_true(is.finite(totals[2]))
  # values of the wrong type are refused, naming them
  inputs <- sim_settings_examples[["Motor: excess of loss layer"]]
  inputs$lamda <- "abc"
  expect_match(sim_settings_validate(inputs), "not of their setting's type.*'lamda'")
  # the Compare description holds the slices' thresholds and alphas
  s <- list(freqDistr = "Poisson", freq_params = list(5), sevDistr = "LogNormal", sev_params = list(8, 1.5),
            paretoSlice = TRUE, pareto_slice_times = 2, slice_pareto_x_ms = list(1e5, 1e6), slice_pareto_alphas = list(1.5, 2.25),
            reinsuranceStructureEEL = "No Reinsurance Structure", reinsuranceStructureAL = "No Reinsurance Structure")
  d1 <- sim_tab_describe_settings(s)
  s$slice_pareto_alphas <- list(1.5, 2.5)
  expect_false(identical(d1, sim_tab_describe_settings(s)))
  expect_match(d1, "100,000")
})

test_that("the reserving note says what each origin's method lacks", {
  r <- data.frame(origin = c("2024", "2025"), premium = c(100, NA), prior_loss_ratio = c(0.6, NA), ultimate = c(NA, NA),
                  method = c("Cape Cod", "Cape Cod"), stringsAsFactors = FALSE)
  expect_match(rsv_missing_ultimate_note(r), "Cape Cod needs every origin's premium, and 2025 has none.", fixed = TRUE)
  r$method <- c("Bornhuetter-Ferguson", "Chain ladder")
  r$premium <- c(100, 100)
  r$prior_loss_ratio <- c(NA, 0.5)
  expect_match(rsv_missing_ultimate_note(r)[1], "2024: its method needs an a priori loss ratio")
})

test_that("NetDisFit keeps the digits of small parameters and reads currency amounts", {
  cell <- as.character(dft_param_cell("Scale", 0.06255506, amounts = c(0.01, 3)))
  expect_match(cell, "0.06256", fixed = TRUE)
  expect_equal(netsimr_as_numeric(c("$1,200", "1.200 EUR", "GBP 30")), c(1200, 1.2, 30))
})

test_that("a number with thousands marks is not one with three decimals, and accounts' forms are read", {
  expect_equal(netsimr_as_numeric(c("0,653", "-0,050", "1,200", "1,234,567")), c(NA, NA, 1200, 1234567))
  expect_equal(netsimr_as_numeric(c("0.125", "0,653", "1.200"), dec = ","), c(0.125, 0.653, 1200))
  expect_equal(netsimr_as_numeric(c("(1,200)", "($350)", "1 234.5", "1'234'567", paste0("12", intToUtf8(160), "500"), "(none)")),
               c(-1200, -350, 1234.5, 1234567, 12500, NA))
  expect_equal(netsimr_as_numeric("1 234,5", dec = ","), 1234.5)
})

test_that("a column of a workbook that is blank for its first thousand rows is read as it is", {
  skip_if_not_installed("readxl")
  skip_if_not_installed("writexl")
  file <- tempfile(fileext = ".xlsx")
  on.exit(unlink(file))
  writexl::write_xlsx(data.frame(id = 1:1500, loss = c(rep(NA, 1200), rep(5000, 300))), file)
  expect_equal(sum(netsimr_read_excel(file)$loss, na.rm = TRUE), 1500000)
})

test_that("a VaR in the comparison of two settings files is an amount, and a share a percentage", {
  cells <- settings_result_cells(compare_results(list(`VaR 99.5%` = 1250000, `Rate on line %` = 0.1), list(`VaR 99.5%` = 1389026, `Rate on line %` = 0.12)))
  expect_identical(cells$Result, c("VaR 99.5%", "Rate on line"))
  expect_identical(cells$After, c("1,389,026", "12.00%"))
  expect_identical(cells$Change[2], "+2.00 points")
})

test_that("a downloaded table marks formulas as text and leaves numbers held as text alone", {
  expect_identical(csv_safe(data.frame(x = c("-0.2", "+1e5", "-3%", "=1+1", "-1+2", "@a")))$x, c("-0.2", "+1e5", "-3%", "'=1+1", "'-1+2", "'@a"))
})
