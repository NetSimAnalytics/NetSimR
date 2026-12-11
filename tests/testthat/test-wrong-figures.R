#Figures the QA review found wrong (the low-severity ones that gave a wrong number)

test_that("a fitted tail is 1 when the development has stopped, as MackChainLadder() gives", {
  flat <- raa_triangle
  flat[1, 8:10] <- flat[1, 7]
  flat[2, 8:9] <- flat[2, 7]
  flat[3, 8] <- flat[3, 7]
  fit <- chain_ladder(flat, tail = "exponential")
  expect_equal(fit$tail, 1)
  expect_true(fit$tail_curve$stopped)
  expect_true(any(grepl("development has stopped", fit$notes)))
  # (still a curve to draw)
  expect_true(is.function(fit$tail_curve$fitted))
  # a triangle still developing keeps its curve
  expect_gt(chain_ladder(raa_triangle, tail = "exponential")$tail, 1)
})

test_that("Clark's truncation must be at least the last development period", {
  expect_error(clark_growth(raa_triangle, truncation = 9.5), "last development period \\(10\\)")
  fit <- clark_growth(raa_triangle, truncation = 10)
  expect_true(all(fit$by_origin$ibnr >= -1e-6))
})

test_that("the tail of an origin developed before the latest diagonal is inflated as a future payment", {
  # a rectangle: two older origins, fully developed before the latest diagonal
  older <- rbind(raa_triangle[1, ] * 0.9, raa_triangle[1, ] * 0.95)
  rect <- rbind(older, raa_triangle)
  rownames(rect) <- 1979:1990
  fit <- inflation_adjusted_chain_ladder(rect, past = 0, future = 0.10, tail = 1.05)
  b <- fit$by_origin
  expect_true(all(b$future_inflation[1:3] > 0))
  # one period of 10% at least
  expect_true(all(b$ibnr[1:3] >= b$ibnr_today[1:3] * 1.1 - 1e-6))
})

test_that("a blank incremental cell on the latest diagonal of a wide table is a period without claims", {
  inc <- rsv_increments(unclass(taylor_ashe_triangle))
  inc[3, 8] <- 0
  inc[2, 9] <- 0
  long <- data.frame(origin = rep(rownames(inc), 10), dev = rep(1:10, each = 10), paid = as.vector(inc))
  long <- long[!is.na(long$paid) & long$paid != 0, ]
  wide <- data.frame(origin = rownames(inc), inc, check.names = FALSE)
  wide[-1][!is.na(wide[-1]) & wide[-1] == 0] <- NA
  from_long <- as_triangle(long, "origin", "dev", "paid", cumulative = FALSE)
  from_wide <- as_triangle(wide, "origin", NULL, NULL, cumulative = FALSE)
  expect_equal(unname(from_wide), unname(from_long))
  expect_equal(chain_ladder(from_wide)$total[["ibnr"]], chain_ladder(from_long)$total[["ibnr"]])
})

test_that("the reserving report states the choices behind its other methods, bootstrap and IFRS figures", {
  skip_server_on_cran()
  shiny::testServer(reserving_tool_Server, {
    session$setInputs(data_source = "example", example = "raa", clark_truncation = 20, inflation_past = 3, inflation_future = 6,
                      ra_method = "cost of capital", coc_rate = 6, ra_capital = "sii", yield_curve = "3")
    s <- report_settings()
    expect_identical(s$`More methods`$`Clark truncation`, "20")
    expect_identical(s$`More methods`$`Future claims inflation`, "6%")
    expect_identical(s$Bootstrap$Bootstrap, "Not run")
    expect_identical(s$`IFRS 17`$`Cost of capital rate`, "6%")
    session$setInputs(boot_n = 200, boot_seed = 3, boot_tail = FALSE, run_bootstrap = 1)
    expect_identical(report_settings()$Bootstrap$Seed, "3")
  })
})

test_that("burning_cost() keeps a loss column named like one it adds", {
  losses <- xl_large_losses
  losses$layer <- "orig"
  losses$index <- 99
  bc <- burning_cost(losses, xl_premium[, c("year", "premium")], 1e6, 4e6)
  expect_true(all(bc$losses$layer_input == "orig"))
  expect_true(all(bc$losses$index_input == 99))
  expect_false(anyDuplicated(names(bc$losses)) > 0)
  expect_true(is.numeric(bc$losses$layer))
})

test_that("the rate table writes number levels in full, and a TRUE/FALSE predictor has a base row", {
  expect_identical(glm_level_text(c(1e5, 250000, 2e6, 0.5)), c("100000", "250000", "2000000", "0.5"))
  d <- motor_policies
  d$young <- d$age < 25
  r <- glm_fit_model(list(response = "claim_count", family = "poisson", link = "log", offset = "exposure", offset_log = TRUE,
                          weights = "None", formula = "young + vehicle", holdout = "0", seed = 1, power = 1.5), d)
  t <- glm_relativity_table(r$model)
  young <- t[t$variable == "young", ]
  expect_identical(young$level, c("FALSE", "TRUE"))
  expect_identical(young$base, c(TRUE, FALSE))
})

test_that("expenses and profit that add up to 100% are refused, in floating point too", {
  expect_error(indicated_rate_change(c(6.3e6, 6.6e6), c(9e6, 9e6), 2023:2024, effective = 2026, expense_ratio = 0.7, profit = 0.3),
               "permissible loss ratio above 0")
})

test_that("the Pareto above a threshold counts one parameter in its AIC", {
  set.seed(1)
  x <- 1000 * stats::runif(500)^(-1 / 1.7)
  d <- 2000
  above <- dft_truncated_severity_models(x[x > d], d)
  pareto <- above[[which(vapply(above, `[[`, character(1), "name") == "Pareto")]]
  expect_identical(pareto$k, 1)
  # (below the claims' own minimum, the threshold still fixes xm)
  expect_identical(dft_truncated_severity_models(x, 500)[[which(vapply(above, `[[`, character(1), "name") == "Pareto")]]$k, 1)
})

test_that("the simulation report gives the reinstatement figures with an aggregate exclusion, and none for no reinstatements", {
  settings <- list(freqDistr = "Fixed number of Counts", freqFixed = 3, sevDistr = "Fixed Severity", sevFixed = 100,
                   reinsuranceStructureEEL = "Limited Layer", reinsurance_structure_eel_deductible_amount = 30,
                   reinsurance_structure_eel_limit_amount = 60, reinsuranceStructureLimitedReinstatements = TRUE,
                   reinsuranceStructureReinstatementLimit = 2, reinsurance_structure_eel_premium = 10,
                   reinsurance_structure_eel_reinstatement_rates = 1,
                   reinsuranceStructureAL = "Exclude Layer", reinsurance_structure_al_deductible_amount = 50,
                   reinsurance_structure_al_limit_amount = 150)
  results <- simulate_claims(100, "Fixed_number_of_Counts", 3, "Fixed_Severity", 100, eel_layer = "limited", eel_deductible = 30, eel_limit = 60,
                             eel_reinstatements = 2, eel_premium = 10, agg_layer = "exclude", agg_deductible = 50, agg_limit = 150)
  layer <- summarise_simulation(settings, results)$layer
  expect_true(layer$partial)
  expect_equal(layer$reinstatements_avg, 2)
  expect_equal(layer$expected_reinstatement_premium, mean(results$reinstatement_premium))
  file <- tempfile(fileext = ".html")
  write_simulation_report(file, settings, results)
  html <- paste(readLines(file, warn = FALSE), collapse = "\n")
  expect_match(html, "Expected reinstatement premium", fixed = TRUE)

  settings$reinsuranceStructureReinstatementLimit <- 0
  settings$reinsuranceStructureAL <- "No Reinsurance Structure"
  results <- simulate_claims(100, "Fixed_number_of_Counts", 3, "Fixed_Severity", 100, eel_layer = "limited", eel_deductible = 30, eel_limit = 60,
                             eel_reinstatements = 0)
  layer <- summarise_simulation(settings, results)$layer
  expect_false(layer$partial)
  expect_true(is.na(layer$reinstatements_all_used_prob))
  write_simulation_report(file, settings, results)
  html <- paste(readLines(file, warn = FALSE), collapse = "\n")
  expect_no_match(html, "Chance all reinstatements are used", fixed = TRUE)
})

test_that("the report says the largest claim is gross beside the ceded figures of an aggregate cover", {
  settings <- list(freqDistr = "Poisson", freqLambda = 3, sevDistr = "LogNormal", sevMu = 9, sevSigma = 1.3,
                   reinsuranceStructureEEL = "No Reinsurance Structure", reinsuranceStructureAL = "Limited Layer",
                   reinsurance_structure_al_deductible_amount = 1e5, reinsurance_structure_al_limit_amount = 2e5)
  results <- simulate_claims(2000, "Poisson", 3, "LogNormal", c(9, 1.3), agg_layer = "limited", agg_deductible = 1e5,
                             agg_limit = 2e5, largest_claims = TRUE, seed = 1)
  file <- tempfile(fileext = ".html")
  write_simulation_report(file, settings, results)
  html <- paste(readLines(file, warn = FALSE), collapse = "\n")
  expect_match(html, "there is none, so it is the gross claim", fixed = TRUE)
})
