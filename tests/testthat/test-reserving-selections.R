test_that("chain_ladder() uses the factors entered in place of the averages", {
  plain <- chain_ladder(raa_triangle)
  fit <- chain_ladder(raa_triangle, factors = c("1-2" = 2.5, "3-4" = 1.25), reasons = c("1-2" = " An outlier ", tail = "None seen"))
  expect_equal(unname(fit$factors[c("1-2", "3-4")]), c(2.5, 1.25))
  expect_equal(fit$factors[-c(1, 3)], plain$factors[-c(1, 3)])
  # the latest origin by hand: its claims times every factor
  expect_equal(fit$by_origin$ultimate[10], 2063 * prod(fit$factors))
  s <- fit$selections
  expect_identical(s$factor, c(names(plain$factors), "tail"))
  expect_equal(s$average[1:9], unname(plain$factors))
  expect_identical(which(s$entered), c(1L, 3L))
  expect_identical(s$reason[c(1, 3, 10)], c("An outlier", "", "None seen"))
  # sigma and the factors' standard errors stay those of the averages
  expect_equal(fit$sigma, plain$sigma)
  expect_equal(fit$factor_se, plain$factor_se)
  expect_match(paste(fit$notes, collapse = " "), "Factors 1-2, 3-4 entered in place of the averages")
  # one for each factor, NA for the average; all NA changes nothing
  expect_equal(chain_ladder(raa_triangle, factors = c(2.5, NA, 1.25, rep(NA, 6)))$total, fit$total)
  expect_identical(chain_ladder(raa_triangle, factors = rep(NA_real_, 9))$by_origin, plain$by_origin)
  # an entered tail is a judgement too
  expect_true(chain_ladder(raa_triangle, tail = 1.02)$selections$entered[10])
  # the tail curve is fitted to the selected factors, and the other methods use them
  expect_false(isTRUE(all.equal(chain_ladder(raa_triangle, tail = "exponential")$tail,
                                chain_ladder(raa_triangle, tail = "exponential", factors = c("1-2" = 2))$tail)))
  premium <- rep(6e4, 10)
  bf <- bornhuetter_ferguson(raa_triangle, premium, 0.35, factors = c("1-2" = 2.5))
  expect_equal(bf$by_origin$ultimate[10], 2063 + (1 - 1 / prod(chain_ladder(raa_triangle, factors = c("1-2" = 2.5))$factors)) * 0.35 * 6e4)
})

test_that("chain_ladder() checks the factors entered and their reasons", {
  expect_error(chain_ladder(raa_triangle, factors = 2), "a value for each of the 9")
  expect_error(chain_ladder(raa_triangle, factors = c("1-9" = 2)), "not a development factor")
  expect_error(chain_ladder(raa_triangle, factors = c("1-2" = 0)), "must be a number above 0")
  expect_error(chain_ladder(raa_triangle, factors = c("1-2" = Inf)), "must be a number above 0")
  expect_error(chain_ladder(raa_triangle, factors = c("1-2" = 2, "1-2" = 3)), "more than once")
  expect_error(chain_ladder(raa_triangle, factors = "a"), "must be numbers")
  expect_error(chain_ladder(raa_triangle, factors = c("1-2" = 2), reasons = c("2-3" = "x")), "not a factor entered")
  expect_error(chain_ladder(raa_triangle, factors = c("1-2" = 2), reasons = "x"), "named by the factors")
})

test_that("the checks and the bootstrap follow the selected factors", {
  entered <- c("1-2" = 2.5, "9-10" = 1.02)
  ave <- actual_vs_expected(raa_triangle, factors = entered, reasons = c("1-2" = "x"))
  # origin 1989 went from period 1 to 2; the earlier triangle has no factor 9-10
  expect_equal(ave$by_origin$expected[9], raa_triangle[9, 1] * 1.5)
  expect_length(ave$chain_ladder$factors, 8)
  bt <- backtest_development(raa_triangle, selected = list(average = "volume", factors = entered, label = "Mine"))
  mine <- bt$cells[bt$cells$choice == "Mine" & bt$cells$development == "2", ]
  expect_equal(mine$expected[mine$origin == "1989"], unname(raa_triangle["1989", 1]) * 1.5)

  plain <- bootstrap_chain_ladder(raa_triangle, n = 500, seed = 1)
  same <- bootstrap_chain_ladder(raa_triangle, n = 500, seed = 1, factors = chain_ladder(raa_triangle)$factors)
  expect_identical(same$total_reserves, plain$total_reserves)
  selected <- chain_ladder(raa_triangle, average = "simple", periods = 5, factors = c("1-2" = 2.5))
  boot <- bootstrap_chain_ladder(raa_triangle, n = 20000, seed = 1, factors = selected$factors)
  expect_equal(boot$selected_factors, selected$factors)
  expect_equal(boot$factors, plain$factors)
  # as the plain bootstrap, whose mean is a little above the chain ladder's on this triangle
  expect_equal(boot$total[["ibnr"]], selected$total[["ibnr"]], tolerance = 0.06)
  expect_error(bootstrap_chain_ladder(raa_triangle, n = 100, factors = c("1-9" = 2)), "not a development factor")
})

test_that("claims_development() rebuilds the estimates of each earlier year-end", {
  cd <- claims_development(raa_triangle)
  cl <- chain_ladder(raa_triangle)
  expect_s3_class(cd, "netsimr_claims_development")
  # the latest estimates are the chain ladder's
  latest <- cd$ultimates[cbind(1:10, 10:1)]
  expect_equal(latest, cl$by_origin$ultimate)
  expect_equal(cd$by_origin$liability, cl$by_origin$ibnr)
  # a year before, by hand: the factors of the triangle without its latest diagonal, and beyond
  # its last period the latest triangle's
  before <- raa_triangle[1:9, 1:9]
  before[row(before) + col(before) > 10] <- NA
  then <- chain_ladder(before)
  expect_equal(cd$ultimates[cbind(1:9, 9:1)], then$by_origin$ultimate * unname(cl$factors[9]))
  none <- claims_development(raa_triangle, beyond = "none")
  expect_equal(none$ultimates[cbind(1:9, 9:1)], then$by_origin$ultimate)
  # one origin alone has no factors, so no estimate
  expect_true(is.na(cd$ultimates[1, 1]))
  expect_match(cd$notes, "end of 1981 is too small")
  # the disclosure: an origin's estimate less its payments is its liability
  t <- cd$table
  expect_identical(t$item[c(1, 2, 3, 11, 12)], c("At the end of the year", "1 year later", "2 years later", "Claims paid", "Undiscounted liability"))
  expect_equal(t[["1990"]][1] + t[["1990"]][11], t[["1990"]][12])
  expect_equal(t$Total[12], cl$total[["ibnr"]])
  expect_output(print(cd), "undiscounted ultimate claims")
})

test_that("claims_development() reconciles to the liability for incurred claims", {
  paid <- as_triangle(simulated_motor_claims, "accident_year", "development_year", "paid", cumulative = FALSE)
  be <- discount_reserves(paid, yield_curve = 0.03)
  ra <- risk_adjustment("cost of capital", discounted = be, capital = 3e6)
  cd <- claims_development(paid, years = 5, discounted = be, risk_adjustment = ra, unit = "period")
  expect_equal(ncol(cd$table), 7)
  expect_identical(cd$table$item[2], "1 period later")
  r <- cd$reconciliation
  expect_equal(unname(r["Liability of the origins shown"] + r["Liability of earlier origins"]), be$total[["reserve"]])
  expect_equal(r[["Liability for incurred claims"]], be$total[["discounted"]] + ra$risk_adjustment)
  expect_equal(utils::tail(cd$table$Total, 1), r[["Liability for incurred claims"]])
  expect_equal(claims_development(paid, risk_adjustment = 100)$reconciliation[["Risk adjustment"]], 100)
  expect_error(claims_development(paid, tail = 1.1, discounted = be), "discount the same reserves")
})

test_that("claims_development() takes each origin's method, the development settings and the estimates on record", {
  premium <- rep(6e4, 10)
  method <- c(rep("chain ladder", 7), "cape cod", "benktander", "bornhuetter-ferguson")
  ex <- matrix(FALSE, 10, 9)
  ex[2, 1] <- TRUE
  cd <- claims_development(raa_triangle, method = method, premium = premium, loss_ratio = 0.35, average = "simple", exclude = ex,
                           factors = c("2-3" = 1.6), tail = 1.05)
  cl <- chain_ladder(raa_triangle, average = "simple", exclude = ex, factors = c("2-3" = 1.6), tail = 1.05)
  expect_equal(cd$by_origin$latest, c(cl$by_origin$ultimate[1:7], cape_cod(cl, premium)$by_origin$ultimate[8],
                                      bornhuetter_ferguson(cl, premium, 0.35, iterations = 2)$by_origin$ultimate[9],
                                      bornhuetter_ferguson(cl, premium, 0.35)$by_origin$ultimate[10]))
  # Bornhuetter-Ferguson of 1989 a year before, with that triangle's own factors
  before <- raa_triangle[1:9, 1:9]
  before[row(before) + col(before) > 10] <- NA
  then <- chain_ladder(before, average = "simple", exclude = ex[1:9, 1:8], factors = c("2-3" = 1.6), tail = cl$factors[[9]] * 1.05)
  expect_equal(cd$ultimates["1989", 1], bornhuetter_ferguson(then, premium[1:9], 0.35, iterations = 2)$by_origin$ultimate[9])

  # the estimates on record replace those rebuilt
  record <- matrix(NA_real_, 1, 3, dimnames = list("1988", NULL))
  record[1, ] <- c(15000, NA, 25000)
  given <- claims_development(raa_triangle, ultimates = record)
  expect_equal(unname(given$ultimates["1988", 1:3]), c(15000, claims_development(raa_triangle)$ultimates["1988", 2], 25000))
  expect_equal(given$by_origin$liability[8], 25000 - 13112)
  late <- matrix(1, 1, 4, dimnames = list("1988", NULL))
  expect_error(claims_development(raa_triangle, ultimates = late), "after the triangle's latest diagonal")
  expect_error(claims_development(raa_triangle, ultimates = matrix(1, 1, 1, dimnames = list("1970", NULL))), "1970, which is not")

  # payments from a triangle of their own, for a method on incurred claims
  incurred <- claims_development(quarg_mack_incurred, paid = quarg_mack_paid)
  latest <- function(x) x[cbind(seq_len(nrow(x)), rowSums(!is.na(x)))]
  expect_equal(incurred$by_origin$liability, chain_ladder(quarg_mack_incurred)$by_origin$ultimate - latest(quarg_mack_paid))
  expect_error(claims_development(raa_triangle, paid = quarg_mack_paid), "same origins")
  expect_error(claims_development(raa_triangle, method = "bornhuetter-ferguson"), "premium")
  expect_error(claims_development(raa_triangle, method = "magic"), "method must be one of")
  expect_error(claims_development(raa_triangle, years = 0), "years")
  # years developed by half-year: a diagonal is not a year-end
  half <- raa_triangle[1:3, 1:6]
  half[2, 5:6] <- NA
  half[3, 3:6] <- NA
  expect_error(claims_development(half), "same length")
  # origins fully developed before the latest diagonal keep their ultimate
  square <- claims_development(raa_triangle[1:6, 1:5], years = 3)
  expect_equal(square$by_origin$latest, unname(raa_triangle[4:6, 5]))
})

selection_text <- function(x) gsub("\\s+", " ", gsub("<[^>]+>", " ", as.character(x$html)))

test_that("the tool's factors go through its methods, report, workbook and settings file", {
  skip_server_on_cran()
  file <- tempfile(fileext = ".txt")
  on.exit(unlink(file), add = TRUE)
  shiny::testServer(reserving_tool_Server, {
    session$setInputs(data_source = "example", example = "raa", average = "volume", tail_method = "factor", tail_factor = 1.02,
                      tail_reason = "Benchmark", yield_curve = "3", ra_method = "cost of capital", coc_regime = "solvency_ii",
                      ra_capital = "sii", cd_years = 10, boot_factors = TRUE, boot_tail = TRUE, boot_n = 200, boot_seed = 1,
                      run_bootstrap = 1)
    expect_no_error(current_boot())
    expect_match(selection_text(output$factor_note), "Every factor is the average")
    typed <- list(2.5, "1982's ratio of 40 & more", 1.25)
    names(typed) <- c(factor_id("factor", 1), factor_id("reason", 1), factor_id("factor", 3))
    do.call(session$setInputs, typed)
    expect_equal(cl()$factors[["1-2"]], 2.5)
    expect_equal(cl()$total, chain_ladder(raa_triangle, factors = c("1-2" = 2.5, "3-4" = 1.25), tail = 1.02)$total)
    expect_match(selection_text(output$factor_note), "2 factors entered.*with the averages.*No reason is given for 3-4")
    expect_match(output$link_ratio_table$html, "rsv-entered")
    expect_equal(ave()$chain_ladder$factors[["1-2"]], 2.5)
    # the bootstrap of the averages is out of date, and the next is centred on the factors
    expect_error(current_boot(), "factors have changed")
    session$setInputs(run_bootstrap = 2)
    expect_equal(current_boot()$selected_factors, cl()$factors)
    expect_match(selection_text(output$bootstrap_table), "centred on the factors")
    # the claims development ends at the liability of the tab
    cd <- claims_dev()
    expect_equal(cd$reconciliation[["Liability for incurred claims"]], discounted()$total[["discounted"]] + ra()$risk_adjustment)
    shown <- selection_text(output$claims_dev_table)
    expect_match(shown, "At the end of the year")
    expect_match(shown, paste("Reconciliation Amount.*Effect of discounting.*Liability for incurred claims",
                              netsimr_amount(cd$reconciliation[["Liability for incurred claims"]])))
    html <- paste(readLines(output$download_report, warn = FALSE), collapse = "\n")
    expect_match(html, "Factors selected by judgement", fixed = TRUE)
    expect_match(html, "1982's ratio of 40 &amp; more", fixed = TRUE)
    expect_match(html, "Benchmark", fixed = TRUE)
    expect_match(html, "No reason given", fixed = TRUE)
    expect_match(html, "Claims development</h3>", fixed = TRUE)
    file.copy(output$save_settings, file)
    # a factor of zero is refused with its name
    do.call(session$setInputs, stats::setNames(list(0), factor_id("factor", 1)))
    expect_error(cl(), "entered for 1-2 must be a number above 0")
    # back to the averages
    session$setInputs(factors_clear = 1)
    expect_false(any(cl()$selections$entered[1:9]))
  })
  saved <- read_settings_file(file, rsv_settings_tool)$values
  expect_equal(saved$entered_factors, c("1-2" = 2.5, "3-4" = 1.25))
  expect_identical(saved$factor_reasons, c("1-2" = "1982's ratio of 40 & more"))
  expect_identical(saved$tail_reason, "Benchmark")
  # loaded onto another triangle, then onto its own
  shiny::testServer(reserving_tool_Server, {
    session$setInputs(data_source = "example", example = "raa", average = "volume")
    expect_false(any(cl()$selections$entered))
    session$setInputs(load_settings = list(datapath = file, name = "reserving.txt"))
    expect_equal(unname(cl()$factors[c(1, 3)]), c(2.5, 1.25))
    expect_identical(cl()$selections$reason[1], "1982's ratio of 40 & more")
    # another triangle starts with its own averages
    session$setInputs(example = "taylor_ashe")
    expect_false(any(cl()$selections$entered))
  })
})

test_that("the settings of entered factors that are not factors are left out", {
  s <- rsv_entered_settings(c("1-2" = 2, "2-3" = -1, "3-4" = NA), c("1-2" = "a", "2-3" = NA))
  expect_equal(s$factors, c("1-2" = 2))
  expect_identical(s$reasons, c("1-2" = "a"))
  expect_length(rsv_entered_settings(NULL, NULL)$factors, 0)
  expect_length(rsv_entered_settings("a", 3)$reasons, 0)
  expect_length(rsv_entered_settings(2, "x")$factors, 0)
})
