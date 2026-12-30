#the reinsurance pricing tool's server, driven through shiny::testServer(): it runs on every
#platform and on CRAN, unlike the browser tests (test-app-reinsurance-pricing.R). The test session
#has no page, so updates the server sends to inputs go nowhere; where the page would set an input
#in return, the test sets it

#the text of a rendered UI output
xlp_ui_text <- function(x) gsub("\\s+", " ", gsub("<[^>]+>", " ", as.character(x$html)))

#the page's starting inputs
xlp_page_inputs <- function(session, ...) {
  inputs <- list(deductible = 1e6, limit = 4e6, reinstatements = 1, reinstatement_rate = 100, aggregate_deductible = 0,
                 rating_year = 2025, rating_premium = 6e7, loading = 25, loss_source = "example", first_year = NA,
                 last_year = NA, inflation = 4, threshold = 5e5, weights = "premium", pareto_threshold = 7.5e5,
                 pareto_alpha = NA, profile_source = "example", profile_example = "property", loss_ratio = 55,
                 curve = "Y3", severity = "LogNormal", severity_p1 = 10, severity_p2 = 2,
                 experience_method = "burning_cost", experience_weight = 50, full_credibility = 1082)
  do.call(session$setInputs, utils::modifyList(inputs, list(...)))
}

xlp_example_burning_cost <- function(...) {
  burning_cost(xl_large_losses, xl_premium[, c("year", "premium")], 1e6, 4e6, aggregate_limit = 8e6, inflation = 0.04,
               rating_year = 2025, development = stats::setNames(xl_premium$development, xl_premium$year),
               premium_index = stats::setNames(xl_premium$rate_index, xl_premium$year), threshold = 5e5,
               rating_premium = 6e7, ...)
}

test_that("the server rates the example's experience with the layer and each year's factors", {
  skip_server_on_cran()
  shiny::testServer(reinsurance_pricing_tool_Server, {
    xlp_page_inputs(session)
    expected <- xlp_example_burning_cost()
    expect_equal(bc()$rate, expected$rate)
    expect_equal(bc()$by_year, expected$by_year)
    expect_identical(years(), 2015:2024)
    expect_match(xlp_ui_text(output$experience_stats), "Losses in the layer")
    expect_match(xlp_ui_text(output$burning_cost_table), netsimr_percent(expected$rate, 2), fixed = TRUE)
    expect_match(xlp_ui_text(output$year_inputs), "Rate index")
    #the Pareto with the example's factors
    pr <- pareto_rating(xl_large_losses, xl_premium[, c("year", "premium")], 7.5e5, 1e6, 4e6, inflation = 0.04,
                        rating_year = 2025, development = stats::setNames(xl_premium$development, xl_premium$year),
                        premium_index = stats::setNames(xl_premium$rate_index, xl_premium$year), rating_premium = 6e7)
    expect_equal(pareto()$rate, pr$rate)
    expect_match(xlp_ui_text(output$pareto_note), "losses above 750,000")
    #a year's premium, index and development typed in, and a year left out
    g <- generation()
    do.call(session$setInputs, stats::setNames(list(5e7, 1.1, 2, FALSE),
                                               paste0("year_", c("premium", "index", "development", "include"), "_", g, "_10")))
    premium <- xl_premium[, c("year", "premium")]
    premium$premium[10] <- 5e7
    changed <- burning_cost(xl_large_losses, premium, 1e6, 4e6, aggregate_limit = 8e6, inflation = 0.04, rating_year = 2025,
                            development = stats::setNames(c(xl_premium$development[-10], 2), xl_premium$year),
                            premium_index = stats::setNames(c(xl_premium$rate_index[-10], 1.1), xl_premium$year),
                            threshold = 5e5, exclude = 2024, rating_premium = 6e7)
    expect_equal(bc()$rate, changed$rate)
    expect_match(xlp_ui_text(output$burning_cost_table), "Left out: 2024")
    #fewer years: the inputs get new ids, and the losses outside are counted
    session$setInputs(first_year = 2018, last_year = 2024)
    expect_gt(generation(), g)
    expect_identical(nrow(bc()$by_year), 7L)
    expect_match(xlp_ui_text(output$burning_cost_table), "losses outside the years 2018 to 2024 left out")
    #equal weights, a given alpha, aggregate terms and unlimited reinstatements
    session$setInputs(weights = "equal", pareto_alpha = 2, aggregate_deductible = 1e6, reinstatements = NA)
    expect_identical(bc()$weights, "equal")
    expect_equal(pareto()$alpha, 2)
    expect_equal(bc()$aggregate_limit, Inf)
    expect_equal(bc()$aggregate_deductible, 1e6)
    #a threshold above the deductible stops the Pareto, not the burning cost
    session$setInputs(pareto_threshold = 2e6)
    expect_s3_class(pareto(), "error")
    expect_true(is.finite(bc()$rate))
    expect_match(xlp_ui_text(output$experience_stats), "Not available")
  })
})

test_that("the experience needs every year's premium, and a valid layer", {
  skip_server_on_cran()
  shiny::testServer(reinsurance_pricing_tool_Server, {
    xlp_page_inputs(session)
    g <- generation()
    do.call(session$setInputs, stats::setNames(list(NA), paste0("year_premium_", g, "_3")))
    expect_error(bc(), "subject premium of each year in the By year card: 2017")
    do.call(session$setInputs, stats::setNames(list(4e7), paste0("year_premium_", g, "_3")))
    expect_true(is.finite(bc()$rate))
    session$setInputs(limit = 0)
    expect_error(layer(), "limit of the layer")
    session$setInputs(limit = 4e6, reinstatements = 1.5)
    expect_error(layer(), "whole number")
    session$setInputs(reinstatements = 1, loading = 100)
    expect_error(rating(), "loading")
    session$setInputs(loading = 25, first_year = 2020, last_year = 2019)
    expect_error(years(), "first year")
    #the threshold warning shows under the table
    session$setInputs(first_year = 2015, last_year = 2024, threshold = 9e5)
    expect_match(xlp_ui_text(output$burning_cost_table), "reporting threshold, indexed to 2025, is above the deductible")
  })
})

test_that("an uploaded file of losses is read with the chosen columns", {
  skip_server_on_cran()
  file <- tempfile(fileext = ".csv")
  on.exit(unlink(file), add = TRUE)
  utils::write.csv(data.frame(uw_year = xl_large_losses$year, gross_loss = xl_large_losses$amount, ref = xl_large_losses$claim),
                   file, row.names = FALSE)
  shiny::testServer(reinsurance_pricing_tool_Server, {
    xlp_page_inputs(session, loss_source = "upload")
    session$setInputs(loss_file = list(datapath = file, name = "losses.csv"), loss_header = TRUE, loss_sep = ",", loss_dec = ".",
                      loss_year_col = "uw_year", loss_amount_col = "gross_loss")
    expect_equal(losses()$amount, xl_large_losses$amount)
    #an upload has no premiums until they are typed in
    expect_error(bc(), "subject premium of each year")
    g <- generation()
    premiums <- stats::setNames(as.list(xl_premium$premium), paste0("year_premium_", g, "_", 1:10))
    do.call(session$setInputs, premiums)
    expected <- burning_cost(xl_large_losses, xl_premium[, c("year", "premium")], 1e6, 4e6, aggregate_limit = 8e6,
                             inflation = 0.04, rating_year = 2025, threshold = 5e5, rating_premium = 6e7)
    expect_equal(bc()$rate, expected$rate)
    session$setInputs(loss_amount_col = "uw_year")
    expect_error(losses(), "different columns")
  })
})

test_that("the server rates the exposure of the example profiles and an uploaded one", {
  skip_server_on_cran()
  file <- tempfile(fileext = ".csv")
  on.exit(unlink(file), add = TRUE)
  utils::write.csv(data.frame(name = c("a", "b"), tsi = c(2e6, 1e7), gnpi = c(1e6, 5e5), lr = c(0.5, 0.7)), file, row.names = FALSE)
  shiny::testServer(reinsurance_pricing_tool_Server, {
    xlp_page_inputs(session)
    expected <- property_exposure_rating(xl_property_profile, 1e6, 4e6, "Y3", 0.55)
    expect_equal(exposure()$expected_loss, expected$expected_loss)
    expect_identical(output$profile_type, "property")
    expect_match(xlp_ui_text(output$exposure_table), "Layer, of sum insured")
    expect_match(xlp_ui_text(output$exposure_stats), "Exposure rate")
    #other curves
    session$setInputs(curve = "c", curve_c = 4)
    expect_equal(exposure()$expected_loss, property_exposure_rating(xl_property_profile, 1e6, 4e6, 4, 0.55)$expected_loss)
    session$setInputs(curve = "bg", curve_b = 2, curve_g = 10)
    expect_equal(exposure()$curve$b, 2)
    session$setInputs(curve_g = 0.5)
    expect_error(exposure(), "Enter g")
    #the casualty example, with each claim size distribution
    session$setInputs(curve = "Y3", profile_example = "casualty")
    expect_identical(output$profile_type, "casualty")
    expect_equal(exposure()$expected_loss,
                 casualty_exposure_rating(xl_casualty_profile, 1e6, 4e6, "LogNormal", c(10, 2), 0.55)$expected_loss)
    expect_match(xlp_ui_text(output$exposure_table), "Policy limit")
    session$setInputs(severity = "Pareto", severity_p1 = 1.5, severity_p2 = 1e5)
    expect_equal(exposure()$severity$id, "Pareto")
    session$setInputs(severity = "Exponential", severity_p1 = 1e-5)
    expect_equal(exposure()$severity$params[["rate"]], 1e-5)
    #an uploaded property profile, with its loss ratio column
    session$setInputs(profile_source = "upload", profile_type = "property", profile_header = TRUE, profile_sep = ",",
                      profile_dec = ".", profile_file = list(datapath = file, name = "profile.csv"), band_col = "name",
                      size_col = "tsi", premium_col = "gnpi", loss_ratio_col = "lr")
    up <- exposure()
    expect_equal(up$bands$loss_ratio, c(0.5, 0.7))
    expect_identical(up$bands$band, c("a", "b"))
    session$setInputs(loss_ratio_col = "none")
    expect_equal(exposure()$bands$loss_ratio, c(0.55, 0.55))
    session$setInputs(premium_col = "tsi")
    expect_error(exposure(), "different column")
  })
})

test_that("the pricing blends the rates and gives the technical premium", {
  skip_server_on_cran()
  shiny::testServer(reinsurance_pricing_tool_Server, {
    xlp_page_inputs(session)
    p <- pricing()
    bc_rate <- xlp_example_burning_cost()$rate
    #the exposure rate after the limit of one reinstatement, by the distribution of the year's losses
    annual <- annual_layer_loss(property_exposure_rating(xl_property_profile, 1e6, 4e6, "Y3", 0.55), aggregate_limit = 8e6, rating_premium = 6e7)
    exposure_rate <- annual$rate
    expect_lt(exposure_rate, annual$rate_before)
    expect_equal(p$rate[p$method == "Exposure"], exposure_rate)
    expect_equal(p$rate[p$method == "Blended"], 0.5 * bc_rate + 0.5 * exposure_rate)
    blended_loss <- (0.5 * bc_rate + 0.5 * exposure_rate) * 6e7
    #the reinstated cover from the burning cost's years at the rating premium, each year weighted by its
    #on-level premium as the burning cost weighs it, mixed with that of the exposure rating's year
    years <- xlp_example_burning_cost()$by_year
    w <- years$onlevel_premium
    used <- 0.5 * stats::weighted.mean(pmin(years$at_rating_premium, 4e6), w) / 4e6 + 0.5 * annual$reinstated
    tp <- technical_premium(blended_loss, 4e6, loading = 0.25, reinstatements = 1, reinstatement_rate = 1, used = used)
    expect_equal(p$upfront_premium[p$method == "Blended"], tp$upfront_premium)
    expect_lt(used, blended_loss / 4e6)
    expect_equal(p$upfront_premium + p$reinstatement_premium, p$expected_loss / 0.75)
    #no reinstatements: no reinstatement premium; without the burning cost, the expected loss over the limit
    session$setInputs(reinstatements = 0)
    expect_equal(pricing()$reinstatement_premium, rep(0, 4))
    session$setInputs(reinstatements = 1)
    expect_match(xlp_ui_text(output$pricing_stats), netsimr_amount(tp$upfront_premium), fixed = TRUE)
    expect_match(xlp_ui_text(output$pricing_table), "Reinstatement premium")
    expect_match(xlp_ui_text(output$pricing_table), "apply to every method")
    #without annual terms every rate is the rating's own
    session$setInputs(reinstatements = NA)
    expect_equal(pricing()$rate[p$method == "Exposure"], annual$rate_before)
    session$setInputs(reinstatements = 1)
    expect_match(xlp_ui_text(output$glance_table), "Burning cost")
    expect_match(xlp_ui_text(output$layer_stats), "4,000,000 xs 1,000,000")
    #the Pareto as the experience, all weight on it
    session$setInputs(experience_method = "pareto", experience_weight = 100)
    p <- pricing()
    expect_equal(p$rate[p$method == "Blended"], p$rate[p$method == "Pareto"])
    #without the exposure rating, the blend is the experience rate
    session$setInputs(experience_method = "burning_cost", experience_weight = 30, curve = "bg", curve_g = 0.5)
    p <- pricing()
    expect_equal(p$rate[p$method == "Blended"], bc_rate)
    expect_match(p$note[p$method == "Blended"], "exposure rating is not available")
    expect_true(is.na(p$rate[p$method == "Exposure"]))
    #the downloads
    session$setInputs(curve = "Y3")
    csv <- utils::read.csv(output$download_pricing)
    expect_identical(csv$method, c("Burning cost", "Pareto", "Exposure", "Blended"))
    expect_equal(nrow(utils::read.csv(output$download_burning_cost)), 10)
    expect_equal(nrow(utils::read.csv(output$download_losses)), nrow(xl_large_losses))
    expect_equal(nrow(utils::read.csv(output$download_exposure)), 9)
  })
})

test_that("the credibility button sets the weight of the experience", {
  skip_server_on_cran()
  shiny::testServer(reinsurance_pricing_tool_Server, {
    xlp_page_inputs(session, full_credibility = 100)
    n <- bc()$n_layer_losses
    expect_identical(method_rates()$experience_n, n)
    expect_equal(credibility_weight(n, 100), sqrt(n / 100))
    #(the slider update goes nowhere in the test session; the button must not fail)
    expect_no_error(session$setInputs(use_credibility = 1))
    session$setInputs(full_credibility = NA, use_credibility = 2)
    expect_true(is.finite(method_rates()$Blended$rate))
  })
})

test_that("the settings file keeps the layer, the options and each year's values, and loads them back", {
  skip_server_on_cran()
  file <- tempfile(fileext = ".txt")
  on.exit(unlink(file), add = TRUE)
  shiny::testServer(reinsurance_pricing_tool_Server, {
    xlp_page_inputs(session, deductible = 2e6, curve = "Y4", severity = "Gamma", severity_p1 = 0.5, severity_p2 = 2e5)
    g <- generation()
    do.call(session$setInputs, stats::setNames(list(5e7, FALSE), paste0("year_", c("premium", "include"), "_", g, "_10")))
    saved <- read_settings_file(output$save_settings, xlp_settings_tool)
    v <- saved$values
    expect_identical(saved$version, as.numeric(xlp_settings_version))
    expect_equal(v$deductible, 2e6)
    expect_identical(v$curve, "Y4")
    expect_equal(v$year_labels, 2015:2024)
    expect_equal(v$year_premium[10], 5e7)
    expect_identical(v$year_include[10], FALSE)
    expect_null(v$loss_year_col)
    file.copy(output$save_settings, file)
  })
  shiny::testServer(reinsurance_pricing_tool_Server, {
    xlp_page_inputs(session)
    bc()
    session$setInputs(load_settings = list(datapath = file, name = "pricing.txt"))
    #the years showing are the file's: their values apply at once (the test sets what the page would)
    saved <- loaded_by_year()
    expect_equal(saved$premium[10], 5e7)
    expect_false(saved$include[10])
    #the claim size distribution changed with the file: its defaults do not overwrite the file's parameters
    expect_identical(own_updates$waiting("severity"), "Gamma")
    session$setInputs(deductible = 2e6, curve = "Y4", severity = "Gamma", severity_p1 = 0.5, severity_p2 = 2e5)
    expect_length(own_updates$waiting("severity"), 0)
    #new years take their defaults from the file
    session$setInputs(first_year = 2016)
    expect_equal(year_values()$premium[9], 5e7)
    expect_false(year_values()$include[9])
    #a file of another tool changes nothing
    bad <- tempfile(fileext = ".txt")
    write_settings_file(list(deductible = 1), bad, rsv_settings_tool, rsv_settings_version)
    session$setInputs(load_settings = list(datapath = bad, name = "reserving.txt"))
    expect_equal(loaded_by_year()$premium[10], 5e7)
    unlink(bad)
  })
})

test_that("the charts of the reinsurance pricing tool render", {
  skip_server_on_cran()
  shiny::testServer(reinsurance_pricing_tool_Server, {
    xlp_page_inputs(session)
    for (id in c("burning_cost_plot", "losses_plot", "layer_losses_plot", "pareto_plot", "band_plot", "curve_plot", "method_plot")) {
      expect_chart(output[[id]])
    }
    session$setInputs(profile_example = "casualty")
    expect_chart(output$curve_plot)
  })
})

test_that("the report holds the pricing, both ratings and, once run, the programmes", {
  skip_server_on_cran()
  shiny::testServer(reinsurance_pricing_tool_Server, {
    xlp_page_inputs(session)
    html <- paste(readLines(output$download_report, warn = FALSE), collapse = "\n")
    for (text in c("Reinsurance Pricing Report", "Technical premium", "Burning cost by year", "Pareto fit",
                   "Bands of the risk profile", "Exposure curve", "Swiss Re Y3")) {
      expect_match(html, text, fixed = TRUE)
    }
    expect_no_match(html, "Best value programme", fixed = TRUE)
    # each year's premium, rate index and development, so the burning cost can be worked out again
    expect_match(html, "<dt>By year</dt>", fixed = TRUE)
    expect_match(html, "2015: premium [0-9,]+, rate index")
    # (every method rates the layer: no warnings)
    expect_no_match(html, "class=\"callout callout-warning\"", fixed = TRUE)
    session$setInputs(prog_frequency = "Poisson", prog_severity = "LogNormal", prog_f1 = 200, prog_s1 = 11, prog_s2 = 1.5,
                      prog_n = 2000, prog_level = "0.995", prog_loading = 25, prog_coc = 10, prog_seed = 1, run_programmes = 1)
    html <- paste(readLines(output$download_report, warn = FALSE), collapse = "\n")
    for (text in c("Best value programme", "Surplus 4 lines", "Net result by return period")) {
      expect_match(html, text, fixed = TRUE)
    }
    # the eight charts, drawn by the page from their data
    expect_identical(lengths(regmatches(html, gregexpr("class=\"ichart\"", html, fixed = TRUE))), 8L)
    expect_no_match(html, "data:image/png", fixed = TRUE)
  })
})

test_that("a change of the years keeps the values typed for the years still shown", {
  skip_server_on_cran()
  shiny::testServer(reinsurance_pricing_tool_Server, {
    xlp_page_inputs(session)
    ys <- years()
    at <- match(2024, ys)
    do.call(session$setInputs, stats::setNames(list(7e7), year_id("premium", at)))
    expect_equal(year_values()$premium[at], 7e7)
    session$setInputs(first_year = min(ys) + 1)
    expect_equal(year_values()$premium[match(2024, years())], 7e7)
    session$setInputs(first_year = min(ys))
    expect_equal(year_values()$premium[match(2024, years())], 7e7)
    # a year set back to its default is not remembered
    other <- match(2023, years())
    expect_equal(year_values()$premium[other], NetSimR::xl_premium$premium[NetSimR::xl_premium$year == 2023])
  })
})

test_that("the reinstated share scales the past years to the method's expected loss, weighted as the burning cost", {
  skip_server_on_cran()
  shiny::testServer(reinsurance_pricing_tool_Server, {
    xlp_page_inputs(session)
    do.call(session$setInputs, stats::setNames(list(5e6), year_id("premium", 1)))
    b <- bc()
    years <- past_years_of(b)
    expect_equal(stats::weighted.mean(years$losses, years$weights), b$expected_loss)
    # scaled to the expected loss, the uncapped years average it
    big <- list(reinstatements = 1e6, limit = layer()$limit)
    expect_equal(reinstated_share(b$expected_loss, big, years) * big$limit, b$expected_loss)
  })
})

test_that("a programme's layer or stop loss figures without a limit are refused, and no payback is shown as none", {
  skip_server_on_cran()
  shiny::testServer(reinsurance_pricing_tool_Server, {
    xlp_page_inputs(session)
    session$setInputs(prog_sl_premium_4 = 1e6)
    expect_error(programme_list(), "limit of the stop loss of 'Quota share 20% and layer 4m xs 1m'")
    session$setInputs(prog_sl_premium_4 = NA)
    expect_true("Quota share 20% and layer 4m xs 1m" %in% names(programme_list()))
  })
  expect_identical(xlp_payback_text(Inf), "none (no expected loss)")
  expect_identical(xlp_payback_text(12.345), "12.3 years")
})

test_that("NetTreaty rates casualty business with a Pareto tail and keeps it in its settings", {
  skip_server_on_cran()
  shiny::testServer(reinsurance_pricing_tool_Server, {
    xlp_page_inputs(session)
    session$setInputs(profile_example = "casualty", severity = "LogNormal", severity_p1 = 10, severity_p2 = 2,
                      severity_tail = TRUE, severity_tail_threshold = 5e5, severity_tail_alpha = 1.5)
    expect_equal(exposure()$expected_loss,
                 casualty_exposure_rating(xl_casualty_profile, 1e6, 4e6, "LogNormal", c(10, 2), 0.55, 5e5, 1.5)$expected_loss)
    expect_match(xlp_ui_text(output$exposure_stats), "Pareto tail above 500,000", fixed = TRUE)
    session$setInputs(severity_tail_alpha = 0)
    expect_error(exposure(), "tail alpha")
    session$setInputs(severity_tail_alpha = 1.5)
    saved <- read_settings_file(output$save_settings, xlp_settings_tool)
    expect_true(saved$values$severity_tail)
    expect_equal(saved$values$severity_tail_threshold, 5e5)
    session$setInputs(severity_tail = FALSE)
    expect_null(exposure()$severity$tails)
  })
})

test_that("the programmes grid refuses bad commissions and reinstatements, and the workbook has every table", {
  skip_server_on_cran()
  shiny::testServer(reinsurance_pricing_tool_Server, {
    xlp_page_inputs(session)
    session$setInputs(prog_frequency = "Poisson", prog_severity = "LogNormal", prog_f1 = 200, prog_s1 = 11, prog_s2 = 1.5,
                      prog_n = 2000, prog_level = "0.995", prog_loading = 25, prog_coc = 10, prog_seed = 1)
    session$setInputs(prog_commission_5 = 150)
    expect_error(programme_list(), "commission of 'Surplus 4 lines' must be from 0% to 100%")
    session$setInputs(prog_commission_5 = 30, prog_xl_reinstatements_2 = 0.5)
    expect_error(programme_list(), "reinstatements of the layer of 'Layer 4m xs 1m' must be a whole number")
    session$setInputs(prog_xl_reinstatements_2 = 1)
    # the capital is worded the same in the tile and the table
    session$setInputs(run_programmes = 1)
    expect_match(xlp_ui_text(output$programme_stats), "1-in-200 bad year")
    expect_match(programme_table()$note, "1-in-200 bad year (its 0.5% quantile)", fixed = TRUE)
    skip_if_not_installed("writexl")
    skip_if_not_installed("readxl")
    sheets <- readxl::excel_sheets(output$download_excel)
    expect_true(all(c("Pareto rating", "Pareto by year", "Programmes") %in% sheets))
    expect_equal(readxl::read_excel(output$download_excel, "Programmes")$programme, current_programmes()$summary$programme)
  })
})

test_that("NetTreaty rates the layer with a curve file from NetDisFit", {
  skip_server_on_cran()
  file <- tempfile(fileext = ".txt")
  on.exit(unlink(file), add = TRUE)
  write_settings_file(list(profile_type = "property", curve = "bg", curve_b = 3.5, curve_g = 50), file, xlp_settings_tool,
                      xlp_settings_version)
  shiny::testServer(reinsurance_pricing_tool_Server, {
    xlp_page_inputs(session)
    session$setInputs(load_settings = list(datapath = file, name = "exposure_curve_nettreaty.txt"))
    # (the test sets what the page would once the file has updated its inputs)
    session$setInputs(curve = "bg", curve_b = 3.5, curve_g = 50)
    expect_equal(curve(), c(b = 3.5, g = 50))
    expect_equal(pricing_curve(curve())$label, pricing_curve(c(b = 3.5, g = 50))$label)
  })
})

test_that("a rate that is more than the layer can pay in a year is limited to its cover", {
  skip_server_on_cran()
  shiny::testServer(reinsurance_pricing_tool_Server, {
    xlp_page_inputs(session)
    before <- pricing()
    #from the ground up the exposure rate costs more than the cover of two limits
    session$setInputs(deductible = 0)
    p <- pricing()
    expect_gt(exposure()$rate * 6e7, 8e6)
    expect_lte(p$expected_loss[p$method == "Exposure"], 8e6)
    expect_gt(p$expected_loss[p$method == "Exposure"], 7.5e6)
    expect_no_error(output$pricing_stats)
    expect_no_error(output$method_plot)
    #unlimited reinstatements pay it
    session$setInputs(reinstatements = NA)
    expect_true(is.finite(pricing()$rate[p$method == "Exposure"]))
    session$setInputs(deductible = 1e6, reinstatements = 1)
    expect_equal(pricing(), before)
    session$setInputs(rating_year = 1e9)
    expect_error(rating(), "from 1900 to 2200")
  })
})

test_that("each source of losses keeps its own values by year, typed or from a settings file", {
  skip_server_on_cran()
  file <- tempfile(fileext = ".csv")
  settings <- tempfile(fileext = ".txt")
  on.exit(unlink(c(file, settings)), add = TRUE)
  utils::write.csv(data.frame(year = 2015:2024, amount = 2e6), file, row.names = FALSE)
  upload <- list(loss_file = list(datapath = file, name = "losses.csv"), loss_header = TRUE, loss_sep = ",", loss_dec = ".",
                 loss_year_col = "year", loss_amount_col = "amount", loss_source = "upload")
  type <- function(session, kind, g, values) {
    do.call(session$setInputs, stats::setNames(as.list(values), paste0("year_", kind, "_", g, "_", seq_along(values))))
  }
  shiny::testServer(reinsurance_pricing_tool_Server, {
    xlp_page_inputs(session)
    example <- bc()$rate
    file.copy(output$save_settings, settings)
    # a development factor typed for the example is not that of the uploaded losses
    type(session, "development", generation(), c(xl_premium$development[1:9], 3))
    do.call(session$setInputs, upload)
    expect_equal(year_values()$development, rep(1, 10))
    type(session, "premium", generation(), rep(1e6, 10))
    expect_equal(year_values()$premium, rep(1e6, 10))
    # nor are the premiums of the uploaded losses the example's
    session$setInputs(loss_source = "example")
    expect_equal(year_values()$premium, xl_premium$premium)
    expect_equal(year_values()$development[10], 3)
    type(session, "development", generation(), xl_premium$development)
    expect_equal(bc()$rate, example)
    # and each comes back with its losses
    session$setInputs(loss_source = "upload")
    expect_equal(year_values()$premium, rep(1e6, 10))
  })
  # a settings file saved with the example (as of earlier versions, which say no more than that)
  shiny::testServer(reinsurance_pricing_tool_Server, {
    xlp_page_inputs(session)
    session$setInputs(load_settings = list(datapath = settings, name = "s.txt"))
    expect_equal(year_values()$premium, xl_premium$premium)
    do.call(session$setInputs, upload)
    expect_error(bc(), "subject premium of each year")
    type(session, "premium", generation(), rep(1e7, 10))
    file.copy(output$save_settings, settings, overwrite = TRUE)
  })
  # and one saved with uploaded losses gives them to the losses uploaded again
  shiny::testServer(reinsurance_pricing_tool_Server, {
    xlp_page_inputs(session)
    session$setInputs(load_settings = list(datapath = settings, name = "s.txt"))
    expect_equal(year_values()$premium, xl_premium$premium)
    do.call(session$setInputs, upload)
    expect_equal(year_values()$premium, rep(1e7, 10))
  })
})

test_that("a settings file is loaded whole on a page whose years are not valid", {
  skip_server_on_cran()
  file <- tempfile(fileext = ".txt")
  on.exit(unlink(file), add = TRUE)
  shiny::testServer(reinsurance_pricing_tool_Server, {
    xlp_page_inputs(session)
    session$setInputs(prog_qs_1 = 45)
    file.copy(output$save_settings, file)
    session$setInputs(first_year = 2030, last_year = 2020)
    session$setInputs(load_settings = list(datapath = file, name = "s.txt"))
    expect_equal(loaded_programmes()$qs[1], 45)
    expect_equal(loaded_by_year()$premium, xl_premium$premium)
  })
})

#a comparison of the default programmes, on few simulated years
xlp_programme_inputs <- function(session, ...) {
  inputs <- list(prog_frequency = "Poisson", prog_severity = "LogNormal", prog_f1 = 200, prog_s1 = 11, prog_s2 = 1.5, prog_n = 2000,
                 prog_level = "0.995", prog_loading = 25, prog_coc = 10, prog_seed = 1)
  do.call(session$setInputs, utils::modifyList(inputs, list(...)))
}

test_that("the page and the report say when the comparison is of earlier settings", {
  skip_server_on_cran()
  shiny::testServer(reinsurance_pricing_tool_Server, {
    xlp_page_inputs(session)
    xlp_programme_inputs(session, run_programmes = 1)
    expect_false(programmes_stale())
    expect_no_match(xlp_ui_text(output$programme_stats), "settings have changed")
    expect_length(report_data()$warnings, 0)
    exact <- function() report_data()$programmes$tables[[3]]$table$note
    expect_match(exact(), "claim count Poisson (200), claim size LogNormal (11, 1.5)", fixed = TRUE)
    # the comparison stays that of 200 claims a year, and the layer beside it says what it is of
    session$setInputs(prog_f1 = 20)
    expect_true(programmes_stale())
    expect_match(xlp_ui_text(output$programme_stats), "The settings have changed since this comparison")
    r <- report_data()
    expect_match(r$warnings, "settings have changed since the comparison was run")
    expect_identical(r$settings$Programmes$`Claim counts`, "Poisson (200)")
    expect_match(exact(), "claim count Poisson (20),", fixed = TRUE)
    session$setInputs(prog_f1 = 200)
    expect_false(programmes_stale())
    # the subject premium of the Layer tab, a programme of the grid, or a setting that is not valid
    session$setInputs(rating_premium = 9e7)
    expect_true(programmes_stale())
    session$setInputs(rating_premium = 6e7, prog_qs_1 = 35)
    expect_true(programmes_stale())
    session$setInputs(prog_qs_1 = 30, prog_n = NA)
    expect_true(programmes_stale())
    session$setInputs(prog_n = 2000, run_programmes = 2)
    expect_false(programmes_stale())
  })
})

test_that("the report states the terms its prices are made with, as they were typed", {
  skip_server_on_cran()
  shiny::testServer(reinsurance_pricing_tool_Server, {
    xlp_page_inputs(session, loading = 22.5, reinstatement_rate = 87.5, loss_ratio = 57.25)
    do.call(session$setInputs, stats::setNames(list(FALSE), paste0("year_include_", generation(), "_3")))
    xlp_programme_inputs(session, prog_loading = 12.5, prog_coc = 7.5, prog_seed = 11, prog_xl_premium_2 = 1.5e6, prog_xl_reinstatements_4 = NA,
                         run_programmes = 1)
    expect_match(paste(pricing_table()$note, collapse = " "), "one minus the loading of 22.5%.", fixed = TRUE)
    expect_match(paste(pricing_table()$note, collapse = " "), "at 87.5% of the upfront premium", fixed = TRUE)
    expect_match(exposure_table()$note[1], "loss ratio of 57.25%.", fixed = TRUE)
    r <- report_data()
    expect_identical(r$settings$`Rating year`$Loading, "22.5%")
    expect_identical(r$settings$Layer$`Reinstatement rate`, "87.5%")
    expect_identical(r$settings$Experience$`Years left out`, "2017")
    p <- r$settings$Programmes
    expect_identical(c(p$Seed, p$`Reinsurer's loading`, p$`Cost of capital`), c("11", "12.5%", "7.5%"))
    terms <- r$programmes$tables[[2]]$table
    of <- stats::setNames(lapply(terms$rows, function(row) unlist(row[-1])), vapply(terms$rows, `[[`, "", 1))
    expect_identical(of$`Quota share 30%`[2], "30%, commission 25%")
    expect_identical(of$`Layer 4m xs 1m`[3], "4,000,000 xs 1,000,000, 1 reinstatement at 87.5%, premium 1,500,000 given")
    expect_match(of$`Quota share 20% and layer 4m xs 1m`[3], "unlimited reinstatements at 87.5%, premium priced", fixed = TRUE)
    expect_identical(of$`Stop loss`[4], "30,000,000 xs 45,000,000, premium priced")
    expect_identical(of$`Surplus 4 lines`[1], "4 lines above 1,000,000, commission 30%")
    html <- paste(readLines(output$download_report, warn = FALSE), collapse = "\n")
    expect_match(html, "Terms of the programmes", fixed = TRUE)
  })
})

test_that("the Pareto chart says when the years included have no losses above the threshold", {
  skip_server_on_cran()
  shiny::testServer(reinsurance_pricing_tool_Server, {
    # the largest loss, 8.1 million in the money of 2025, is of 2015
    xlp_page_inputs(session, pareto_threshold = 7.5e6, deductible = 8e6, pareto_alpha = 1.5)
    expect_chart(output$pareto_plot)
    do.call(session$setInputs, stats::setNames(list(FALSE), paste0("year_include_", generation(), "_1")))
    expect_identical(pareto()$n, 0L)
    expect_error(output$pareto_plot, "No losses above the Pareto threshold in the years included")
    expect_no_warning(html <- paste(readLines(output$download_report, warn = FALSE), collapse = "\n"))
    expect_no_match(html, "Pareto fit", fixed = TRUE)
  })
})

test_that("figures of a programme that cannot be used are refused, not left out", {
  skip_server_on_cran()
  shiny::testServer(reinsurance_pricing_tool_Server, {
    xlp_page_inputs(session)
    session$setInputs(prog_qs_1 = -30)
    expect_error(programme_list(), "figures of 'Quota share 30%' must be at least 0")
    session$setInputs(prog_qs_1 = 30, prog_surplus_lines_1 = 4)
    expect_error(programme_list(), "retention of the surplus treaty of 'Quota share 30%'")
    # a retention of 0 without lines is no surplus treaty
    session$setInputs(prog_surplus_lines_1 = NA, prog_surplus_retention_1 = 0)
    expect_identical(names(programme_list()$`Quota share 30%`), c("quota_share", "commission"))
  })
})

test_that("settings loaded while the file is on the page choose its columns, and are saved whole before it is", {
  skip_server_on_cran()
  losses_file <- tempfile(fileext = ".csv")
  profile_file <- tempfile(fileext = ".csv")
  settings_file <- tempfile(fileext = ".txt")
  on.exit(unlink(c(losses_file, profile_file, settings_file)), add = TRUE)
  utils::write.csv(data.frame(uwy = 2015:2024, paid = 1e6, incurred = 2e6), losses_file, row.names = FALSE)
  utils::write.csv(data.frame(size = c(1e6, 5e6), other = c(2e6, 6e6), gross = 1e6, net = 5e5), profile_file, row.names = FALSE)
  upload <- list(loss_source = "upload", loss_header = TRUE, loss_sep = ",", loss_dec = ".", loss_file = list(datapath = losses_file, name = "losses.csv"),
                 profile_source = "upload", profile_type = "property", profile_header = TRUE, profile_sep = ",", profile_dec = ".", profile_file = list(datapath = profile_file, name = "profile.csv"))
  type_premiums <- function(session, g, n) do.call(session$setInputs, stats::setNames(as.list(rep(3e7, n)), paste0("year_premium_", g, "_", seq_len(n))))
  shiny::testServer(reinsurance_pricing_tool_Server, {
    xlp_page_inputs(session)
    do.call(session$setInputs, upload)
    session$setInputs(loss_year_col = "uwy", loss_amount_col = "incurred", size_col = "other", premium_col = "net", first_year = 2016, last_year = 2023)
    type_premiums(session, generation(), 8)
    file.copy(output$save_settings, settings_file)
  })
  saved <- read_settings_file(settings_file, xlp_settings_tool)$values
  # loaded and saved again before the files are uploaded: their columns and years are still there
  shiny::testServer(reinsurance_pricing_tool_Server, {
    xlp_page_inputs(session)
    session$setInputs(load_settings = list(datapath = settings_file, name = "pricing.txt"))
    session$setInputs(loss_source = "upload", profile_source = "upload")
    again <- read_settings_file(output$save_settings, xlp_settings_tool)$values
    for (k in c("loss_year_col", "loss_amount_col", "size_col", "premium_col", "year_labels", "year_premium", "year_include")) expect_equal(again[[k]], saved[[k]], info = k)
  })
  # loaded with the files on the page: the columns and the years are the settings'
  shiny::testServer(reinsurance_pricing_tool_Server, {
    sent <- new.env()
    session$sendInputMessage <- function(inputId, message) assign(inputId, message$value, envir = sent)
    xlp_page_inputs(session)
    do.call(session$setInputs, upload)
    session$setInputs(loss_year_col = "uwy", loss_amount_col = "paid", size_col = "size", premium_col = "gross")
    session$setInputs(load_settings = list(datapath = settings_file, name = "pricing.txt"))
    expect_identical(c(sent$loss_amount_col, sent$size_col, sent$premium_col), c("incurred", "other", "net"))
    session$setInputs(loss_amount_col = "incurred", size_col = "other", premium_col = "net")
    expect_equal(as.numeric(c(sent$first_year, sent$last_year)), c(2016, 2023))
    # a column chosen since is kept when the file is read again
    session$setInputs(loss_amount_col = "paid")
    session$setInputs(loss_dec = ",")
    expect_identical(sent$loss_amount_col, "paid")
  })
})

test_that("an amount of the programmes grid that cannot be read is refused, not taken as empty", {
  skip_server_on_cran()
  shiny::testServer(reinsurance_pricing_tool_Server, {
    xlp_page_inputs(session)
    expect_length(programme_list(), 5)
    # what the page sends for "4m" typed in a box of amounts
    session$setInputs(prog_xl_deductible_2 = NA, prog_xl_deductible_2_unread = TRUE)
    expect_error(programme_list(), "the layer deductible of 'Layer 4m xs 1m'", fixed = TRUE)
    session$setInputs(prog_xl_deductible_2 = 1e6, prog_xl_deductible_2_unread = FALSE)
    expect_length(programme_list(), 5)
  })
})

test_that("the workbook states the terms its prices are made with", {
  skip_server_on_cran()
  skip_if_not_installed("writexl")
  skip_if_not_installed("readxl")
  shiny::testServer(reinsurance_pricing_tool_Server, {
    xlp_page_inputs(session)
    s <- readxl::read_excel(output$download_excel, "Settings")
    expect_identical(s$value[s$setting == "Deductible"], "1,000,000")
    expect_identical(s$value[s$setting == "Claims inflation"], "4% a year")
  })
})

test_that("a profile or losses of thousands of rows show the largest, and the totals are of all", {
  skip_server_on_cran()
  file <- tempfile(fileext = ".csv")
  on.exit(unlink(file), add = TRUE)
  utils::write.csv(data.frame(size = seq(1e5, 6e6, length.out = 600), premium = 1e4), file, row.names = FALSE)
  shiny::testServer(reinsurance_pricing_tool_Server, {
    xlp_page_inputs(session)
    session$setInputs(profile_source = "upload", profile_type = "property", profile_header = TRUE, profile_sep = ",", profile_dec = ".", profile_file = list(datapath = file, name = "p.csv"),
                      size_col = "size", premium_col = "premium", loss_ratio_col = "none", band_col = "none")
    expect_equal(nrow(exposure()$bands), 600)
    expect_length(exposure_table()$rows, 250)
    expect_match(paste(exposure_table()$note, collapse = " "), "The 250 rows with the largest layer loss, of 600", fixed = TRUE)
  })
  expect_identical(xlp_largest(c(5, 1, 7, 3), 2), c(1L, 3L))
  expect_identical(xlp_largest(c(5, 1), 2), 1:2)
  detail <- data.frame(year = rep(2023:2024, each = 2500), indexed = seq_len(5000) * 1000, layer = 0)
  expect_match(xlp_losses_chart(detail, 2023:2024, 1e6, 4e6)$y_title, "the 3,000 largest", fixed = TRUE)
  # the thinned line of the Pareto chart still has its smallest and largest loss, at their share above
  chart <- xlp_pareto_chart(detail$indexed + 1e6, 1e6, 2)
  observed <- Filter(function(l) identical(l$name, "Losses (share above)"), chart$layers)[[1]]
  expect_lt(length(observed$x), 3002)
  expect_equal(observed$y[match(c(1001000, 6000000), observed$x)], c(4999 / 5000, 0))
})

test_that("the casualty rating takes the distributions of three parameters and the Riebesell curve", {
  skip_server_on_cran()
  shiny::testServer(reinsurance_pricing_tool_Server, {
    xlp_page_inputs(session)
    session$setInputs(profile_example = "casualty", severity = "Burr", severity_p1 = 1.8, severity_p2 = 0.9, severity_p3 = 1e5)
    expected <- function(...) casualty_exposure_rating(xl_casualty_profile, 1e6, 4e6, ..., loss_ratio = 0.55)$rate
    expect_equal(exposure()$rate, expected("Burr", c(1.8, 0.9, 1e5)))
    session$setInputs(severity = "Generalised_Pareto", severity_p1 = 0, severity_p2 = 6e4, severity_p3 = 0.6)
    expect_equal(exposure()$rate, expected("Generalised Pareto", c(0, 6e4, 0.6)))
    expect_no_error(output$curve_plot)
    #the Riebesell curve has no tail, whatever the switch it hides says
    session$setInputs(severity = "Riebesell", severity_p1 = 0.2, severity_tail = TRUE, severity_tail_threshold = 5e5, severity_tail_alpha = 1.5)
    expect_equal(exposure()$rate, expected("Riebesell", 0.2))
    expect_match(xlp_ui_text(output$exposure_table), "part of the factor of the policy limit")
    expect_no_error(output$curve_plot)
    expect_true(all(is.finite(pricing()$rate)))
    session$setInputs(severity_p1 = 1.2)
    expect_error(exposure(), "above 0 and below 1")
  })
  #every distribution of the page starts with parameters it takes
  for (id in names(xlp_severities)) {
    s <- xlp_severities[[id]]
    expect_length(s$params, length(s$defaults))
    rate <- casualty_exposure_rating(xl_casualty_profile, 1e6, 4e6, id, s$defaults, loss_ratio = 0.55)$rate
    expect_true(rate > 0 && rate < 0.55, info = id)
  }
})

test_that("the programmes' further terms reach the comparison, its tables and the settings file", {
  skip_server_on_cran()
  shiny::testServer(reinsurance_pricing_tool_Server, {
    xlp_page_inputs(session)
    session$setInputs(prog_frequency = "Poisson", prog_severity = "LogNormal", prog_f1 = 200, prog_s1 = 11, prog_s2 = 1.5,
                      prog_n = 2000, prog_level = "0.995", prog_loading = 25, prog_coc = 10, prog_seed = 1)
    plain <- programme_list()
    expect_identical(plain[["Quota share 30%"]], list(quota_share = 0.3, commission = 0.25))
    session$setInputs(prog_ss_high_1 = 35, prog_ss_high_at_1 = 50, prog_ss_low_1 = 25)
    expect_error(programme_list(), "both commissions of the sliding scale")
    session$setInputs(prog_ss_low_at_1 = 45)
    expect_error(programme_list(), "must fall from its highest")
    session$setInputs(prog_ss_low_at_1 = 65, prog_pc_share_5 = 20, prog_pc_expenses_5 = 5, prog_lc_from_1 = 80)
    expect_error(programme_list(), "starts and ends at")
    session$setInputs(prog_lc_to_1 = 90, prog_lr_cap_1 = 120, prog_xl_aad_2 = 1e6, prog_xl_time_2 = "1")
    p <- programme_list()
    expect_equal(p[[1]], list(quota_share = 0.3, sliding_scale = list(loss_ratio = c(0.5, 0.65), commission = c(0.35, 0.25)),
                              loss_corridor = list(from = 0.8, to = 0.9, share = 1), loss_ratio_cap = 1.2))
    expect_equal(p[["Surplus 4 lines"]]$surplus$profit_commission, list(share = 0.2, expenses = 0.05))
    expect_true(p[[2]]$xl$reinstatement_time)
    expect_equal(p[[2]]$xl$aggregate_deductible, 1e6)
    session$setInputs(prog_pc_share_3 = 10)
    expect_error(programme_list(), "need a quota share or a surplus treaty")
    session$setInputs(prog_pc_share_3 = NA, run_programmes = 1)
    cmp <- current_programmes()
    direct <- do.call(compare_reinsurance, c(list("Poisson", 200, "LogNormal", c(11, 1.5), p, premium = 6e7, n = 2000, seed = 1)))
    expect_equal(cmp$summary, direct$summary)
    page <- xlp_ui_text(output$programme_table)
    expect_match(page, "Paid by the reinsurer")
    expect_match(page, "25.0% to 35.0%", fixed = TRUE)
    terms <- unlist(xlp_programme_terms_table(cmp)$rows)
    expect_true(any(grepl("commission sliding from 35% up to a loss ratio of 50% to 25% from 65%", terms, fixed = TRUE)))
    expect_true(any(grepl("pro rata to amount and time, annual aggregate deductible 1,000,000", terms, fixed = TRUE)))
    file <- output$save_settings
    v <- read_settings_file(file, xlp_settings_tool)$values
    expect_equal(v$prog_ss_highs, c(35, NA, NA, NA, NA))
    expect_equal(v$prog_xl_times, c(0, 1, 0, 0, 0))
    #a file loaded into a page of its own brings them back
    expect_match(output$programme_inputs$html, "Further terms")
  })
})

test_that("a burning cost above the layer's cover is left out with the reason, and the other methods still price", {
  skip_slow_on_cran()
  shiny::testServer(reinsurance_pricing_tool_Server, {
    xlp_page_inputs(session, rating_premium = 2.5e8)
    p <- pricing()
    expect_true(is.na(p$rate[p$method == "Burning cost"]))
    expect_match(p$note[p$method == "Burning cost"], "more than the layer can pay in a year")
    expect_true(all(is.finite(p$rate[p$method != "Burning cost"])))
    expect_equal(p$rate[p$method == "Blended"], p$rate[p$method == "Exposure"])
    expect_lte(max(p$expected_loss, na.rm = TRUE), 8e6 * (1 + 1e-9))
    expect_match(xlp_ui_text(output$pricing_table), "would use up the cover")
    #a layer without reinstatement limits has no such cap
    session$setInputs(reinstatements = NA)
    expect_true(all(is.finite(pricing()$rate)))
  })
})

test_that("columns with names that say nothing are left to the user, with no rate until they are chosen", {
  skip_server_on_cran()
  losses <- function(numbers) xlp_guess_pair(numbers, "year|uwy|(^|[^a-z])[au]y([^a-z]|$)|accident|underwriting|period", "amount|loss|incurred|claim|value|cost|gross")
  expect_identical(losses(c("uw_year", "gross_loss")), c("uw_year", "gross_loss"))
  expect_identical(losses(c("AY", "Paid", "Incurred")), c("AY", "Incurred"))
  expect_identical(losses(c("Schadennr", "Jahr", "Betrag")), c("", ""))
  # a claim's number is neither its amount nor its year, and "payment" is not "ay"
  expect_identical(losses(c("Claim no", "Year", "Betrag")), c("Year", ""))
  expect_identical(losses(c("payment", "other", "third")), c("", ""))
  # the one column that is left
  expect_identical(losses(c("Year", "Betrag")), c("Year", "Betrag"))
  expect_identical(losses(c("Jahr", "Amount")), c("Jahr", "Amount"))
  expect_error(xlp_upload_losses(data.frame(a = 2020, b = 1), "", "b"), "Choose the year column of the losses")
  expect_error(xlp_upload_profile(data.frame(a = 2020, b = 1), "casualty", "a", ""), "Choose the premium column of the profile")

  file <- tempfile(fileext = ".csv")
  profile_file <- tempfile(fileext = ".csv")
  on.exit(unlink(c(file, profile_file)), add = TRUE)
  utils::write.csv(data.frame(Schadennr = 1:6, Jahr = 2019:2024, Betrag = c(3, 1, 2, 4, 1, 6) * 1e6), file, row.names = FALSE)
  utils::write.csv(data.frame(Von = c(0, 1e6), Bis = c(1e6, 5e6), Beitrag = c(1e6, 2e6)), profile_file, row.names = FALSE)
  shiny::testServer(reinsurance_pricing_tool_Server, {
    sent <- new.env()
    session$sendInputMessage <- function(inputId, message) assign(inputId, message$value, envir = sent)
    xlp_page_inputs(session)
    session$setInputs(loss_source = "upload", loss_header = TRUE, loss_sep = ",", loss_dec = ".", loss_file = list(datapath = file, name = "schaden.csv"),
                      profile_source = "upload", profile_type = "property", profile_header = TRUE, profile_sep = ",", profile_dec = ".",
                      profile_file = list(datapath = profile_file, name = "profil.csv"))
    expect_identical(c(sent$loss_year_col, sent$loss_amount_col, sent$size_col, sent$premium_col), rep("", 4))
    session$setInputs(loss_year_col = "", loss_amount_col = "", size_col = "", premium_col = "")
    expect_error(losses(), "Choose the year and amount columns of the losses")
    expect_error(bc(), "Choose the year and amount columns")
    expect_error(profile(), "Choose the sum insured and premium columns of the profile")
    session$setInputs(loss_year_col = "Jahr", loss_amount_col = "Betrag")
    expect_equal(losses()$year, 2019:2024)
    # the choice is kept when the file is read again
    session$setInputs(loss_dec = ",")
    expect_identical(c(sent$loss_year_col, sent$loss_amount_col), c("Jahr", "Betrag"))
  })
})

test_that("NetTreaty searches, and adds the best to the comparison", {
  skip_server_on_cran()
  shiny::testServer(reinsurance_pricing_tool_Server, {
    sent <- new.env()
    session$sendInputMessage <- function(inputId, message) assign(inputId, message$value, envir = sent)
    xlp_page_inputs(session)
    expect_error(current_search(), "Click Search")
    session$setInputs(prog_frequency = "Poisson", prog_f1 = 200, prog_severity = "LogNormal", prog_s1 = 11, prog_s2 = 1.5, prog_loading = 25, prog_coc = 10, prog_seed = 1,
                      prog_n = 2000, prog_level = "0.99", srch_retentions = "500,000, 1,000,000, 2,000,000", srch_limits = "2000000; 4000000", srch_shares = "0, 20",
                      srch_commission = 25, srch_reinstatements = "1", srch_objective = "capital", srch_sd = 10, srch_minimum = 1, srch_capital = NA, srch_budget = 2e7)
    session$setInputs(run_search = 1)
    x <- current_search()
    expect_identical(nrow(x$programmes), 14L)
    expect_false(search_stale())
    b <- x$programmes[x$best, ]
    expect_match(output$search_stats$html, b$programme, fixed = TRUE)
    expect_match(output$search_tables$html, "Limit 4,000,000", fixed = TRUE)
    expect_s3_class(xlp_search_chart(x), "netsimr_chart")
    # the comparison is full, until a programme's name is cleared
    session$setInputs(search_compare = 1)
    expect_null(sent$prog_name_5)
    session$setInputs(prog_name_5 = "")
    session$setInputs(search_compare = 2)
    expect_identical(sent$prog_name_5, b$programme)
    expect_equal(as.numeric(c(sent$prog_qs_5, sent$prog_xl_deductible_5, sent$prog_xl_limit_5, sent$prog_xl_premium_5)),
                 c(20, b$retention, b$limit, round(b$layer_premium)))
    # the report and the settings file have the search
    r <- report_data()
    expect_true("Best of the search" %in% names(r$programmes$tiles))
    v <- read_settings_file(output$save_settings, xlp_settings_tool)$values
    expect_identical(v$srch_shares, "0, 20")
    expect_equal(v$srch_budget, 2e7)
    # a change is said, and what cannot be read too
    session$setInputs(srch_retentions = "1m")
    expect_true(search_stale())
    session$setInputs(run_search = 2)
    expect_error(current_search(), "retentions to try have '1m'")
    session$setInputs(srch_retentions = "1,000,000", srch_capital = 1, run_search = 3)
    expect_match(output$search_stats$html, "No programme is within")
  })
})

test_that("the report of a search says what was searched and for what", {
  skip_server_on_cran()
  shiny::testServer(reinsurance_pricing_tool_Server, {
    xlp_page_inputs(session)
    session$setInputs(prog_frequency = "Poisson", prog_f1 = 200, prog_severity = "LogNormal", prog_s1 = 11, prog_s2 = 1.5, prog_loading = 25,
                      prog_coc = 10, prog_seed = 1, prog_n = 2000, prog_level = "0.99", srch_retentions = "500,000, 1,000,000",
                      srch_limits = "2,000,000, 4,000,000", srch_shares = "0, 20", srch_commission = 25, srch_reinstatements = "1",
                      srch_objective = "margin", srch_sd = 10, srch_minimum = 1, srch_capital = 17e6, srch_budget = NA)
    session$setInputs(run_search = 1)
    page <- gsub("(\\|\\s*)+", "| ", gsub("<[^>]+>", "|", paste(readLines(output$download_report, encoding = "UTF-8", warn = FALSE), collapse = " ")))
    for (words in c("Search for a layer", "Looks for| Lowest margin", "Highest capital| 17,000,000", "Highest reinsurance premium| None",
                    "Commission of the quota share| 25%")) {
      expect_match(page, words, fixed = TRUE)
    }
    expect_match(page, "Lowest margin of [0-9]+ programmes")
    expect_match(page, "Claim counts\\| [^|]*200")
  })
})

test_that("a file of losses with a date of loss needs no column of years", {
  # the column chosen for the year: numbers named as one, or else the date of the loss
  expect_identical(xlp_guess_losses(c("Claim No", "Amount"), c("Report Date", "Date of Loss")), c("Date of Loss", "Amount"))
  expect_identical(xlp_guess_losses(c("Claim No", "UWY", "Amount"), "Date of Loss"), c("UWY", "Amount"))
  expect_identical(xlp_guess_losses("Betrag", "Datum"), c("Datum", "Betrag"))
  expect_identical(xlp_guess_losses(c("Claim No", "Jahr", "Betrag"), character(0)), c("", ""))
  df <- data.frame(when = c("31/12/2020", "01/01/2021", ""), amount = c(10, 20, NA))
  expect_equal(xlp_upload_losses(df, "when", "amount"), data.frame(year = c(2020, 2021), amount = c(10, 20)))
  df$when <- as.Date(c("2020-12-31", "2021-01-01", NA))
  expect_equal(xlp_upload_losses(df, "when", "amount")$year, c(2020, 2021))
  expect_error(xlp_upload_losses(data.frame(when = c("2020", "soon"), amount = 1:2), "when", "amount"), "a whole number, or a date")
})

test_that("a blend of uploaded and made-up figures says so, and the annual terms make a whole sentence", {
  skip_server_on_cran()
  file <- tempfile(fileext = ".csv")
  on.exit(unlink(file), add = TRUE)
  utils::write.csv(xl_large_losses, file, row.names = FALSE)
  shiny::testServer(reinsurance_pricing_tool_Server, {
    xlp_page_inputs(session)
    text <- function(x) gsub("\\s+", " ", gsub("<[^>]*>", "", x$html))
    # both of the example: nothing to say
    expect_no_match(text(output$pricing_stats), "made up|made-up")
    expect_match(text(output$pricing_table), "ratings? expects?, one by one at a constant rate, where they take off [0-9.]+%")
    session$setInputs(loss_source = "upload", loss_file = list(datapath = file, name = "losses.csv"), loss_header = TRUE, loss_sep = ",",
                      loss_dec = ".", loss_year_col = "year", loss_amount_col = "amount")
    do.call(session$setInputs, stats::setNames(as.list(xl_premium$premium), paste0("year_premium_", generation(), "_", 1:10)))
    expect_match(text(output$pricing_stats), "gives 50% to the exposure rating of the example's risk profile")
    expect_match(paste(pricing_table()$note, collapse = " "), "a made-up portfolio")
    expect_no_match(text(output$pricing_table), "made-up")
    session$setInputs(experience_weight = 100)
    expect_no_match(text(output$pricing_stats), "made-up")
  })
})

test_that("the columns of a file are those of a risk's size and of the year of the loss", {
  profile <- function(...) xlp_guess_profile(c(...), "none")
  expect_identical(profile("Total SI", "Average SI", "Premium"), c("Average SI", "Premium"))
  expect_identical(profile("Lower limit", "Upper limit", "GNPI"), c("Upper limit", "GNPI"))
  #the total of a band says nothing of its risks, while a policy's is its own
  expect_identical(profile("Number of risks", "Total sum insured", "Premium"), c("", "Premium"))
  expect_identical(profile("Total sum insured", "Premium"), c("Total sum insured", "Premium"))
  expect_identical(xlp_guess_losses(c("Reported year", "Accident year", "Incurred"), character(0)), c("Accident year", "Incurred"))
  expect_identical(xlp_guess_losses(c("Loss year", "Incurred"), character(0)), c("Loss year", "Incurred"))
  expect_identical(xlp_guess_losses(c("Amount", "Notified"), "Date of loss"), c("Date of loss", "Amount"))
  expect_identical(xlp_guess_losses(c("Paid loss", "Incurred loss"), c("Policy inception", "Loss reported", "Accident date")), c("Accident date", "Incurred loss"))
  expect_identical(xlp_guess_losses(c("Number of claimants", "Year built", "Loss year", "Total paid", "Reserve"), character(0)), c("Loss year", "Total paid"))
  expect_identical(profile("Number of locations", "TSI", "Average TSI", "Premium"), c("Average TSI", "Premium"))
  expect_identical(profile("TSI", "Premium"), c("TSI", "Premium"))
  expect_identical(profile("Aggregate sum insured", "Sum insured", "Premium"), c("Sum insured", "Premium"))
})

test_that("the first and last years typed stay when the losses are read again, or left for the example and back", {
  skip_server_on_cran()
  path <- tempfile(fileext = ".csv")
  utils::write.csv(data.frame(uwy = c(2016, 2018, 2022), incurred = c(2e6, 3e6, 4e6), paid = c(1e6, 2e6, 3e6)), path, row.names = FALSE)
  other <- tempfile(fileext = ".csv")
  utils::write.csv(data.frame(uwy = c(1995, 1999), incurred = c(2e6, 3e6), paid = 1e6), other, row.names = FALSE)
  shiny::testServer(reinsurance_pricing_tool_Server, {
    sent <- list()
    session$sendInputMessage <- function(inputId, message) if (!is.null(message$value)) sent[[inputId]] <<- message$value
    #the page's boxes take what the server sends
    settle <- function() {
      boxes <- lapply(sent[c("first_year", "last_year")], as.numeric)
      sent <<- list()
      do.call(session$setInputs, boxes[lengths(boxes) > 0])
    }
    shown_years <- function() c(input$first_year, input$last_year)
    upload <- function(path) session$setInputs(loss_file = list(datapath = path, name = "losses.csv"))
    xlp_page_inputs(session, loss_source = "upload", loss_header = TRUE, loss_sep = ",", loss_dec = ".", loss_year_col = "uwy", loss_amount_col = "incurred")
    upload(path)
    losses()
    settle()
    expect_equal(shown_years(), c(2016, 2022))
    #a first and a last year without a large loss
    session$setInputs(first_year = 2015)
    session$setInputs(last_year = 2024)
    session$setInputs(loss_amount_col = "paid")
    settle()
    expect_equal(shown_years(), c(2015, 2024))
    session$setInputs(loss_source = "example")
    settle()
    expect_equal(shown_years(), range(xl_large_losses$year))
    session$setInputs(loss_source = "upload")
    settle()
    expect_equal(shown_years(), c(2015, 2024))
    #a later file of the same losses adds its years
    later <- tempfile(fileext = ".csv")
    utils::write.csv(data.frame(uwy = c(2016, 2018, 2022, 2026), incurred = 2e6, paid = 1e6), later, row.names = FALSE)
    upload(later)
    settle()
    expect_equal(shown_years(), c(2015, 2026))
    #losses of other years have their own
    upload(other)
    settle()
    expect_equal(shown_years(), c(1995, 1999))
  })
})

test_that("last year's settings take the years of this year's file, and those left out on purpose stay out", {
  skip_server_on_cran()
  csv <- function(years) {
    path <- tempfile(fileext = ".csv")
    utils::write.csv(data.frame(uwy = years, incurred = 2e6), path, row.names = FALSE)
    path
  }
  #settings of losses to `seen` with the last year 2022, and then a file of losses to 2024
  last_after <- function(seen) {
    out <- NULL
    shiny::testServer(reinsurance_pricing_tool_Server, {
      session$sendInputMessage <- function(inputId, message) if (identical(inputId, "last_year")) out <<- message$value
      xlp_page_inputs(session, loss_source = "upload", loss_header = TRUE, loss_sep = ",", loss_dec = ".", loss_year_col = "uwy", loss_amount_col = "incurred")
      loaded$years <- list(first = 2016, last = 2022, seen = seen)
      session$setInputs(loss_file = list(datapath = csv(c(2016, 2022, 2024)), name = "losses.csv"))
      losses()
    })
    as.numeric(out)
  }
  expect_equal(last_after(2022), 2024)
  expect_equal(last_after(2024), 2022)
  expect_equal(last_after(NULL), 2022)
})

test_that("an index of around 100 is not taken for the factor to the rating year", {
  skip_server_on_cran()
  shiny::testServer(reinsurance_pricing_tool_Server, {
    xlp_page_inputs(session)
    years()
    session$flushReact()
    ids <- vapply(1:10, function(i) year_id("index", i), "")
    do.call(session$setInputs, stats::setNames(as.list(seq(100, 118, by = 2)), ids))
    expect_error(bc(), "look like an index of around 100")
  })
})

test_that("the programmes say when their claims are the example's beside losses of one's own", {
  skip_server_on_cran()
  path <- tempfile(fileext = ".csv")
  utils::write.csv(data.frame(uwy = c(2016, 2022), incurred = 2e6), path, row.names = FALSE)
  shiny::testServer(reinsurance_pricing_tool_Server, {
    xlp_page_inputs(session)
    d <- prog_models$severity[[1]]$defaults
    f <- prog_models$frequency[[1]]$defaults
    xlp_programme_inputs(session, prog_frequency = names(prog_models$frequency)[1], prog_severity = names(prog_models$severity)[1], prog_f1 = f[1], prog_f2 = f[2],
                         prog_s1 = d[1], prog_s2 = d[2], run_programmes = 1)
    expect_no_match(xlp_ui_text(output$programme_stats), "example's claim count")
    session$setInputs(loss_source = "upload", loss_header = TRUE, loss_sep = ",", loss_dec = ".", loss_file = list(datapath = path, name = "losses.csv"))
    expect_match(xlp_ui_text(output$programme_stats), "example's claim count")
    expect_match(programme_table()$note, "example's claim count")
    session$setInputs(prog_f1 = f[1] + 1)
    expect_no_match(programme_table()$note, "example's claim count")
  })
})

test_that("a settings file whose first or last year is empty has all the years of the losses", {
  skip_server_on_cran()
  file <- tempfile(fileext = ".csv")
  settings <- tempfile(fileext = ".txt")
  on.exit(unlink(c(file, settings)), add = TRUE)
  utils::write.csv(data.frame(year = 2015:2024, amount = 2e6), file, row.names = FALSE)
  upload <- list(loss_file = list(datapath = file, name = "losses.csv"), loss_header = TRUE, loss_sep = ",", loss_dec = ".",
                 loss_year_col = "year", loss_amount_col = "amount", loss_source = "upload")
  shiny::testServer(reinsurance_pricing_tool_Server, {
    xlp_page_inputs(session)
    do.call(session$setInputs, upload)
    session$setInputs(first_year = 2017, last_year = NA)
    expect_equal(range(years()), c(2017, 2024))
    file.copy(output$save_settings, settings)
  })
  #(an error in an observer, a warning here, would close the page)
  expect_no_warning(shiny::testServer(reinsurance_pricing_tool_Server, {
    xlp_page_inputs(session)
    session$setInputs(load_settings = list(datapath = settings, name = "s.txt"))
    do.call(session$setInputs, upload)
    expect_equal(loaded$own_years$upload, c(2017, 2024))
  }))
})
