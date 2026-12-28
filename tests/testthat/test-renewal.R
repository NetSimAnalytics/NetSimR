#quotes against technical prices, and NetTreaty's Renewal and Catastrophe tabs

test_that("quotes are compared with the technical premium", {
  q <- data.frame(layer = c("A", "B", "C"), deductible = c(1e6, 5e6, 1e7), limit = c(4e6, 5e6, 1e7), reinstatements = c(1, 0, 1),
                  expected_loss = c(1.2e6, 3e5, 1e5), used = c(0.25, 0, 0.01), quoted = c(1.5e6, 4e5, NA), expiring = c(1.4e6, NA, NA))
  x <- compare_quotes(q, loading = 0.25)
  expect_equal(x$technical[1], 1.2e6 / 0.75 / 1.25)
  expect_equal(x$technical[2], 4e5)
  expect_equal(x$margin[1], 1 - 1.2e6 / (1.5e6 * 1.25))
  # a quote at the technical premium leaves the loading
  expect_equal(x$margin[2], 0.25)
  expect_identical(x$view, c("above technical", "in line", "no quote"))
  expect_equal(x$change[1], 1.5 / 1.4 - 1)
  expect_equal(c(x$rol_quoted[1], x$loss_on_line[1], x$payback[1]), c(0.375, 0.3, 4 / 1.5))
  expect_output(print(x), "above technical")
  expect_match(rnw_sentence(x), "quoted at 1,500,000, 17.2% above the technical premium of 1,280,000; 7.1% up on the expiring premium", fixed = TRUE, all = FALSE)
  expect_match(rnw_sentence(x), "no quote", all = FALSE)
  expect_error(compare_quotes(transform(q, quoted = 0)), "above 0")
  expect_error(compare_quotes(q[-5]), "expected_loss")
})

treaty <- list(deductible = 1e6, limit = 4e6, reinstatements = 1, reinstatement_rate = 100, aggregate_deductible = 0, rating_year = 2025, rating_premium = 6e7, loading = 25,
               loss_source = "example", inflation = 4, threshold = 5e5, weights = "premium", pareto_threshold = 1e6, experience_method = "burning_cost", experience_weight = 50,
               profile_source = "example", profile_example = "property", loss_ratio = 60, curve = "Y3")

test_that("the quotes' table has the reinstatements, and a note the layers it is of", {
  q <- compare_quotes(data.frame(layer = c("A", "B"), deductible = 1e6, limit = 4e6, reinstatements = c(1, Inf), reinstatement_rate = c(1, 0.5), expected_loss = 1e6, used = 0.2, quoted = 2e6))
  expect_identical(vapply(rnw_quote_table(q)$rows, `[[`, "", 2), c("4,000,000 xs 1,000,000, 1 reinstatement at 100%", "4,000,000 xs 1,000,000, unlimited reinstatements at 50%"))
})

test_that("the Renewal tab prices each layer as the Pricing tab does, and writes the pack", {
  skip_server_on_cran()
  testServer(reinsurance_pricing_tool_Server, {
    do.call(session$setInputs, treaty)
    q <- renewal()$quotes
    expect_identical(q$layer, c("First layer", "Second layer"))
    p <- pricing()
    # the first layer is the Layer tab's
    expect_equal(q$technical[1], p$upfront_premium[p$method == "Blended"])
    expect_equal(q$expected_loss[1], p$expected_loss[p$method == "Blended"])
    expect_false(rnw_quoted())
    expect_match(output$renewal_stats$html, "0 of 2 layers quoted")
    session$setInputs(rnw_quoted_1 = round(1.3 * q$technical[1]), rnw_quoted_2 = round(q$technical[2]), rnw_expiring_1 = round(q$technical[1]), rnw_text = "Retain the first layer.")
    expect_identical(renewal()$quotes$view, c("above technical", "in line"))
    expect_match(output$renewal_table$html, "Programme")
    h <- renewal()$history
    expect_equal(h[[1]]$loss, bc()$by_year$at_rating_premium)
    expect_match(output$renewal_history$html, "Years with a loss")
    html <- paste(readLines(output$download_renewal, warn = FALSE), collapse = "\n")
    expect_match(html, "Reinsurance Renewal Pack", fixed = TRUE)
    expect_match(html, "Retain the first layer.", fixed = TRUE)
    expect_match(html, "30.0% above", fixed = TRUE)
    expect_equal(nrow(utils::read.csv(output$download_renewal_csv)), 2)
    session$setInputs(rnw_limit_2 = NA)
    expect_error(renewal(), "Second layer")
    session$setInputs(rnw_name_2 = "")
    expect_equal(nrow(renewal()$quotes), 1)
  })
})

test_that("the Catastrophe tab prices a layer on the example or an uploaded table", {
  skip_server_on_cran()
  path <- tempfile(fileext = ".csv")
  utils::write.csv(data.frame(EventID = 1:3, Rate = c(0.1, 0.04, 0.01), PerspValue = c(2e6, 1e7, 4e7), StdDevI = c(5e5, 2e6, 1e7), StdDevC = c(5e5, 2e6, 1e7), ExpValue = c(5e7, 2e8, 5e8)), path, row.names = FALSE)
  terms <- list(cat_retention = 5e6, cat_limit = 2e7, cat_reinstatements = 1, cat_reinstatement_rate = 100, cat_aggregate_deductible = 0, cat_load = "sd", cat_sd_load = 30, cat_expenses = 10,
                cat_years = 20000, cat_seed = 1)
  testServer(reinsurance_pricing_tool_Server, {
    do.call(session$setInputs, c(treaty, terms))
    session$setInputs(cat_source = "none")
    expect_error(output$cat_curve_table, "Choose the example")
    expect_null(report_data()$catastrophe)
    session$setInputs(cat_source = "example")
    direct <- cat_layer(cat_loss_table(cat_example_table(), "elt", loss = "mean_loss", rate = "rate", sd = "sd", exposure = "exposure", event = "event", years = 20000, seed = 1),
                        5e6, 2e7, 1, sd_load = 0.3, expenses = 0.1)
    expect_equal(cat_priced()$summary, direct$summary)
    expect_match(output$cat_stats$html, netsimr_amount(direct$summary[["upfront_premium"]]), fixed = TRUE)
    expect_match(output$cat_layer_table$html, "30% of the standard deviation")
    expect_equal(utils::read.csv(output$download_cat_years)$net, direct$annual$net)
    session$setInputs(cat_load = "coc", cat_coc = 8, cat_level = "0.995")
    expect_equal(cat_priced()$summary[["load"]], 0.08 * direct$summary[["capital"]])
    r <- report_data()
    expect_identical(r$catastrophe$tiles$Table$value, "Example event table")
    file <- tempfile(fileext = ".html")
    write_reinsurance_report(file, r)
    expect_match(paste(readLines(file, warn = FALSE), collapse = "\n"), "The occurrence layer", fixed = TRUE)
    # an uploaded event table, with its standard deviation in two parts
    session$setInputs(cat_source = "upload", cat_type = "elt", cat_header = TRUE, cat_sep = ",", cat_dec = ".", cat_file = list(datapath = path, name = "elt.csv"))
    session$setInputs(cat_loss_col = "PerspValue", cat_rate_col = "Rate", cat_sd_col = "StdDevI", cat_sd2_col = "StdDevC", cat_exposure_col = "ExpValue", cat_event_col = "EventID")
    expect_equal(mean(cat_ylt()$annual), 1e6, tolerance = 0.2)
    session$setInputs(cat_exposure_col = "none")
    expect_error(cat_ylt(), "exposed value")
  })
})

test_that("the Layer tab's layer is worked out on the gross portfolio without simulation", {
  skip_server_on_cran()
  testServer(reinsurance_pricing_tool_Server, {
    do.call(session$setInputs, c(treaty, list(prog_frequency = "Poisson", prog_f1 = 200, prog_severity = "LogNormal", prog_s1 = 11, prog_s2 = 1.5)))
    a <- exact_layer()
    expect_equal(a$mean, aggregate_distribution("Poisson", 200, "LogNormal", c(11, 1.5), deductible = 1e6, limit = 4e6, reinstatements = 1)$mean)
    expect_match(output$exact_table$html, "1 in 200")
    session$setInputs(prog_severity = "Normal", prog_s1 = 2e5, prog_s2 = 5e4)
    expect_error(exact_layer(), "negative")
  })
})

test_that("a work that uses neither new tab is still the work approved, and the file keeps both tabs", {
  skip_server_on_cran()
  path <- tempfile(fileext = ".txt")
  old <- tempfile(fileext = ".txt")
  testServer(reinsurance_pricing_tool_Server, {
    do.call(session$setInputs, c(treaty, list(sign_prepared_by = "A", sign_reviewed_by = "B", sign_status = "draft")))
    session$setInputs(sign_status = "approved")
    expect_length(sign_off$report()$changed, 0)
    # a file as it was before the tabs
    lines <- readLines(output$save_settings, warn = FALSE)
    writeLines(lines[!grepl("^\\s*(cat|rnw)_", lines)], old)
    session$setInputs(cat_source = "example", cat_seed = 7, rnw_quoted_1 = 1.5e6, rnw_text = "Buy.")
    file.copy(output$save_settings, path)
  })
  expect_lt(length(readLines(old)), length(readLines(path)))
  testServer(reinsurance_pricing_tool_Server, {
    do.call(session$setInputs, treaty)
    session$setInputs(load_settings = list(datapath = path, name = "s.txt"))
    expect_equal(loaded_renewal()$quoted[1], 1.5e6)
    expect_equal(rnw_value("quoted", 1), 1.5e6)
    session$setInputs(load_settings = list(datapath = old, name = "old.txt"))
    expect_true(is.na(loaded_renewal()$quoted[1]))
    expect_identical(sign_off$report()$status, "approved")
    expect_length(sign_off$report()$changed, 0)
  })
})

test_that("a layer without a technical premium is not said to be quoted above it", {
  x <- compare_quotes(data.frame(layer = "Top", deductible = 5e7, limit = 1e7, expected_loss = 0, quoted = 1e5), loading = 0.225)
  expect_identical(rnw_sentence(x), "Top (10,000,000 xs 50,000,000): quoted at 100,000; the technical premium is 0, as the rating expects no loss to the layer.")
  expect_null(rnw_from_technical(x))
  expect_match(rnw_quote_table(x)$note, "a loading of 22.5% of the premium", fixed = TRUE)
})

test_that("a catastrophe year table needs no years to simulate, and the layer's terms are stated", {
  skip_server_on_cran()
  path <- tempfile(fileext = ".csv")
  on.exit(unlink(path), add = TRUE)
  utils::write.csv(data.frame(Year = c(1, 3, 3, 9), EventID = 1:4, Day = c(3, 200, 10, 5), GrossLoss = c(1e7, 2e7, 3e7, 4e7)), path, row.names = FALSE)
  testServer(reinsurance_pricing_tool_Server, {
    do.call(session$setInputs, c(treaty, list(cat_retention = 5e6, cat_limit = 2e7, cat_reinstatements = 2, cat_reinstatement_rate = 62.5, cat_aggregate_deductible = 1e6,
                                              cat_load = "sd", cat_sd_load = 30, cat_expenses = 12.5, cat_seed = 3)))
    session$setInputs(cat_source = "upload", cat_type = "ylt", cat_header = TRUE, cat_sep = ",", cat_dec = ".", cat_years = NA, cat_file = list(datapath = path, name = "ylt.csv"),
                      cat_loss_col = "GrossLoss", cat_year_col = "Year", cat_event_col = "none")
    expect_equal(cat_ylt()$years, 9)
    expect_equal(mean(cat_ylt()$annual), 1e8 / 9)
    r <- report_data()
    expect_identical(r$settings$Catastrophe$`Simulated years`, "9")
    expect_null(r$settings$Catastrophe$Seed)
    rows <- r$catastrophe$tables[[1]]$table$rows
    expect_identical(vapply(rows[1:3], `[[`, "", 2), c("2 reinstatements at 62.5%", "1,000,000", "12.5%"))
    session$setInputs(cat_source = "example")
    expect_error(cat_ylt(), "years to simulate")
    session$setInputs(cat_years = 2000)
    expect_identical(report_data()$settings$Catastrophe[c("Simulated years", "Seed")], list(`Simulated years` = "2,000", Seed = "3"))
  })
})

test_that("a layer whose price rests on few losses says so, and columns of the quotes print", {
  skip_server_on_cran()
  testServer(reinsurance_pricing_tool_Server, {
    do.call(session$setInputs, treaty)
    session$setInputs(rnw_deductible_1 = 1e6, rnw_limit_1 = 1e6, rnw_deductible_2 = 2e7, rnw_limit_2 = 5e6)
    expect_match(paste(renewal()$notes, collapse = " "), "Second layer: the experience has 50% of its price, on no losses in the layer", fixed = TRUE)
    expect_no_match(paste(renewal()$notes, collapse = " "), "First layer")
    file <- tempfile(fileext = ".html")
    write_renewal_pack(file, renewal()$quotes, renewal()$history, rating(), notes = renewal()$notes)
    expect_match(paste(readLines(file, encoding = "UTF-8", warn = FALSE), collapse = " "), "50% of its price, on no losses", fixed = TRUE)
    expect_output(print(renewal()$quotes[, c("layer", "quoted")]), "Second layer")
  })
})

test_that("the past years of a renewal layer are at most its cover, and its capital states its level", {
  skip_server_on_cran()
  testServer(reinsurance_pricing_tool_Server, {
    do.call(session$setInputs, treaty)
    session$setInputs(rnw_deductible_1 = 1e6, rnw_limit_1 = 1e6, rnw_reinstatements_1 = 1)
    loss <- renewal()$history[[1]]$loss
    y <- bc_for(layers()[[1]])$by_year
    # the cap applied to the past year's own volume would show more than the layer's 2,000,000
    expect_gt(max(y$at_rating_premium), 2e6)
    expect_equal(loss, pmin(y$developed_losses * rating()$premium / y$onlevel_premium, 2e6))
    expect_match(gsub("<[^>]+>", " ", as.character(output$renewal_inputs$html)), "no annual aggregate deductible")
    session$setInputs(cat_source = "example", cat_retention = 5e6, cat_limit = 2e7, cat_reinstatements = 1, cat_reinstatement_rate = 100, cat_load = "coc", cat_coc = 8, cat_level = "0.99",
                      cat_expenses = 10, cat_years = 2000, cat_seed = 1)
    expect_match(output$cat_layer_table$html, "Capital (TVaR 99% less the mean)", fixed = TRUE)
    expect_match(report_data()$settings$Catastrophe$`Occurrence layer`, "20,000,000 xs 5,000,000", fixed = TRUE)
  })
})
