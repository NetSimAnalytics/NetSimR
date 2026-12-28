#the reserving tool's server, driven through shiny::testServer(): it runs on every platform and on
#CRAN, unlike the browser tests (test-app-reserving.R). The test session has no page, so updates
#the server sends to inputs go nowhere; where the page would set an input in return, the test
#sets it

#the text of a rendered UI output
ui_text <- function(x) gsub("\\s+", " ", gsub("<[^>]+>", " ", as.character(x$html)))

motor_triangle <- function(value = "paid") {
  as_triangle(simulated_motor_claims, "accident_year", "development_year", value, cumulative = FALSE)
}
motor_premium <- function() unique(simulated_motor_claims[c("accident_year", "earned_premium")])$earned_premium

test_that("the server fits the example's chain ladder with the development settings", {
  skip_server_on_cran()
  shiny::testServer(reserving_tool_Server, {
    session$setInputs(data_source = "example", example = "raa")
    expect_identical(triangle(), raa_triangle)
    expect_null(data_input()$premium)
    expect_equal(cl()$total[["se"]], chain_ladder(raa_triangle)$total[["se"]])
    expect_match(ui_text(output$data_overview), "160,987")
    expect_match(ui_text(output$development_stats), "52,135")
    #simple averages of the latest 5 periods, with a fitted tail and Mack's rule
    session$setInputs(average = "simple", periods = "5", tail_method = "exponential", sigma = "Mack")
    expected <- chain_ladder(raa_triangle, average = "simple", periods = 5, tail = "exponential", sigma = "Mack")
    expect_equal(cl()$total, expected$total)
    expect_match(as.character(output$link_ratio_table$html), "rsv-outside", fixed = TRUE)
    #an entered tail factor, and one the server refuses
    session$setInputs(tail_method = "factor", tail_factor = 1.05)
    expect_equal(cl()$tail, 1.05)
    session$setInputs(tail_factor = -1)
    expect_error(cl(), "tail factor above 0")
    #a curve fitted from a later factor
    session$setInputs(tail_method = "exponential", tail_from = "3")
    expect_identical(cl()$tail_curve$from, 3L)
    expect_match(ui_text(output$projected_table), "Ultimate")
    expect_match(ui_text(output$development_notes), "simple averages")
  })
})

test_that("a clicked link ratio is left out, and brought back", {
  skip_server_on_cran()
  shiny::testServer(reserving_tool_Server, {
    session$setInputs(data_source = "example", example = "raa")
    cl()
    session$setInputs(ratio_toggle = list(row = 2, col = 1))
    expect_true(excluded()[2, 1])
    exclude <- matrix(FALSE, 10, 9)
    exclude[2, 1] <- TRUE
    expect_equal(cl()$factors, chain_ladder(raa_triangle, exclude = exclude)$factors)
    expect_match(ui_text(output$development_stats), "Ratios left out 1 of 45")
    #clicked again, it is back
    session$setInputs(ratio_toggle = list(row = 2, col = 1))
    expect_false(excluded()[2, 1])
    #a position outside the triangle is ignored
    session$setInputs(ratio_toggle = list(row = 99, col = 1))
    expect_false(any(excluded()))
    session$setInputs(ratio_toggle = list(row = 3, col = 2))
    session$setInputs(include_all = 1)
    expect_false(any(excluded()))
    #another triangle starts with every link ratio
    session$setInputs(ratio_toggle = list(row = 3, col = 2))
    session$setInputs(example = "taylor_ashe")
    cl()
    expect_false(any(excluded()))
    #reading the same triangle again keeps them
    session$setInputs(ratio_toggle = list(row = 3, col = 2))
    session$setInputs(example = "taylor_ashe")
    expect_true(excluded()[3, 2])
  })
})

test_that("each origin's method, premium and loss ratio give its ultimate", {
  skip_server_on_cran()
  shiny::testServer(reserving_tool_Server, {
    session$setInputs(data_source = "example", example = "motor", prior_loss_ratio = 70, decay = 1, method_all = "cl")
    cl_motor <- chain_ladder(motor_triangle())
    #before the By origin card shows, the data's premiums and the settings for all origins
    r <- results()
    expect_equal(r$premium, motor_premium())
    expect_equal(r$ultimate, cl_motor$by_origin$ultimate)
    expect_equal(r$cape_cod, cape_cod(cl_motor, motor_premium())$by_origin$ultimate)
    #the inputs of the last origin: Bornhuetter-Ferguson with its own premium and loss ratio
    g <- generation()
    inputs <- list(13e6, 65, "bf")
    names(inputs) <- paste0(c("premium_", "prior_", "method_"), g, "_12")
    do.call(session$setInputs, inputs)
    premium <- motor_premium()
    premium[12] <- 13e6
    bf <- bornhuetter_ferguson(cl_motor, premium, c(rep(0.7, 11), 0.65))$by_origin$ultimate[12]
    expect_equal(results()$ultimate[12], bf)
    expect_match(ui_text(output$ultimate_stats), "Mixed")
    expect_match(ui_text(output$ultimate_table), "Bornhuetter-Ferguson")
    #without a premium, the origin has no ultimate, and the table says why
    do.call(session$setInputs, stats::setNames(list(NA), paste0("premium_", g, "_12")))
    expect_true(is.na(results()$ultimate[12]))
    expect_match(ui_text(output$ultimate_table), "No ultimate for 2025")
    expect_match(ui_text(output$ultimate_table), "Cape Cod every origin")
    #the downloads
    results_file <- utils::read.csv(output$download_results)
    expect_equal(nrow(results_file), 12)
    expect_true("cdf" %in% names(results_file))
    expect_equal(nrow(utils::read.csv(output$download_triangle)), 12)
  })
})

test_that("the RAA triangle has no premiums, so its expected loss ratio methods say so", {
  skip_server_on_cran()
  shiny::testServer(reserving_tool_Server, {
    session$setInputs(data_source = "example", example = "raa", prior_loss_ratio = 70, method_all = "bf")
    r <- results()
    expect_true(all(is.na(r$premium)))
    expect_true(all(is.na(r$ultimate)))
    expect_match(ui_text(output$ultimate_stats), "Needs every origin's premium")
    expect_error(output$loss_ratio_plot, "Enter premiums")
    expect_match(ui_text(output$data_overview), "None")
  })
})

test_that("the Paid & incurred tab and the one-year view give the package's results", {
  skip_server_on_cran()
  shiny::testServer(reserving_tool_Server, {
    session$setInputs(data_source = "example", example = "raa")
    expect_error(munich(), "needs incurred claims")
    #no CSV button when there is nothing to download
    expect_false(any(grepl("CSV", ui_text(output$munich_download))))
    mw <- merz_wuthrich(raa_triangle)
    expect_equal(one_year()$total, mw$total)
    expect_match(ui_text(output$one_year_table), "25,166")
    expect_match(ui_text(output$uncertainty_stats), "25,166")
    expect_match(ui_text(output$mack_table), "26,881")

    session$setInputs(example = "quarg_mack")
    expect_equal(munich()$by_origin, munich_chain_ladder(quarg_mack_paid, quarg_mack_incurred)$by_origin)
    expect_match(ui_text(output$munich_stats), "Paid ultimate")
    expect_match(ui_text(output$munich_table), "7,505")
    expect_match(ui_text(output$data_overview), "With incurred claims")
    expect_equal(nrow(utils::read.csv(output$download_munich)), 7)
    expect_match(ui_text(output$munich_download), "incurred (CSV)", fixed = TRUE)
    #the ultimates' gap in their decimals, not an amount's own
    expect_match(ui_text(output$munich_stats), "-598", fixed = TRUE)
    expect_no_match(ui_text(output$munich_stats), "-598.", fixed = TRUE)
    skip_if_not_installed("writexl")
    skip_if_not_installed("readxl")
    excel <- output$download_excel
    expect_true("Paid and incurred" %in% readxl::excel_sheets(excel))
    expect_equal(readxl::read_excel(excel, "Paid and incurred")$ultimate_paid, munich()$by_origin$ultimate_paid)
  })
})

test_that("an incurred column with a problem leaves the other tabs working and says why on Paid & incurred", {
  skip_server_on_cran()
  file <- tempfile(fileext = ".csv")
  on.exit(unlink(file), add = TRUE)
  motor <- simulated_motor_claims
  motor$incurred <- as.character(motor$incurred)
  motor$incurred[motor$accident_year == 2016 & motor$development_year == 2] <- "approx 5000"
  utils::write.csv(motor, file, row.names = FALSE)
  shiny::testServer(reserving_tool_Server, {
    session$setInputs(data_source = "upload", file1 = list(datapath = file, name = "motor.csv"), data_includes_header = TRUE,
                      sep = ",", dec = ".", quote = "\"", layout = "long", origin_col = "accident_year",
                      development_col = "development_year", value_col = "paid", incurred_col = "incurred",
                      premium_col = "earned_premium", cumulative = "incremental")
    expect_equal(unname(triangle()), unname(motor_triangle()))
    expect_match(ui_text(output$data_overview), "Incurred column left out")
    expect_error(munich(), "The incurred column 'incurred' is left out")
    expect_false(any(grepl("CSV", ui_text(output$munich_download))))
  })
})

test_that("the bootstrap runs on the triangle showing, and asks to run again for another", {
  skip_server_on_cran()
  shiny::testServer(reserving_tool_Server, {
    session$setInputs(data_source = "example", example = "raa", boot_n = 500, boot_seed = 3, boot_process = "gamma",
                      boot_tail = FALSE)
    expect_error(current_boot(), "Click Run bootstrap")
    session$setInputs(run_bootstrap = 1)
    expected <- bootstrap_chain_ladder(raa_triangle, n = 500, seed = 3)
    expect_equal(current_boot()$total, expected$total)
    expect_match(ui_text(output$bootstrap_table), "500 simulations")
    expect_equal(utils::read.csv(output$download_bootstrap, check.names = FALSE)$total, expected$total_reserves)
    #the tail of the Development tab, when asked
    session$setInputs(tail_method = "factor", tail_factor = 1.02, boot_tail = TRUE, run_bootstrap = 2)
    expect_equal(current_boot()$tail, 1.02)
    #a number of simulations out of range
    session$setInputs(boot_n = 50, run_bootstrap = 3)
    expect_error(boot(), "from 100 to 100,000")
    #another triangle
    session$setInputs(boot_n = 500, run_bootstrap = 4)
    current_boot()
    session$setInputs(example = "taylor_ashe")
    expect_error(current_boot(), "run the bootstrap again")
  })
})

test_that("an uploaded table is read with the chosen columns", {
  skip_server_on_cran()
  file <- tempfile(fileext = ".csv")
  on.exit(unlink(file), add = TRUE)
  utils::write.csv(simulated_motor_claims, file, row.names = FALSE)
  shiny::testServer(reserving_tool_Server, {
    session$setInputs(data_source = "upload", file1 = list(datapath = file, name = "motor.csv"), data_includes_header = TRUE,
                      sep = ",", dec = ".", quote = "\"", layout = "long", origin_col = "accident_year",
                      development_col = "development_year", value_col = "paid", incurred_col = "incurred",
                      premium_col = "earned_premium", cumulative = "incremental")
    expect_equal(unname(triangle()), unname(motor_triangle()))
    expect_equal(unname(data_input()$incurred), unname(motor_triangle("incurred")))
    expect_equal(data_premium(), motor_premium())
    expect_match(ui_text(output$data_overview), "motor.csv")
    #a column chosen twice
    session$setInputs(value_col = "accident_year")
    expect_error(data_input(), "different column")
    #the wide layout of the RAA triangle
    wide <- tempfile(fileext = ".csv")
    on.exit(unlink(wide), add = TRUE)
    utils::write.csv(data.frame(origin = rownames(raa_triangle), raa_triangle, check.names = FALSE), wide, row.names = FALSE,
                     na = "")
    session$setInputs(file1 = list(datapath = wide, name = "raa.csv"), layout = "wide", origin_col = "origin",
                      premium_col = "none", cumulative = "cumulative")
    expect_equal(unname(triangle()), unname(raa_triangle))
  })
})

test_that("a saved settings file holds the session's choices, by origin", {
  skip_server_on_cran()
  shiny::testServer(reserving_tool_Server, {
    session$setInputs(data_source = "example", example = "motor", average = "simple", periods = "6",
                      tail_method = "exponential", tail_from = "1", sigma = "log-linear", prior_loss_ratio = 65,
                      decay = 1, method_all = "cl", boot_n = 2000, boot_process = "odp", boot_tail = TRUE, boot_seed = 9,
                      origin_col = "")
    cl()
    session$setInputs(ratio_toggle = list(row = 8, col = 1))
    g <- generation()
    do.call(session$setInputs, stats::setNames(list("bf", 13e6), paste0(c("method_", "premium_"), g, "_12")))
    saved <- read_settings_file(output$save_settings, rsv_settings_tool)
    v <- saved$values
    expect_identical(saved$version, as.numeric(rsv_settings_version))
    expect_identical(v$example, "motor")
    expect_identical(v$periods, "6")
    expect_identical(v$boot_process, "odp")
    expect_identical(v$excluded_ratios, "2021 | 1-2")
    expect_identical(v$origin_labels, as.character(2014:2025))
    expect_identical(v$origin_method[12], "bf")
    expect_equal(v$origin_premium[12], 13e6)
    expect_equal(v$origin_prior, rep(65, 12))
    #an empty column select is not saved
    expect_null(v$origin_col)
  })
})

test_that("settings can be saved before the data file is uploaded, keeping a loaded file's choices", {
  skip_server_on_cran()
  file <- tempfile(fileext = ".txt")
  on.exit(unlink(file), add = TRUE)
  write_settings_file(list(data_source = "upload", layout = "wide", origin_col = "origin", periods = "6",
                           excluded_ratios = "1985 | 1-2", origin_labels = as.character(1981:1990),
                           origin_premium = rep(30000, 10), origin_prior = rep(65, 10), origin_method = rep("cl", 10)),
                      file, rsv_settings_tool, rsv_settings_version)
  shiny::testServer(reserving_tool_Server, {
    #no file yet: saving gives the page's settings instead of failing
    session$setInputs(data_source = "upload", layout = "long", average = "simple")
    v <- read_settings_file(output$save_settings, rsv_settings_tool)$values
    expect_identical(v$data_source, "upload")
    expect_identical(v$average, "simple")
    expect_null(v$origin_labels)
    #a loaded file's columns, periods, link ratios and origins wait for the data, and are saved
    session$setInputs(load_settings = list(datapath = file, name = "raa.txt"))
    session$setInputs(layout = "wide")
    v <- read_settings_file(output$save_settings, rsv_settings_tool)$values
    expect_identical(v$origin_col, "origin")
    expect_identical(v$periods, "6")
    expect_identical(v$excluded_ratios, "1985 | 1-2")
    expect_identical(v$origin_labels, as.character(1981:1990))
    expect_equal(v$origin_premium, rep(30000, 10))
  })
})

test_that("a loaded settings file sets the triangle it names, its link ratios and each origin's choices", {
  skip_server_on_cran()
  file <- tempfile(fileext = ".txt")
  on.exit(unlink(file), add = TRUE)
  write_settings_file(list(data_source = "example", example = "motor", average = "simple", periods = "6",
                           tail_method = "exponential", prior_loss_ratio = 65, method_all = "cl",
                           excluded_ratios = "2021 | 1-2", origin_labels = as.character(2014:2025),
                           origin_premium = c(motor_premium()[-12], 13e6), origin_prior = rep(65, 12),
                           origin_method = c(rep("cl", 11), "bf")),
                      file, rsv_settings_tool, rsv_settings_version)
  shiny::testServer(reserving_tool_Server, {
    session$setInputs(data_source = "example", example = "raa", prior_loss_ratio = 70, method_all = "cl")
    cl()
    session$setInputs(load_settings = list(datapath = file, name = "motor.txt"))
    #another triangle is to come: its periods and link ratios wait for it
    pending <- loaded$pending
    expect_identical(pending$exclusions, "2021 | 1-2")
    expect_identical(pending$periods, "6")
    #the page sets the inputs the server updated
    session$setInputs(example = "motor", average = "simple", tail_method = "exponential", prior_loss_ratio = 65)
    cl()
    expect_true(excluded()["2021", "1-2"])
    expect_null(loaded$pending)
    session$setInputs(periods = "6")
    exclude <- matrix(FALSE, 12, 11)
    exclude[8, 1] <- TRUE
    expect_equal(cl()$total, chain_ladder(motor_triangle(), average = "simple", periods = 6, exclude = exclude,
                                          tail = "exponential")$total)
    #the loss ratio for all origins changed with the file, which kept each origin's own values
    v <- origin_values()
    expect_identical(v$method[12], "bf")
    expect_equal(v$premium[12], 13e6)
    expect_equal(v$prior, rep(0.65, 12))
    expect_false(is.null(loaded_origins()))
    #a later change of the loss ratio for all origins sets it for every origin again, and
    #keeps the file's premiums and methods; so does one of the method
    session$setInputs(prior_loss_ratio = 60)
    v <- origin_values()
    expect_equal(v$prior, rep(0.6, 12))
    expect_equal(v$premium, c(motor_premium()[-12], 13e6))
    expect_identical(v$method[12], "bf")
    session$setInputs(method_all = "cc")
    v <- origin_values()
    expect_identical(v$method, rep("cc", 12))
    expect_equal(v$premium[12], 13e6)
    expect_equal(v$prior, rep(0.6, 12))
  })
})

test_that("a loaded settings file for the triangle showing sets its link ratios at once, and a bad file is refused", {
  skip_server_on_cran()
  file <- tempfile(fileext = ".txt")
  on.exit(unlink(file), add = TRUE)
  write_settings_file(list(data_source = "example", example = "raa", excluded_ratios = c("1982 | 1-2", "1990 | 1-2")),
                      file, rsv_settings_tool, rsv_settings_version)
  bad <- tempfile(fileext = ".txt")
  on.exit(unlink(bad), add = TRUE)
  write_settings_file(list(example = "raa"), bad, sim_settings_tool, sim_settings_version)
  newer <- tempfile(fileext = ".txt")
  on.exit(unlink(newer), add = TRUE)
  write_settings_file(list(example = "raa"), newer, rsv_settings_tool, rsv_settings_version + 1)
  shiny::testServer(reserving_tool_Server, {
    session$setInputs(data_source = "example", example = "raa")
    cl()
    session$setInputs(load_settings = list(datapath = file, name = "raa.txt"))
    #(the 1990 label names no link ratio and is passed over)
    expect_identical(which(excluded()), 2L)
    expect_null(loaded$pending)
    #a file of another tool, or of a newer version, changes nothing
    session$setInputs(load_settings = list(datapath = bad, name = "simulator.txt"))
    expect_identical(which(excluded()), 2L)
    session$setInputs(load_settings = list(datapath = newer, name = "newer.txt"))
    expect_identical(which(excluded()), 2L)
  })
})

test_that("the charts of the reserving tool render", {
  skip_server_on_cran()
  shiny::testServer(reserving_tool_Server, {
    session$setInputs(data_source = "example", example = "motor", tail_method = "exponential",
                      prior_loss_ratio = 70, method_all = "cl", decay = 1, boot_n = 200, boot_seed = 1, run_bootstrap = 1)
    for (id in c("development_plot", "link_ratio_plot", "tail_plot", "ultimate_plot", "loss_ratio_plot",
                 "munich_plot", "munich_ratio_plot", "bootstrap_plot", "residual_origin_plot",
                 "residual_development_plot", "residual_calendar_plot")) {
      expect_chart(output[[id]])
    }
    #without a tail curve, the tail chart explains itself
    session$setInputs(tail_method = "none")
    expect_error(output$tail_plot, "Choose a tail curve")
  })
})

test_that("the More methods tab gives the actual vs expected, Clark's curve and the chain ladder for inflation", {
  skip_server_on_cran()
  shiny::testServer(reserving_tool_Server, {
    session$setInputs(data_source = "example", example = "raa")
    expect_equal(ave()$total, actual_vs_expected(raa_triangle)$total)
    expect_match(ui_text(output$ave_table), "Actual / expected")
    expect_match(ui_text(output$ave_table), "Without an expected development, and not in the total: 1981, 1990 (", fixed = TRUE)
    # the newest of quarterly developed years has several values, so only the oldest is without one
    session$setInputs(example = "quarterly")
    expect_match(ui_text(output$ave_table), "not in the total: 2018 (", fixed = TRUE)
    session$setInputs(example = "raa")
    expect_chart(output$ave_plot)
    #Clark's LDF method, then the Cape Cod method, which needs premiums the RAA example lacks
    expect_equal(clark()$total, clark_growth(raa_triangle)$total)
    expect_match(ui_text(output$clark_table), "omega")
    expect_chart(output$clark_plot)
    session$setInputs(clark_curve = "weibull", clark_truncation = 20)
    expect_equal(clark()$total, clark_growth(raa_triangle, "weibull", truncation = 20)$total)
    yearly <- tail_options()$tail
    session$setInputs(clark_origins = "underwriting")
    expect_equal(clark()$total, clark_growth(raa_triangle, "weibull", truncation = 20, origins = "underwriting")$total)
    expect_match(ui_text(output$clark_table), "still to happen on the policies written")
    expect_false(isTRUE(all.equal(tail_options()$tail[6], yearly[6])))
    session$setInputs(clark_origins = "accident")
    session$setInputs(clark_method = "cape cod")
    expect_error(clark(), "needs every origin's premium")
    #inflation of 5% in the past and 8% in the future
    session$setInputs(inflation_past = 5, inflation_future = 8)
    expect_equal(inflation()$total, inflation_adjusted_chain_ladder(raa_triangle, 0.05, 0.08)$total)
    expect_match(ui_text(output$inflation_table), "today's money")
    stats <- ui_text(output$more_stats)
    expect_match(stats, "Actual vs expected")
    expect_match(stats, "of future inflation")
  })
  #the motor example has premiums, so the Cape Cod method runs
  shiny::testServer(reserving_tool_Server, {
    session$setInputs(data_source = "example", example = "motor", clark_method = "cape cod")
    expect_match(clark()$method, "Cape Cod")
    expect_equal(clark()$total[["ibnr"]], clark_growth(triangle(), premium = motor_premium(), method = "cape cod")$total[["ibnr"]])
  })
})

test_that("the tool keeps its bootstrap, inflation, actual vs expected and best estimate in step with its choices", {
  skip_server_on_cran()
  shiny::testServer(reserving_tool_Server, {
    session$setInputs(data_source = "example", example = "raa", average = "volume", periods = "all", tail_method = "factor",
                      tail_factor = 1.05, tail_from = "1", tail_periods = 100, sigma = "log-linear", prior_loss_ratio = 75,
                      method_all = "cl", decay = 1, inflation_past = 0, inflation_future = 0, yield_curve = "3",
                      period_length = "1", payment_timing = "0.5", boot_n = 200, boot_process = "gamma", boot_tail = TRUE,
                      boot_seed = 1)
    session$setInputs(run_bootstrap = 1)
    expect_equal(current_boot()$tail, 1.05)
    # a new tail, or the tail switched off, asks for a new run
    session$setInputs(tail_factor = 1.2)
    expect_error(current_boot(), "tail has changed")
    session$setInputs(run_bootstrap = 2)
    expect_equal(current_boot()$tail, 1.2)
    session$setInputs(boot_tail = FALSE)
    expect_error(current_boot(), "tail has changed")
    # a link ratio left out on the Development tab is left out of the other methods too
    session$setInputs(tail_method = "none")
    ex <- excluded()
    ex[2, 1] <- TRUE
    excluded(ex)
    expect_equal(inflation()$total[["ibnr"]], cl()$total[["ibnr"]])
    expect_equal(ave()$total, actual_vs_expected(raa_triangle, exclude = ex)$total)
    # the best estimate discounts the selected reserves
    expect_identical(discounted()$basis, "selected")
    expect_equal(discounted()$total[["reserve"]], sum(results()$ibnr))
  })
  shiny::testServer(reserving_tool_Server, {
    session$setInputs(data_source = "example", example = "motor", tail_method = "none", prior_loss_ratio = 75, method_all = "cl",
                      decay = 1, yield_curve = "3", period_length = "1", payment_timing = "0.5")
    n <- nrow(triangle())
    methods <- stats::setNames(as.list(c(rep("cl", n - 3), "bk", "bf", "cc")), paste0("method_", generation(), "_", seq_len(n)))
    do.call(session$setInputs, methods)
    expect_false(isTRUE(all.equal(sum(results()$ibnr), cl()$total[["ibnr"]])))
    expect_equal(discounted()$total[["reserve"]], sum(results()$ibnr))
    expect_equal(discounted()$by_origin$reserve, results()$ibnr)
  })
})

test_that("a settings file's development choices apply to the triangle showing when only its premium column differs", {
  skip_server_on_cran()
  path <- tempfile(fileext = ".csv")
  long <- simulated_motor_claims[c("accident_year", "development_year", "paid", "earned_premium")]
  utils::write.csv(long, path, row.names = FALSE)
  shiny::testServer(reserving_tool_Server, {
    session$setInputs(data_source = "upload", file1 = list(datapath = path, name = "motor.csv"), data_includes_header = TRUE,
                      sep = ",", dec = ".", quote = "\"", layout = "long", origin_col = "accident_year",
                      development_col = "development_year", value_col = "paid", premium_col = "earned_premium",
                      incurred_col = "none", cumulative = "incremental")
    expect_equal(sum(excluded()), 0)
    # what a loaded file with another premium column leaves for the triangle once it is read again
    loaded$pending <- list(periods = "3", tail_from = "2", exclusions = "2015 | 1-2")
    session$setInputs(premium_col = "none")
    expect_equal(sum(excluded()), 1)
    expect_null(loaded$pending)
  })
})

test_that("the last link ratio of a factor cannot be left out", {
  skip_server_on_cran()
  shiny::testServer(reserving_tool_Server, {
    session$setInputs(data_source = "example", example = "raa")
    # 9-10 has one ratio, 1981's
    session$setInputs(ratio_toggle = list(row = 1, col = 9))
    expect_false(excluded()[1, 9])
    expect_true(is.finite(cl()$total[["ibnr"]]))
  })
})

test_that("the spot rates refuse an entry that is not a number, and the workbook has the risk adjustment", {
  skip_server_on_cran()
  shiny::testServer(reserving_tool_Server, {
    session$setInputs(data_source = "example", example = "raa", average = "volume", periods = "all", tail_method = "none",
                      tail_from = "1", tail_periods = 100, sigma = "log-linear", prior_loss_ratio = 75, method_all = "cl",
                      decay = 1, inflation_past = 0, inflation_future = 0, yield_curve = "3.0, x, 3.4", period_length = "1",
                      payment_timing = "0.5", boot_n = 200, boot_process = "gamma", boot_tail = FALSE, boot_seed = 1,
                      ra_method = "percentile", ra_level = 75)
    expect_error(yield_curve(), "Spot rate 2 .*is not a number")
    session$setInputs(yield_curve = "3.0, , 3.4")
    expect_error(yield_curve(), "Spot rate 2 \\(empty\\)")
    session$setInputs(yield_curve = "3%, 3.2%, 3.4,")
    expect_equal(yield_curve(), c(0.03, 0.032, 0.034))
    session$setInputs(run_bootstrap = 1)
    session$setInputs(ra_level = 30)
    expect_error(ra(), "below the confidence level of the mean")
    session$setInputs(ra_level = 75)
    skip_if_not_installed("writexl")
    skip_if_not_installed("readxl")
    excel <- output$download_excel
    sheet <- readxl::read_excel(excel, "Risk adjustment")
    expect_equal(sheet$risk_adjustment, ra()$risk_adjustment)
  })
})

test_that("a claims listing is turned into a triangle at the chosen periods, rows and valuation date", {
  skip_server_on_cran()
  set.seed(1)
  n <- 400
  loss <- as.Date("2021-01-01") + sample(0:1825, n, replace = TRUE)
  tx <- data.frame(claim_id = seq_len(n), class = ifelse(seq_len(n) %% 3 == 0, "Motor", "Property"),
                   loss_date = format(loss, "%d/%m/%Y"), payment_date = format(loss + round(stats::rexp(n, 1 / 400)), "%d/%m/%Y"),
                   paid = round(stats::rlnorm(n, 8, 1.2)))
  tx$incurred <- round(tx$paid * 1.2)
  path <- tempfile(fileext = ".csv")
  utils::write.csv(tx, path, row.names = FALSE)
  shiny::testServer(reserving_tool_Server, {
    session$setInputs(data_source = "upload", file1 = list(datapath = path, name = "listing.csv"), data_includes_header = TRUE,
                      sep = ",", dec = ".", quote = "\"", layout = "listing", listing_origin_col = "loss_date",
                      listing_date_col = "payment_date", value_col = "paid", incurred_col = "incurred", listing_origin_period = "year",
                      listing_development_period = "quarter", listing_valuation = "31/12/2025", listing_values = "movements",
                      listing_claim_col = "claim_id", listing_large_loss = NA, listing_large_losses = "cap",
                      listing_filter_col = "class", listing_filter_value = "Motor")
    motor <- tx[tx$class == "Motor", ]
    direct <- suppressWarnings(claims_triangle(motor, "loss_date", "payment_date", "paid", development_period = "quarter",
                                               valuation_date = "2025-12-31"))
    expect_equal(triangle(), direct, ignore_attr = TRUE)
    expect_false(is.null(data_input()$incurred))
    expect_match(data_input()$description, "only the rows where class is Motor", fixed = TRUE)
    expect_match(data_input()$description, "the origins are years of loss_date, developed by quarter, as at 2025-12-31", fixed = TRUE)
    expect_match(data_input()$description, "after the valuation date")
    expect_match(output$triangle_table$html, "only the rows where class is Motor", fixed = TRUE)
    # large losses capped
    session$setInputs(listing_large_loss = 5000)
    expect_lte(max(rsv_increments(triangle()), na.rm = TRUE), 5000 * nrow(motor))
    expect_match(data_input()$description, "Claims above 5,000 capped", fixed = TRUE)
    # claim numbers with a point are two claims, not one of twice the size
    points <- tempfile(fileext = ".csv")
    two <- data.frame(claim = c("2024.010", "2024.01"), loss_date = "2024-02-01", payment_date = "2024-05-01", paid = 3000)
    utils::write.csv(rbind(two, data.frame(claim = "2023.500", loss_date = "2023-02-01", payment_date = c("2023-05-01", "2024-05-01"), paid = 1000)), points,
                     row.names = FALSE, quote = FALSE)
    before <- list(input$file1, input$listing_claim_col, input$incurred_col, input$listing_filter_col)
    session$setInputs(file1 = list(datapath = points, name = "points.csv"), listing_claim_col = "claim", incurred_col = "none", listing_filter_col = "none",
                      listing_development_period = "year", listing_valuation = "31/12/2024")
    expect_equal(triangle()[["2024", 1]], 6000)
    session$setInputs(file1 = before[[1]], listing_claim_col = before[[2]], incurred_col = before[[3]], listing_filter_col = before[[4]],
                      listing_development_period = "quarter", listing_valuation = "31/12/2025", listing_filter_value = "Motor")
    # the settings file keeps the listing's choices
    saved <- read_settings_file(output$save_settings, rsv_settings_tool)$values
    expect_identical(saved$layout, "listing")
    expect_identical(saved$listing_development_period, "quarter")
    expect_identical(saved$listing_filter_value, "Motor")
    expect_equal(saved$listing_large_loss, 5000)
    # a numeric column is not taken for dates
    session$setInputs(listing_origin_col = "paid")
    expect_error(triangle(), "holds numbers, not dates")
  })
})

test_that("the Development tab tests the chain ladder's assumptions and offers a Bondy tail; case outstanding shows beside Munich", {
  skip_server_on_cran()
  shiny::testServer(reserving_tool_Server, {
    session$setInputs(data_source = "example", example = "motor", average = "volume", tail_method = "none", sigma = "log-linear")
    t <- mack_tests(triangle())
    tests <- ui_text(output$mack_tests_table)
    expect_match(tests, "Calendar period effects", fixed = TRUE)
    expect_match(tests, formatC(t$correlation$t, format = "f", digits = 4), fixed = TRUE)
    expect_match(tests, "Correlation of the factors", fixed = TRUE)
    session$setInputs(tail_method = "bondy", tail_from = "1", tail_periods = 100)
    expect_equal(cl()$tail, chain_ladder(triangle(), tail = "bondy")$tail)
    expect_match(ui_text(output$development_stats), "Bondy curve", fixed = TRUE)
    expect_match(ui_text(output$tail_comparison), "Bondy curve, from factor 1", fixed = TRUE)
    co <- case_outstanding(triangle(), data_input()$incurred)
    table <- ui_text(output$case_outstanding_table)
    expect_match(table, netsimr_amount(co$total[["ultimate"]]), fixed = TRUE)
    session$setInputs(average = "simple")
    expect_identical(case_os()$average, "simple")
    html <- paste(readLines(output$download_report, warn = FALSE), collapse = "\n")
    expect_match(html, "Mack&#39;s tests|Mack's tests")
    expect_match(html, "Case outstanding development", fixed = TRUE)
    skip_if_not_installed("writexl")
    skip_if_not_installed("readxl")
    excel <- output$download_excel
    expect_true(all(c("Case outstanding", "Mack tests") %in% readxl::excel_sheets(excel)))
    expect_equal(readxl::read_excel(excel, "Mack tests")$statistic[2], t$correlation$t, tolerance = 1e-9)
  })
})

test_that("the Back-test tab ranks the factor choices with the one in use, and applies the top one", {
  skip_server_on_cran()
  shiny::testServer(reserving_tool_Server, {
    session$setInputs(data_source = "example", example = "raa", average = "simple", periods = "all", tail_method = "none",
                      sigma = "log-linear", backtest_diagonals = "2")
    bt <- backtest()
    expect_identical(bt$diagonals, 2L)
    expect_true(any(bt$table$selected & bt$table$choice == "Your selection"))
    expect_equal(bt$table$ibnr[bt$table$selected], cl()$total[["ibnr"]])
    expect_match(ui_text(output$backtest_table), "Your selection", fixed = TRUE)
    best <- bt$table[!bt$table$selected & !is.na(bt$table$rank), ][1, ]
    session$setInputs(backtest_apply = 1)
    expect_identical(sum(excluded()), if (best$high_low) sum(reserving_high_low(triangle(), if (is.na(best$periods)) NULL else best$periods)) else 0L)
    session$setInputs(backtest_diagonals = "1")
    expect_match(ui_text(output$backtest_table), "without its latest 1 diagonal and predicts", fixed = TRUE)
    html <- paste(readLines(output$download_report, warn = FALSE), collapse = "\n")
    expect_match(html, "Back-test of the factor choices", fixed = TRUE)
    expect_match(html, "without its latest 1 diagonal, predicting", fixed = TRUE)
  })
})

#what the page sends for a file of the simulated motor claims
motor_file <- function(data, name = "motor.csv", env = parent.frame()) {
  path <- tempfile(fileext = ".csv")
  utils::write.csv(data, path, row.names = FALSE)
  do.call(on.exit, list(substitute(unlink(x), list(x = path)), add = TRUE), envir = env)
  list(data_source = "upload", file1 = list(datapath = path, name = name), data_includes_header = TRUE, sep = ",", dec = ".", quote = "\"",
       layout = "long", origin_col = "accident_year", development_col = "development_year", value_col = "paid", incurred_col = "none",
       counts_col = "none", premium_col = "earned_premium", loss_ratio_col = "none", cumulative = "incremental")
}

test_that("the origins of a loaded settings file are for the first triangle after it, and give way to the data's own", {
  skip_server_on_cran()
  settings <- tempfile(fileext = ".txt")
  on.exit(unlink(settings), add = TRUE)
  shiny::testServer(reserving_tool_Server, {
    session$setInputs(data_source = "example", example = "motor", prior_loss_ratio = 70, method_all = "bf")
    file.copy(output$save_settings, settings, overwrite = TRUE)
    session$setInputs(load_settings = list(datapath = settings, name = "motor.txt"))
    expect_equal(origin_values()$premium, data_premium())
    #another example, with origins of the same names, has its own premiums
    session$setInputs(example = "quarterly")
    expect_null(loaded_origins())
    expect_equal(origin_values()$premium, data_premium())
  })
  #last year's settings, with a premium typed for 2023 and Bornhuetter-Ferguson for 2024
  data <- simulated_motor_claims[c("accident_year", "development_year", "paid", "earned_premium")]
  last_year <- motor_file(data[data$accident_year + data$development_year <= 2025, ])
  shiny::testServer(reserving_tool_Server, {
    do.call(session$setInputs, c(last_year, list(prior_loss_ratio = 70, method_all = "cl")))
    cl()
    do.call(session$setInputs, stats::setNames(list(9e6, "bf"), paste0(c("premium_", "method_"), generation(), "_", 10:11)))
    file.copy(output$save_settings, settings, overwrite = TRUE)
  })
  data$earned_premium[data$accident_year == 2024] <- 15e6
  this_year <- motor_file(data)
  told <- character(0)
  local_mocked_bindings(showNotification = function(ui, ...) told <<- c(told, as.character(ui)))
  shiny::testServer(reserving_tool_Server, {
    session$setInputs(load_settings = list(datapath = settings, name = "last.txt"))
    do.call(session$setInputs, c(this_year, list(prior_loss_ratio = 70, method_all = "cl")))
    expect_equal(origin_values()$premium, data_premium())
    expect_equal(origin_values()$premium[11], 15e6)
    expect_identical(origin_values()$method[11], "bf")
    expect_match(told, "premiums of its own that differ from those of the settings file, for 2023, 2024: the data's are used", all = FALSE)
  })
  #with the file they were saved with, a premium typed over the data's is kept
  told <- character(0)
  shiny::testServer(reserving_tool_Server, {
    session$setInputs(load_settings = list(datapath = settings, name = "last.txt"))
    do.call(session$setInputs, c(last_year, list(prior_loss_ratio = 70, method_all = "cl")))
    expect_equal(origin_values()$premium[10], 9e6)
    expect_false(any(grepl("of its own", told)))
  })
  #premiums typed for data without any are used with another file too
  values <- read_settings_file(settings, rsv_settings_tool)$values
  values$premium_col <- "none"
  write_settings_file(values, settings, rsv_settings_tool, rsv_settings_version)
  this_year$premium_col <- "none"
  shiny::testServer(reserving_tool_Server, {
    session$setInputs(load_settings = list(datapath = settings, name = "last.txt"))
    do.call(session$setInputs, c(this_year, list(prior_loss_ratio = 70, method_all = "cl")))
    expect_equal(origin_values()$premium[10], 9e6)
    expect_false(any(grepl("of its own", told)))
    #a premium column chosen since takes their place, and the methods stay
    session$setInputs(premium_col = "earned_premium")
    expect_equal(origin_values()$premium, data_premium())
    expect_identical(origin_values()$method[11], "bf")
  })
})

test_that("a loaded file's choices wait for its columns, and not for the choices of another layout", {
  skip_server_on_cran()
  settings <- tempfile(fileext = ".txt")
  on.exit(unlink(settings), add = TRUE)
  data <- simulated_motor_claims[c("accident_year", "development_year", "paid", "incurred", "earned_premium")]
  file <- motor_file(data)
  shiny::testServer(reserving_tool_Server, {
    do.call(session$setInputs, c(file, list(listing_values = "snapshots", prior_loss_ratio = 70, method_all = "cl")))
    session$setInputs(ratio_toggle = list(row = 8, col = 1))
    file.copy(output$save_settings, settings, overwrite = TRUE)
  })
  shiny::testServer(reserving_tool_Server, {
    #the kind of a listing's amounts, which this layout does not read, is another
    do.call(session$setInputs, c(file, list(listing_values = "movements", prior_loss_ratio = 70, method_all = "cl")))
    session$setInputs(load_settings = list(datapath = settings, name = "motor.txt"))
    expect_true(excluded()["2021", "1-2"])
    expect_null(loaded$pending)
  })
  shiny::testServer(reserving_tool_Server, {
    #the page shows the columns of an earlier file until it reports those of the settings
    session$setInputs(load_settings = list(datapath = settings, name = "motor.txt"))
    before <- file
    before$value_col <- "incurred"
    do.call(session$setInputs, c(before, list(prior_loss_ratio = 70, method_all = "cl")))
    expect_equal(sum(excluded()), 0)
    expect_false(is.null(loaded$pending))
    session$setInputs(value_col = "paid")
    expect_true(excluded()["2021", "1-2"])
    expect_false(is.null(loaded_origins()))
  })
})

test_that("the length of a development period follows the data until one is chosen", {
  skip_server_on_cran()
  settings <- tempfile(fileext = ".txt")
  on.exit(unlink(settings), add = TRUE)
  days <- as.Date("2023-01-01") + seq(0, 1090, 5)
  claims <- data.frame(loss_date = rep(days, 3), payment_date = rep(days, 3) + rep(c(20, 150, 400), each = length(days)),
                       paid = 1000 + 300 * sin(seq_len(3 * length(days))))
  claims <- claims[claims$payment_date <= as.Date("2025-12-31"), ]
  path <- tempfile(fileext = ".csv")
  on.exit(unlink(path), add = TRUE)
  utils::write.csv(claims, path, row.names = FALSE)
  listing <- list(data_source = "upload", file1 = list(datapath = path, name = "claims.csv"), data_includes_header = TRUE, sep = ",", dec = ".",
                  quote = "\"", layout = "listing", listing_origin_col = "loss_date", listing_date_col = "payment_date", value_col = "paid",
                  listing_origin_period = "quarter", listing_development_period = "quarter", listing_valuation = "31/12/2025", yield_curve = "4")
  sent <- list()
  local_mocked_bindings(updateSelectInput = function(session, inputId, ..., selected = NULL) sent[[inputId]] <<- selected)
  shiny::testServer(reserving_tool_Server, {
    do.call(session$setInputs, listing)
    expect_identical(sent$period_length, "0.25")
    expect_equal(discounted()$total, discount_reserves(cl(), 0.04, period = 0.25)$total)
    expect_match(output$one_year_table$html, "Next quarter's standard error")
    expect_match(output$uncertainty_stats$html, "Next quarter's standard error")
    #the page's answer is not a choice: another period of the listing sets it again
    session$setInputs(period_length = "0.25")
    session$setInputs(listing_origin_period = "month", listing_development_period = "month")
    expect_identical(sent$period_length, rsv_period_lengths[["month"]])
    session$setInputs(period_length = rsv_period_lengths[["month"]])
    expect_equal(discounted()$period, 1 / 12, tolerance = 1e-9)
    expect_null(discounted()$notes)
    #a length the user chose stays, and is queried
    session$setInputs(period_length = "0.5")
    session$setInputs(listing_origin_period = "quarter", listing_development_period = "quarter")
    expect_identical(sent$period_length, rsv_period_lengths[["month"]])
    expect_equal(discounted()$period, 0.5)
    expect_match(discounted()$notes, "by its data it is a quarter, and the length chosen is a half-year")
    session$setInputs(period_length = "1")
    file.copy(output$save_settings, settings, overwrite = TRUE)
  })
  #and so does that of a settings file, also when the page shows it already
  sent <- list()
  shiny::testServer(reserving_tool_Server, {
    session$setInputs(period_length = "1")
    loaded$period_chosen <- FALSE
    session$setInputs(load_settings = list(datapath = settings, name = "listing.txt"))
    sent <<- list()
    do.call(session$setInputs, listing)
    expect_null(sent$period_length)
    expect_equal(discounted()$period, 1)
  })
})

test_that("origins named as months set the length of a period, which the tool's tables and report name", {
  skip_server_on_cran()
  tri <- outer(1000 + 60 * (1:12 %% 3), cumprod(c(1, 2, 1.5, 1.3, 1.2, 1.1, 1.08, 1.05, 1.03, 1.02, 1.01, 1.005)))
  tri <- tri * (1 + 0.02 * sin(row(tri) * col(tri)))
  tri[row(tri) + col(tri) > 13] <- NA
  path <- tempfile(fileext = ".csv")
  on.exit(unlink(path))
  utils::write.csv(data.frame(origin = paste0("2024-", sprintf("%02d", 1:12)), unname(tri)), path, row.names = FALSE, na = "")
  shiny::testServer(reserving_tool_Server, {
    session$setInputs(data_source = "upload", file1 = list(datapath = path, name = "months.csv"), data_includes_header = TRUE, sep = ",", dec = ".",
                      quote = "\"", layout = "wide", origin_col = "origin", cumulative = "cumulative", yield_curve = "3%", ra_method = "cost of capital",
                      coc_rate = 6, ra_capital = "sii", sii_segment = "1", cd_years = 3)
    expect_identical(horizons()$horizons$horizon[1], "Next month")
    expect_match(output$ra_horizons_table$html, "over the next one only")
    expect_match(output$claims_dev_table$html, "At the end of the month")
    html <- paste(readLines(output$download_report, warn = FALSE), collapse = "\n")
    expect_match(html, "Next month's standard error")
    expect_match(html, "the next month's, the part that can emerge over the next month")
    expect_no_match(html, "One-year standard error|the next year")
    expect_no_match(html, "3%%", fixed = TRUE)
    #the length chosen names them all
    session$setInputs(period_length = "1")
    expect_identical(horizons()$horizons$horizon[1], "One year")
    expect_match(output$one_year_table$html, "One-year standard error")
    expect_match(discounted()$notes, "by its data it is a month, and the length chosen is a year")
  })
})

test_that("the back-test tries the latest 3 and 5 years, and claims inflation says it leaves entered factors out", {
  skip_server_on_cran()
  shiny::testServer(reserving_tool_Server, {
    session$setInputs(data_source = "example", example = "quarterly")
    expect_setequal(backtest()$table$periods[!backtest()$table$selected], c(NA, 12, 20))
    session$setInputs(example = "raa", inflation_past = 0, inflation_future = 0)
    expect_setequal(backtest()$table$periods[!backtest()$table$selected], c(NA, 3, 5))
    expect_no_match(output$inflation_table$html, "The factors entered")
    do.call(session$setInputs, stats::setNames(list(2), factor_id("factor", 1)))
    expect_match(output$inflation_table$html, "The factors entered on the Development tab")
    html <- paste(readLines(output$download_report, warn = FALSE), collapse = "\n")
    expect_match(html, "The factors entered on the Development tab are of nominal claims")
  })
})

test_that("a tail curve with claims inflation is fitted to the factors in today's money", {
  skip_server_on_cran()
  shiny::testServer(reserving_tool_Server, {
    # paid as its curve falls whatever the inflation, which makes the payments grow
    suppressWarnings(session$setInputs(data_source = "example", example = "taylor_ashe", tail_method = "inverse power", tail_from = "1",
                                       tail_periods = 50, inflation_past = 5, inflation_future = 5, tail_payment = "always"))
    expect_match(suppressWarnings(inflation())$notes, "they grow with time")
    expect_match(ui_text(output$inflation_table), "The tail is paid over 50 periods after the triangle's last as its curve falls", fixed = TRUE)
    expect_match(output$inflation_table$html, "alert-warning.*depends mostly on the number of periods")
    expect_no_match(ui_text(output$inflation_table), "close to the chain ladder", fixed = TRUE)
    session$setInputs(tail_payment = "even", tail_payment_periods = 1)
    expected <- inflation_adjusted_chain_ladder(taylor_ashe_triangle, 0.05, 0.05, tail = "inverse power", tail_periods = 50, tail_payments = 1)
    expect_equal(inflation()$total, expected$total)
    expect_no_match(output$inflation_table$html, "alert-warning")
    # and by default in the next period too, with a warning
    suppressWarnings(session$setInputs(tail_payment = "curve"))
    expect_equal(suppressWarnings(inflation())$total, expected$total)
    expect_match(output$inflation_table$html, "alert-warning.*therefore paid in the period after")
    expect_match(ui_text(output$more_stats), "may be too low for the tail", fixed = TRUE)
    # the same inflation in the future as in the past is close to the chain ladder, as the table says
    expect_lt(abs(inflation()$total[["ibnr"]] / cl()$total[["ibnr"]] - 1), 0.03)
    expect_match(ui_text(output$inflation_table), paste("a tail factor of", rsv_ratio(expected$chain_ladder$tail, 4)), fixed = TRUE)
    expect_match(ui_text(output$inflation_table), "paid in the period after the triangle's last", fixed = TRUE)
    # an entered tail is used as it is, and so is the curve without past inflation
    session$setInputs(tail_method = "factor", tail_factor = 1.05)
    expect_equal(inflation()$chain_ladder$tail, 1.05)
    session$setInputs(tail_method = "inverse power", inflation_past = 0)
    expect_equal(inflation()$chain_ladder$tail, cl()$tail)
    # the average cost's tail is the same one
    session$setInputs(example = "quarterly", tail_method = "exponential", inflation_past = 1, tail_payment = "even")
    expect_lt(inflation()$chain_ladder$tail, cl()$tail)
    expect_equal(average_cost()$total[["ibnr"]],
                 average_cost_reserve(data_input()$counts, triangle(), past = 0.01, future = 0.05, tail = inflation()$chain_ladder$tail,
                                      tail_payments = 1)$total[["ibnr"]])
    # every method pays it when the Development tab says, with and without past inflation
    session$setInputs(tail_payment = "curve", yield_curve = "3", period_length = "0.25", payment_timing = "0.5")
    shares <- inflation()$tail_payments
    expect_gt(length(shares), 1)
    expect_equal(average_cost()$tail_payments, shares)
    session$setInputs(inflation_past = 0)
    expect_equal(inflation()$tail_payments, as.vector(reserving_tail_shares(cl())))
    expect_equal(average_cost()$tail_payments, inflation()$tail_payments)
    expect_equal(discounted()$tail_payments, inflation()$tail_payments)
    session$setInputs(tail_payment = "even", tail_payment_periods = 3)
    expect_equal(discounted()$tail_payments, rep(1 / 3, 3))
    expect_match(paste(discounted()$notes, collapse = " "), "paid evenly over the 3 periods")
    expect_match(paste(readLines(output$download_report, warn = FALSE), collapse = "\n"), "paid evenly over 3 periods")
    session$setInputs(tail_payment_periods = 2.5)
    expect_error(discounted(), "a whole number from 1 to 1,000")
  })
})

test_that("large claims left out of a listing are left out of the paid and incurred claims and of their number", {
  d <- data.frame(claim = c("a", "a", "b", "b", "c"), loss = "2024-02-01", date = c("2024-03-01", "2025-03-01", "2024-04-01", "2025-05-01", "2024-06-01"),
                  paid = c(10, 20, 30, 40, 5), incurred = c(200, 0, 60, 20, 10), stringsAsFactors = FALSE)
  build <- function(large, how) {
    rsv_listing_input(d, "paid", "incurred", list(origin = "loss", date = "date", valuation = "2025-12-31", claim = "claim", large_loss = large,
                                                  large_losses = how))
  }
  # claim a is above 100 by its incurred, not by its paid
  left <- build(100, "exclude")
  expect_equal(unname(left$triangle[1, ]), c(35, 75))
  expect_equal(unname(left$incurred[1, ]), c(70, 90))
  expect_equal(unname(left$counts[1, ]), c(2, 2))
  expect_match(left$description, "Claims above 100, paid or incurred, left out: 1 claim.", fixed = TRUE)
  expect_equal(nrow(left$listing$data), 5)
  expect_identical(left$large_text, ", with claims above 100 left out")
  expect_equal(unname(build(100, "cap")$incurred[1, ]), c(170, 190))
  expect_error(build(1, "exclude"), "Every claim is above")
})

test_that("the premium, incurred claims and claim count of a file are not taken for its development or amounts", {
  skip_server_on_cran()
  sent <- list()
  local_mocked_bindings(updateSelectizeInput = function(session, inputId, ..., selected = NULL) sent[[inputId]] <<- selected)
  guess <- function(...) {
    file <- tempfile(fileext = ".csv")
    on.exit(unlink(file))
    writeLines(c(...), file)
    sent <<- list()
    shiny::testServer(reserving_tool_Server, {
      session$setInputs(data_source = "upload", file1 = list(datapath = file, name = "data.csv"), data_includes_header = TRUE, sep = ",", dec = ".")
      expect_false(session$isClosed())
    })
    unlist(sent[c("development_col", "value_col", "incurred_col", "counts_col", "premium_col")])
  }
  # a table with a row per origin: a premium left out of the choices would be its first development period
  for (header in c("year,premium,12,24", "year,premium,Dev 1,Dev 2", "year,premium,reported 12,reported 24", "year,12,24,premium")) {
    expect_identical(guess(header, "2023,100,150,1000", "2024,120,,1100")[["premium_col"]], "premium")
  }
  # a claims listing has no development column
  listing <- guess("claim_id,loss_date,payment_date,paid,incurred", "1,2023-02-01,2023-05-01,10,12", "2,2024-02-01,2024-05-01,10,12")
  expect_identical(unname(listing[c("value_col", "incurred_col")]), c("paid", "incurred"))
  # nor is a date of report that of a payment
  guess("claim_id,report_date,loss_date,transaction_date,paid", "1,2023-03-01,2023-02-01,2023-05-01,10", "2,2024-03-01,2024-02-01,2024-05-01,10")
  expect_identical(unlist(sent[c("listing_origin_col", "listing_date_col")], use.names = FALSE), c("loss_date", "transaction_date"))
  counted <- guess("year,dev,claims_no,paid,premium", "2023,1,5,100,1000", "2023,2,2,50,1000", "2024,1,6,110,1100")
  expect_identical(unname(counted), c("dev", "paid", "none", "claims_no", "premium"))
})

test_that("a settings file with more or less than one value for a choice does not end the session", {
  skip_server_on_cran()
  file <- tempfile(fileext = ".txt")
  on.exit(unlink(file))
  for (value in list(c("1", "2"), character(0), NA_character_)) {
    write_settings_file(list(data_source = "example", example = "motor", periods = value, tail_from = value), file, rsv_settings_tool, rsv_settings_version)
    shiny::testServer(reserving_tool_Server, {
      session$setInputs(data_source = "example", example = "raa")
      session$setInputs(load_settings = list(datapath = file, name = "damaged.txt"))
      session$setInputs(example = "motor")
      expect_false(session$isClosed())
      expect_equal(nrow(cl()$triangle), 12)
    })
  }
})

test_that("the back-test's button leaves a selection that is already the best alone", {
  skip_server_on_cran()
  shiny::testServer(reserving_tool_Server, {
    session$setInputs(data_source = "example", example = "taylor_ashe", average = "volume", periods = "all", tail_method = "none",
                      sigma = "log-linear", backtest_diagonals = 3)
    # link ratios left out until this selection is the best
    for (cell in list(c(1, 1), c(2, 1), c(1, 2), c(3, 1), c(2, 2))) {
      session$setInputs(ratio_toggle = list(row = cell[1], col = cell[2]))
      t <- backtest()$table
      if (t$rank[t$selected] %in% 1) break
    }
    expect_identical(t$rank[t$selected], 1L)
    before <- excluded()
    session$setInputs(backtest_apply = 1)
    expect_gt(sum(before), 0)
    expect_identical(excluded(), before)
  })
})

test_that("the notes beside the figures of the page are in the report and the workbook", {
  skip_server_on_cran()
  skip_if_not_installed("readxl")
  words <- function(x) gsub("\\s+", " ", gsub("<[^>]+>", " ", paste(x, collapse = " ")))
  # claims that all but stop after three periods, but for one late payment: Clark's errors cannot be used
  triangle <- round(outer(1e6 * (1 + 0.05 * (1:10)), cumsum(c(0.62, 0.33, 0.05, rep(0, 7)))))
  triangle[1, 9:10] <- triangle[1, 8] + 30000
  triangle[row(triangle) + col(triangle) > 11] <- NA
  dimnames(triangle) <- list(2001:2010, 1:10)
  path <- tempfile(fileext = ".csv")
  on.exit(unlink(path))
  utils::write.csv(data.frame(origin = rownames(triangle), triangle, check.names = FALSE), path, row.names = FALSE, na = "")
  suppressWarnings(shiny::testServer(reserving_tool_Server, {
    session$setInputs(data_source = "upload", data_includes_header = TRUE, sep = ",", dec = ".", quote = "\"", layout = "wide", origin_col = "origin",
                      cumulative = "cumulative", premium_col = "none", average = "volume", periods = "all", tail_method = "none", sigma = "log-linear",
                      method_all = "cl", decay = 1, prior_loss_ratio = 65, file1 = list(datapath = path, name = "t.csv"), clark_curve = "weibull",
                      clark_method = "ldf", clark_truncation = NA, clark_origins = "accident")
    expect_match(paste(clark()$notes, collapse = " "), "cannot be used")
    for (page in list(output$clark_table$html, readLines(output$download_report, encoding = "UTF-8", warn = FALSE))) {
      expect_match(words(page), "cannot be used")
    }
    notes <- as.data.frame(readxl::read_excel(output$download_excel, "Notes"))
    expect_true(any(notes$sheet == "Clark" & grepl("cannot be used", notes$note)))
  }))
})

test_that("the same claims with another cap or valuation date keep the choices made", {
  skip_server_on_cran()
  set.seed(1)
  n <- 600
  loss <- as.Date("2019-01-01") + sample(0:2190, n, replace = TRUE)
  tx <- data.frame(loss_date = format(loss), payment_date = format(loss + round(stats::rexp(n, 1 / 400))), paid = round(stats::rlnorm(n, 8, 1.2)), claim = seq_len(n),
                   class = rep(c("A", "B"), n / 2))
  path <- tempfile(fileext = ".csv")
  utils::write.csv(tx, path, row.names = FALSE)
  said <- character(0)
  local_mocked_bindings(showNotification = function(ui, ...) said <<- c(said, as.character(ui)))
  shiny::testServer(reserving_tool_Server, {
    session$setInputs(data_source = "upload", file1 = list(datapath = path, name = "listing.csv"), data_includes_header = TRUE, sep = ",", dec = ".", quote = "\"", layout = "listing",
                      listing_origin_col = "loss_date", listing_date_col = "payment_date", value_col = "paid", listing_origin_period = "year", listing_development_period = "year",
                      listing_valuation = "2024-12-31", listing_values = "movements", listing_claim_col = "claim", listing_large_loss = NA, listing_large_losses = "cap",
                      listing_filter_col = "none", prior_loss_ratio = 70, method_all = "cl", periods = "all", average = "volume", tail_method = "none")
    cl()
    session$setInputs(ratio_toggle = list(row = 2, col = 1))
    expect_true(excluded()[2, 1])
    id <- regmatches(output$factor_inputs$html, regexpr("entered_factor_[0-9]+_2", output$factor_inputs$html))
    do.call(session$setInputs, stats::setNames(list(1.9), id))
    expect_equal(unname(entered()$factors[2]), 1.9)
    uncapped <- sum(triangle(), na.rm = TRUE)
    session$setInputs(listing_large_loss = 5000)
    expect_lt(sum(triangle(), na.rm = TRUE), uncapped)
    expect_true(excluded()[2, 1])
    expect_equal(sum(excluded()), 1)
    expect_equal(unname(entered()$factors[2]), 1.9)
    #a year later the choices are with their origins and factors
    session$setInputs(listing_valuation = "2023-12-31")
    expect_true(excluded()[2, 1])
    expect_no_match(paste(said, collapse = " "), "other claims of the file")
    #other claims start again, and the tool says so
    session$setInputs(listing_filter_col = "class", listing_filter_value = "A")
    triangle()
    expect_equal(sum(excluded()), 0)
    expect_match(paste(said, collapse = " "), "other claims of the file")
  })
})

test_that("a valuation within the year is said beside the reserves, and the last origin can count its claims so far only", {
  skip_server_on_cran()
  set.seed(2)
  n <- 6000
  loss <- as.Date("2018-01-01") + floor(stats::runif(n, 0, 365.25 * 8))
  paid <- loss + ceiling(stats::rexp(n, 1 / 365))
  tx <- data.frame(claim = seq_len(n), loss_date = loss, payment_date = paid, paid = 1000)
  path <- tempfile(fileext = ".csv")
  utils::write.csv(tx[tx$payment_date <= as.Date("2025-12-31"), ], path, row.names = FALSE)
  still_to_pay <- 1000 * sum(loss <= as.Date("2025-06-30") & paid > as.Date("2025-06-30"))
  shiny::testServer(reserving_tool_Server, {
    session$setInputs(data_source = "upload", file1 = list(datapath = path, name = "listing.csv"), data_includes_header = TRUE,
                      sep = ",", dec = ".", quote = "\"", layout = "listing", listing_origin_col = "loss_date",
                      listing_date_col = "payment_date", value_col = "paid", incurred_col = "none", listing_origin_period = "year",
                      listing_development_period = "quarter", listing_valuation = "31/12/2025", listing_values = "movements",
                      listing_claim_col = "claim", listing_large_loss = NA, listing_large_losses = "cap", listing_filter_col = "none",
                      average = "volume", periods = "all", tail_method = "none", method_all = "cl", prior_loss_ratio = 70, decay = 1, yield_curve = "3")
    session$flushReact()
    expect_length(part_notes(), 0)
    premium <- stats::setNames(as.list(1e6 + 1:8), vapply(1:8, function(i) origin_id("premium", i), ""))
    do.call(session$setInputs, premium)
    expect_equal(origin_values()$premium, 1e6 + 1:8)

    #back at an earlier date, and forward again with what was typed for the years between
    session$setInputs(listing_valuation = "31/12/2023")
    session$flushReact()
    expect_equal(origin_values()$premium, 1e6 + 1:6)
    session$setInputs(listing_valuation = "30/06/2025")
    session$flushReact()
    expect_equal(origin_values()$premium, 1e6 + 1:8)

    expect_match(part_notes(), "2025 has run for 2 of its 4 development periods. Its ultimate is of the whole period", fixed = TRUE)
    for (id in c("part_ultimates", "part_uncertainty", "part_ifrs17")) expect_match(output[[id]]$html, "claims that are still to happen")
    expect_match(report_settings()$Data$`Part of a period`, "2025 has run for 2 of its 4")
    expect_match(report_settings()$Data$Claims, "as at 2025-06-30")
    expect_gt(sum(results()$ibnr), 1.35 * still_to_pay)
    whole <- results()
    session$setInputs(claims_to_date = TRUE)
    expect_equal(sum(results()$ibnr), still_to_pay, tolerance = 0.12)
    expect_equal(results()$ultimate[8], whole$ultimate[8] / 2)
    expect_equal(results()$premium[8], (1e6 + 8) / 2)
    expect_equal(results()[1:7, ], whole[1:7, ], ignore_attr = TRUE)
    expect_equal(discounted()$total[["reserve"]], sum(results()$ibnr))
    expect_error(valuation(), "compares whole origins")

    #years by year at a date within one
    session$setInputs(claims_to_date = FALSE, listing_development_period = "year")
    session$flushReact()
    expect_match(part_notes(), "the IBNR is too low. Choose development by half year on the Data tab", fixed = TRUE)

    session$setInputs(yield_curve = "2,5")
    expect_error(yield_curve(), "could be one number or two: enter 2.5, or 2, 5 with a space", fixed = TRUE)
  })
})

test_that("payments and estimates on rows of their own are valued at one date", {
  tx <- data.frame(claim = c(1, 1, 2, 2), loss = c("2023-02-01", "2023-02-01", "2024-03-01", "2024-03-01"), date = c("2023-06-30", "2025-02-01", "2024-06-30", "2024-09-30"),
                   paid = c(100, NA, 50, 60), incurred = c(NA, 300, NA, 80))
  listing <- list(origin = "loss", date = "date", claim = "claim", origin_period = "year", development_period = "year")
  x <- rsv_listing_input(tx, "paid", "incurred", listing)
  expect_null(x$incurred_problem)
  expect_identical(dimnames(x$incurred), dimnames(x$triangle))
  expect_equal(x$valued$valuation_date, as.Date("2025-02-01"))
})
