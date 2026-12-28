#the server of the rate change tool, its charts and its report

rch_csv <- function(df, ...) {
  file <- tempfile(fileext = ".csv")
  utils::write.csv(df, file, row.names = FALSE, ...)
  data.frame(name = "book.csv", size = file.size(file), type = "text/csv", datapath = file)
}
rch_upload_inputs <- function(session, file, ...) {
  session$setInputs(source = "upload", header = TRUE, sep = ",", dec = ".", other_units = "share", plan_source = "enter", plan_first = 2020,
                    plan_years = 5, plan_trend = 4, plan_next = 0, sign_status = "draft", file = file, ...)
}
rch_example_inputs <- function(session, ...) {
  session$setInputs(source = "example", other_units = "share", plan_source = "example", plan_trend = 4, plan_next = 3, sign_status = "draft", ...)
}

test_that("the columns of a file are guessed from their names", {
  guess <- function(...) as.list(rch_guess_columns(c(...)))
  g <- guess("Policy No", "Inception Date", "LOB", "Expiring GWP", "Renewal GWP", "Technical Premium", "Prior TIV", "Current TIV",
             "Old Limit", "New Limit", "Expiring Deductible", "Renewing Deductible", "UW")
  expect_identical(unname(unlist(g[c("policy", "renewal_date", "class")])), c("Policy No", "Inception Date", "LOB"))
  expect_identical(unname(unlist(g[c("expiring_premium", "renewing_premium", "technical_premium")])), c("Expiring GWP", "Renewal GWP", "Technical Premium"))
  expect_identical(unname(unlist(g[c("expiring_exposure", "renewing_exposure", "expiring_limit", "renewing_limit")])),
                   c("Prior TIV", "Current TIV", "Old Limit", "New Limit"))
  expect_identical(unname(unlist(g[c("expiring_deductible", "renewing_deductible")])), c("Expiring Deductible", "Renewing Deductible"))
  expect_identical(g$other_change, "")
  #the example's own names are found, each in its place
  own <- rch_guess_columns(names(renewal_book))
  in_book <- setdiff(names(own), c("expiring_share", "renewing_share", "expiring_term", "renewing_term", "currency"))
  expect_identical(unname(own[in_book]), in_book)
  expect_true(all(own[setdiff(names(own), in_book)] == ""))
  more <- guess("Expiring GWP", "Renewing GWP", "Expiring signed line %", "Renewing signed line %", "Expiring term (months)", "Renewing term (months)",
                "Premium CCY", "Market share", "Terms and conditions", "CCY")
  expect_identical(more$expiring_share, "Expiring signed line %")
  expect_identical(more$renewing_share, "Renewing signed line %")
  expect_identical(more$expiring_term, "Expiring term (months)")
  expect_identical(more$renewing_term, "Renewing term (months)")
  expect_identical(more$currency, "CCY")
  expect_identical(more$other_change, "Terms and conditions")
  own <- rch_guess_plan_columns(names(plan_history))
  expect_identical(unname(own), names(own))
})

test_that("numbers are read with their signs, and text that is not a number stops", {
  expect_equal(rch_numbers(c("1,200", "", "n/a", "-", "35"), "x"), c(1200, NA, NA, NA, 35))
  expect_equal(rch_numbers(c("5%", "0.1", "-3 %"), "x", shares = TRUE), c(0.05, 0.1, -0.03))
  expect_equal(rch_numbers(c("5%", "10"), "x", shares = TRUE, percent = TRUE), c(0.05, 0.1))
  expect_equal(rch_numbers(c("1.200,5"), "x", dec = ","), 1200.5)
  expect_error(rch_numbers(c("10", "TBC"), "premium"), "'TBC' in row 2")
  expect_true(rch_looks_percent(c(65, 70), ratio = TRUE))
  expect_false(rch_looks_percent(c(0.65, 1.4), ratio = TRUE))
  expect_true(rch_looks_percent(c(0, 5, -3)))
})

test_that("the example gives the figures of the functions", {
  skip_server_on_cran()
  shiny::testServer(rate_change_tool_Server, {
    rch_example_inputs(session)
    direct <- rate_change(renewal_book, by = "class",
                          terms = list(Property = list(curve = "Y3"), Liability = list(doubling = 0.2),
                                       Cyber = list(severity = "LogNormal", severity_params = c(11, 2))))
    expect_equal(result()$total, direct$total)
    session$setInputs(segment = "class")
    expect_equal(by_segment()$table$rate_change, direct$by$rate_change)
    expect_true("(month)" %in% segments())
    session$setInputs(segment = "(month)")
    expect_identical(by_segment()$table$level[1:2], c("Jan 2026", "Feb 2026"))
    expect_equal(sum(by_segment()$table$assessed), direct$total$assessed)
    expect_equal(plan()$by_class, plan_against_actual(plan_history, 0.04, 0.03)$by_class)
    #a class's method changed by its input
    session$setInputs(segment = "class")
    do.call(session$setInputs, stats::setNames(list("none"), term_id("method", "Liability")))
    expect_lt(result()$total$assessed, direct$total$assessed)
    expect_match(result()$problems$problem, "no way to value it")
    expect_match(output$problems_card$html, "no way to value it", fixed = TRUE)
    do.call(session$setInputs, stats::setNames(list("doubling", NA), c(term_id("method", "Liability"), term_id("doubling", "Liability"))))
    expect_error(result(), "% per doubling of Liability")
  })
})

test_that("an uploaded file with other names, percentages and a decimal text is read", {
  skip_server_on_cran()
  book <- renewal_book
  book$other_change <- ifelse(is.na(book$other_change), "", paste0(100 * book$other_change, "%"))
  names(book) <- sub("^expiring_", "Prior ", sub("^renewing_", "New ", names(book)))
  shiny::testServer(rate_change_tool_Server, {
    rch_upload_inputs(session, rch_csv(book, na = ""))
    expect_identical(columns()[["expiring_premium"]], "Prior premium")
    #an uploaded class is not valued until its method is chosen
    expect_true(all(result()$terms$valued == "Not valued"))
    set <- function(class, ...) {
      v <- list(...)
      do.call(session$setInputs, stats::setNames(v, vapply(names(v), term_id, "", class = class)))
    }
    set("Property", method = "curve", curve = "Y3")
    set("Liability", method = "doubling", doubling = 20)
    set("Cyber", method = "lognormal", meanlog = 11, sdlog = 2)
    direct <- rate_change(renewal_book, terms = list(Property = list(curve = "Y3"), Liability = list(doubling = 0.2),
                                                     Cyber = list(severity = "LogNormal", severity_params = c(11, 2))))
    expect_equal(result()$total, direct$total)
    #one of a pair of columns, and one column twice, are told
    session$setInputs(col_renewing_limit = "")
    expect_error(result(), "limit of both years")
    session$setInputs(col_renewing_limit = "Prior limit")
    expect_error(result(), "chosen twice")
  })
})

test_that("a premium that is not a number stops, and does not pass for a lapse", {
  skip_server_on_cran()
  book <- renewal_book[1:20, ]
  book$renewing_premium <- as.character(book$renewing_premium)
  book$renewing_premium[3] <- "TBC"
  shiny::testServer(rate_change_tool_Server, {
    rch_upload_inputs(session, rch_csv(book, na = ""))
    expect_error(result(), "'TBC' in row 3")
  })
})

test_that("the plan is read as typed in and from a file in percentages", {
  skip_server_on_cran()
  shiny::testServer(rate_change_tool_Server, {
    session$setInputs(source = "upload", plan_source = "enter", plan_first = 2023, plan_years = 4, plan_trend = 4, plan_next = 0, sign_status = "draft")
    expect_error(plan(), "Enter the premium")
    expect_false(has_plan())
    type <- function(i, ...) {
      v <- list(...)
      do.call(session$setInputs, stats::setNames(v, vapply(names(v), year_id, "", i = i)))
    }
    type(1, premium = 100, plan_lr = 60, actual_lr = 70)
    type(2, premium = 200, plan_lr = 60)
    expect_error(plan(), "2024")
    type(2, actual_lr = 60, plan_rate = 5, actual_rate = 2)
    expect_true(has_plan())
    #the empty years at the end are left out
    direct <- plan_against_actual(data.frame(year = 2023:2024, premium = c(100, 200), plan_loss_ratio = 0.6, actual_loss_ratio = c(0.7, 0.6),
                                             plan_rate_change = c(NA, 0.05), actual_rate_change = c(NA, 0.02)), 0.04, 0)
    expect_equal(plan()$by_class, direct$by_class)

    percents <- plan_history
    for (name in setdiff(names(percents), c("year", "class", "premium"))) percents[[name]] <- 100 * percents[[name]]
    session$setInputs(plan_source = "upload", plan_header = TRUE, plan_sep = ",", plan_dec = ".", plan_units = "percent", plan_file = rch_csv(percents))
    expect_equal(plan()$by_class, plan_against_actual(plan_history, 0.04, 0)$by_class)
  })
})

test_that("the settings file brings back the columns, the methods and the plan typed in", {
  skip_server_on_cran()
  file <- rch_csv(renewal_book, na = "")
  saved <- NULL
  shiny::testServer(rate_change_tool_Server, {
    rch_upload_inputs(session, file, col_technical_premium = "")
    v <- list("doubling", 35)
    do.call(session$setInputs, stats::setNames(v, c(term_id("method", "Liability"), term_id("doubling", "Liability"))))
    session$setInputs(plan_premium_1 = 500, plan_plan_lr_1 = 61)
    saved <<- settings_values()
    kept <- output$save_settings
    expect_true(file.exists(kept))
    saved$path <<- tempfile(fileext = ".txt")
    file.copy(kept, saved$path)
  })
  expect_equal(saved$term_doubling[match("Liability", saved$term_class)], 35)
  shiny::testServer(rate_change_tool_Server, {
    #loaded before the file: the columns wait for it, and a method whose box is not on the page gives way
    rch_upload_inputs(session, NULL)
    do.call(session$setInputs, stats::setNames(list(12), term_id("doubling", "Liability")))
    session$setInputs(load_settings = data.frame(name = "s.txt", size = 1, type = "text/plain", datapath = saved$path))
    session$setInputs(file = file)
    expect_identical(columns(), saved$columns)
    expect_equal(term_values("Liability")$doubling, 35)
    expect_identical(term_values("Liability")$method, "doubling")
    expect_equal(plan_value("premium", 1), 500)
    expect_equal(plan_value("plan_lr", 1), 61)
  })
})

test_that("the downloads hold every policy, the workbook its sheets, and the report its sections", {
  skip_server_on_cran()
  shiny::testServer(rate_change_tool_Server, {
    rch_example_inputs(session, segment = "underwriter", adequacy_segment = "region")
    policies <- utils::read.csv(output$download_policies)
    expect_equal(nrow(policies), 600)
    expect_equal(sum(policies$as_if_premium, na.rm = TRUE), result()$total$as_if_premium)
    expect_equal(nrow(utils::read.csv(output$download_plan)), nrow(plan_history))
    if (requireNamespace("readxl", quietly = TRUE)) {
      expect_true(all(c("Summary", "Steps", "By underwriter", "By region", "Policies", "Basis", "Plan by year") %in% readxl::excel_sheets(output$download_excel)))
    }
    html <- paste(readLines(output$download_report, warn = FALSE, encoding = "UTF-8"), collapse = "\n")
    for (text in c("Rate Monitoring Report", "What changed", "Price adequacy", "Plan against actual", "By underwriter", "exposure curve", "Sign-off")) {
      expect_match(html, text, fixed = TRUE)
    }
  })
})

test_that("a column of the file with a name of the tool's results is kept in the download", {
  skip_server_on_cran()
  book <- renewal_book[1:30, ]
  book$status <- "bound"
  shiny::testServer(rate_change_tool_Server, {
    rch_upload_inputs(session, rch_csv(book, na = ""))
    out <- utils::read.csv(output$download_policies)
    expect_true(all(out$status == "bound"))
    expect_true("status.1" %in% names(out))
  })
})

test_that("the report without a plan, or with the plan alone, has what there is", {
  skip_server_on_cran()
  shiny::testServer(rate_change_tool_Server, {
    session$setInputs(source = "upload", plan_source = "enter", plan_first = 2020, plan_years = 5, plan_trend = 4, plan_next = 0, sign_status = "draft")
    expect_error(output$download_report, "Load the renewals or enter a plan")
    session$setInputs(plan_source = "example")
    html <- paste(readLines(output$download_plan_report, warn = FALSE), collapse = "\n")
    expect_match(html, "Actual less plan", fixed = TRUE)
    expect_no_match(html, "What changed", fixed = TRUE)
  })
})

test_that("the charts draw small and one-sided books", {
  grDevices::pdf(NULL)
  on.exit(grDevices::dev.off())
  r <- rate_change(data.frame(expiring_premium = c(100, 100), renewing_premium = c(100, 100), technical_premium = c(100, 100)))
  t <- rate_change_by(r$policies, c("a", "b"), "x")
  for (chart in list(rch_steps_chart(r$total), rch_spread_chart(r$policies), rch_segment_chart(t, "x"), rch_adequacy_chart(t, "x"), rch_scatter_chart(r$policies))) {
    expect_true(all(is.finite(c(chart$xlim, chart$ylim))))
    expect_true(diff(chart$xlim) > 0 && diff(chart$ylim) > 0)
  }
  #every renewed policy is in a band, the extreme ones in the end bands
  p <- data.frame(rate_change = c(-0.9, -0.4, 0, 0.399, 0.4, 7, NA))
  expect_equal(sum(rch_spread_chart(p)$layers[[1]]$y1), 6)
})

test_that("a sign-off follows the settings, and not what the figures are shown by", {
  skip_server_on_cran()
  shiny::testServer(rate_change_tool_Server, {
    rch_example_inputs(session, segment = "class")
    session$setInputs(sign_status = "reviewed")
    expect_length(sign_off$report()$changed, 0)
    session$setInputs(segment = "region")
    expect_length(sign_off$report()$changed, 0)
    session$setInputs(plan_trend = 6)
    expect_identical(sign_off$report()$changed, "the settings")
  })
})

test_that("the preview of the data shows large numbers in full", {
  html <- as.character(netsimr_data_preview(data.frame(a = c(4900000, 1e5, 0.25, NA), b = 1:4)))
  for (x in c("4900000", "100000", "0.25")) expect_match(html, paste0(">", x, "<"), fixed = TRUE)
  expect_no_match(html, "e+0", fixed = TRUE)
})

test_that("a column set to None stays None when the file is read again", {
  skip_server_on_cran()
  book <- renewal_book
  book$other_change <- ifelse(is.na(book$other_change), NA, 0.5 * sign(book$other_change))
  shiny::testServer(rate_change_tool_Server, {
    rch_upload_inputs(session, rch_csv(book, na = ""))
    session$setInputs(col_technical_premium = "", col_expiring_limit = "", col_renewing_limit = "", col_expiring_deductible = "",
                      col_renewing_deductible = "", other_units = "percent")
    before <- result()$total
    expect_equal(before$assessed, 489)
    session$setInputs(file = rch_csv(book, na = ""))
    expect_equal(result()$total, before)
    expect_identical(columns()[["technical_premium"]], "")
    #a file with a likely column of another name is new: its column is guessed
    names(book) <- sub("technical_premium", "Benchmark premium", names(book))
    session$setInputs(file = rch_csv(book, na = ""))
    expect_identical(columns()[["technical_premium"]], "Benchmark premium")
    expect_identical(columns()[["expiring_limit"]], "")
  })
})

test_that("a settings file's columns outlast another reading of the file", {
  skip_server_on_cran()
  book <- renewal_book
  file <- tempfile(fileext = ".csv")
  utils::write.csv2(book, file, row.names = FALSE, na = "")
  file <- data.frame(name = "book.csv", size = 1, type = "text/csv", datapath = file)
  kept <- tempfile(fileext = ".txt")
  before <- NULL
  shiny::testServer(rate_change_tool_Server, {
    rch_upload_inputs(session, NULL)
    session$setInputs(sep = ";", dec = ",", file = file)
    session$setInputs(col_technical_premium = "", col_expiring_deductible = "", col_renewing_deductible = "")
    before <<- result()$total$rate_change
    file.copy(output$save_settings, kept)
  })
  shiny::testServer(rate_change_tool_Server, {
    rch_upload_inputs(session, NULL)
    session$setInputs(sep = ";", file = file)
    session$setInputs(load_settings = data.frame(name = "s.txt", size = 1, type = "text/plain", datapath = kept))
    #the page then reports the decimal mark, and the file is read again
    session$setInputs(dec = ",")
    expect_identical(columns()[["technical_premium"]], "")
    expect_equal(result()$total$rate_change, before)
  })
})

test_that("the choice of how shares are written is kept for its column, else guessed", {
  skip_server_on_cran()
  sent <- list()
  shiny::testServer(function(input, output, session) {
    units <- rch_unit_choice(input, session, "units", function() "x")
  }, {
    session$setInputs(units = "share")
    session$sendInputMessage <- function(inputId, message) sent[[length(sent) + 1]] <<- message$value
    units$guess("y", TRUE)
    expect_identical(sent, list("percent"))
    session$setInputs(units = "percent")
    #the user says otherwise, for the column x chosen now
    session$setInputs(units = "share")
    units$guess("x", TRUE)
    expect_length(sent, 1)
    #a settings file's, for its column only
    units$hold("z", "share")
    units$guess("z", TRUE)
    expect_length(sent, 1)
    units$guess("y", TRUE)
    expect_length(sent, 2)
  })
})

test_that("the plan file's columns are kept too, and mixed units are told", {
  skip_server_on_cran()
  mixed <- plan_history
  for (name in c("plan_loss_ratio", "actual_loss_ratio")) mixed[[name]] <- 100 * mixed[[name]]
  shiny::testServer(rate_change_tool_Server, {
    session$setInputs(source = "upload", plan_source = "upload", plan_trend = 4, plan_next = 0, sign_status = "draft", plan_header = TRUE,
                      plan_sep = ",", plan_dec = ".", plan_units = "percent", plan_file = rch_csv(mixed))
    #loss ratios of 65 with rate changes of 0.05
    expect_match(plan_note(), "look like shares, and the loss ratios like percentages")
    expect_match(output$plan_stats$html, "Write both in the same way", fixed = TRUE)
    expect_match(paste(readLines(output$download_plan_report, warn = FALSE), collapse = " "), "Write both in the same way", fixed = TRUE)
    session$setInputs(plan_col_class = "", plan_col_actual_rate = "")
    session$setInputs(plan_file = rch_csv(mixed))
    expect_identical(unname(plan_selects$chosen(plan_data())[c("class", "actual_rate_change")]), c("", ""))
  })
  expect_null(rch_mixed_units(plan_history, FALSE))
  expect_null(rch_mixed_units(plan_history, TRUE))
  #loss ratios of 0.65 with rate changes of 5: the error of a fall of 5 says why
  mixed <- plan_history
  for (name in c("plan_rate_change", "actual_rate_change")) mixed[[name]] <- 100 * mixed[[name]]
  shiny::testServer(rate_change_tool_Server, {
    session$setInputs(source = "upload", plan_source = "upload", plan_trend = 4, plan_next = 0, sign_status = "draft", plan_header = TRUE,
                      plan_sep = ",", plan_dec = ".", plan_units = "share", plan_file = rch_csv(mixed))
    expect_error(plan(), "look like percentages, and the loss ratios like shares")
  })
})

test_that("a typed plan's values stay with their year", {
  skip_server_on_cran()
  kept <- tempfile(fileext = ".txt")
  shiny::testServer(rate_change_tool_Server, {
    rch_upload_inputs(session, NULL)
    session$setInputs(plan_premium_1 = 100, plan_plan_lr_1 = 60, plan_actual_lr_1 = 70, plan_premium_2 = 200, plan_plan_lr_2 = 50, plan_actual_lr_2 = 55)
    before <- plan()$by_year
    expect_equal(before$year, 2020:2021)
    session$setInputs(plan_first = 2019)
    expect_equal(plan()$by_year, before)
    expect_equal(plan_value("premium", 2), 100)
    expect_true(is.na(plan_value("premium", 1)))
    #the boxes drawn again report what they show, and a year typed in is added
    session$setInputs(plan_premium_1 = NA_real_, plan_plan_lr_1 = NA_real_, plan_actual_lr_1 = NA_real_, plan_premium_2 = 100, plan_plan_lr_2 = 60,
                      plan_actual_lr_2 = 70, plan_premium_3 = 200, plan_plan_lr_3 = 50, plan_actual_lr_3 = 55)
    expect_equal(plan()$by_year, before)
    session$setInputs(plan_premium_1 = 90, plan_plan_lr_1 = 61, plan_actual_lr_1 = 62)
    expect_equal(plan()$by_year$premium, c(90, 100, 200))
    #a year half typed changes nothing, and years off the table come back
    session$setInputs(plan_first = 20)
    session$setInputs(plan_first = 2021)
    expect_equal(plan()$by_year$premium, 200)
    session$setInputs(plan_first = 2019)
    expect_equal(plan()$by_year$premium, c(90, 100, 200))
    file.copy(output$save_settings, kept)
  })
  #a settings file's plan replaces the one there, whose boxes may not be on the page
  shiny::testServer(rate_change_tool_Server, {
    rch_upload_inputs(session, NULL)
    session$setInputs(plan_premium_1 = 7, plan_premium_4 = 8)
    session$setInputs(load_settings = data.frame(name = "s.txt", size = 1, type = "text/plain", datapath = kept))
    session$setInputs(plan_first = 2019)
    expect_equal(plan()$by_year$year, 2019:2021)
    expect_equal(plan()$by_year$premium, c(90, 100, 200))
    expect_true(is.na(plan_value("premium", 4)))
  })
})

test_that("the figures by class use the classes that the methods are for", {
  skip_server_on_cran()
  book <- renewal_book
  book$class[1:300] <- paste0(book$class[1:300], " ")
  book$class[1:20] <- ""
  shiny::testServer(rate_change_tool_Server, {
    rch_upload_inputs(session, rch_csv(book, na = ""), segment = "class")
    expect_identical(by_segment()$table$level, c("Cyber", "Liability", "Property", "(no class)"))
    expect_setequal(by_segment()$table$level, classes())
  })
})

test_that("a column called Renewal month is shown beside the month of the date", {
  skip_server_on_cran()
  book <- renewal_book
  book$`Renewal month` <- rep(c("First half", "Second half"), 300)
  shiny::testServer(rate_change_tool_Server, {
    rch_upload_inputs(session, rch_csv(book, na = ""))
    expect_identical(anyDuplicated(names(segments())), 0L)
    html <- paste(readLines(output$download_report, warn = FALSE), collapse = "\n")
    expect_match(html, "Second half", fixed = TRUE)
    expect_match(html, "Jan 2026", fixed = TRUE)
  })
})

test_that("the report of new business alone has its price adequacy", {
  skip_server_on_cran()
  book <- renewal_book[!is.na(renewal_book$renewing_premium), ]
  book$expiring_premium <- NA
  shiny::testServer(rate_change_tool_Server, {
    rch_upload_inputs(session, rch_csv(book, na = ""))
    html <- paste(readLines(output$download_report, warn = FALSE), collapse = "\n")
    expect_match(html, "Written below technical", fixed = TRUE)
    expect_match(html, netsimr_percent(priced()$total$adequacy), fixed = TRUE)
    expect_match(html, "so there is no rate change", fixed = TRUE)
    expect_no_match(html, "From the expiring to the renewing premium", fixed = TRUE)
  })
})

test_that("columns that only look like the tool's are not guessed", {
  guess <- function(...) as.list(rch_guess_columns(c(...)))
  #a client's country is no change of terms, a model year no technical premium, a premium's change no premium
  g <- guess("Policyholder", "Policy Type", "Policy Number", "Client Country", "Limit Change", "Model Year", "Target Loss Ratio", "Last Updated",
             "Expiry Date", "Inception Date", "Renewal Premium Change", "Expiring Premium", "Renewal Premium", "Product Code")
  expect_identical(g$other_change, "")
  expect_identical(g$technical_premium, "")
  expect_identical(unlist(g[c("policy", "renewal_date", "expiring_premium", "renewing_premium")], use.names = FALSE),
                   c("Policy Number", "Inception Date", "Expiring Premium", "Renewal Premium"))
  expect_identical(guess("T&C change")$other_change, "T&C change")
  expect_identical(guess("Expiring Technical Premium", "Renewing Technical Premium")$technical_premium, "Renewing Technical Premium")
  #names without spaces
  g <- guess("ExpiringPremium", "RenewalPremium", "ExpiringTIV", "RenewalTIV", "LoB")
  expect_identical(unlist(g[c("expiring_exposure", "renewing_exposure", "class")], use.names = FALSE), c("ExpiringTIV", "RenewalTIV", "LoB"))
  #names by year
  g <- guess("GWP 2026", "GWP 2025", "TIV 2026", "TIV 2025", "Rate 2024")
  expect_identical(unlist(g[c("expiring_premium", "renewing_premium", "expiring_exposure", "renewing_exposure")], use.names = FALSE),
                   c("GWP 2025", "GWP 2026", "TIV 2025", "TIV 2026"))
  expect_identical(guess("Expiring premium", "Renewal premium", "TIV 2025", "TIV 2026")$renewing_exposure, "TIV 2026")
  #a name that is not quite right is taken when there is no better one
  g <- guess("Premium before change", "Premium after change", "Bound date")
  expect_identical(unlist(g[c("expiring_premium", "renewing_premium", "renewal_date")], use.names = FALSE),
                   c("Premium before change", "Premium after change", "Bound date"))
  g <- as.list(rch_guess_plan_columns(c("YOA", "Plan premium", "EPI", "Budget GLR", "Incurred GLR", "Ultimate GLR")))
  expect_identical(unlist(g[c("premium", "plan_loss_ratio", "actual_loss_ratio")], use.names = FALSE), c("EPI", "Budget GLR", "Ultimate GLR"))
})

test_that("a policy is in the band of its rate change, whatever floating point does to it", {
  bands <- function(x) {
    l <- rch_spread_chart(data.frame(rate_change = x))$layers[[1]]
    stats::setNames(l$y1, round(l$x0, 3))[l$y1 > 0]
  }
  premium <- 100 * 1:50
  expect_equal(bands(c(-0.2, 0.3, premium * 1.075 / premium - 1)), c(`-0.2` = 1, `0.075` = 50, `0.275` = 1))
  #a book whose rates are all up by more than 40%: the last band ends at 40%, as the note says
  expect_equal(bands(c(0.6, 0.8, 2)), c(`0.375` = 3))
  #a rate that did not change is not a fall
  expect_identical(rch_worst(data.frame(rate_change = c(-1e-16, -0.01, -0.01), adequacy = c(0.9, 0.9, 1))), c(FALSE, TRUE, FALSE))
})

test_that("the months are read from dates with a midnight and from firsts of the month", {
  expect_identical(levels(rch_months(c("2026-02-15 00:00:00", "2026-03-15 00:00:00", ""))), c("Feb 2026", "Mar 2026"))
  #renewals on the first of the month, with the month first: not 4 and 7 January
  expect_identical(as.character(rch_months(c("04/01/2026", "07/01/2026", "1/1/2026"))), c("Apr 2026", "Jul 2026", "Jan 2026"))
  expect_identical(as.character(rch_months(c("01/04/2026", "01/07/2026"))), c("Apr 2026", "Jul 2026"))
  expect_identical(as.character(rch_months(c("04/01/2026", "07/01/2026"))), c("Jan 2026", "Jan 2026"))
  expect_identical(as.character(rch_months(c("04/01/2026", "15/01/2026"))), c("Jan 2026", "Jan 2026"))
  expect_error(rch_months(c("TBC", "2026-01-01"), "Start"), "The column 'Start' is not dates")
})

test_that("an unlimited cover is read as one", {
  book <- data.frame(expiring_premium = c(100, 100, 100), renewing_premium = c(110, 110, 110),
                     expiring_limit = c("Unlimited", "1,000", "2000"), renewing_limit = c("unlimited", "No limit", "2000"))
  r <- rate_change(rch_renewals(book, stats::setNames(nm = names(book))))
  expect_equal(r$policies$rate_change, c(0.1, NA, 0.1))
  expect_match(r$problems$problem, "no way to value it")
  expect_error(rch_numbers("unlimited", "premium"), "not a number")
})

test_that("rows that are not a policy each are told", {
  skip_server_on_cran()
  book <- data.frame(expiring_premium = c(100, 200, 300, NA), renewing_premium = c(110, 190, NA, 320))
  expect_null(rch_rows_note(book))
  expect_null(rch_rows_note(book, c("a", "b", "c", NA)))
  note <- rch_rows_note(book, c("a", "a", "c", "c "))
  expect_match(note[1], "2 policy numbers are on more than one row, such as 'a'")
  expect_match(note[2], "1 of them has the expiring premium on one row .* such as 'c'")
  #a policy split in two, whose second part counts as new
  note <- rch_rows_note(data.frame(expiring_premium = c(100, NA, 80), renewing_premium = c(60, 50, 85)), c("p", "p", "q"))
  expect_match(note[2], "both premiums on one row and only one of them on another, such as 'p'")
  note <- rch_rows_note(rbind(book, data.frame(expiring_premium = 600, renewing_premium = 620)), c("a", "b", "c", "d", "Total"))
  expect_match(note, "Row 5 of the data has the total of the others")
  expect_identical(claims_listing_ids(c(100000, 2e6, NA)), c("100000", "2000000", NA))
  shiny::testServer(rate_change_tool_Server, {
    twice <- renewal_book[c(1:20, 1), ]
    rch_upload_inputs(session, rch_csv(twice, na = ""))
    expect_match(output$renewals_stats$html, "1 policy number is on more than one row", fixed = TRUE)
    expect_match(paste(readLines(output$download_report, warn = FALSE), collapse = " "), "1 policy number is on more than one row", fixed = TRUE)
  })
})

test_that("the figures by a column name its blank values, and the report keeps the column's name", {
  skip_server_on_cran()
  book <- renewal_book
  names(book)[names(book) == "underwriter"] <- "UW"
  book$UW[1:100] <- ""
  shiny::testServer(rate_change_tool_Server, {
    rch_upload_inputs(session, rch_csv(book, na = ""), segment = "UW")
    expect_true("Missing" %in% by_segment()$table$level)
    expect_true(all(nzchar(by_segment()$table$level)))
    expect_match(paste(readLines(output$download_report, warn = FALSE), collapse = " "), "By UW", fixed = TRUE)
  })
})

test_that("a chart that cannot draw every value draws the largest and says so", {
  skip_server_on_cran()
  book <- renewal_book
  book$broker <- sprintf("Broker %02d", rep(1:50, 12))
  book$expiring_premium[book$broker == "Broker 50"] <- 1e7
  shiny::testServer(rate_change_tool_Server, {
    rch_upload_inputs(session, rch_csv(book, na = ""), segment = "broker", adequacy_segment = "broker")
    expect_match(output$segment_table$html, "The chart shows the 40 with the most premium, of 50.", fixed = TRUE)
    expect_match(output$adequacy_table$html, "The chart shows the 40 with the most premium, of 50.", fixed = TRUE)
    session$setInputs(segment = "class")
    expect_no_match(output$segment_table$html, "The chart shows", fixed = TRUE)
  })
  table <- data.frame(level = letters[1:5], premium = c(3, 1, 5, 2, 4))
  expect_identical(rch_largest_rows(table, table$premium, 3)$level, c("a", "c", "e"))
})

test_that("a small book can be shown by its class", {
  book <- data.frame(class = letters[1:4], expiring_premium = 1:4, renewing_premium = 2:5)
  expect_identical(rch_segments(book, rch_guess_columns(names(book))), "class")
  expect_identical(rch_segments(book[1, ], rch_guess_columns(names(book))), character(0))
  expect_identical(rch_segments(book[-1], rch_guess_columns(names(book)[-1])), character(0))
})

test_that("other changes written as factors can be read as such, and changes near 1 are told", {
  skip_server_on_cran()
  expect_match(rch_factor_note(c("1.05", "0.97", "", "1"), ".", "percent"), "from 0.97 to 1.05, and are read as percentages")
  expect_null(rch_factor_note(c("1.05", "0.97"), ".", "factor"))
  for (x in list(c(5, -3), c(1, 1.5, 2), c(0.05, -0.03), c(1, 0), NA)) expect_null(rch_factor_note(x, ".", "percent"))
  book <- renewal_book
  book$other_change <- 1 + ifelse(is.na(book$other_change), 0, book$other_change)
  shiny::testServer(rate_change_tool_Server, {
    session$sendInputMessage <- function(inputId, message) if (inputId == "other_units") sent <<- message$value
    sent <- NULL
    rch_upload_inputs(session, rch_csv(book, na = ""))
    #percentages of 1% look the same, so the guess stays
    expect_identical(sent, "percent")
    session$setInputs(other_units = "percent")
    expect_match(output$renewals_stats$html, "If they are factors", fixed = TRUE)
    session$setInputs(other_units = "factor")
    expect_no_match(output$renewals_stats$html, "If they are factors", fixed = TRUE)
    direct <- rate_change(renewal_book)
    expect_equal(result()$total$rate_change, direct$total$rate_change)
    expect_equal(result()$total$other_effect, direct$total$other_effect)
  })
})

test_that("the steps in amounts have their signs, also in millions", {
  steps <- function(...) rch_steps_cells(rate_change(data.frame(...))$total)$Amount
  expect_identical(steps(expiring_premium = 1.5, renewing_premium = 1.8), c("1.50", "0.00", "0.00", "0.00", "0.00", "+0.30", "1.80"))
  expect_identical(steps(expiring_premium = 1500, renewing_premium = 1400)[6], "-100")
})

test_that("shares, terms and currencies are read, converted, saved and loaded back", {
  skip_server_on_cran()
  set.seed(1)
  book <- renewal_book[1:120, setdiff(names(renewal_book), c("expiring_limit", "renewing_limit", "expiring_deductible", "renewing_deductible"))]
  book$expiring_share <- "50%"
  book$renewing_share <- ifelse(seq_len(120) %% 2 == 0, "25%", "50%")
  book$expiring_term <- 12
  book$renewing_term <- 12
  book$currency <- rep(c("GBP", "EUR", "GBP"), 40)
  file <- rch_csv(book, na = "")
  numbers <- transform(book, expiring_share = 0.5, renewing_share = ifelse(seq_len(120) %% 2 == 0, 0.25, 0.5))
  direct <- rate_change(numbers, exchange_rates = c(GBP = 1, EUR = 0.85))
  saved <- NULL
  shiny::testServer(rate_change_tool_Server, {
    rch_upload_inputs(session, file)
    expect_error(result(), "exchange rate of EUR")
    expect_match(output$exchange_inputs$html, "1 EUR is")
    #(the page reports the box of the most frequent, which shows 1)
    do.call(session$setInputs, stats::setNames(list(1, 0.85), c(rch_exchange_id("GBP"), rch_exchange_id("EUR"))))
    expect_equal(result()$total, direct$total)
    expect_match(output$steps_table$html, "Share and term")
    expect_true("currency" %in% segments())
    #each policy's amounts give its rate change: those worked out are in the currency of the results, and so named
    policies <- utils::read.csv(output$download_policies)
    expect_equal(policies$renewing_premium_converted, book$renewing_premium * ifelse(book$currency == "EUR", 0.85, 1))
    expect_equal(policies$renewing_premium_converted / policies$as_if_premium_converted - 1, policies$rate_change)
    expect_false(any(c("as_if_premium", "share_effect") %in% names(policies)))
    report <- paste(readLines(output$download_report, warn = FALSE, encoding = "UTF-8"), collapse = " ")
    expect_match(report, "Exchange rates")
    saved <<- settings_values()
    session$setInputs(col_renewing_share = "")
    expect_error(result(), "share of both years")
  })
  path <- tempfile(fileext = ".txt")
  on.exit(unlink(path), add = TRUE)
  write_settings_file(saved, path, rch_settings_tool, rch_settings_version)
  shiny::testServer(rate_change_tool_Server, {
    rch_upload_inputs(session, file)
    session$setInputs(load_settings = list(datapath = path, name = "s.txt"))
    expect_equal(result()$total, direct$total)
  })
  # a file of before the choice does not take the columns, whose figures it had without them
  saved$columns <- saved$columns[!names(saved$columns) %in% c("expiring_share", "renewing_share", "expiring_term", "renewing_term", "currency")]
  write_settings_file(saved[!startsWith(names(saved), "exchange_")], path, rch_settings_tool, rch_settings_version)
  shiny::testServer(rate_change_tool_Server, {
    rch_upload_inputs(session, file)
    session$setInputs(load_settings = list(datapath = path, name = "s.txt"))
    expect_identical(columns()[["currency"]], "")
    expect_equal(result()$total, rate_change(book[!grepl("share|term|currency", names(book))])$total)
  })
})

test_that("the rate index is on the page, in the report and in the workbook", {
  skip_server_on_cran()
  shiny::testServer(rate_change_tool_Server, {
    session$setInputs(source = "upload", plan_source = "example", plan_trend = 4, plan_next = 0, sign_status = "draft")
    expect_equal(index(), rate_index(plan_history, trend = 0.04))
    expect_match(output$index_table$html, "After the claims trend, total")
    expect_match(paste(readLines(output$download_plan_report, warn = FALSE, encoding = "UTF-8"), collapse = " "), "The index by year")
  })
  one <- rate_index(plan_history[plan_history$class == "Cyber", ], trend = 0.04)
  expect_named(rch_index_cells(one), c("Underwriting year", "Rate change", "Index", "Planned", "After the claims trend", "Factor to the latest year"))
  factors <- as.numeric(rch_index_cells(one)[["Factor to the latest year"]])
  expect_equal(factors, one$index[nrow(one)] / one$index, tolerance = 1e-3)
  expect_equal(factors[length(factors)], 1)
  chart <- rch_index_chart(one)
  expect_identical(vapply(chart$legend, `[[`, "", "label"), c("Planned", "After the claims trend", "Rates"))
  expect_true(chart$ylim[1] > 0)
  several <- rch_index_chart(rate_index(plan_history))
  expect_identical(vapply(several$legend, `[[`, "", "label"), c("Property", "Liability", "Cyber", "Total"))
})

test_that("a file of plans without the rate changes is read, and its own errors are told", {
  skip_server_on_cran()
  book <- plan_history[plan_history$class == "Cyber", c("year", "premium", "plan_loss_ratio", "actual_loss_ratio")]
  expect_null(rch_mixed_units(book, FALSE))
  shiny::testServer(rate_change_tool_Server, {
    session$setInputs(source = "upload", plan_source = "upload", plan_trend = 4, plan_next = 0, sign_status = "draft", plan_header = TRUE,
                      plan_sep = ",", plan_dec = ".", plan_units = "share", plan_file = rch_csv(book))
    expect_match(output$plan_stats$html, "Actual less plan", fixed = TRUE)
    expect_equal(plan()$by_class, plan_against_actual(book, 0.04, 0)$by_class)
    session$setInputs(plan_file = rch_csv(book[-2, ]))
    expect_error(plan(), "must follow each other")
  })
})

test_that("a book without a column to show it by has its workbook", {
  skip_server_on_cran()
  skip_if_not_installed("readxl")
  shiny::testServer(rate_change_tool_Server, {
    rch_upload_inputs(session, rch_csv(data.frame(expiring_premium = c(100, 200), renewing_premium = c(110, 190))))
    expect_length(segments(), 0)
    expect_identical(readxl::excel_sheets(output$download_excel), c("Summary", "Steps", "Policies", "Basis"))
  })
})

test_that("a currency has no rate of 1 of its own when another has a rate already", {
  skip_server_on_cran()
  book <- function(currency) rch_csv(data.frame(expiring_premium = 100, renewing_premium = 110, currency = currency))
  shiny::testServer(rate_change_tool_Server, {
    rch_upload_inputs(session, book(c("GBP", "GBP", "USD")))
    expect_equal(exchange_value("GBP"), 1)
    do.call(session$setInputs, stats::setNames(list(1, 0.75), c(rch_exchange_id("GBP"), rch_exchange_id("USD"))))
    expect_equal(result()$total$expiring_premium, 275)
    #a file with most in a third currency: its rate is asked for, not taken as that of the pound
    session$setInputs(file = book(c("EUR", "EUR", "GBP")))
    expect_error(result(), "Enter the exchange rate of EUR")
    do.call(session$setInputs, stats::setNames(list(0.85), rch_exchange_id("EUR")))
    expect_equal(result()$total$expiring_premium, 270)
  })
})

test_that("the policies without a class have its name in the largest changes too", {
  skip_server_on_cran()
  book <- renewal_book[1:60, ]
  high <- which(!is.na(book$expiring_premium) & !is.na(book$renewing_premium))[1]
  book$class[high] <- NA
  book$renewing_premium[high] <- 1e9
  book[c("renewing_limit", "renewing_deductible")] <- book[c("expiring_limit", "expiring_deductible")]
  shiny::testServer(rate_change_tool_Server, {
    rch_upload_inputs(session, rch_csv(book))
    expect_match(output$largest$html, "(no class)", fixed = TRUE)
  })
})

test_that("an index is not taken for a rate change, nor a share for premiums of the whole policy", {
  expect_identical(rch_guess_plan_columns(c("Year", "Rate index", "Exposure rate", "Rate change"))[["actual_rate_change"]], "Rate change")
  expect_identical(rch_guess_plan_columns(c("Year", "Rate index"))[["actual_rate_change"]], "")
  shares <- c("Expiring signed line", "Renewing signed line")
  expect_identical(unname(rch_guess_columns(c("Expiring GWP", "Renewing GWP", shares))[c("expiring_share", "renewing_share")]), shares)
  whole <- rch_guess_columns(c("Expiring GWP (100%)", "Renewing GWP (100%)", shares))
  expect_identical(unname(whole[c("expiring_premium", "expiring_share", "renewing_share")]), c("Expiring GWP (100%)", "", ""))
})

test_that("the shares of the two years written in two ways are refused, not taken for a fall of 99%", {
  columns <- c(expiring_premium = "Exp", renewing_premium = "Ren", expiring_share = "Exp line", renewing_share = "Ren line")
  book <- function(old, new) data.frame(Exp = c(100, 200, 300), Ren = c(110, 210, 330), `Exp line` = old, `Ren line` = new, check.names = FALSE)
  expect_error(rch_renewals(book(c("50%", "40%", "10%"), c(50, 45, 10)), columns), "'Exp line' and 'Ren line' look written in two ways")
  expect_error(rch_renewals(book(c(50, 40, 10), c(0.5, 0.45, 0.1)), columns), "in the same way")
  same <- rch_renewals(book(c("50%", "40%", "10%"), c("50%", "45%", "10%")), columns)
  expect_equal(rate_change(same)$total$rate_change, rate_change(rch_renewals(book(c(50, 40, 10), c(50, 45, 10)), columns))$total$rate_change)
  #one policy that starts from a line of almost nothing is no such mistake
  expect_no_error(rch_renewals(book(c(0.01, 0.4, 0.1), c(0.5, 0.45, 0.1)), columns))
})

test_that("a column of currencies named after the premium is found, and one not chosen is told", {
  premiums <- c("Expiring GWP", "Renewing GWP")
  expect_identical(rch_guess_columns(c(premiums, "Premium CCY"))[["currency"]], "Premium CCY")
  expect_identical(rch_guess_columns(c(premiums, "Premium currency", "Currency"))[["currency"]], "Currency")
  df <- data.frame(a = 1:3, money = c("GBP", "eur ", NA), region = c("UK", "FR", "DE"))
  none <- c(expiring_premium = "a", currency = "")
  expect_match(rch_currency_note(df, none), "The column 'money' has 2 currencies", fixed = TRUE)
  expect_null(rch_currency_note(df, c(currency = "money")))
  expect_null(rch_currency_note(transform(df, money = "GBP"), none))
})

test_that("the methods of a settings file are for its own renewals, not for the example or the other way round", {
  skip_server_on_cran()
  path <- tempfile(fileext = ".txt")
  on.exit(unlink(path))
  values <- list(source = "upload", term_class = c("Cyber", "Property"), term_method = c("none", "doubling"), term_doubling = c(20, 33))
  write_settings_file(values, path, rch_settings_tool, rch_settings_version)
  shiny::testServer(rate_change_tool_Server, {
    rch_upload_inputs(session, rch_csv(renewal_book, na = ""))
    session$setInputs(load_settings = list(datapath = path, name = "s.txt"))
    expect_equal(terms(), list(Property = list(doubling = 0.33)))
    session$setInputs(source = "example")
    expect_named(terms(), c("Property", "Liability", "Cyber"), ignore.order = TRUE)
    expect_identical(terms()$Property, list(curve = "Y3"))
    session$setInputs(source = "upload")
    expect_equal(terms(), list(Property = list(doubling = 0.33)))
  })
})

test_that("an MBBEFD curve fitted to a company's own losses values the cover", {
  skip_server_on_cran()
  expect_equal(rch_term_entry(list(method = "mbbefd", b = 12, g = 60), "Property"), list(curve = c(b = 12, g = 60)))
  expect_error(rch_term_entry(list(method = "mbbefd", b = -1, g = 60), "Property"), "b of Property must be 0 or more")
  expect_error(rch_term_entry(list(method = "mbbefd", b = 1, g = 1), "Property"), "the g, above 1, of Property")
  shiny::testServer(rate_change_tool_Server, {
    session$setInputs(source = "example")
    do.call(session$setInputs, stats::setNames(list("mbbefd", 12, 60), vapply(c("method", "b", "g"), term_id, character(1), class = "Property")))
    others <- list(Liability = list(doubling = 0.2), Cyber = list(severity = "LogNormal", severity_params = c(11, 2)))
    expect_equal(result()$total, rate_change(renewal_book, terms = c(list(Property = list(curve = c(b = 12, g = 60))), others))$total)
  })
})

test_that("the example's plan is not in the report of the user's own renewals, and the page says so", {
  skip_server_on_cran()
  shiny::testServer(rate_change_tool_Server, {
    rch_upload_inputs(session, rch_csv(renewal_book, na = ""))
    #(a value typed before the example was chosen does not make it the user's)
    do.call(session$setInputs, stats::setNames(list(1000), year_id("premium", 1)))
    session$setInputs(plan_source = "example", plan_trend = 4, plan_next = 0, sign_status = "draft")
    expect_false(has_plan())
    expect_match(output$plan_downloads$html, "leaves out the example", fixed = TRUE)
    session$setInputs(source = "example")
    expect_true(has_plan())
    expect_no_match(output$plan_downloads$html, "leaves out the example", fixed = TRUE)
  })
})

test_that("a nil deductible is 0, years have no thousands mark, and an unlisted currency is one too", {
  expect_equal(rch_numbers(c("Nil", "none", "", "2,500"), "deductible", deductibles = TRUE), c(0, 0, NA, 2500))
  expect_equal(rch_numbers(c("Nil", "2,500"), "limit"), c(NA, 2500))
  expect_identical(glm_value_labels(c(2022, 2023, 2024)), c("2022", "2023", "2024"))
  expect_identical(glm_value_labels(c(2000, 25000)), c("2,000", "25,000"))
  columns <- c(currency = "")
  expect_match(rch_currency_note(data.frame(ccy = c("GBP", "XOF", "GBP")), columns), "'ccy' has 2 currencies")
  expect_null(rch_currency_note(data.frame(region = c("NTH", "STH")), columns))
})

test_that("settings saved before the file is uploaded keep the choices of the settings loaded, and the report has the page's notes", {
  skip_server_on_cran()
  book <- renewal_book[1:60, ]
  book$ccy <- rep(c("GBP", "XOF"), 30)
  kept <- tempfile(fileext = ".txt")
  shiny::testServer(rate_change_tool_Server, {
    rch_upload_inputs(session, rch_csv(book, na = ""))
    session$setInputs(col_currency = "")
    expect_match(paste(readLines(output$download_report, warn = FALSE, encoding = "UTF-8"), collapse = " "), "has 2 currencies, and their amounts are added")
    session$setInputs(col_currency = "ccy")
    do.call(session$setInputs, stats::setNames(list(1, 0.0013), c(rch_exchange_id("GBP"), rch_exchange_id("XOF"))))
    class <- classes()[1]
    do.call(session$setInputs, stats::setNames(list("doubling", 35), c(term_id("method", class), term_id("doubling", class))))
    file.copy(output$save_settings, kept)
  })
  shiny::testServer(rate_change_tool_Server, {
    session$setInputs(source = "upload", plan_source = "example")
    session$setInputs(load_settings = list(datapath = kept, name = "kept.txt"))
    again <- read_settings_file(output$save_settings, rch_settings_tool)$values
    first <- read_settings_file(kept, rch_settings_tool)$values
    for (name in c("columns", "exchange_currency", "exchange_rate", "term_class", "term_method", "term_doubling")) expect_equal(again[[name]], first[[name]], info = name)
  })
})
