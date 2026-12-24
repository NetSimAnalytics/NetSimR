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
  expect_identical(unname(own), names(own))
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
  book <- renewal_book[1:20, ]
  book$renewing_premium <- as.character(book$renewing_premium)
  book$renewing_premium[3] <- "TBC"
  shiny::testServer(rate_change_tool_Server, {
    rch_upload_inputs(session, rch_csv(book, na = ""))
    expect_error(result(), "'TBC' in row 3")
  })
})

test_that("the plan is read as typed in and from a file in percentages", {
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
    #loaded before the file: the columns wait for it
    rch_upload_inputs(session, NULL)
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
