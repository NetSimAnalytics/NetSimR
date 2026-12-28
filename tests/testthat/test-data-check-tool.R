#the data check tool: its columns, its server and its files

dck_page_inputs <- function(session, ...) {
  session$setInputs(header = TRUE, sep = ",", dec = ".", layout = "claim", as_at = "", day_order = "auto", tolerance = 1, unusual = "4.5", rare = 5, control_claims = NA, control_paid = NA,
                    control_outstanding = NA, control_incurred = NA, control_tolerance = 1, sign_status = "draft", ...)
}

test_that("the columns are guessed from their names", {
  guess <- function(...) {
    x <- dck_guess_columns(c(...))
    x[nzchar(x)]
  }
  expect_identical(guess(names(messy_claims)), c(claim = "ClaimNo", policy = "PolicyNo", loss_date = "LossDate", report_date = "Reported", close_date = "Closed", policy_start = "PolicyStart",
                                                policy_end = "PolicyEnd", status = "Status", type = "Cause", paid = "Paid", outstanding = "Outstanding", incurred = "Incurred"))
  expect_identical(guess(names(motor_claims_history)), c(claim = "claim", loss_date = "accident_date", type = "type", incurred = "incurred"))
  expect_identical(guess("Claim Reference", "Policy Number", "Inception Date", "Expiry Date", "Date of Loss", "Date Notified", "Settlement Date", "LoB", "Peril", "Claim Status", "Total Paid", "OS Reserve", "Total Incurred"),
                   c(claim = "Claim Reference", policy = "Policy Number", loss_date = "Date of Loss", report_date = "Date Notified", close_date = "Settlement Date", policy_start = "Inception Date",
                     policy_end = "Expiry Date", status = "Claim Status", type = "Peril", class = "LoB", paid = "Total Paid", outstanding = "OS Reserve", incurred = "Total Incurred"))
  expect_identical(guess("claim_id", "transaction_date", "amount"), c(claim = "claim_id", loss_date = "transaction_date", incurred = "amount"))
  expect_length(guess("a", "b"), 0)
})

test_that("the example gives the figures of the functions, and nothing changes unasked", {
  skip_server_on_cran()
  shiny::testServer(data_check_tool_Server, {
    dck_page_inputs(session, source = "example")
    cols <- columns()
    same <- check_claims(messy_claims, cols[nzchar(cols)], as_at = "2025-12-31")
    expect_equal(check()$issues, same$issues)
    expect_length(fixes(), 0)
    expect_equal(nrow(clean()$removed), 0)
    #(but for the text that is no date or number, which the record has)
    expect_setequal(clean()$changes$id, c("unread:loss_date", "unread:paid"))
    for (id in c("data_stats", "profile", "preview", "problem_stats", "problem_table", "fix_grid", "fix_note", "clean_stats", "total_table", "change_table", "open_table", "years_table",
                 "clean_preview", "downloads")) expect_true(nzchar(output[[id]]$html), info = id)
    expect_error(output$log_table, "No fix is chosen yet")
    #the rows of a problem, with their numbers in the file
    session$setInputs(shown_problem = "report_first")
    expect_identical(problem_rows()$rows, same$rows$report_first)
    expect_identical(names(problem_rows()$data), c("ClaimNo", "LossDate", "Reported", "What"))
    expect_equal(nrow(read.csv(output$download_rows)), 9)
    #the suggested fixes, then one of the user's own in the inputs drawn for them
    session$setInputs(suggested = 1)
    expect_identical(fixes(), c(total_row = "remove", `spelling:type` = "use", copy = "remove"))
    session$setInputs(fix_2_unread_loss_date = "clear", reason_2_unread_loss_date = " asked the handler ")
    expect_identical(fixes()[["unread:loss_date"]], "clear")
    expect_equal(clean()$data, clean_claims(same, fixes())$data)
    expect_identical(clean()$log$reason[clean()$log$id == "unread:loss_date"], "asked the handler")
    #a problem that a fix brings about can be fixed as well
    expect_match(output$fix_grid$html, "Brought about by a fix", fixed = TRUE)
    session$setInputs(fix_2_missing_loss_date = "remove")
    expect_false(anyNA(clean()$data$LossDate))
    expect_match(output$log_table$html, "asked the handler", fixed = TRUE)
    #the control totals
    session$setInputs(control_claims = 1196, control_incurred = clean()$totals$incurred[2])
    expect_true(all(clean()$reconciliation$agrees))
    expect_match(output$total_table$html, "Agrees", fixed = TRUE)
    session$setInputs(control_paid_unread = TRUE)
    expect_error(clean(), "the paid as a number")
    session$setInputs(control_paid_unread = FALSE, leave_all = 1)
    expect_length(fixes(), 0)
    #what cannot be used is said
    session$setInputs(as_at = "soon")
    expect_error(check(), "not a date")
    session$setInputs(as_at = "31/12/2024")
    expect_true("future:loss_date" %in% check()$issues$id)
    session$setInputs(as_at = "", tolerance = NA)
    expect_error(check(), "0 or more")
    session$setInputs(tolerance = 1, col_policy = "ClaimNo")
    expect_error(check(), "chosen twice")
  })
})

test_that("the settings file cleans the next extract the same way, and another file starts anew", {
  skip_server_on_cran()
  dir <- tempfile("data-check")
  dir.create(dir)
  on.exit(unlink(dir, recursive = TRUE), add = TRUE)
  file <- function(name, rows) {
    path <- file.path(dir, name)
    write.csv(messy_claims[rows, ], path, row.names = FALSE)
    list(name = name, datapath = path, size = 1, type = "text/csv")
  }
  saved <- NULL
  june <- file("june.csv", c(1:700, 1201:1210))
  july <- file("july.csv", c(1:900, 1201:1215))
  shiny::testServer(data_check_tool_Server, {
    dck_page_inputs(session, source = "upload")
    expect_error(check(), "Upload a file")
    session$setInputs(file = june)
    session$setInputs(suggested = 1)
    session$setInputs(fix_3_report_first = "accept", reason_3_report_first = "Seen")
    expect_identical(fixes()[["report_first"]], "accept")
    saved <<- fixes()
    file.copy(output$save_settings, file.path(dir, "settings.txt"))
    html <- paste(readLines(output$download_report, encoding = "UTF-8", warn = FALSE), collapse = "\n")
    expect_match(html, "Data Check Report", fixed = TRUE)
    expect_match(html, "june.csv", fixed = TRUE)
    expect_match(html, "Seen", fixed = TRUE)
    expect_equal(nrow(read.csv(output$download_clean)), nrow(clean()$data))
    expect_equal(nrow(read.csv(output$download_changes)), nrow(clean()$changes))
    if (netsimr_can_write_excel()) expect_gt(file.size(output$download_excel), 20000)
    #the fixes of one file are not made in another without a word
    session$setInputs(file = july)
    expect_length(fixes(), 0)
    #unless its settings are loaded
    session$setInputs(load_settings = list(name = "settings.txt", datapath = file.path(dir, "settings.txt")))
    expect_identical(fixes(), saved)
    expect_identical(reasons(), c(report_first = "Seen"))
    #(the copies of rows this file has)
    expect_equal(nrow(clean()$removed), sum(duplicated(messy_claims[c(1:900, 1201:1215), ])))
  })
  #or were loaded before the file
  shiny::testServer(data_check_tool_Server, {
    dck_page_inputs(session, source = "upload")
    session$setInputs(load_settings = list(name = "settings.txt", datapath = file.path(dir, "settings.txt")))
    expect_identical(settings_values()$fix, saved)
    session$setInputs(file = july)
    expect_identical(fixes(), saved)
    session$setInputs(file = june)
    expect_length(fixes(), 0)
  })
})

test_that("a listing with little in it still gives a page and a report", {
  skip_server_on_cran()
  path <- tempfile(fileext = ".csv")
  report <- tempfile(fileext = ".html")
  on.exit(unlink(c(path, report)))
  write.csv(data.frame(claim_id = c("a", "b", "c"), region = c("N", "S", "N")), path, row.names = FALSE)
  shiny::testServer(data_check_tool_Server, {
    dck_page_inputs(session, source = "upload", file = list(name = "small.csv", datapath = path, size = 1, type = "text/csv"))
    expect_equal(nrow(check()$issues), 0)
    expect_match(output$problem_table$html, "Nothing was found", fixed = TRUE)
    expect_error(output$moved_plot, "no column of amounts")
    expect_error(output$years_plot, "date of loss")
    expect_match(output$clean_stats$html, "None entered", fixed = TRUE)
    file.copy(output$download_report, report)
  })
  expect_match(paste(readLines(report, warn = FALSE), collapse = ""), "The checks found nothing", fixed = TRUE)
})

test_that("claim numbers with a point are those written in the file", {
  skip_server_on_cran()
  path <- tempfile(fileext = ".csv")
  on.exit(unlink(path))
  writeLines(c("claim;paid", "2024.010;1,50", "2024.01;2,50", ";3,00", "2024.100;4,00", "", ""), path)
  shiny::testServer(data_check_tool_Server, {
    dck_page_inputs(session, source = "upload", file = list(name = "small.csv", datapath = path, size = 1, type = "text/csv"))
    session$setInputs(sep = ";", dec = ",")
    expect_identical(claims_data()$claim, c("2024.010", "2024.01", NA, "2024.100"))
    expect_equal(check()$totals$paid, 11)
    expect_false(any(grepl("copy|repeated", check()$issues$id)))
  })
  #with a decimal point they were numbers, and the first two one claim
  writeLines(c("claim,paid", "2024.010,1.50", "2024.01,2.50", ",3.00", "2024.100,4.00"), path)
  shiny::testServer(data_check_tool_Server, {
    dck_page_inputs(session, source = "upload", file = list(name = "small.csv", datapath = path, size = 1, type = "text/csv"))
    expect_identical(claims_data()$claim, c("2024.010", "2024.01", NA, "2024.100"))
    expect_equal(check()$totals$paid, 11)
    expect_false(any(grepl("copy|repeated", check()$issues$id)))
  })
})

test_that("amounts to date, their parts and what only looks like an amount are told apart", {
  guess <- function(...) {
    x <- dck_guess_columns(c(...))
    x[nzchar(x)]
  }
  expect_identical(guess("Claim No", "Paid to date", "Incurred to date"), c(claim = "Claim No", paid = "Paid to date", incurred = "Incurred to date"))
  expect_identical(guess("Claim No", "IndemnityPaid", "TotalPaid", "Total OS"), c(claim = "Claim No", paid = "TotalPaid", outstanding = "Total OS"))
  expect_identical(guess("Claim No", "LossYear", "Claim Handler", "Loss Time"), c(claim = "Claim No"))
  expect_identical(guess("Claim No", "Loss Date", "Valuation Date", "Incurred"), c(claim = "Claim No", loss_date = "Loss Date", valued = "Valuation Date", incurred = "Incurred"))
  expect_identical(guess("Policy No", "Policy to date"), c(policy = "Policy No", policy_end = "Policy to date"))
})

test_that("the choice of a problem not found at the moment is kept", {
  skip_server_on_cran()
  shiny::testServer(data_check_tool_Server, {
    dck_page_inputs(session, source = "example")
    session$setInputs(fix_1_not_adding = "incurred", reason_1_not_adding = "By hand")
    expect_identical(fixes()[["not_adding"]], "incurred")
    #amounts that may be out by more: the problem is gone, not what was chosen for it
    session$setInputs(tolerance = 1e9)
    expect_false("not_adding" %in% names(fixes()))
    saved <- read_settings_file(output$save_settings, dck_settings_tool)$values
    expect_identical(saved$fix[["not_adding"]], "incurred")
    expect_identical(saved$reason[["not_adding"]], "By hand")
    session$setInputs(suggested = 1)
    session$setInputs(tolerance = 1)
    expect_identical(fixes()[["not_adding"]], "incurred")
    expect_identical(reasons()[["not_adding"]], "By hand")
  })
})

test_that("loaded settings say that the extract's date and control totals are theirs", {
  skip_server_on_cran()
  said <- character(0)
  local_mocked_bindings(showNotification = function(ui, ...) said <<- c(said, as.character(ui)))
  shiny::testServer(data_check_tool_Server, {
    dck_page_inputs(session, source = "example")
    load <- function(...) {
      said <<- character(0)
      path <- tempfile(fileext = ".txt")
      write_settings_file(utils::modifyList(settings_values(), list(...)), path, dck_settings_tool, dck_settings_version)
      session$setInputs(load_settings = list(datapath = path, name = "last.txt"))
      paste(said, collapse = " ")
    }
    expect_no_match(load(), "newer extract")
    expect_match(load(as_at = "2025-11-30", control_paid = 100), "the date of the extract, 2025-11-30, and the control totals")
  })
})

test_that("the claims are not checked again for each column that the browser reports", {
  skip_server_on_cran()
  runs <- 0
  whole <- check_claims
  local_mocked_bindings(check_claims = function(...) {
    runs <<- runs + 1
    whole(...)
  })
  shiny::testServer(data_check_tool_Server, {
    dck_page_inputs(session, source = "example")
    check()
    cols <- columns()
    runs <<- 0
    do.call(session$setInputs, as.list(stats::setNames(cols, dck_columns$id)))
    check()
    expect_lte(runs, 1)
  })
})

test_that("a file's text stays as it is written, and one date for all rows is no valuation", {
  skip_server_on_cran()
  path <- tempfile(fileext = ".csv")
  on.exit(unlink(path))
  writeLines(c("Claim No,Policy,Type,Date of loss,Payment amount,ExtractDate", "A,2024.10,F,2024-01-05,100,2025-12-31",
                            "A,2024.1,T,2024-01-05,50,2025-12-31", "B,2024.10,F,2024-02-05,30,2025-12-31"), path)
  shiny::testServer(data_check_tool_Server, {
    session$setInputs(source = "upload", header = TRUE, sep = ",", dec = ".", layout = "several", as_at = "2025-12-31", tolerance = 1, unusual = "4.5", rare = 5,
                      file = list(name = "a.csv", datapath = path))
    expect_equal(claims_data()$Policy, c("2024.10", "2024.1", "2024.10"))
    expect_equal(claims_data()$Type, c("F", "T", "F"))
    expect_equal(columns()[["valued"]], "")
    expect_equal(check()$totals$paid, 180)
  })
})

test_that("the columns of a settings file are kept until there is a file, and those it does not have are named", {
  said <- character(0)
  local_mocked_bindings(showNotification = function(ui, ...) said <<- c(said, paste(as.character(ui), collapse = "")))
  shiny::testServer(function(input, output, session) selects <- netsimr_column_selects(input, session, dck_columns), {
    netsimr_load_columns(c(claim = "Claim Ref", paid = "Paid"), dck_columns, selects, NULL)
    expect_equal(selects$saved(NULL)[["claim"]], "Claim Ref")
    df <- data.frame(UCR = 1, Paid = 2)
    selects$choose(df, dck_guess_columns(names(df)))
    selects$choose(df, dck_guess_columns(names(df)))
    expect_equal(selects$saved(df)[["claim"]], "UCR")
  })
  expect_length(said, 1)
  expect_match(said, "'Claim Ref' (Claim number, 'UCR' is taken)", fixed = TRUE)
})
