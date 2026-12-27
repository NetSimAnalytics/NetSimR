#the Claim histories tab of the claims simulator

history_inputs <- list(first_year = 2018, years = 6, claims = 100, severity = "LogNormal", s1 = 8, s2 = 1, cap = NA, inflation = 4, loss_ratio = 70, report_delay = 0.4,
                       settlement_delay = 1.2, payments = 3, size_effect = TRUE, change = "none", change_year = 2022, change_size = 1.5, seed = 1, portfolios = 10)

test_that("the tab simulates claims and gives their listing and their answer", {
  skip_server_on_cran()
  testServer(sim_histories_tab_server, {
    do.call(session$setInputs, history_inputs)
    expect_error(output$by_year, "Click Simulate")
    session$setInputs(run = 1)
    h <- current()$histories
    expect_identical(h$paid, simulate_claim_histories(2018, 6, 100, "LogNormal", c(8, 1), size_effect = 0.15, settlement_delay = 1.2, inflation = 0.04, seed = 1)$paid)
    expect_match(output$stats$html, netsimr_amount(sum(h$by_origin$ultimate - h$by_origin$paid)), fixed = TRUE)
    expect_match(output$by_year$html, "True cost")
    expect_match(output$counts$html, "2018")
    listing <- utils::read.csv(output$download_listing)
    expect_equal(sum(listing$paid), sum(h$by_origin$paid), tolerance = 1e-6)
    # the listing makes the triangle again
    again <- claims_triangle(listing, "loss_date", "transaction_date", "paid", "year", "year", "2023-12-31", values = "movements")
    expect_equal(unname(again), unname(h$paid), tolerance = 1e-6, ignore_attr = TRUE)
    session$setInputs(claims = 120)
    expect_match(output$stats$html, "have changed")
  }, args = list(id = "histories"))
})

test_that("the methods are tested, with a change of practice", {
  skip_server_on_cran()
  testServer(sim_histories_tab_server, {
    do.call(session$setInputs, utils::modifyList(history_inputs, list(change = "speed", change_size = 2)))
    expect_equal(arguments()$settlement_speed, c(1, 1, 1, 1, 2))
    session$setInputs(test = 1)
    s <- tested()$result$summary
    expect_gt(s$bias[s$method == "chain ladder paid"], 0.1)
    expect_match(output$methods$html, "Chain ladder, paid")
    session$setInputs(change = "case")
    expect_equal(arguments()$settlement_speed, 1)
    expect_match(output$methods$html, "have changed")
    session$setInputs(change_year = 2030)
    expect_error(arguments(), "after the last")
    session$setInputs(change = "none", severity = "Pareto", s1 = 0.9, s2 = 1000, run = 1)
    #(it asked for severity_cap, an argument of the function behind the tab)
    expect_error(current(), "infinite.*enter the largest claim")
    session$setInputs(cap = 1e6, run = 2)
    expect_s3_class(current()$histories, "netsimr_claim_histories")
  }, args = list(id = "histories"))
})

test_that("values that no portfolio has are refused with their range", {
  skip_server_on_cran()
  testServer(sim_histories_tab_server, {
    do.call(session$setInputs, utils::modifyList(history_inputs, list(change = "speed")))
    # (R's own messages showed, such as "cannot allocate vector of size 28807946.9 Gb", or the run took minutes)
    for (odd in list(list(id = "inflation", value = 1e300, says = "at most 1,000%"), list(id = "settlement_delay", value = 1e15, says = "from 0 to 100 years"),
                     list(id = "payments", value = 1e6, says = "from 1 to 100"), list(id = "first_year", value = 1e6, says = "from 1950 to 2100"),
                     list(id = "change_size", value = 1e-9, says = "from 0.01 to 100 times"))) {
      do.call(session$setInputs, stats::setNames(list(odd$value), odd$id))
      expect_error(arguments(), odd$says)
      do.call(session$setInputs, history_inputs[odd$id])
    }
    # (this one asked for severity_cap, an argument of the function behind the tab)
    session$setInputs(s2 = 40)
    expect_error(arguments(), "infinite with these parameters: enter the largest claim", fixed = TRUE)
    session$setInputs(s2 = 1)
    # one message for one empty field
    session$setInputs(portfolios = NA, test = 1)
    expect_error(tested(), "^The portfolios must be a whole number from 10 to 500[.]$")
  }, args = list(id = "histories"))
})

test_that("the test of the methods says how many portfolios each could not reserve", {
  skip_server_on_cran()
  testServer(sim_histories_tab_server, {
    do.call(session$setInputs, utils::modifyList(history_inputs, list(claims = 1, years = 2, change_year = 2019)))
    session$setInputs(test = 1)
    s <- tested()$result$summary
    failed <- s$failed[s$method == "chain ladder paid"]
    expect_gt(failed, 0)
    expect_match(output$methods$html, paste0("Chain ladder, paid ", failed, " of 10"), fixed = TRUE)
  }, args = list(id = "histories"))
})

test_that("the workbook holds the test of the methods of its own claims only, and a listing that fits", {
  skip_server_on_cran()
  testServer(sim_histories_tab_server, {
    do.call(session$setInputs, history_inputs)
    session$setInputs(run = 1, test = 1)
    sheets <- sim_history_sheets(current(), tested())
    expect_null(sheets$Notes)
    expect_identical(sheets$Methods, tested()$result$summary)
    expect_equal(nrow(sheets$Listing), nrow(current()$histories$transactions))
    # other claims: the methods' reserves were exported beside an answer that is not theirs
    session$setInputs(claims = 150, run = 2)
    sheets <- sim_history_sheets(current(), tested())
    expect_null(sheets$Methods)
    expect_match(sheets$Notes$note, "made with other settings")
    # Excel's sheets end at row 1,048,576, and a longer listing stopped the download
    short <- sim_history_sheets(current(), max_rows = 100)
    expect_null(short$Listing)
    expect_match(short$Notes$note, "more than the 100 an Excel sheet holds")
    expect_equal(nrow(short$Answer), 6)
    skip_if_not_installed("writexl")
    expect_true(file.exists(output$download_excel))
  }, args = list(id = "histories"))
})

test_that("a change of the seed or the portfolios marks the test of the methods as old", {
  skip_server_on_cran()
  testServer(sim_histories_tab_server, {
    do.call(session$setInputs, history_inputs)
    session$setInputs(portfolios = 10L, test = 1)
    expect_no_match(output$methods$html, "have changed")
    session$setInputs(portfolios = 20)
    expect_match(output$methods$html, "have changed")
    session$setInputs(portfolios = 10, seed = 2)
    expect_match(output$methods$html, "have changed")
  }, args = list(id = "histories"))
})

test_that("a largest claim that cannot be used is asked for again, and methods without a result have a dash", {
  skip_server_on_cran()
  testServer(sim_histories_tab_server, {
    do.call(session$setInputs, history_inputs)
    # both were taken for no largest claim
    session$setInputs(cap_unread = TRUE)
    expect_error(arguments(), "Enter the largest claim as a number")
    session$setInputs(cap_unread = FALSE, cap = -5)
    expect_error(arguments(), "must be above 0")
    session$setInputs(cap = 50000)
    expect_equal(arguments()$severity_cap, 50000)
    # so few claims that no portfolio can be reserved: R's "missing value where TRUE/FALSE needed"
    session$setInputs(cap = NA, claims = 0.2, years = 2, test = 1)
    expect_match(output$methods$html, netsimr_dash, fixed = TRUE)
  }, args = list(id = "histories"))
})

test_that("the simulator's settings file holds the tab's settings, and the sign-off leaves them out", {
  skip_server_on_cran()
  # the ids of the tab's inputs, but for its buttons
  page <- as.character(sim_histories_tab_ui("histories"))
  ids <- unique(sub('id="', "", regmatches(page, gregexpr('id="histories-[a-z_0-9]+', page))[[1]], fixed = TRUE))
  not_settings <- c("run", "test", "triangles", "stats", "by_year", "paid", "incurred", "counts", "methods", "download_listing", "download_excel")
  expect_setequal(ids, c(names(sim_history_settings), paste0("histories-", not_settings)))

  values <- list("histories-years" = 8, "histories-severity" = "Pareto", "histories-s1" = 2.2, "histories-s2" = 5000, "histories-cap" = 1e6,
                 "histories-size_effect" = FALSE, "histories-change" = "case", "histories-change_year" = 2020, "histories-seed" = NA_real_)
  file <- tempfile(fileext = ".txt")
  on.exit(unlink(file), add = TRUE)
  sim_settings_write(c(list(freqDistr = "Poisson", lamda = 4), values), file)
  back <- sim_settings_read(file)$inputs
  expect_equal(back[names(values)], values[names(values)])
  expect_true(sim_settings_validate(back))
  plan <- sim_settings_plan(back)
  names(plan) <- vapply(plan, `[[`, character(1), "id")
  expect_true(all(names(values) %in% names(plan)))
  # the parameters wait for the claim size, whose choice sets its own
  expect_false(plan[["histories-s1"]]$gate(list("histories-severity" = "LogNormal")))
  expect_true(plan[["histories-s1"]]$gate(list("histories-severity" = "Pareto")))
  expect_null(plan[["histories-years"]]$gate)
  expect_named(sim_settings_used(back), c("freqDistr", "lamda"))
  # a parameter that the page already holds is sent all the same: the default of the claim size loaded is on
  # its way to it, and took its place
  sent <- character(0)
  local_mocked_bindings(sim_settings_apply_update = function(session, id, kind, value) sent <<- c(sent, paste(id, value)),
                        sim_settings_notify = function(message, type = "message") NULL)
  shiny::testServer(shiny_simulator_server, {
    set_page_inputs(session)
    session$setInputs("histories-severity" = "Gamma", "histories-s1" = 2.2, "histories-s2" = 3000)
    session$setInputs(settingsIO_load = list(name = "settings.txt", datapath = file))
    sent <<- character(0)
    session$setInputs("histories-severity" = "Pareto")
    expect_setequal(sent, c("histories-s1 2.2", "histories-s2 5000"))
  })
  back[["histories-severity"]] <- "Cauchy"
  expect_match(sim_settings_validate(back), "unknown claim size of the claim histories")
})

test_that("the workbook has what the methods' errors are measured by", {
  skip_server_on_cran()
  skip_if_not_installed("readxl")
  skip_if_not_installed("writexl")
  testServer(sim_histories_tab_server, {
    do.call(session$setInputs, history_inputs)
    session$setInputs(run = 1)
    session$setInputs(test = 1)
    settings <- sim_history_sheets(current(), tested())$Settings
    expect_equal(as.numeric(settings$value[settings$setting == "portfolios_tested"]), 10)
    expect_gt(as.numeric(settings$value[settings$setting == "mean_reserve_needed"]), 0)
    expect_false("portfolios_tested" %in% sim_history_sheets(current())$Settings$setting)
  }, args = list(id = "histories"))
})
