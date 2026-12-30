#comparing two settings files, and the change record

test_that("only what differs is a change, item by item, with the page's names", {
  before <- list(tail = 1L, average = "volume", origin_labels = c("2020", "2021"), origin_prior = c(65, 70), entered = c(`12-24` = 1.5), gone = "x", blank = "")
  after <- list(tail = 1, average = "simple", origin_labels = c("2020", "2021"), origin_prior = c(65, 72.5), entered = c(`12-24` = 1.5, `24-36` = 1.2), new = TRUE)
  changes <- compare_settings(before, after, labels = list(average = "Average"), choices = list(average = c(volume = "Volume-weighted", simple = "Simple")),
                              items = c(origin_ = "origin_labels"))
  expect_identical(changes$id, c("average", "origin_prior", "entered", "new", "gone"))
  expect_identical(changes$item, c("", "2021", "24-36", "", ""))
  expect_identical(changes$before, c("Volume-weighted", "70", "Not set", "Not set", "x"))
  expect_identical(changes$after, c("Simple", "72.5", "1.2", "On", "Not set"))
  expect_identical(changes$status, c("Changed", "Changed", "Added", "Added", "Removed"))
  expect_identical(settings_change_cells(changes)$Setting[2], "Origin prior: 2021")
  expect_identical(nrow(compare_settings(before, before)), 0L)
  #another origin at the front: the others are matched by name, not by place
  longer <- compare_settings(list(o_l = c("a", "b"), o_x = c(1, 2)), list(o_l = c("z", "a", "b"), o_x = c(9, 1, 2)), items = c(o_ = "o_l"))
  expect_identical(longer$item[longer$id == "o_x"], "z")
})

test_that("results are compared by name, a share in points", {
  r <- compare_results(c(IBNR = 100, `Loss ratio %` = 0.65), c(IBNR = 110, `Loss ratio %` = 0.7, New = 5))
  expect_equal(r$difference, c(10, 0.05, NA))
  cells <- settings_result_cells(r)
  expect_identical(cells$Change, c("+10.0%", "+5.00 points", netsimr_dash))
  expect_identical(cells$Result[2], "Loss ratio")
  expect_identical(nrow(compare_results(NULL, NULL)), 0L)
})

test_that("every tool's page names nearly all of its settings", {
  skip_slow_on_cran()
  pages <- list(claims_inflation_tool_UI, data_check_tool_UI, distribution_fitting_tool_UI, GLMFittingToolUI, portfolio_tool_UI, rate_change_tool_UI, reinsurance_pricing_tool_UI, reserving_tool_UI, shiny_simulator_ui)
  kinds <- list(names(cit_settings_inputs), names(dck_settings_inputs), names(dft_settings_inputs), glm_settings_inputs$id, names(pfo_settings_inputs), names(rch_settings_inputs), names(xlp_settings_inputs),
                names(rsv_settings_inputs), character(0))
  for (k in seq_along(pages)) {
    page <- page_input_labels(pages[[k]](NULL))
    without <- setdiff(kinds[[k]], names(page$labels))
    #(those the server builds have none on the page)
    expect_lte(length(without) / max(length(kinds[[k]]), 1), 0.35, label = paste("tool", k, "without:", paste(without, collapse = ", ")))
    expect_false(any(grepl("[<>]", unlist(page$labels))))
  }
  rsv <- page_input_labels(reserving_tool_UI(NULL))
  expect_identical(rsv$choices$average[["volume"]], "Volume-weighted")
  expect_identical(rsv$labels$periods, "Calendar periods used")
})

test_that("NetReserve keeps its results in the file, and compares it with the work after a change", {
  skip_server_on_cran()
  saved <- tempfile(fileext = ".txt")
  on.exit(unlink(saved))
  shiny::testServer(reserving_tool_Server, {
    session$setInputs(data_source = "example", example = names(rsv_examples)[1], average = "volume", periods = "all", tail = "none", sign_status = "draft")
    session$flushReact()
    file.copy(output$save_settings, saved, overwrite = TRUE)
    before <- read_settings_file(saved, rsv_settings_tool)$values$sign_results
    expect_equal(before[["Chain ladder IBNR"]], cl()$total[["ibnr"]])
    session$setInputs(average = "simple")
    session$setInputs(compare_open = 1)
    session$setInputs(compare_first = list(datapath = saved, name = "q3.txt"))
    html <- output$compare_result$html
    expect_match(html, "1 setting differs between 'q3.txt' and the work in the tool now", fixed = TRUE)
    expect_match(html, "Volume-weighted", fixed = TRUE)
    expect_match(html, "Chain ladder IBNR", fixed = TRUE)
    session$setInputs(compare_reason = "Few claims in 2021 <b>", sign_prepared_by = "A. Actuary")
    record <- paste(readLines(output$download_change_record, warn = FALSE), collapse = "\n")
    expect_match(record, "Few claims in 2021 &lt;b&gt;", fixed = TRUE)
    expect_match(record, "A. Actuary", fixed = TRUE)
    csv <- utils::read.csv(output$download_change_csv)
    expect_identical(csv$after[csv$kind == "setting"], "Simple")
    now <- csv[csv$name == "Chain ladder IBNR", ]
    expect_equal(as.numeric(now$before), before[["Chain ladder IBNR"]], tolerance = 1e-9)
    expect_equal(as.numeric(now$after), cl()$total[["ibnr"]], tolerance = 1e-9)
    #a second file in place of the work in the tool, and a file of another tool is refused
    session$setInputs(compare_second = list(datapath = saved, name = "q3-copy.txt"))
    expect_match(output$compare_result$html, "No setting differs", fixed = TRUE)
    other <- tempfile(fileext = ".txt")
    write_settings_file(list(a = 1), other, "GLM fitting tool", 1)
    session$setInputs(compare_first = list(datapath = other, name = "glm.txt"))
    expect_match(output$compare_result$html, "Choose the settings file of the earlier work", fixed = TRUE)
  })
})

test_that("a model's results are saved only with the settings it was fitted with", {
  skip_server_on_cran()
  shiny::testServer(GLMFittingToolServer, {
    session$setInputs(data_source = "Example", submit = 1)
    session$setInputs(glm_distribution = "poisson", link_function = "log", response_variable = "claim_count", offset = "exposure", offset_log = TRUE,
                      weights = "None", formula = "region", holdout_share = "0", rate_values = 100, refine_refit = TRUE, refinements = "", fit_model = 1)
    results <- function() read_settings_file(output$DownloadDataHandlerConf, glm_settings_tool)$values$sign_results
    expect_equal(results()[["AIC"]], stats::AIC(fitted_model()))
    base <- results()[["Base rate"]]
    session$setInputs(refinements = "region: East = 0.5")
    expect_false(isTRUE(all.equal(results()[["Base rate"]], base)))
    session$setInputs(formula = "region + vehicle")
    expect_null(results())
  })
})

test_that("an item without a name and a choice the page does not know are compared", {
  #each stopped the comparison with "subscript out of bounds"
  changes <- compare_settings(list(limit_a = c(5, 6), layers = c("", "Second")), list(limit_a = c(5, 7), layers = c("", "Second")),
                              items = c(limit_ = "layers"))
  expect_identical(changes$item, "Second")
  changes <- compare_settings(list(limit_a = c(5, 6), layers = c("", "Second")), list(limit_a = c(4, 6), layers = c("", "Second")),
                              items = c(limit_ = "layers"))
  expect_identical(changes$item, "(no name)")
  expect_identical(c(changes$before, changes$after), c("5", "4"))
  changes <- compare_settings(list(column = "paid"), list(column = "b"), choices = list(column = c(a = "Column A", b = "Column B")))
  expect_identical(c(changes$before, changes$after), c("paid", "Column B"))
})

test_that("the change of a negative result has the sign of the difference", {
  results <- compare_results(c(IBNR = -100, Net = -100, Gross = 100), c(IBNR = -50, Net = 100, Gross = -50))
  expect_equal(results$change, c(0.5, 2, -1.5), tolerance = 1e-12)
})
