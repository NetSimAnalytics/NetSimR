#NetReserve's average costs, large losses, net reserves and horizons (R/reserving_large_tool.R)

page_words <- function(x) gsub("\\s+", " ", gsub("<[^>]+>", " ", as.character(x$html)))

test_that("the simulated claims example has counts and a listing, and reserves close to the truth", {
  skip_server_on_cran()
  shiny::testServer(reserving_tool_Server, {
    session$setInputs(data_source = "example", example = "claims", inflation_past = 4, inflation_future = 4, cost_method = "payments per claim")
    d <- data_input()
    expect_equal(dim(d$counts), dim(d$triangle))
    expect_false(is.null(d$listing))
    a <- average_cost()
    expect_identical(a$method, "Payments per claim")
    expect_equal(a$by_origin$ibnr, average_cost_reserve(d$counts, d$triangle, "payments per claim", past = 0.04, future = 0.04)$by_origin$ibnr)
    expect_match(page_words(output$cost_table), "Chain ladder IBNR")
    session$setInputs(cost_method = "average cost")
    expect_match(page_words(output$cost_per_claim_table), "Factor")
    # nothing of it for a triangle without counts
    session$setInputs(example = "raa")
    expect_error(average_cost())
    expect_error(net(), "upload a claims listing")
  })
})

test_that("large losses are reserved on their own, gross and net of the layers", {
  skip_server_on_cran()
  shiny::testServer(reserving_tool_Server, {
    session$setInputs(data_source = "example", example = "claims", large_threshold = NA, large_method = "cl", large_alpha = NA, large_severity_cap = 5e6, large_layers = "")
    gross <- net()
    expect_gt(sum(gross$large$known), 0)
    expect_equal(gross$total[["net_ibnr"]], gross$total[["ibnr"]])
    expect_match(page_words(output$large_stats), "No layers entered")
    session$setInputs(large_threshold = 1e5, large_layers = "400,000 xs 100,000\n4.5m xs 500k at 50%")
    r <- net()
    t <- r$total
    expect_equal(t[["net_ultimate"]] + t[["ceded_ultimate"]], t[["ultimate"]])
    expect_gt(t[["ceded_ultimate"]], 0)
    expect_match(page_words(output$large_table), "Net IBNR")
    expect_match(page_words(output$large_parts_table), "Still expected")
    expect_equal(nrow(utils::read.csv(output$download_large)), 10)
    file <- output$download_report
    html <- paste(readLines(file, warn = FALSE), collapse = "\n")
    expect_match(html, "Large losses and net reserves", fixed = TRUE)
    session$setInputs(large_layers = "nonsense")
    expect_error(net())
    session$setInputs(large_layers = "400,000 xs 50,000")
    expect_error(net())
  })
})

test_that("the settings these parts added are left out of what is signed when they are not used", {
  values <- c(list(example = "raa"), rsv_added_settings)
  expect_identical(rsv_without_unused(values), list(example = "raa"))
  values$large_threshold <- 1e5
  expect_named(rsv_without_unused(values), c("example", "large_threshold"))
})

test_that("layers are read as they are typed", {
  l <- rsv_read_layers("750,000 xs 250,000 at 90%\n4m xs 1m\n\nunlimited xs 5m")
  expect_equal(l$limit, c(750000, 4e6, Inf))
  expect_equal(l$retention, c(250000, 1e6, 5e6))
  expect_equal(l$share, c(0.9, 1, 1))
  expect_equal(nrow(rsv_read_layers("")), 0)
})

test_that("the smallest triangles open, with one diagonal of link ratios", {
  skip_server_on_cran()
  file <- tempfile(fileext = ".csv")
  on.exit(unlink(file))
  two <- rbind(c(1000, 1500), c(1100, NA))
  for (origins in 1:2) {
    utils::write.csv(data.frame(origin = 2022 + seq_len(origins), two[seq_len(origins), , drop = FALSE]), file, row.names = FALSE, na = "")
    shiny::testServer(reserving_tool_Server, {
      session$setInputs(data_source = "upload", data_includes_header = TRUE, sep = ",", dec = ".", quote = "\"", layout = "wide", cumulative = "cumulative",
                        file1 = list(datapath = file, name = "small.csv"), origin_col = "origin", average = "volume", sigma = "log-linear", tail = "none",
                        method_all = "cl")
      expect_false(session$isClosed())
      expect_equal(dim(triangle()), c(origins, 2))
      expect_equal(utils::tail(results()$ultimate, 1), if (origins == 2) 1650 else 1500)
    })
  }
})

test_that("the horizons say in the tool's words that they need a reserve", {
  skip_server_on_cran()
  file <- tempfile(fileext = ".csv")
  on.exit(unlink(file))
  # claims that go down a little each year: the chain ladder's reserve is below 0
  amounts <- rbind(c(1000, 990, 985, 980), c(1100, 1080, 1078, NA), c(1200, 1190, NA, NA), c(1300, NA, NA, NA))
  utils::write.csv(data.frame(origin = 2021:2024, amounts), file, row.names = FALSE, na = "")
  shiny::testServer(reserving_tool_Server, {
    session$setInputs(data_source = "upload", data_includes_header = TRUE, sep = ",", dec = ".", quote = "\"", layout = "wide", cumulative = "cumulative",
                      file1 = list(datapath = file, name = "down.csv"), origin_col = "origin", ra_method = "cost of capital", coc_rate = 6,
                      ra_capital = "sii", sii_segment = "1", yield_curve = "0", payment_timing = "0.5")
    expect_lt(one_year()$total[["ibnr"]], 0)
    expect_error(horizons(), "needs a chain ladder reserve above 0")
  })
})

test_that("a decimal comma in a layer is refused, not read as thousands", {
  expect_error(rsv_read_layers("4,5m xs 1m"), "is not as")
  expect_error(rsv_read_layers("750,000 xs 250,00"), "is not as")
  expect_equal(rsv_read_layers("1,250,000 xs 2.5m")$limit, 1250000)
})

test_that("a file of payments with two dates is read as a claims listing", {
  skip_server_on_cran()
  file <- tempfile(fileext = ".csv")
  on.exit(unlink(file), add = TRUE)
  utils::write.csv(data.frame("Claim No" = c(1, 1, 2, 3), "Loss Date" = c("03/01/2020", "03/01/2020", "15/06/2021", "20/02/2022"),
                              "Payment Date" = c("13/05/2020", "14/08/2021", "15/09/2021", "25/11/2022"), "Paid Amount" = c(100, 50, 80, 20),
                              check.names = FALSE), file, row.names = FALSE)
  shiny::testServer(reserving_tool_Server, {
    sent <- new.env()
    session$sendInputMessage <- function(inputId, message) assign(inputId, message$value, envir = sent)
    upload <- function(...) session$setInputs(data_source = "upload", file1 = list(datapath = file, name = "payments.csv"), data_includes_header = TRUE,
                                              sep = ",", quote = "\"", ...)
    upload(dec = ".", layout = "long")
    expect_identical(sent$layout, "listing")
    expect_identical(c(sent$listing_origin_col, sent$listing_date_col, sent$value_col), c("Loss Date", "Payment Date", "Paid Amount"))
    # another layout chosen since is left alone when the file is read again
    rm("layout", envir = sent)
    upload(dec = ",")
    expect_null(sent$layout)
  })
})

test_that("the capped claims take the averages, periods and tail of the Development tab", {
  skip_server_on_cran()
  shiny::testServer(reserving_tool_Server, {
    session$setInputs(data_source = "example", example = "claims", large_threshold = 1e5, large_method = "cl", large_alpha = NA, large_severity_cap = 5e6,
                      large_layers = "", average = "volume", periods = "all", tail_method = "none")
    capped <- function() net()$by_origin$capped_ultimate
    triangle <- large_split()$capped
    expect_equal(capped(), chain_ladder(triangle)$by_origin$ultimate)
    session$setInputs(average = "simple", periods = "5")
    expect_equal(capped(), chain_ladder(triangle, "simple", 5)$by_origin$ultimate)
    expect_match(page_words(output$large_table), "simple averages of the link ratios of the latest 5 calendar periods, and no tail", fixed = TRUE)
    session$setInputs(tail_method = "exponential", tail_from = "2", tail_periods = 50)
    expect_match(page_words(output$large_table), "no tail, as these claims have stopped developing", fixed = TRUE)
  })

  # claims that still develop at the end of the triangle, paid and incurred
  h <- simulate_claim_histories(years = 6, claims = 300, severity_params = c(8, 1.2), report_delay = 0.5, settlement_delay = 2.5, seed = 5)
  file <- tempfile(fileext = ".csv")
  on.exit(unlink(file))
  utils::write.csv(h$transactions, file, row.names = FALSE)
  shiny::testServer(reserving_tool_Server, {
    session$setInputs(data_source = "upload", file1 = list(datapath = file, name = "claims.csv"), data_includes_header = TRUE, sep = ",", dec = ".", quote = "\"",
                      layout = "listing", listing_origin_col = "loss_date", listing_date_col = "transaction_date", value_col = "paid", incurred_col = "none",
                      listing_claim_col = "claim", listing_values = "movements", listing_origin_period = "year", listing_development_period = "year",
                      listing_valuation = as.character(h$valuation_date), listing_large_loss = NA, listing_large_losses = "cap", listing_filter_col = "none",
                      large_threshold = 5e4, large_method = "cl", large_alpha = NA, large_severity_cap = 5e6, large_layers = "",
                      average = "volume", periods = "all", tail_method = "inverse power", tail_from = "1", tail_periods = 20)
    capped <- function() net()$by_origin$capped_ultimate
    # a curve is fitted to the capped claims' own factors
    curve <- chain_ladder(large_split()$capped, tail = "inverse power", tail_periods = 20)
    expect_gt(curve$tail, 1.01)
    expect_false(isTRUE(all.equal(curve$tail, cl()$tail)))
    expect_equal(capped(), curve$by_origin$ultimate)
    expect_match(page_words(output$large_table), "that tab's inverse power curve, fitted to these claims", fixed = TRUE)
    # a factor typed is used as it is, but not that of the paid claims for the incurred
    session$setInputs(tail_method = "factor", tail_factor = 1.1)
    expect_equal(capped(), chain_ladder(large_split()$capped, tail = 1.1)$by_origin$ultimate)
    session$setInputs(incurred_col = "incurred")
    expect_equal(capped(), chain_ladder(large_split()$capped)$by_origin$ultimate)
    expect_match(page_words(output$large_table), "is of the paid claims", fixed = TRUE)
  })
})

test_that("a point that could be between thousands is asked for again in the layers", {
  expect_error(rsv_read_layers("750.000 xs 250.000"), "is not as")
  expect_equal(rsv_read_layers("1.250m xs 250k")$limit, 1.25e6)
})
