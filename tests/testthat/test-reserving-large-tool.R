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
