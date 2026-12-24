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
    expect_error(current(), "infinite")
  }, args = list(id = "histories"))
})
