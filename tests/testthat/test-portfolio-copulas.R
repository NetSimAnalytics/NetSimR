#NetCapital's copulas with tail dependence, their comparison and its catastrophe line

base <- list(line_source = "model", n_lines = 2, corr_mode = "all", corr_all = 0.4, copula = "gumbel", copula_df = 4, n_sims = 5000,
             level = "0.99", seed = 1)

test_that("the lines are joined by a Gumbel copula, and the copulas compared", {
  skip_server_on_cran()
  testServer(portfolio_tool_Server, {
    do.call(session$setInputs, base)
    expect_match(output$dependence_stats$html, "Gumbel")
    expect_match(output$dependence_stats$html, netsimr_percent(copula_tail_dependence("gumbel", 0.4)$tail_dependence), fixed = TRUE)
    session$setInputs(run = 1)
    p <- current()$portfolio
    expect_identical(p$copula, "gumbel")
    expect_match(output$dependence_table$html, "Motor and Property")
    expect_error(output$copula_table, "Click Compare")
    session$setInputs(compare_copulas = 1)
    x <- copulas_compared()
    # the run's own row is the run
    expect_equal(x$summary$tvar[x$summary$copula == "gumbel"], p$summary$tvar[p$summary$line == "total"])
    expect_equal(nrow(x$summary), 4)
    expect_match(output$copula_table$html, "Share of Motor")
    html <- paste(readLines(output$download_report, warn = FALSE), collapse = "\n")
    expect_match(html, "Dependence in the bad years", fixed = TRUE)
    expect_match(html, "The capital under each copula", fixed = TRUE)
    # a new run is not compared yet
    session$setInputs(seed = 2, run = 2)
    expect_error(output$copula_table, "Click Compare")
    # one strength only
    session$setInputs(corr_all = -0.2)
    expect_error(copula_settings(), "one strength")
    session$setInputs(corr_mode = "matrix", corr_1_2 = 0.3)
    expect_identical(copula_settings()$copula, "gumbel")
  })
})

test_that("a catastrophe table is a line of the portfolio, gross or net of its layer", {
  skip_server_on_cran()
  testServer(portfolio_tool_Server, {
    do.call(session$setInputs, utils::modifyList(base, list(copula = "gaussian")))
    before <- sign_off$now()$settings
    expect_identical(line_names(), c("Motor", "Property"))
    session$setInputs(cat_source = "example", cat_name = "Windstorm", cat_seed = 1)
    expect_identical(line_names(), c("Motor", "Property", "Windstorm"))
    expect_match(output$lines_table$html, "Example event table")
    expect_match(output$lines_stats$html, "a catastrophe table")
    session$setInputs(run = 1)
    s <- current()$portfolio$summary
    gross <- s$mean[s$line == "Windstorm"]
    expect_equal(gross, sum(cat_example_table(0.05)$rate * cat_example_table(0.05)$mean_loss), tolerance = 0.2)
    session$setInputs(cat_retention = 5e5, cat_limit = 1e6, cat_reinstatements = 1)
    expect_true(stale())
    session$setInputs(run = 2)
    s <- current()$portfolio$summary
    expect_lt(s$mean[s$line == "Windstorm"], gross)
    html <- paste(readLines(output$download_report, warn = FALSE), collapse = "\n")
    expect_match(html, "net of 1,000,000 xs 500,000, 1 reinstatement", fixed = TRUE)
    # a name of its own
    session$setInputs(cat_name = "motor")
    expect_error(line_names(), "name of its own")
    session$setInputs(cat_source = "none", cat_name = "Windstorm")
    # (nothing of it is in what a sign-off covers)
    plain <- function(values) values[!startsWith(names(values), "cat_")]
    expect_identical(settings_without_part(sign_off$now()$settings, "cat_", FALSE), plain(before))
  })
})

test_that("a year loss table uploaded is spread over the simulated years", {
  skip_server_on_cran()
  path <- tempfile(fileext = ".csv")
  utils::write.csv(data.frame(Year = c(1, 1, 5, 9), Day = c(200, 20, 3, 4), EventID = 1:4, GrossLoss = c(1e6, 2e6, 5e6, 3e7)), path, row.names = FALSE)
  testServer(portfolio_tool_Server, {
    do.call(session$setInputs, utils::modifyList(base, list(copula = "gaussian", cat_source = "upload", cat_type = "ylt", cat_header = TRUE, cat_sep = ",", cat_dec = ".",
                                                            cat_name = "Cat", cat_model_years = 10)))
    session$setInputs(cat_file = list(datapath = path, name = "ylt.csv"))
    session$setInputs(cat_loss_col = "GrossLoss", cat_year_col = "Year", cat_order_col = "Day", cat_event_col = "EventID")
    expect_equal(mean(cat_losses()$losses), 3.8e6)
    expect_equal(mean(cat_losses()$losses == 0), 0.7)
    session$setInputs(cat_model_years = 5)
    expect_error(cat_losses(), "beyond")
  })
})
