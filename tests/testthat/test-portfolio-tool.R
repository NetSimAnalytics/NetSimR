#the portfolio capital tool

test_that("the tool runs the portfolio of its lines, with one correlation or a matrix", {
  skip_server_on_cran()
  testServer(portfolio_tool_Server, {
    session$setInputs(line_source = "model", n_lines = 3, copula = "gaussian", corr_mode = "all", corr_all = 0.3,
                      n_sims = 5000, level = "0.995", seed = 1)
    expect_identical(names(model_lines()), c("Motor", "Property", "Liability"))
    expect_match(output$lines_table$html, "Negative Binomial, mean 8")
    session$setInputs(run = 1)
    p <- current()$portfolio
    #the same as simulate_portfolio() with the same lines
    direct <- simulate_portfolio(lapply(model_lines(), function(l) l[c("frequency", "frequency_params", "severity",
                                                                       "severity_params")]),
                                 correlation = 0.3, n = 5000, seed = 1)
    expect_identical(p$losses, direct$losses)
    expect_match(output$capital_stats$html, netsimr_amount(p$summary$var[4]), fixed = TRUE)
    expect_match(output$capital_table$html, "Liability")
    expect_false(stale())
    #a matrix, and the run is then out of date until run again
    session$setInputs(corr_mode = "matrix", corr_1_2 = 0.5, corr_1_3 = 0.2, corr_2_3 = 0.1)
    expect_equal(unname(correlation()), matrix(c(1, 0.5, 0.2, 0.5, 1, 0.1, 0.2, 0.1, 1), 3))
    expect_true(stale())
    expect_match(output$capital_stats$html, "have changed")
    #an impossible matrix is reported before a run
    session$setInputs(corr_1_2 = 0.9, corr_1_3 = 0.9, corr_2_3 = -0.9)
    expect_match(output$dependence_stats$html, "Not valid")
    session$setInputs(corr_2_3 = 0.8, copula = "t", copula_df = 3, run = 2)
    expect_identical(current()$portfolio$copula, "t")
    #the downloads
    summary <- utils::read.csv(output$download_summary)
    expect_identical(summary$line, c("Motor", "Property", "Liability", "total"))
    losses <- utils::read.csv(output$download_losses, check.names = FALSE)
    expect_equal(nrow(losses), 5000)
    html <- paste(readLines(output$download_report, warn = FALSE), collapse = "\n")
    expect_match(html, "Portfolio Capital Report", fixed = TRUE)
    expect_match(html, "t, 3 degrees of freedom", fixed = TRUE)
  })
})

test_that("the lines can be uploaded simulated losses, and the settings file restores the lines", {
  skip_server_on_cran()
  set.seed(5)
  path <- tempfile(fileext = ".csv")
  utils::write.csv(data.frame(simulation = 1:2000, motor = stats::rgamma(2000, 4, 1e-4), fire = stats::rlnorm(2000, 11, 1)),
                   path, row.names = FALSE)
  testServer(portfolio_tool_Server, {
    session$setInputs(line_source = "upload", upload_file = list(datapath = path, name = "sims.csv"), upload_header = TRUE,
                      upload_sep = ",", upload_dec = ".", corr_mode = "all", corr_all = 0.2, copula = "gaussian",
                      level = "0.99", seed = 2)
    session$setInputs(upload_columns = c("motor", "fire"))
    expect_identical(names(upload_lines()), c("motor", "fire"))
    session$setInputs(run = 1)
    p <- current()$portfolio
    expect_equal(p$n, 2000)
    expect_equal(sort(p$losses$fire), sort(utils::read.csv(path)$fire))
    expect_equal(p$level, 0.99)
  })
  testServer(portfolio_tool_Server, {
    session$setInputs(line_source = "model", n_lines = 2, line_name_1 = "Home", line_frequency_1 = "Poisson", line_f1_1 = 12,
                      line_severity_1 = "Gamma", line_s1_1 = 2, line_s2_1 = 3000, corr_mode = "all", corr_all = 0.4)
    saved <- output$save_settings
    settings <- read_settings_file(saved, pfo_settings_tool)$values
    expect_identical(settings$line_name, c("Home", "Property"))
    expect_equal(settings$line_s2, c(3000, 20000))
    session$setInputs(load_settings = list(datapath = saved, name = "portfolio_settings.txt"))
    expect_identical(loaded_lines()$severity, c("Gamma", "Pareto"))
    expect_equal(loaded_lines()$s1, c(2, 1.8))
  })
})

test_that("the correlations above the diagonal make a symmetric matrix, by row", {
  R <- pfo_correlation_matrix(4, c(0.12, 0.13, 0.14, 0.23, 0.24, 0.34))
  expect_equal(R[1, 4], 0.14)
  expect_equal(R[2, 3], 0.23)
  expect_equal(R[4, 3], 0.34)
  expect_equal(R, t(R))
  expect_equal(diag(R), rep(1, 4))
  expect_equal(pfo_correlation_matrix(3, 0.3)[3, 1], 0.3)
  expect_error(pfo_upload_lines(data.frame(a = 1:200, b = c(NA, 2:200)), c("a", "b")), "'b' has")
  expect_error(pfo_upload_lines(data.frame(a = 1:200), "a"), "at least two columns")
  # the Lines tab asks for the 1,000 rows the capital needs
  expect_error(pfo_upload_lines(data.frame(a = 1:500, b = 1:500), c("a", "b")), "has 500 rows")
  expect_error(pfo_upload_lines(data.frame(a = 1, b = 1), c("a", "b")), "has 1 row:")
  expect_length(pfo_upload_lines(data.frame(a = 1:1000, b = 1:1000), c("a", "b")), 2)
})

test_that("the standard formula refuses volumes it cannot read and fixes the diversification Annex III fixes", {
  skip_server_on_cran()
  testServer(portfolio_tool_Server, {
    session$setInputs(sf_premium_1 = 40e6, sf_reserve_1 = 60e6)
    expect_gt(sf_result()$total[["capital"]], 0)
    # "40.000.000" reaches the server as NA
    session$setInputs(sf_premium_1 = NA)
    expect_error(sf_result(), "cannot read those of segment 1")
    session$setInputs(sf_premium_1 = 40e6, sf_div_1 = 0.02)
    expect_error(sf_result(), "from 1/18")
    session$setInputs(sf_div_1 = 0.5, sf_premium_10 = 1e7, sf_reserve_10 = 2e7)
    expect_equal(sf_result()$by_segment$volume[sf_result()$by_segment$segment == 10], 3e7)
    expect_match(as.character(output$sf_inputs$html), "Annex III", fixed = TRUE)
  })
})

test_that("a total column or a line named total is not taken for a line", {
  # the tool's own simulated losses come back without their total
  expect_identical(pfo_guess_columns(c("simulation", "Motor", "Property", "Liability", "total")), c("Motor", "Property", "Liability"))
  expect_identical(pfo_guess_columns(c("id", "a", "Total")), "a")
  expect_error(pfo_upload_lines(data.frame(a = 1:200, b = 1:200, Total = 2 * (1:200)), c("a", "b", "Total")), "Leave out the column 'Total'")
  skip_server_on_cran()
  testServer(portfolio_tool_Server, {
    session$setInputs(line_source = "model", n_lines = 2, line_name_1 = "Home", line_frequency_1 = "Poisson", line_f1_1 = 12,
                      line_severity_1 = "Gamma", line_s1_1 = 2, line_s2_1 = 3000, line_name_2 = "total", line_frequency_2 = "Poisson",
                      line_f1_2 = 5, line_severity_2 = "Gamma", line_s1_2 = 2, line_s2_2 = 1000)
    expect_error(model_lines(), "cannot be called Total")
  })
})

test_that("the claims simulator's download gives its total claims, not its counts, as the line", {
  expect_identical(pfo_guess_columns(c("simulation", "claim_counts", "total_claims", "gross_claims", "largest_claim",
                                       "number_of_reinstatements_used")), "total_claims")
})

test_that("the rank chart orders tied losses the same way each time and leaves the session's random numbers alone", {
  x <- c(rep(0, 40), 1:60)
  y <- c(1:50, rep(0, 50))
  set.seed(42)
  before <- .Random.seed
  a <- pfo_rank_chart(x, y, "A", "B")
  expect_identical(.Random.seed, before)
  b <- pfo_rank_chart(x, y, "A", "B")
  expect_identical(a, b)
  #the ties are still spread out, as a band, not stacked on one rank
  u <- a$layers[[1]]$x
  expect_length(unique(u[1:40]), 40)
  expect_equal(sort(u[1:40]), ((1:40) - 0.5) / 100)
})

test_that("the capital is named for what it is, thin tails are noted, and the downloads hold the standard formula", {
  skip_server_on_cran()
  testServer(portfolio_tool_Server, {
    session$setInputs(line_source = "model", n_lines = 3, copula = "t", copula_df = 4, corr_mode = "all", corr_all = 0.5,
                      n_sims = 1000, level = "0.999", seed = 1)
    # Kendall's tau is exact for the t copula; Spearman's rho formula is the Gaussian copula's only
    expect_match(output$dependence_stats$html, "Kendall's tau 0.333", fixed = TRUE)
    expect_no_match(output$dependence_stats$html, "Spearman")
    session$setInputs(run = 1)
    expect_match(output$capital_table$html, "Allocated TVaR")
    expect_match(output$capital_stats$html, "only 1 simulated year beyond the VaR")
    summary <- utils::read.csv(output$download_summary)
    expect_identical(unique(summary$copula), "t")
    expect_equal(unique(summary$df), 4)
    expect_equal(unique(summary$seed), 1)
    html <- paste(readLines(output$download_report, warn = FALSE), collapse = "\n")
    expect_match(html, "TVaR allocated by line")
    expect_match(html, "Standard formula")
    expect_match(html, "sum of the lines' VaR on their own less the VaR of their total", fixed = TRUE)
    sf <- utils::read.csv(output$download_sf)
    expect_true(all(c("geographical_diversification", "np_adjustment") %in% names(sf)))
    expect_identical(utils::tail(sf$name, 1), "Total")
    skip_if_not_installed("writexl")
    skip_if_not_installed("readxl")
    sheets <- readxl::excel_sheets(output$download_excel)
    expect_true(all(c("Standard formula", "Standard formula total") %in% sheets))
  })
})

test_that("the correlations stay with their lines when the number of lines changes, the catastrophe line's too", {
  skip_server_on_cran()
  shiny::testServer(portfolio_tool_Server, {
    session$setInputs(n_lines = 3, line_source = "model", cat_source = "example", cat_name = "Catastrophe", cat_seed = 1, cat_retention = NA,
                      cat_limit = NA, cat_reinstatements = NA, n_sims = 1000, corr_mode = "matrix", corr_all = 0.25)
    expect_identical(dim(correlation()), c(4L, 4L))
    cat_box <- corr_id(2, 4, TRUE)
    expect_match(as.character(output$corr_inputs$html), paste0("id=\"", cat_box, "\""), fixed = TRUE)
    do.call(session$setInputs, stats::setNames(list(0.8, 0.4), c(cat_box, corr_id(1, 2))))
    expect_equal(correlation()[2, 4], 0.8)
    for (k in c(4, 2, 3)) {
      session$setInputs(n_lines = k)
      R <- correlation()
      expect_equal(R[2, "Catastrophe"], 0.8)
      expect_equal(R[1, 2], 0.4)
      expect_equal(sum(R[upper.tri(R)] != 0.25), 2)
    }
  })
})

test_that("a settings file restores the lines and correlations whose boxes the page had before", {
  skip_server_on_cran()
  file <- tempfile(fileext = ".txt")
  on.exit(unlink(file))
  names <- c("A", "B", "C", "Cyber", "E")
  shiny::testServer(portfolio_tool_Server, {
    session$setInputs(n_lines = 5, line_source = "model", cat_source = "none", n_sims = 1000, corr_mode = "matrix", corr_all = 0.25)
    do.call(session$setInputs, stats::setNames(as.list(names), line_id("name", 1:5)))
    do.call(session$setInputs, stats::setNames(list("LogNormal", 11, 1.2, 0.6), c(line_id("severity", 4), line_id("s1", 4), line_id("s2", 4), corr_id(3, 4))))
    file.copy(output$save_settings, file, overwrite = TRUE)
  })
  shiny::testServer(portfolio_tool_Server, {
    #the fourth line was on the page, with other values, and was taken off again
    session$setInputs(n_lines = 4, line_source = "model", cat_source = "none", n_sims = 1000, corr_mode = "matrix", corr_all = 0.25)
    do.call(session$setInputs, stats::setNames(list("Marine", "Pareto", 1.5, 1e4, 0.1), c(line_id(c("name", "severity", "s1", "s2"), 4), corr_id(3, 4))))
    session$setInputs(n_lines = 3)
    session$setInputs(load_settings = list(datapath = file, name = "five.txt"))
    session$setInputs(n_lines = 5)
    expect_identical(names(model_lines()), names)
    expect_identical(model_lines()$Cyber$severity, "LogNormal")
    expect_equal(model_lines()$Cyber$severity_params, c(11, 1.2))
    expect_equal(correlation()[3, 4], 0.6)
    #what is typed after that counts, also the value from before
    do.call(session$setInputs, stats::setNames(list("Cyber"), line_id("name", 4)))
    do.call(session$setInputs, stats::setNames(list("Marine"), line_id("name", 4)))
    expect_identical(names(model_lines())[4], "Marine")
  })
})

test_that("an unreadable retention of the catastrophe line is not taken as none", {
  skip_server_on_cran()
  shiny::testServer(portfolio_tool_Server, {
    session$setInputs(n_lines = 2, line_source = "model", cat_source = "example", cat_seed = 1, cat_retention = NA, cat_limit = NA, cat_reinstatements = NA, n_sims = 1000)
    expect_null(cat_losses()$layer)
    session$setInputs(cat_retention_unread = TRUE)
    expect_error(cat_losses(), "retention of the catastrophe reinsurance as a number")
  })
})
