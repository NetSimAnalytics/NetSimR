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
  expect_error(pfo_upload_lines(data.frame(a = 1:200, b = c(NA, 2:200)), c("a", "b")), "'b' has.*first in row 1\\)")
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
  # words that only begin like a simulation number, or hold a count, are lines
  lines <- c("Accountants PI", "Identity theft", "Simple motor", "Discount stores", "Rowing clubs")
  expect_identical(pfo_guess_columns(c("SimulationID", "sim_no", "Year", "Row number", "ClaimCount", "claim count", lines)), lines)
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
    #the volumes the tab starts with are an example, not this portfolio's
    html <- paste(readLines(output$download_report, warn = FALSE), collapse = "\n")
    expect_match(html, "still those of its example")
    session$setInputs(sf_premium_1 = 45e6)
    html <- paste(readLines(output$download_report, warn = FALSE), collapse = "\n")
    expect_no_match(html, "still those of its example")
    expect_match(html, "TVaR allocated by line")
    expect_match(html, "Standard formula")
    expect_match(html, "sum of the lines' VaR on their own less the VaR of their total", fixed = TRUE)
    sf <- utils::read.csv(output$download_sf)
    expect_true(all(c("geographical_diversification", "np_adjustment") %in% names(sf)))
    expect_identical(utils::tail(sf$name, 1), "Total")
    skip_if_not_installed("writexl")
    skip_if_not_installed("readxl")
    sheets <- readxl::excel_sheets(output$download_excel)
    expect_true(all(c("Standard formula", "Standard formula total", "Lines") %in% sheets))
    lines <- as.data.frame(readxl::read_excel(output$download_excel, "Lines"))
    expect_identical(lines$Line, c("Motor", "Property", "Liability"))
    #with volumes the tool cannot read, the workbook says why it has no standard formula
    kept <- or_default(input$sf_premium_1, 0)
    session$setInputs(sf_premium_1 = NA_real_)
    reason <- readxl::read_excel(output$download_excel, "Standard formula")
    expect_identical(names(reason), "Not in this workbook")
    expect_match(reason[[1]], "cannot read those of segment 1")
    expect_false("Standard formula total" %in% readxl::excel_sheets(output$download_excel))
    session$setInputs(sf_premium_1 = kept)
    expect_identical(lines[["Claim size"]][2], "Pareto (1.8, 20000)")
    spec <- list(described = list(A = list(frequency = "Poisson", frequency_params = 0.004, severity = "Pareto", severity_params = c(1.5, 1e5))))
    expect_identical(unlist(pfo_line_rows(spec, "A"), use.names = FALSE), c("A", "Poisson (0.004)", "Pareto (1.5, 100000)"))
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

test_that("the correlations of uploaded columns stay with their columns, also in a file saved before the losses are uploaded again", {
  skip_server_on_cran()
  path <- tempfile(fileext = ".csv")
  file <- tempfile(fileext = ".txt")
  on.exit(unlink(c(path, file)))
  set.seed(1)
  utils::write.csv(data.frame(A = stats::rexp(1000), B = stats::rexp(1000), C = stats::rexp(1000), D = stats::rexp(1000)), path, row.names = FALSE)
  losses <- list(datapath = path, name = "sims.csv")
  settings <- list(line_source = "model", n_lines = 3, upload_header = TRUE, upload_sep = ",", upload_dec = ".", cat_source = "none", copula = "gaussian",
                   corr_mode = "matrix", corr_all = 0.1, level = "0.99", seed = 1)
  shiny::testServer(portfolio_tool_Server, {
    do.call(session$setInputs, utils::modifyList(settings, list(line_source = "upload")))
    session$setInputs(upload_file = losses)
    session$setInputs(upload_columns = c("A", "B", "C", "D"))
    do.call(session$setInputs, stats::setNames(list(0.8, 0.3, 0.5), c(corr_id(1, 2), corr_id(2, 3), corr_id(3, 4))))
    session$setInputs(upload_columns = c("B", "C", "D"))
    expect_equal(correlation()["B", "C"], 0.3)
    expect_equal(correlation()["C", "D"], 0.5)
    session$setInputs(upload_columns = c("D", "C", "A", "B"))
    expect_equal(correlation()[upper.tri(diag(4))], c(0.5, 0.1, 0.1, 0.1, 0.3, 0.8))
    file.copy(output$save_settings, file, overwrite = TRUE)
  })
  shiny::testServer(portfolio_tool_Server, {
    do.call(session$setInputs, settings)
    session$setInputs(load_settings = list(datapath = file, name = "four.txt"))
    session$setInputs(line_source = "upload")
    # saved again without the losses, it still has their columns and correlations
    again <- read_settings_file(output$save_settings, pfo_settings_tool)$values
    expect_identical(again[c("upload_columns", "corr_matrix")], read_settings_file(file, pfo_settings_tool)$values[c("upload_columns", "corr_matrix")])
    session$setInputs(upload_file = losses)
    session$setInputs(upload_columns = c("B", "A"))
    expect_equal(correlation()["A", "B"], 0.8)
  })
})

test_that("a correlation left blank does not lose the others of a settings file", {
  skip_server_on_cran()
  file <- tempfile(fileext = ".txt")
  on.exit(unlink(file))
  inputs <- list(line_source = "model", n_lines = 3, cat_source = "none", corr_mode = "matrix", corr_all = 0.25)
  shiny::testServer(portfolio_tool_Server, {
    do.call(session$setInputs, c(inputs, list(corr_1_2 = 0.6, corr_1_3 = NA, corr_2_3 = 0.4)))
    file.copy(output$save_settings, file, overwrite = TRUE)
  })
  shiny::testServer(portfolio_tool_Server, {
    do.call(session$setInputs, inputs)
    session$setInputs(load_settings = list(datapath = file, name = "blank.txt"))
    expect_equal(c(corr_value(1, 2), corr_value(1, 3), corr_value(2, 3)), c(0.6, NA, 0.4))
  })
})

test_that("few claims a year are not shown as none, and claim sizes too large to be numbers are named", {
  skip_server_on_cran()
  shiny::testServer(portfolio_tool_Server, {
    session$setInputs(line_source = "model", n_lines = 2, cat_source = "none", line_f1_1 = 0.3, line_f1_2 = 0.004, n_sims = 1000, level = "0.99", copula = "gaussian",
                      corr_mode = "all", corr_all = 0.2, seed = 1)
    expect_match(output$lines_stats$html, "0.304", fixed = TRUE)
    # an amount typed as the meanlog
    session$setInputs(line_s1_1 = 5000, line_f1_1 = 5)
    expect_match(output$lines_stats$html, "logarithm of an amount", fixed = TRUE)
    session$setInputs(run = 1)
    expect_error(result(), "losses of Motor are too large to be numbers")
  })
})

test_that("the capital at each return period agrees with the run, and its range covers the capital of many years", {
  skip_slow_on_cran()
  netsimr_local_seed(1)
  make <- function(n, seed) simulate_portfolio(list(a = stats::rlnorm(n, 8, 1), b = stats::rgamma(n, 2, 1e-4)), 0.4, n = n, level = 0.99, seed = seed)
  p <- make(5000, 1)
  r <- pfo_return_periods(p)
  at <- r[r$return_period == 100, ]
  expect_equal(c(at$var, at$tvar), unlist(p$summary[3, c("var", "tvar")], use.names = FALSE))
  expect_equal(at$stand_alone_var, p$diversification[["stand_alone_var"]])
  expect_equal(at$diversification, p$diversification[["benefit_share"]])
  true <- pfo_return_periods(make(200000, 2))
  runs <- lapply(1:60, function(s) pfo_return_periods(make(1000, s)))
  covered <- vapply(runs, function(x) x$var_low <= true$var & (is.na(x$var_high) | x$var_high >= true$var), logical(nrow(true)))
  expect_gt(mean(covered), 0.92)
  # the standard error is the spread of the TVaR from run to run (1 in 10 years)
  expect_equal(mean(vapply(runs, function(x) x$tvar_se[2], 0)), stats::sd(vapply(runs, function(x) x$tvar[2], 0)), tolerance = 0.3)
  # one year beyond the 1 in 1,000 VaR has no upper end and no standard error
  expect_true(is.na(runs[[1]]$var_high[8]) && is.na(runs[[1]]$tvar_se[8]))
  # a catastrophe table of 1,000 years repeated in 20,000 simulations says no more than its 1,000 years
  few <- lapply(1:100, function(s) {
    x <- { set.seed(s); cat_years_spread(stats::rlnorm(1000, 8, 1), 20000) }
    pfo_return_periods(list(n = 20000, table_years = 1000, losses = data.frame(cat = x, total = x)), c(20, 100, 1000))
  })
  truth <- stats::qlnorm(c(0.95, 0.99), 8, 1)
  expect_gt(mean(vapply(few, function(r) r$var_low[1:2] <= truth & truth <= r$var_high[1:2], logical(2))), 0.9)
  expect_equal(mean(vapply(few, function(r) r$tvar_se[1], 0)), stats::sd(vapply(few, function(r) r$tvar[1], 0)), tolerance = 0.3)
  expect_true(is.na(few[[1]]$var_high[3]) && is.na(few[[1]]$tvar_se[3]))
  p$table_years <- 1000
  expect_match(as.character(do.call(netsimr_table, pfo_return_table(p))), "the 1,000 years of the catastrophe table, which the 5,000 simulations repeat", fixed = TRUE)
  expect_match(as.character(do.call(netsimr_table, pfo_return_table(make(1000, 3)))), "From", fixed = TRUE)
})

test_that("the chart of the total leaves out the few years far beyond the capital, and says so", {
  total <- c(stats::qexp(stats::ppoints(5000)), 500, 1000)
  chart <- pfo_total_chart(total, 6, 8)
  expect_lt(chart$xlim[2], 20)
  expect_match(chart$x_title, "(2 larger years not drawn)", fixed = TRUE)
  expect_identical(pfo_total_chart(total[1:5000], 6, 8)$x_title, "Total annual loss")
})

test_that("the report shows the correlations with the decimals they have", {
  file <- tempfile(fileext = ".html")
  on.exit(unlink(file))
  netsimr_local_seed(1)
  p <- simulate_portfolio(list(a = stats::rexp(1000), b = stats::rexp(1000)), 0.999, n = 1000, seed = 1)
  write_portfolio_report(file, p, list(source = "sims.csv", seed = 1))
  html <- paste(readLines(file, warn = FALSE), collapse = "\n")
  expect_match(html, "0.999", fixed = TRUE)
  expect_match(html, "uploaded from sims.csv.", fixed = TRUE)
  expect_match(html, "Capital by return period", fixed = TRUE)
})

test_that("the columns chosen are kept for another file with all of them, not for one with some of them", {
  skip_server_on_cran()
  file <- function(...) {
    path <- tempfile(fileext = ".csv")
    utils::write.csv(as.data.frame(lapply(c(...), function(name) stats::setNames(data.frame(1:1000), name))), path, row.names = FALSE)
    list(datapath = path, name = "sims.csv")
  }
  files <- list(file("Motor", "Property", "Cyber"), file("Motor", "Fire", "Theft"))
  saved <- tempfile(fileext = ".txt")
  on.exit(unlink(c(saved, vapply(files, `[[`, "", "datapath"))))
  writeLines(c("NetSimRSettings: Portfolio capital tool", "SettingsVersion: 1", "line_source: \"upload\"", "upload_columns: c(\"Cyber\", \"Motor\")"), saved)
  chosen <- NULL
  shiny::testServer(portfolio_tool_Server, {
    session$setInputs(line_source = "upload", upload_header = TRUE, upload_sep = ",", upload_dec = ".", cat_source = "none", upload_columns = c("Motor", "Property"))
    session$setInputs(upload_file = files[[1]])
    session$setInputs(upload_file = files[[2]])
    # a settings file for the first of them, while the second is there: its columns wait for their file
    session$setInputs(load_settings = list(datapath = saved, name = "saved.txt"))
    session$setInputs(upload_file = files[[1]])
  }, session = {
    s <- shiny::MockShinySession$new()
    unlockBinding("sendInputMessage", s)
    s$sendInputMessage <- function(inputId, message) if (inputId == "upload_columns") chosen <<- c(chosen, list(unlist(message$value)))
    s
  })
  expect_identical(chosen, list(c("Motor", "Property"), c("Motor", "Fire", "Theft"), c("Cyber", "Motor")))
})

test_that("parameters a distribution cannot have give a message, not an expected loss", {
  skip_server_on_cran()
  testServer(portfolio_tool_Server, {
    session$setInputs(line_source = "model", n_lines = 2, cat_source = "none", line_severity_1 = "Gamma", line_s1_1 = -1, line_s2_1 = 5000)
    expect_error(output$lines_stats, "Claim size of Motor: parameter 'shape' must be greater than 0")
    session$setInputs(line_severity_1 = "LogNormal", line_s1_1 = -1, line_s2_1 = -1)
    expect_error(output$lines_table, "parameter 'sdlog' must be at least 0")
    #a meanlog below 0 is one of claims below 1
    session$setInputs(line_s2_1 = 1)
    expect_match(output$lines_table$html, "LogNormal, mean")
  })
})

test_that("a parameter left blank is blank again after loading, and does not lose the correlations", {
  skip_server_on_cran()
  file <- tempfile(fileext = ".txt")
  on.exit(unlink(file))
  inputs <- list(line_source = "model", n_lines = 3, cat_source = "none", corr_mode = "matrix", corr_all = 0.25)
  testServer(portfolio_tool_Server, {
    do.call(session$setInputs, c(inputs, list(line_name_2 = "Fire", line_f1_2 = NA, line_s2_2 = NA, corr_1_2 = 0.6, corr_1_3 = 0.1, corr_2_3 = 0.4)))
    file.copy(output$save_settings, file, overwrite = TRUE)
  })
  testServer(portfolio_tool_Server, {
    sent <- list()
    session$sendInputMessage <- function(inputId, message) sent[[inputId]] <<- message
    do.call(session$setInputs, inputs)
    session$setInputs(load_settings = list(datapath = file, name = "blank.txt"))
    #(the box on the page is emptied, and a line not on the page is blank too)
    expect_identical(sent$line_f1_2$value, "NA")
    expect_null(sent$line_f2_2$value)
    expect_error(model_lines(), "Enter the claim count parameters of Fire")
    expect_equal(c(corr_value(1, 2), corr_value(1, 3), corr_value(2, 3)), c(0.6, 0.1, 0.4))
    session$setInputs(line_f1_2 = 5, line_s2_2 = 1000)
    expect_equal(model_lines()$Fire$severity_params, c(1.8, 1000))
  })
})

test_that("a file of one column is a portfolio beside a catastrophe line, and losses with the wrong sign are noted", {
  skip_server_on_cran()
  one <- tempfile(fileext = ".csv")
  negative <- tempfile(fileext = ".csv")
  on.exit(unlink(c(one, negative)))
  set.seed(1)
  utils::write.csv(data.frame(motor = stats::rexp(1000)), one, row.names = FALSE)
  utils::write.csv(data.frame(motor = -1000 * stats::rexp(1000), fire = -1000 * stats::rexp(1000)), negative, row.names = FALSE)
  semicolons <- tempfile(fileext = ".csv")
  writeLines(c("motor;fire", rep("1;2", 1000)), semicolons)
  testServer(portfolio_tool_Server, {
    session$setInputs(line_source = "upload", upload_header = TRUE, upload_sep = ",", upload_dec = ".", cat_source = "example", cat_seed = 1,
                      cat_retention = NA, copula = "gaussian", corr_mode = "all", corr_all = 0.2, level = "0.99", seed = 1,
                      upload_file = list(datapath = one, name = "one.csv"))
    session$setInputs(upload_columns = "motor")
    session$setInputs(run = 1)
    expect_identical(names(current()$portfolio$losses), c("motor", "Catastrophe", "total"))
    #a file of another separator still says so, and one column alone is not a portfolio
    session$setInputs(upload_file = list(datapath = semicolons, name = "semicolons.csv"))
    expect_error(upload_data(), "separator")
    session$setInputs(upload_file = list(datapath = one, name = "one.csv"), cat_source = "none")
    expect_error(upload_data(), "one column")
    #losses as negative amounts: the diversification is not a share of a VaR below 0
    session$setInputs(upload_file = list(datapath = negative, name = "negative.csv"))
    session$setInputs(upload_columns = c("motor", "fire"))
    expect_match(output$lines_table$html, "The mean of 'motor', 'fire' is below 0")
    session$setInputs(run = 2)
    expect_true(is.na(current()$portfolio$diversification[["benefit_share"]]))
    expect_output(print(current()$portfolio), "\\(the lines' VaR of -")
  })
})

test_that("a claim count with a mean above 10 million is refused before the run", {
  skip_server_on_cran()
  testServer(portfolio_tool_Server, {
    session$setInputs(line_source = "model", n_lines = 2, copula = "gaussian", corr_mode = "all", corr_all = 0, n_sims = 1000, level = "0.995", seed = 1)
    set <- function(frequency, f1, f2 = 1) {
      do.call(session$setInputs, stats::setNames(list(frequency, f1, f2), c(line_id("frequency", 1), line_id("f1", 1), line_id("f2", 1))))
    }
    set("Poisson", 1e7)
    expect_no_error(model_lines())
    set("Poisson", 1.2e7)
    expect_error(model_lines(), "Motor has a mean of 12,000,000 claims a year, and the most that can be simulated is 10,000,000")
    session$setInputs(run = 1)
    expect_error(current(), "Use a smaller claim count")
    # (the mean, not a parameter)
    set("Negative Binomial", 5000, 3000)
    expect_error(model_lines(), "15,000,000 claims")
  })
})

test_that("a run uses worker processes only when they are faster, with the same results", {
  line <- list(frequency = "Poisson", frequency_params = 5, severity = "LogNormal", severity_params = c(9, 1))
  spec <- list(lines = list(motor = line, property = line, cat = seq_len(2000)), correlation = 0.3, copula = "gaussian",
               df = 4, n = 2000, level = 0.99, seed = 1)
  asked <- list()
  original <- simulate_claims
  local_mocked_bindings(simulate_claims = function(..., parallel = FALSE) {
    asked[[length(asked) + 1]] <<- parallel
    original(..., parallel = parallel)
  })
  expected <- simulate_portfolio(spec$lines, correlation = 0.3, n = 2000, level = 0.99, seed = 1)
  asked <- list()
  expect_identical(pfo_simulate(spec)$losses, expected$losses)
  expect_identical(asked, list("auto", "auto"))

  # no worker can be started in a web browser
  asked <- list()
  local({
    local_mocked_bindings(netsimr_in_browser = function() TRUE)
    expect_identical(pfo_simulate(spec)$losses, expected$losses)
  })
  expect_identical(asked, list(FALSE, FALSE))

  # and a computer that does not let R start any runs it in the session
  local_mocked_bindings(simulate_claims = function(..., parallel = FALSE) {
    if (identical(parallel, "auto")) stop("no connection to the workers")
    original(..., parallel = parallel)
  })
  expect_identical(pfo_simulate(spec)$losses, expected$losses)

  # a line that cannot be simulated still gives its own error
  spec$lines$motor$severity_params <- c(9, -1)
  expect_error(pfo_simulate(spec), "Line 'motor' could not be simulated: .*sd of log")
})

test_that("a value at risk of 0 has no shares, and the workbook says what is shared", {
  skip_server_on_cran()
  set.seed(1)
  path <- tempfile(fileext = ".csv")
  utils::write.csv(data.frame(a = c(rep(0, 997), 1, 2, 3), b = c(rep(0, 998), 5, 6)), path, row.names = FALSE)
  testServer(portfolio_tool_Server, {
    session$setInputs(line_source = "upload", upload_file = list(datapath = path, name = "sims.csv"), upload_header = TRUE, upload_sep = ",", upload_dec = ".",
                      corr_mode = "all", corr_all = 0, copula = "gaussian", level = "0.99", seed = 1, allocation_measure = "var")
    session$setInputs(upload_columns = c("a", "b"), run = 1)
    expect_equal(allocation()$measure, "var")
    expect_no_error(pfo_allocation_table(allocation()))
    skip_if_not_installed("writexl")
    skip_if_not_installed("readxl")
    sheet <- readxl::read_excel(output$download_excel, "Allocation methods")
    expect_identical(unique(sheet$measure), "VaR")
    expect_equal(unique(sheet$level), 0.99)
  })
})

test_that("the report names a standard formula it could not have, and its settings have the measure now chosen", {
  skip_server_on_cran()
  testServer(portfolio_tool_Server, {
    session$setInputs(line_source = "model", n_lines = 2, copula = "gumbel", corr_mode = "all", corr_all = 0.3, n_sims = 1000, level = "0.99", seed = 1, allocation_measure = "tvar", run = 1)
    session$setInputs(allocation_measure = "var", sf_premium_1 = NA)
    html <- paste(readLines(output$download_report, warn = FALSE, encoding = "UTF-8"), collapse = "\n")
    expect_match(html, "Not in this report")
    expect_match(html, "cannot read those of segment 1")
    expect_match(html, "allocation_measure[^\n]*var")
    expect_match(html, "Kendall's tau of this correlation|Kendall&#39;s tau of this correlation")
    session$setInputs(sf_premium_1 = 4.5e7)
    expect_no_match(paste(readLines(output$download_report, warn = FALSE), collapse = "\n"), "Not in this report")
  })
})

test_that("a line of the simulator's download is its net claims", {
  results <- data.frame(claim_counts = 1:2, total_claims = c(10, 20), gross_claims = c(15, 60), largest_claim = c(5, 6))
  settings <- function(eel, al = "No Reinsurance Structure") list(reinsuranceStructureEEL = eel, reinsuranceStructureAL = al)
  layer <- sim_download_rows(settings("Limited Layer"), results)
  expect_identical(names(layer), c("claim_counts", "total_claims", "gross_claims", "net_claims", "largest_claim"))
  expect_equal(layer$net_claims, c(5, 40))
  expect_identical(pfo_guess_columns(names(layer)), "net_claims")
  #an exclusion's total claims are the net ones already
  for (s in list(settings("No Reinsurance Structure"), settings("Exclude Layer"), settings("Limited Layer", "Exclude Layer"))) expect_identical(sim_download_rows(s, results), results)
})
