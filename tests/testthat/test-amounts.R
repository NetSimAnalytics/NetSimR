#how the tools and their reports write amounts (netsimr_amount(), R/tool_tables.R)

test_that("amounts are whole unless they are small, and a column is written alike", {
  expect_identical(netsimr_amount(c(12345.67, 1e6, -2500.4)), c("12,346", "1,000,000", "-2,500"))
  #whole numbers have no decimals at any size, and -0 is 0
  expect_identical(netsimr_amount(c(0, 7, -0.2 + 0.2)), c("0", "7", "0"))
  #small amounts (results in millions) keep enough decimals not to show as zero
  expect_identical(netsimr_amount(c(1.2345, 0.5)), c("1.23", "0.50"))
  expect_identical(netsimr_amount(0.001234), "0.00123")
  #a column takes the decimals of its largest amounts: the mean claim of claims in the thousands
  #is whole, even below 1,000
  claims <- c(523.4, 2000.5, 18000.25)
  expect_identical(netsimr_amount(mean(claims[1:2]), scale = claims), "1,262")
  expect_identical(netsimr_amount(claims[1], scale = claims), "523")
  #missing and infinite amounts are a dash; huge ones are in scientific notation
  expect_identical(netsimr_amount(c(NA, Inf, -Inf, NaN)), rep(netsimr_dash, 4))
  expect_identical(netsimr_amount(2e16), "2.000e+16")
  expect_identical(netsimr_amount(numeric(0)), character(0))
})

test_that("the distribution fitting tool writes claim sizes in whole amounts", {
  skip_server_on_cran()
  #claims with decimals, in the thousands: the tool rounded them to four significant digits
  set.seed(10)
  claims <- exp(rnorm(300, 8, 1.2)) + 0.37
  path <- tempfile(fileext = ".csv")
  on.exit(unlink(path), add = TRUE)
  utils::write.csv(data.frame(sev = claims), path, row.names = FALSE)
  shiny::testServer(distribution_fitting_tool_Server, {
    session$setInputs(file1 = list(datapath = path, name = "claims.csv"), data_includes_header = TRUE, sep = ",",
                      quote = "\"", dec = ".")
    session$setInputs(severity_var = "sev", severity_hist_bins = 20, sev_fit_log_scale = FALSE, execute_sev_analysis = 1)
    stats <- paste(as.character(output$sev_stats$html), collapse = "")
    expect_match(stats, formatC(round(mean(claims)), format = "d", big.mark = ","), fixed = TRUE)
    expect_match(stats, formatC(round(max(claims)), format = "d", big.mark = ","), fixed = TRUE)
    #the conditional tail expectations, whole too
    cte <- output$sev_cte_table$html
    expect_no_match(cte, "[0-9],[0-9]{3}[.][0-9]")
  })
})

test_that("the parameters of a claim size distribution in the units of the claims are amounts", {
  claims <- c(1500.25, 92000.5)
  cell <- function(name, value) paste(as.character(dft_param_cell(name, value, amounts = claims)), collapse = "")
  expect_match(cell("Scale", 91638.4), "91,638", fixed = TRUE)
  expect_match(cell("Std. dev.", 91942.7), "91,943", fixed = TRUE)
  #shapes and log-scale parameters keep their significant digits
  expect_match(cell("Shape", 0.66734), "0.6673", fixed = TRUE)
  expect_match(cell("mu", 10.1289), "10.13", fixed = TRUE)
  #the frequency's parameters (no claim sizes) are numbers
  expect_match(paste(as.character(dft_param_cell("Mean", 2.53456)), collapse = ""), "2.535", fixed = TRUE)
})

test_that("a setting's percentage is written as it was typed", {
  expect_identical(netsimr_percent_typed(c(22.5, 7, 87.5, 100, 0, 0.125) / 100), c("22.5%", "7%", "87.5%", "100%", "0%", "0.125%"))
  expect_identical(netsimr_percent_typed(NA_real_), netsimr_dash)
})
