#Browser tests of the portfolio capital tool (helpers in helper-app.R)

pfo_wait_for_text <- function(app, id, regex) {
  tryCatch(
    app_wait_for(function() grepl(regex, app_text(app, paste0("#", id)), perl = TRUE),
                 paste("#", id, "to match", regex), timeout = 60),
    error = function(e) stop("#", id, " did not match ", regex, "; it reads: ", app_text(app, paste0("#", id)), call. = FALSE)
  )
}

test_that("the portfolio tool sets the lines and their dependence, and measures the capital", {
  skip_if_no_app_browser()
  app <- start_netsimr_app("portfolio", "portfolio")
  on.exit(app$stop(), add = TRUE)

  app_goto(app, "lines")
  pfo_wait_for_text(app, "lines_table", "Negative Binomial, mean 8")
  #a fourth line, and a new distribution with its own parameters
  app_set(app, n_lines = 4)
  app$wait_for_js("!!document.getElementById('line_name_4')", timeout = 30000)
  app_set(app, line_severity_4 = "Gamma")
  app_wait_for_inputs(app, list(line_s1_4 = 2, line_s2_4 = 5000), "the Gamma defaults")
  pfo_wait_for_text(app, "lines_stats", "(?i)lines\\s+4")
  expect_no_horizontal_scroll(app, "The Lines tab")

  app_goto(app, "dependence")
  app_set(app, corr_mode = "matrix")
  app$wait_for_js("!!document.getElementById('corr_3_4')", timeout = 30000)
  app_set(app, corr_1_2 = 0.9, corr_1_3 = 0.9, corr_2_3 = -0.9)
  pfo_wait_for_text(app, "dependence_stats", "Not valid")
  app_set(app, corr_2_3 = 0.8)
  pfo_wait_for_text(app, "dependence_stats", "Valid")

  app_goto(app, "capital")
  app_set(app, n_sims = 5000)
  app_click(app, "run")
  pfo_wait_for_text(app, "capital_stats", "(?i)diversification")
  expect_match(app_text(app, "#capital_table"), "Marine")
  app_wait_for_chart(app, "capital_plot")
  app$set_inputs(capital_tabs = "Dependence", wait_ = FALSE)
  app_wait_for_chart(app, "rank_plot")
  app$set_inputs(capital_tabs = "Return periods", wait_ = FALSE)
  pfo_wait_for_text(app, "return_table", "1 in 1,000")
  expect_no_horizontal_scroll(app, "The return periods")
  report <- app_download(app, "download_report")
  expect_true(app_bytes_contain(app_file_bytes(report), "Portfolio Capital Report"))
  expect_app_logs_clean(app)
})

test_that("a correlation matrix copied from a spreadsheet is pasted whole", {
  skip_if_no_app_browser()
  skip_if_not_installed("jsonlite")
  app <- start_netsimr_app("portfolio", "portfolio-paste")
  on.exit(app$stop(), add = TRUE)
  app_goto(app, "dependence")
  app_set(app, corr_mode = "matrix")
  app$wait_for_js("!!document.getElementById('corr_2_3')", timeout = 30000)
  shown <- function() vapply(c("corr_1_2", "corr_1_3", "corr_2_3"), function(id) app$get_js(sprintf("document.getElementById('%s').value", id)), "",
                             USE.NAMES = FALSE)
  matrix_text <- function(...) paste(c(...), collapse = "\n")
  expect_match(app_paste(app, "corr_inputs", 1, 2, matrix_text("1\t0.5\t0.2", "0.5\t1\t10%", "0.2\t0.1\t1")), "^Pasted the 3 correlations")
  expect_equal(shown(), c("0.5", "0.2", "0.1"))
  #with the lines' names, and only the half below the diagonal filled in
  expect_match(app_paste(app, "corr_inputs", 0, 1, matrix_text("\tA\tB\tC", "A\t1\t\t", "B\t0.3\t1\t", "C\t0.4\t0.6\t1")), "^Pasted")
  expect_equal(shown(), c("0.3", "0.4", "0.6"))
  #headed by the lines' names, it is read by them in any order, and a heading that is no line's is refused
  lines <- app$get_js("Array.from(document.querySelectorAll('#corr_inputs .dft-grid-head')).map(function(e){return e.innerText.trim()})")
  lines <- unlist(lines)
  turned <- matrix_text(paste0("\t", lines[3], "\t", lines[1], "\t", lines[2]), paste0(lines[3], "\t1\t0.7\t0.8"),
                        paste0(lines[1], "\t0.7\t1\t0.5"), paste0(lines[2], "\t0.8\t0.5\t1"))
  expect_match(app_paste(app, "corr_inputs", 0, 1, turned), "^Pasted the 3 correlations")
  expect_equal(shown(), c("0.5", "0.7", "0.8"))
  expect_match(app_paste(app, "corr_inputs", 0, 1, sub(lines[1], "Other", turned, fixed = TRUE)), "Give them the same names")
  app_paste(app, "corr_inputs", 0, 1, matrix_text("1\t0.3\t0.4", "0.3\t1\t0.6", "0.4\t0.6\t1"))
  expect_equal(shown(), c("0.3", "0.4", "0.6"))
  expect_match(app_paste(app, "corr_inputs", 0, 1, matrix_text("1\t0.5\t0.2", "0.4\t1\t0.1", "0.2\t0.1\t1")), "not symmetric")
  expect_equal(shown(), c("0.3", "0.4", "0.6"))
})

test_that("premiums pasted from a spreadsheet give each line's return on capital", {
  skip_if_no_app_browser()
  skip_if_not_installed("jsonlite")
  app <- start_netsimr_app("portfolio", "portfolio-return")
  on.exit(app$stop(), add = TRUE)
  app_goto(app, "capital")
  app_set(app, n_sims = 5000)
  app_click(app, "run")
  pfo_wait_for_text(app, "capital_stats", "(?i)diversification")
  app$set_inputs(capital_tabs = "Return on capital", wait_ = FALSE)
  pfo_wait_for_text(app, "roc_table", "Enter the premiums")
  expect_match(app_paste(app, "roc_inputs", 0, 0, "400,000\t25%\n750,000\t30%\n550,000\t28%"), "^Pasted")
  app_wait_for_inputs(app, list(roc_premium_3 = 550000, roc_expenses_1 = 25, roc_expenses_3 = 28), "the pasted premiums and expenses")
  pfo_wait_for_text(app, "roc_table", "A line above the total's return")
  app_wait_for_chart(app, "roc_plot")
  pfo_wait_for_text(app, "roc_methods_table", "(?i)shapley")
  expect_no_horizontal_scroll(app, "The return on capital")
  expect_app_logs_clean(app)
})

test_that("a file for each line is uploaded together, and their years are kept as they are", {
  skip_if_no_app_browser()
  app <- start_netsimr_app("portfolio", "portfolio-files")
  on.exit(app$stop(), add = TRUE)
  dir.create(folder <- tempfile("files"))
  set.seed(2)
  shock <- stats::rnorm(2000)
  for (line in c("Motor", "Fire")) {
    utils::write.csv(data.frame(sim = 1:2000, net_claims = exp(10 + shock + stats::rnorm(2000))), file.path(folder, paste0(line, ".csv")), row.names = FALSE)
  }
  app_goto(app, "lines")
  app_set(app, line_source = "upload")
  app$upload_file(upload_file = file.path(folder, c("Motor.csv", "Fire.csv")), wait_ = FALSE)
  pfo_wait_for_text(app, "lines_table", "Motor and Fire have a correlation of 0.")
  app_goto(app, "dependence")
  pfo_wait_for_text(app, "dependence_stats", "(?i)tail dependence")
  app_set(app, upload_order = "file")
  pfo_wait_for_text(app, "dependence_stats", "(?i)no copula is used")
  shown <- function(id) isTRUE(app$get_js(sprintf("document.getElementById('%s').offsetParent !== null", id)))
  app_wait_for(function() !shown("copula") && !shown("corr_all"), "the copula's settings to go")
  expect_no_horizontal_scroll(app, "The Dependence tab with the years as uploaded")
  app_goto(app, "capital")
  app_click(app, "run")
  pfo_wait_for_text(app, "capital_stats", "In the order uploaded")
  if (nzchar(Sys.getenv("NETSIMR_SHOT"))) {
    app_goto(app, "dependence")
    app$get_screenshot(file.path(Sys.getenv("NETSIMR_SHOT"), "own-dependence.png"))
    app_goto(app, "lines")
    app$get_screenshot(file.path(Sys.getenv("NETSIMR_SHOT"), "own-lines.png"))
  }
  expect_app_logs_clean(app)
})
