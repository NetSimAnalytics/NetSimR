#Browser tests of the reinsurance pricing tool (helpers in helper-app.R)

#waits until an output's text matches a regular expression; on a timeout, the error shows
#the text it had
xlp_wait_for_text <- function(app, id, regex) {
  tryCatch(
    app_wait_for(function() grepl(regex, app_text(app, paste0("#", id)), perl = TRUE),
                 paste("#", id, "to match", regex), timeout = 60),
    error = function(e) stop("#", id, " did not match ", regex, "; it reads: ", app_text(app, paste0("#", id)), call. = FALSE)
  )
}

#the burning cost of the example for a layer, as the server finds it
xlp_expected_rate <- function(deductible, limit, reinstatements = 1) {
  burning_cost(xl_large_losses, xl_premium[, c("year", "premium")], deductible, limit,
               aggregate_limit = (reinstatements + 1) * limit, inflation = 0.04, rating_year = 2025,
               development = stats::setNames(xl_premium$development, xl_premium$year),
               premium_index = stats::setNames(xl_premium$rate_index, xl_premium$year), threshold = 5e5)$rate
}

test_that("the reinsurance pricing tool rates the experience and the exposure, and prices the layer", {
  skip_if_no_app_browser()
  app <- start_netsimr_app("reinsurance", "reinsurance-pricing")
  on.exit(app$stop(), add = TRUE)

  app_goto(app, "experience")
  xlp_wait_for_text(app, "experience_stats", netsimr_percent(xlp_expected_rate(1e6, 4e6), 2))
  expect_match(app_text(app, "#burning_cost_table"), "2015")
  app_wait_for_chart(app, "burning_cost_plot")
  app$set_inputs(experience_tabs = "Pareto fit", wait_ = FALSE)
  app_wait_for_chart(app, "pareto_plot")

  #another layer, set on the Layer tab, rates again
  app_goto(app, "layer")
  app_set(app, deductible = 2e6)
  xlp_wait_for_text(app, "layer_stats", "4,000,000 xs 2,000,000")
  xlp_wait_for_text(app, "glance_table", netsimr_percent(xlp_expected_rate(2e6, 4e6), 2))
  app_wait_for_chart(app, "layer_losses_plot")

  #the casualty example, on its claim size distribution
  app_goto(app, "exposure")
  xlp_wait_for_text(app, "exposure_table", "(?i)of sum insured")
  app_set(app, profile_example = "casualty")
  xlp_wait_for_text(app, "exposure_table", "(?i)policy limit")
  expected <- casualty_exposure_rating(xl_casualty_profile, 2e6, 4e6, "LogNormal", c(10, 2), 0.55)
  xlp_wait_for_text(app, "exposure_stats", netsimr_percent(expected$rate, 2))
  app$set_inputs(exposure_tabs = "Curve", wait_ = FALSE)
  app_wait_for_chart(app, "curve_plot")

  #the pricing: the credibility button sets the weight of the experience
  app_goto(app, "pricing")
  xlp_wait_for_text(app, "pricing_stats", "50% Burning cost")
  app_set(app, full_credibility = 100)
  app_click(app, "use_credibility")
  app_wait_for(function() !identical(app_inputs(app, "experience_weight")$experience_weight, 50L) &&
                 !identical(app_inputs(app, "experience_weight")$experience_weight, 50),
               "the credibility weight", timeout = 30)
  app_wait_for_chart(app, "method_plot")
  expect_match(app_text(app, "#pricing_table"), "Blended")
  expect_app_logs_clean(app)
})

test_that("columns copied from a spreadsheet are pasted into the years' premiums, indices and development", {
  skip_if_no_app_browser()
  skip_if_not_installed("jsonlite")
  app <- start_netsimr_app("reinsurance", "reinsurance-paste")
  on.exit(app$stop(), add = TRUE)
  app_goto(app, "experience")
  app$wait_for_js("!!document.querySelector('#year_inputs [data-paste-row]')", timeout = 60000)
  years <- unlist(app$get_js("Array.from(document.querySelectorAll('#year_inputs .xlp-year-name')).map(function (e) { return e.innerText; })"))
  n <- length(years)
  premium <- 40000000 + 1000000 * seq_len(n)
  block <- paste(years, format(premium, big.mark = ",", trim = TRUE, scientific = FALSE), paste0(100 + seq_len(n), "%"), "1.05", sep = "\t", collapse = "\n")
  expect_match(app_paste(app, "year_inputs", 0, 0, block),
               paste0("Pasted the premiums, rate indices and development factors of ", n, " years, ", years[1], " to ", years[n]), fixed = TRUE)
  expect_equal(app_paste_column(app, "year_inputs", 0), format(premium, big.mark = ",", trim = TRUE, scientific = FALSE))
  expect_equal(as.numeric(app_paste_column(app, "year_inputs", 1)), 1 + seq_len(n) / 100)
  expect_equal(app_paste_column(app, "year_inputs", 2), rep("1.05", n))
})

test_that("a loss file in another language has no rate until its columns are chosen", {
  skip_if_no_app_browser()
  file <- file.path(tempdir(), "schaden.csv")
  on.exit(unlink(file), add = TRUE)
  utils::write.csv(data.frame(Schadennr = 1:6, Jahr = 2019:2024, Betrag = c(3, 1, 2, 4, 1, 6) * 1e6), file, row.names = FALSE)
  app <- start_netsimr_app("reinsurance", "reinsurance-columns")
  on.exit(app$stop(), add = TRUE)
  app_goto(app, "experience")
  app_set(app, loss_source = "upload")
  app_upload(app, "loss_file", file)
  xlp_wait_for_text(app, "experience_stats", "Choose the year and amount columns of the losses")
  expect_identical(app_inputs(app, c("loss_year_col", "loss_amount_col"))[c("loss_year_col", "loss_amount_col")], list(loss_year_col = "", loss_amount_col = ""))
  expect_identical(app$get_js("document.querySelector('#loss_year_col-selectized').placeholder"), "Choose the column")
  if (nzchar(Sys.getenv("NETSIMR_SHOT"))) app$get_screenshot(Sys.getenv("NETSIMR_SHOT"))
  app$set_inputs(loss_year_col = "Jahr", loss_amount_col = "Betrag", wait_ = FALSE)
  app_wait_for_inputs(app, list(first_year = 2019, last_year = 2024), "the years of the file")
  expect_no_match(app_text(app, "#experience_stats"), "Choose the year and amount")
  expect_app_logs_clean(app)
})
