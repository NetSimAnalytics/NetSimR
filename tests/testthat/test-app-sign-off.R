#The sign-off in the browser: in each tool, a work that is approved, saved and loaded in a new
#session is as it was approved, whatever tabs are then opened, until a setting or the data changes.
#Helpers are in helper-app.R.

sign_note <- function(app) {
  html <- app$get_value(output = "sign_note")$html
  trimws(gsub("\\s+", " ", gsub("<[^>]+>", " ", paste(html, collapse = " "))))
}

wait_for_sign_note <- function(app, text) {
  tryCatch(app_wait_for(function() grepl(text, sign_note(app), fixed = TRUE), paste0("the sign-off to say '", text, "'"), timeout = 20),
           error = function(e) stop(conditionMessage(e), "; it says: ", sign_note(app), call. = FALSE))
  app_idle(app)
}

approve <- function(app) {
  app_set(app, sign_prepared_by = "Pat Preparer", sign_reviewed_by = "Robin Reviewer", sign_comments = "First line\nsecond: 5% & \"more\"")
  app_set(app, sign_status = "approved")
  wait_for_sign_note(app, "Nothing has changed since.")
}

#loads the settings in a new session, uploads the data with `upload(app)`, opens every tab, then
#makes a change with `change(app)`
expect_sign_off_kept <- function(tool, settings, load_id, change, upload = NULL, tabs = NULL) {
  app <- start_netsimr_app(tool, paste0(tool, "-signed"))
  on.exit(app$stop(), add = TRUE)
  if (!is.null(tabs)) app_goto(app, tabs[1])
  app_upload(app, load_id, settings)
  app_wait_for_inputs(app, list(sign_status = "approved", sign_prepared_by = "Pat Preparer", sign_reviewed_by = "Robin Reviewer",
                                sign_comments = "First line\nsecond: 5% & \"more\""), "the sign-off of the file")
  if (!is.null(upload)) {
    wait_for_sign_note(app, "Upload its data file")
    upload(app)
  }
  wait_for_sign_note(app, "Nothing has changed since.")
  all_tabs <- unlist(app$get_js("Array.from(document.querySelectorAll('.navbar a[data-value]')).map(function (e) { return e.dataset.value; })"))
  for (tab in all_tabs) app_goto(app, tab)
  expect_match(sign_note(app), "Nothing has changed since.", fixed = TRUE, label = paste("the sign-off after opening every tab of", tool))
  if (!is.null(tabs)) app_goto(app, tabs[1])
  change(app)
  wait_for_sign_note(app, "Changed since it was approved.")
  expect_app_logs_clean(app)
}

motor_csv <- function() {
  path <- file.path(tempdir(), "motor.csv")
  utils::write.csv(simulated_motor_claims, path, row.names = FALSE)
  path
}

test_that("the reserving tool keeps a sign-off with its data", {
  skip_if_no_app_browser()
  app <- start_netsimr_app("reserving", "reserving-sign")
  on.exit(app$stop(), add = TRUE)
  app_goto(app, "data")
  app_set(app, data_source = "upload")
  app_upload(app, "file1", motor_csv())
  app_wait_for_inputs(app, list(value_col = "paid", premium_col = "earned_premium"), "the file's columns")
  app_set(app, cumulative = "incremental", average = "simple", tail_method = "exponential", exclusion_reason = "A late large loss")
  app_goto(app, "ultimates")
  app_set(app, method_all = "bf", method_reason = "Immature")
  app_goto(app, "data")
  approve(app)
  settings <- app_download(app, "save_settings")
  expect_sign_off_kept("reserving", settings, "load_settings", tabs = "data",
                       upload = function(app) app_upload(app, "file1", motor_csv()),
                       change = function(app) app_set(app, average = "volume"))
})

test_that("the claims simulator keeps a sign-off, and its report follows it", {
  skip_if_no_app_browser()
  app <- start_netsimr_app("simulator", "simulator-sign")
  on.exit(app$stop(), add = TRUE)
  app_goto(app, "simulator")
  #values of a distribution no longer chosen are not part of the work
  app_set(app, sevDistr = "Gamma")
  app_set(app, sevDistr = "LogNormal", numberOfSimulations = 2000)
  app$click("settingsIO_load_example", wait_ = FALSE)
  app_wait_for_notification(app, "Loaded example")
  Sys.sleep(1)
  app_idle(app)
  app_set(app, numberOfSimulations = 2000)
  approve(app)
  settings <- app_download(app, "settingsIO_save")
  app$click("RunSimulations", wait_ = FALSE)
  app_goto(app, "report")
  app$wait_for_js("!!document.querySelector('.sim-report-frame')", timeout = 60000)
  frame <- function() app$get_js("document.querySelector('.sim-report-frame').getAttribute('srcdoc')")
  expect_match(frame(), "Reviewed by Robin Reviewer", fixed = TRUE)
  expect_match(frame(), "id=\"settings-file\"", fixed = TRUE)
  app_set(app, sign_reviewed_by = "Sam Second")
  app_wait_for(function() grepl("Reviewed by Sam Second", frame(), fixed = TRUE), "the report to follow the sign-off")
  expect_sign_off_kept("simulator", settings, "settingsIO_load", tabs = "simulator", change = function(app) app_set(app, numberOfSimulations = 3000))
})

test_that("the distribution fitting tool keeps a sign-off with its data", {
  skip_if_no_app_browser()
  app <- start_netsimr_app("distribution", "distribution-sign")
  on.exit(app$stop(), add = TRUE)
  app_goto(app, "data")
  app_upload(app, "file1", app_claims_csv())
  approve(app)
  settings <- app_download(app, "save_settings")
  expect_sign_off_kept("distribution", settings, "load_settings", tabs = "data",
                       upload = function(app) app_upload(app, "file1", app_claims_csv()),
                       change = function(app) app_set(app, data_includes_header = FALSE))
})

test_that("the GLM fitting tool keeps a sign-off with its data, and the report is of the fit", {
  skip_if_no_app_browser()
  import <- function(app) {
    app_goto(app, "data")
    app_upload(app, "csv_file", app_claims_csv())
    app$click("submit", wait_ = FALSE)
    app_idle(app)
  }
  app <- start_netsimr_app("glm", "glm-sign")
  on.exit(app$stop(), add = TRUE)
  import(app)
  app_goto(app, "model")
  app_set(app, response_variable = "claim_count", glm_distribution = "poisson", formula = "age + region")
  app$click("fit_model", wait_ = FALSE)
  app_idle(app)
  app_goto(app, "settings")
  approve(app)
  settings <- app_download(app, "DownloadDataHandlerConf")
  expect_sign_off_kept("glm", settings, "load_config", tabs = "settings",
                       upload = function(app) {
                         import(app)
                         app_goto(app, "settings")
                       },
                       change = function(app) app_set(app, formula = "age"))
})

test_that("the reinsurance pricing tool keeps a sign-off", {
  skip_if_no_app_browser()
  app <- start_netsimr_app("reinsurance", "reinsurance-sign")
  on.exit(app$stop(), add = TRUE)
  app_goto(app, "layer")
  approve(app)
  settings <- app_download(app, "save_settings")
  expect_sign_off_kept("reinsurance", settings, "load_settings", tabs = "layer", change = function(app) app_set(app, loading = 30))
})

test_that("the portfolio tool keeps a sign-off", {
  skip_if_no_app_browser()
  app <- start_netsimr_app("portfolio", "portfolio-sign")
  on.exit(app$stop(), add = TRUE)
  app_goto(app, "lines")
  approve(app)
  settings <- app_download(app, "save_settings")
  expect_sign_off_kept("portfolio", settings, "load_settings", tabs = "lines", change = function(app) app_set(app, copula = "t"))
})

test_that("the rate change tool keeps a sign-off", {
  skip_if_no_app_browser()
  app <- start_netsimr_app("rate_change", "rate-change-sign")
  on.exit(app$stop(), add = TRUE)
  app_goto(app, "renewals")
  app_set(app, source = "example")
  app_wait_for_inputs(app, list(col_expiring_premium = "expiring_premium", segment = "class"), "the columns of the example")
  approve(app)
  settings <- app_download(app, "save_settings")
  expect_sign_off_kept("rate_change", settings, "load_settings", tabs = "renewals", change = function(app) app_set(app, plan_trend = 7))
})
