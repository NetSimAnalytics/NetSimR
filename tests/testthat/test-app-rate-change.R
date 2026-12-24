#Browser tests of the rate change tool (helpers in helper-app.R)

rch_stats_say <- function(app, id, text) {
  app$wait_for_js(sprintf("(document.getElementById('%s') || {innerText: ''}).innerText.indexOf('%s') >= 0", id, text), timeout = 60 * 1000)
}

test_that("the rate change tool shows the example on every tab, and downloads it", {
  skip_if_no_app_browser()
  app <- start_netsimr_app("rate_change", "rate-change")
  on.exit(app$stop(), add = TRUE)
  app_click(app, "try_example")
  app_wait_for_inputs(app, list(source = "example", plan_source = "example", col_expiring_premium = "expiring_premium", segment = "class"), "the example")
  rch_stats_say(app, "rate_stats", "-0.6%")
  app_wait_for_chart(app, "steps_plot")
  app_set(app, segment = "underwriter", rate_tabs = "By segment")
  rch_stats_say(app, "segment_table", "Underwriter D")
  app_set(app, rate_tabs = "Largest changes")
  rch_stats_say(app, "largest", "R0142")
  policies <- utils::read.csv(app_download(app, "download_policies"))
  expect_equal(nrow(policies), 600)

  #a class that is no longer valued: its policies are left out, and the page says so
  app_goto(app, "renewals")
  id <- app$get_js("document.querySelector('#term_inputs select').id")
  do.call(app_set, c(list(app), stats::setNames(list("none"), id)))
  rch_stats_say(app, "problems_card", "no way to value it")
  expect_no_horizontal_scroll(app, "The Renewals tab")

  app_goto(app, "adequacy")
  rch_stats_say(app, "adequacy_stats", "91.9%")
  app_wait_for_chart(app, "adequacy_plot")
  app_goto(app, "plan")
  rch_stats_say(app, "plan_stats", "7 of 9")
  app_wait_for_chart(app, "plan_plot")
  expect_no_horizontal_scroll(app, "The Plan against actual tab")
  expect_true(app_bytes_contain(app_file_bytes(app_download(app, "download_plan_report")), "Rate Monitoring Report"))
  expect_app_logs_clean(app)
})

test_that("plans and results copied from a spreadsheet are pasted by year", {
  skip_if_no_app_browser()
  skip_if_not_installed("jsonlite")
  app <- start_netsimr_app("rate_change", "rate-change-paste")
  on.exit(app$stop(), add = TRUE)
  app_goto(app, "plan")
  app_set(app, plan_first = 2023, plan_years = 3)
  app$wait_for_js("!!document.getElementById('plan_premium_3') && !document.getElementById('plan_premium_4')", timeout = 30000)
  copied <- paste(c("2023\t1,000,000\t60%\t70%\t0%\t0%", "2024\t1,200,000\t60%\t62%\t5%\t2%", "2025\t1,500,000\t58%\t59%\t4%\t4%"), collapse = "\n")
  expect_match(app_paste(app, "plan_inputs", 0, 0, copied), "^Pasted")
  expect_equal(app_paste_column(app, "plan_inputs", 1), c("60", "60", "58"))
  rch_stats_say(app, "plan_stats", "3 of 3")
  expect_app_logs_clean(app)
})
