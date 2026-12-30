#the About card of the tools, the citation and the reports' footer

test_that("the issue forms open with the tool and the version filled in", {
  link <- netsimr_issue_link("bug_report.yml", "Portfolio capital tool")
  expect_match(link, "^https://github.com/NetSimAnalytics/NetSimR/issues/new[?]template=bug_report.yml&")
  expect_match(link, "tool=Portfolio%20capital%20tool", fixed = TRUE)
  expect_match(link, paste0("version=", netsimr_version()), fixed = TRUE)
})

test_that("the citation of the tools is the package's", {
  text <- netsimr_citation_text("0.4.0", "2026")
  expect_identical(text, paste("Parizas, Y. (2026). NetSimR: Non-Life Actuarial Pricing, Reserving, Reinsurance and Capital.",
                               "R package version 0.4.0. https://doi.org/10.32614/CRAN.package.NetSimR"))
  citation_file <- system.file("CITATION", package = "NetSimR")
  skip_if(!nzchar(citation_file), "the CITATION file is not installed")
  entry <- utils::readCitationFile(citation_file, meta = list(Version = "0.4.0", `Date/Publication` = "2026-12-01 10:00:00 UTC"))
  expect_true(nzchar(format(entry, style = "text")))
  expect_identical(attr(unclass(entry)[[1]], "textVersion"), text)
})

test_that("every tool's About card links the website, the tools online and GitHub, and the reports link the website", {
  skip_slow_on_cran()
  skip_if_not_installed("htmltools")
  for (ui in list(shiny_simulator_ui, distribution_fitting_tool_UI, GLMFittingToolUI, reserving_tool_UI,
                  reinsurance_pricing_tool_UI, portfolio_tool_UI, rate_change_tool_UI, claims_inflation_tool_UI, data_check_tool_UI)) {
    page <- as.character(htmltools::renderTags(ui(NULL))$html)
    expect_match(page, "Cite: ", fixed = TRUE)
    expect_match(page, "https://netsimr.netsimanalytics.com/articles/try-online.html", fixed = TRUE)
    expect_match(page, "https://netsimr.netsimanalytics.com/articles/it-security.html", fixed = TRUE)
    expect_match(page, "https://github.com/NetSimAnalytics/NetSimR\"", fixed = TRUE)
    expect_match(page, "issues/new?template=bug_report.yml", fixed = TRUE)
    expect_match(page, "href=\"https://netsimanalytics.com/\"", fixed = TRUE)
    expect_match(page, "href=\"mailto:hello@netsimanalytics.com\"", fixed = TRUE)
    expect_match(page, "href=\"https://www.linkedin.com/company/netsim-analytics\"", fixed = TRUE)
  }
  footer <- as.character(netsimr_report_footer("1 December 2026, 10:00"))
  expect_match(footer, "href=\"https://netsimr.netsimanalytics.com/\"", fixed = TRUE)
  expect_match(footer, "Generated with NetSimR", fixed = TRUE)
})

test_that("a report's source names the permission to share it, and its page does not", {
  file <- tempfile(fileext = ".html")
  on.exit(unlink(file))
  netsimr_write_report(file, "Title", "Eyebrow", list(list(id = "a", title = "A", content = "Text")))
  html <- paste(readLines(file, encoding = "UTF-8"), collapse = "\n")
  expect_match(html, "may be shared with the report", fixed = TRUE)
  expect_no_match(gsub("<!--.*?-->", "", html), "may be shared", fixed = TRUE)
  copyrights <- paste(readLines(system.file("COPYRIGHTS", package = "NetSimR")), collapse = " ")
  expect_match(copyrights, "additional permission under section 7", fixed = TRUE)
})

test_that("a tool's report button brings a line with a link to the custom tools page", {
  skip_slow_on_cran()
  button <- as.character(netsimr_report_button("download_report"))
  expect_match(button, "netsimr-report-download", fixed = TRUE)
  expect_match(button, "btn-outline-dft", fixed = TRUE)
  expect_match(button, "Report (HTML)", fixed = TRUE)
  script <- as.character(netsimr_report_contact_script())
  expect_match(script, "https://netsimr.netsimanalytics.com/articles/custom-tools.html", fixed = TRUE)
  expect_no_match(script, "@url@", fixed = TRUE)
  # every tool's page has the script
  skip_if_not_installed("htmltools")
  for (ui in list(shiny_simulator_ui, distribution_fitting_tool_UI, GLMFittingToolUI, reserving_tool_UI,
                  reinsurance_pricing_tool_UI, portfolio_tool_UI, rate_change_tool_UI, claims_inflation_tool_UI, data_check_tool_UI)) {
    expect_match(as.character(htmltools::renderTags(ui(NULL))$head), "netsimr-report-contact", fixed = TRUE)
  }
})
