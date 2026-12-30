#in a web browser (webR, as on the package's website) the tools leave out what needs worker
#processes or a database

test_that("the tools know when they run in a web browser", {
  expect_false(netsimr_in_browser())
})

test_that("in a web browser the simulator has no processing choice and the GLM tool no database", {
  skip_slow_on_cran()
  skip_if_not_installed("htmltools")
  page_text <- function(ui) as.character(htmltools::renderTags(ui(NULL))$html)
  expect_match(page_text(shiny_simulator_ui), "id=\"processing\"", fixed = TRUE)
  expect_match(page_text(GLMFittingToolUI), "value=\"Database\"", fixed = TRUE)
  local_mocked_bindings(netsimr_in_browser = function() TRUE)
  expect_no_match(page_text(shiny_simulator_ui), "id=\"processing\"", fixed = TRUE)
  glm <- page_text(GLMFittingToolUI)
  expect_no_match(glm, "value=\"Database\"", fixed = TRUE)
  expect_match(glm, "value=\"CSV File\"", fixed = TRUE)
})

test_that("in a web browser the simulator runs without workers, even when a settings file asks for them", {
  skip_server_on_cran()
  local_mocked_bindings(netsimr_in_browser = function() TRUE)
  shiny::testServer(shiny_simulator_server, {
    session$setInputs(freqDistr = "Poisson", lamda = 3, sevDistr = "LogNormal", mu = 6, sigma = 1.5,
                      numberOfSimulations = 500, seedSetBinary = TRUE, seedValue = 1, processing = "parallel",
                      pareto_slice_times = 0, sevCapBinary = FALSE, sevTruncateAtZero = FALSE,
                      reinsuranceStructureEEL = "No Reinsurance Structure", reinsuranceStructureAL = "No Reinsurance Structure")
    #no workers were started for the switch
    expect_null(get("workers", envir = environment(stop_parallel_workers)))
    session$setInputs(RunSimulations = 1)
    expect_false(last_run()$settings$multiprocessing)
    expect_equal(nrow(last_run()$data), 500)
  })
})

test_that("every data upload says where its file is read, and claims no more than is true", {
  skip_if_not_installed("htmltools")
  skip_on_cran()
  page_text <- function(ui) as.character(htmltools::renderTags(ui(NULL))$html)
  uploads <- list(list(distribution_fitting_tool_UI, 1), list(GLMFittingToolUI, 5), list(reserving_tool_UI, 1),
                  list(reinsurance_pricing_tool_UI, 3), list(portfolio_tool_UI, 2),
                  list(rate_change_tool_UI, 2), list(claims_inflation_tool_UI, 1), list(data_check_tool_UI, 1))
  notes <- function(ui) {
    text <- page_text(ui)
    lengths(regmatches(text, gregexpr("netsimr-private", text, fixed = TRUE)))
  }
  for (u in uploads) expect_identical(notes(u[[1]]), as.integer(u[[2]]))
  #from R the file goes to the R session of the tool, which may be someone's server: the note
  #does not say it is the reader's computer
  in_r <- as.character(netsimr_private_note())
  expect_match(in_r, "read by the R session that runs this tool, and is not sent anywhere else", fixed = TRUE)
  expect_no_match(in_r, "your computer", fixed = TRUE)
  #on the website R runs in the page
  local_mocked_bindings(netsimr_in_browser = function() TRUE)
  in_browser <- as.character(netsimr_private_note())
  expect_match(in_browser, "read by the R running in this page, on your computer: it is not sent anywhere", fixed = TRUE)
  expect_match(page_text(reserving_tool_UI), "on your computer: it is not sent anywhere", fixed = TRUE)
})

test_that("on the website every tool saves its downloads through the page", {
  skip_if_not_installed("htmltools")
  skip_on_cran()
  #Chrome would ask the website for the files, which only the R of the page can make, and the
  #download failed ("File wasn't available on site"): the page fetches them itself
  head_of <- function(ui) htmltools::renderTags(ui(NULL))$head
  uis <- list(shiny_simulator_ui, distribution_fitting_tool_UI, GLMFittingToolUI, reserving_tool_UI,
              reinsurance_pricing_tool_UI, portfolio_tool_UI, rate_change_tool_UI, claims_inflation_tool_UI, data_check_tool_UI)
  marker <- "a.shiny-download-link"
  for (ui in uis) expect_no_match(head_of(ui), marker, fixed = TRUE)
  local_mocked_bindings(netsimr_in_browser = function() TRUE)
  for (ui in uis) {
    head <- head_of(ui)
    expect_identical(lengths(regmatches(head, gregexpr(marker, head, fixed = TRUE))), 1L)
  }
})

test_that("the GLM tool names the data sources it has where it runs", {
  page <- function() gsub("\\s+", " ", as.character(GLMFittingToolUI(NULL)))
  html <- page()
  expect_match(html, "A CSV or Excel file, or a query on SQLite, SQL Server or PostgreSQL.", fixed = TRUE)
  expect_match(html, "from a file or a database, fit", fixed = TRUE)
  # a web browser cannot reach a database
  local_mocked_bindings(netsimr_in_browser = function() TRUE)
  html <- page()
  expect_match(html, "A CSV or Excel file, or the example.", fixed = TRUE)
  expect_match(html, "Import data from a file, fit", fixed = TRUE)
  expect_no_match(html, "SQL Server or PostgreSQL|or a database|a database query")
})
