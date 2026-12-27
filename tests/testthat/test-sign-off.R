#The sign-off of the tools' work (R/sign_off.R): the fingerprints, what a settings file and a
#report hold, and what counts as a change since the approval.

report_text <- function(file) {
  html <- paste(readLines(file, warn = FALSE, encoding = "UTF-8"), collapse = "\n")
  list(html = html, text = gsub("\\s+", " ", gsub("<[^>]+>", " ", gsub("<(script|style).*?</\\1>", " ", html, perl = TRUE))))
}

#the settings file inside a report, as the text shown and as its link saves it
report_settings_file <- function(html) {
  shown <- regmatches(html, regexpr("(?s)<pre class=\"settings-text\">.*?</pre>", html, perl = TRUE))
  shown <- sub("^<pre[^>]*>", "", sub("</pre>$", "", shown))
  for (x in list(c("&lt;", "<"), c("&gt;", ">"), c("&quot;", "\""), c("&#39;", "'"), c("&amp;", "&"))) shown <- gsub(x[1], x[2], shown, fixed = TRUE)
  link <- regmatches(html, regexpr("data:text/plain;charset=utf-8,[^\"]*", html))
  linked <- utils::URLdecode(sub("^[^,]*,", "", link))
  Encoding(linked) <- "UTF-8"
  list(shown = shown, linked = linked)
}

test_that("a file's fingerprint is the SHA-256 of its bytes", {
  file <- tempfile()
  on.exit(unlink(file))
  writeBin(charToRaw("abc"), file)
  #the example of FIPS 180-2
  expect_identical(netsimr_file_fingerprint(file), "ba7816bf8f01cfea414140de5dae2223b00361a396177a9cb410ff61f20015ad")
  expect_identical(netsimr_file_fingerprint(tempfile()), NA_character_)
})

test_that("the fingerprint of settings is that of their values", {
  print <- netsimr_settings_fingerprint
  a <- list(x = 1L, name = "a", on = TRUE, grid = c(1, 2.5, NA))
  expect_identical(print(a), print(a[c(3, 1, 4, 2)]))
  expect_identical(print(a), print(c(a, list(empty = "", none = NULL, missing = NA))))
  expect_identical(print(a), print(utils::modifyList(a, list(x = 1))))
  expect_false(print(a) == print(utils::modifyList(a, list(x = 1.0001))))
  expect_false(print(a) == print(utils::modifyList(a, list(grid = c(1, NA, 2.5)))))
  expect_false(print(a) == print(utils::modifyList(a, list(on = FALSE))))
  #a separator inside a value does not make two settings look like another
  expect_false(print(list(x = c("a", "b"))) == print(list(x = "a,b")))
  expect_false(print(list(x = "a\ny:=\"b\"")) == print(list(x = "a", y = "b")))
  #a value survives its settings file
  file <- tempfile()
  on.exit(unlink(file))
  values <- list(third = 1 / 3, factors = c(`1-2` = 1.5, `2-3` = 1.1), text = "caf\u00e9: 5%")
  write_settings_file(values, file, "t", 1)
  expect_identical(print(read_settings_file(file, "t")$values), print(values))
  expect_match(print(list()), "^[0-9a-f]{64}$")
})

test_that("an approved work says what changed since, in the tool, its settings file and its report", {
  skip_server_on_cran()
  settings <- tempfile(fileext = ".txt")
  data <- c(tempfile(fileext = ".csv"), tempfile(fileext = ".csv"))
  report <- tempfile(fileext = ".html")
  on.exit(unlink(c(settings, data, report)))
  utils::write.csv(simulated_motor_claims, data[1], row.names = FALSE)
  utils::write.csv(transform(simulated_motor_claims, paid = paid + (seq_along(paid) == 1)), data[2], row.names = FALSE)
  start <- function(session, file = data[1], name = "motor.csv") {
    session$setInputs(prior_loss_ratio = 70, method_all = "cl", decay = 1, tail_method = "none", average = "volume",
                      data_source = "upload", layout = "long", data_includes_header = TRUE, sep = ",", dec = ".", quote = "\"",
                      cumulative = "incremental", origin_col = "accident_year", development_col = "development_year",
                      value_col = "paid", incurred_col = "none", premium_col = "earned_premium", loss_ratio_col = "none",
                      file1 = list(datapath = file, name = name))
  }
  shiny::testServer(reserving_tool_Server, {
    session$setInputs(sign_status = "draft")
    start(session)
    #a draft nobody filled in says no more than that, with the fingerprint of its data
    file.copy(output$download_report, report)
    blank <- report_text(report)
    expect_match(blank$text, "Status Draft Prepared by Not given", fixed = TRUE)
    expect_match(blank$text, netsimr_file_fingerprint(data[1]), fixed = TRUE)
    expect_false(grepl("Draft. Prepared by", blank$text, fixed = TRUE))

    session$setInputs(sign_status = "approved")
    expect_match(output$sign_note$html, "Enter who reviewed it.", fixed = TRUE)
    session$setInputs(sign_prepared_by = "Pat <b>Preparer</b>", sign_reviewed_by = "pat <b>preparer</b> ")
    expect_match(output$sign_note$html, "The same person prepared and reviewed it.", fixed = TRUE)
    session$setInputs(sign_reviewed_by = "Robin Reviewer", sign_comments = "Line one\nLine two")
    expect_match(output$sign_note$html, "Nothing has changed since.", fixed = TRUE)
    file.copy(output$save_settings, settings)
    file.copy(output$download_report, report, overwrite = TRUE)
    signed <- report_text(report)
    today <- format(Sys.Date(), "%d %B %Y")
    expect_match(signed$html, paste0("Approved on ", today, ". Prepared by Pat &lt;b&gt;Preparer&lt;/b&gt;. Reviewed by Robin Reviewer"), fixed = TRUE)
    expect_false(grepl("changed since", signed$text, fixed = TRUE))
    #the report holds the settings file that was saved
    inside <- report_settings_file(signed$html)
    saved <- paste(readLines(settings, encoding = "UTF-8"), collapse = "\n")
    expect_identical(inside$shown, saved)
    expect_identical(inside$linked, saved)

    #what the valuation is compared with, and who signed, are not changes of the work
    session$setInputs(roll_source = "file", sign_comments = "Other")
    expect_match(output$sign_note$html, "Nothing has changed since.", fixed = TRUE)
    session$setInputs(average = "simple")
    expect_match(output$sign_note$html, "Changed since it was approved.", fixed = TRUE)
    file.copy(output$download_report, report, overwrite = TRUE)
    expect_match(report_text(report)$text, paste("Draft: the settings changed since it was approved on", today), fixed = TRUE)
    session$setInputs(average = "volume")
    expect_match(output$sign_note$html, "Nothing has changed since.", fixed = TRUE)
    #one number of the data, under the same name
    start(session, data[2])
    expect_identical(sign_off$report()$changed, "the data")
    session$setInputs(sign_again = 1)
    expect_length(sign_off$report()$changed, 0)
    session$setInputs(sign_status = "draft")
    expect_null(sign_off$signed())
  })

  fields <- read_settings_file(settings, rsv_settings_tool)$values
  expect_identical(fields$sign_comments, "Line one\nLine two")
  expect_identical(fields$data_files, c(file1 = "motor.csv"))
  expect_identical(fields$sign_data, c(file1 = netsimr_file_fingerprint(data[1])))

  load <- function(file) list(datapath = file, name = "settings.txt")
  shiny::testServer(reserving_tool_Server, {
    session$setInputs(sign_status = "draft", data_source = "upload")
    session$setInputs(load_settings = load(settings))
    #(the browser reports the status the file sets)
    session$setInputs(sign_status = "approved")
    expect_match(output$sign_note$html, "Upload its data file to check", fixed = TRUE)
    #saved again before the data is uploaded, it keeps what it was loaded with
    again <- read_settings_file(output$save_settings, rsv_settings_tool)$values
    expect_identical(again[c("sign_status", "sign_date", "sign_settings", "sign_data", "data_files", "data_fingerprints")],
                     fields[c("sign_status", "sign_date", "sign_settings", "sign_data", "data_files", "data_fingerprints")])
    start(session, data[2])
    expect_true("the data" %in% sign_off$report()$changed)
  })
})

test_that("a settings file without a usable sign-off is a draft", {
  skip_server_on_cran()
  tried <- function(fields) {
    status <- NULL
    server <- function(input, output, session) {
      sign_off <- netsimr_sign_off_server(input, output, session)
      sign_off$setup("t", 1, "t.txt", function() list(a = 1))
    }
    shiny::testServer(server, {
      session$setInputs(sign_status = "draft")
      sign_off$load(fields)
      session$flushReact()
      status <<- sign_off$signed()$status
    })
    status
  }
  whole <- list(sign_status = "approved", sign_date = "2026-01-31", sign_settings = "x")
  expect_identical(tried(whole), "approved")
  expect_null(tried(list(a = 1)))
  expect_null(tried(whole[-3]))
  expect_null(tried(utils::modifyList(whole, list(sign_status = "signed by the board"))))
  expect_null(tried(utils::modifyList(whole, list(sign_status = c("approved", "draft")))))
  expect_null(tried(utils::modifyList(whole, list(sign_status = 1))))
})

test_that("a work without an uploaded file is signed off by its settings", {
  skip_server_on_cran()
  shiny::testServer(reserving_tool_Server, {
    session$setInputs(sign_status = "draft", data_source = "example", example = "RAA", average = "volume", tail_method = "none",
                      prior_loss_ratio = 70, method_all = "cl", decay = 1)
    session$setInputs(sign_status = "reviewed")
    expect_match(output$sign_note$html, "Reviewed on", fixed = TRUE)
    expect_match(output$sign_note$html, "Nothing has changed since.", fixed = TRUE)
    #an uploaded file in place of the example is another work
    session$setInputs(average = "simple")
    expect_identical(sign_off$report()$changed, "the settings")
  })
})

test_that("the report of a run is signed off with the settings of the run", {
  skip_server_on_cran()
  shiny::testServer(portfolio_tool_Server, {
    session$setInputs(sign_status = "draft", line_source = "model", n_lines = 2, copula = "gaussian", copula_df = 4,
                      corr_mode = "all", corr_all = 0.3, n_sims = 1000, level = "0.995", seed = 1)
    session$setInputs(run = 1)
    run <- current()
    session$setInputs(sign_status = "approved")
    expect_length(sign_off$report(run$made_with)$changed, 0)
    session$setInputs(copula = "t")
    expect_identical(sign_off$report()$changed, "the settings")
    expect_length(sign_off$report(run$made_with)$changed, 0)
  })
})

test_that("a run's fingerprint leaves out what it does not use", {
  used <- list(freqDistr = "Poisson", freq_param_1 = 3, sevDistr = "LogNormal", numberOfSimulations = 1000)
  print <- function(x) netsimr_settings_fingerprint(sim_settings_used(x))
  expect_identical(print(used), print(c(used, list(processing = "parallel", seedSetBinary = FALSE, seedValue = 5)[c(1, 3)])))
  expect_false(print(used) == print(utils::modifyList(used, list(numberOfSimulations = 2000))))
})

test_that("a report without a sign-off is as before", {
  file <- tempfile(fileext = ".html")
  on.exit(unlink(file))
  netsimr_write_report(file, "Title", "Eyebrow", list(list(id = "a", title = "A", content = "x")))
  expect_false(grepl("sign-off\"|settings-file", sub("(?s)<style>.*?</style>", "", report_text(file)$html, perl = TRUE)))
})

test_that("a settings file without a sign-off leaves the names typed, also when it keeps results", {
  sent <- list()
  local_mocked_bindings(updateTextInput = function(session, inputId, value, ...) sent[[inputId]] <<- value,
                        updateTextAreaInput = function(session, inputId, value, ...) sent[[inputId]] <<- value)
  shiny::testServer(function(input, output, session) sign_off <- netsimr_sign_off_server(input, output, session), {
    sign_off$setup("test tool", 1, "x.txt", function() list(a = 1))
    sign_off$load(list(a = 1, sign_results = c(Ultimate = 5)))
    expect_length(sent, 0)
    sign_off$load(list(a = 1, sign_prepared_by = "A. Actuary"))
    expect_identical(sent$sign_prepared_by, "A. Actuary")
  })
})

test_that("a report of a run without a seed says that its figures do not come again", {
  expect_true(settings_without_seed(list(seedSetBinary = FALSE, seedValue = 1)))
  expect_false(settings_without_seed(list(seedSetBinary = TRUE, seedValue = 1)))
  expect_true(settings_without_seed(list(seed = NA)))
  expect_false(settings_without_seed(list(seed = 3)))
  expect_false(settings_without_seed(list(level = 0.99)))
  says <- function(random) as.character(netsimr_settings_file_section(list(text = "a = 1", file_name = "s.txt", random = random))$content)
  expect_match(says(TRUE), "without a seed, each run has other random numbers")
  expect_no_match(says(FALSE), "without a seed")
})
