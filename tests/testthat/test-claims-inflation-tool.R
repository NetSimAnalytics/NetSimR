#the claims inflation tool: its columns, its server and its files

cit_page_inputs <- function(session, ...) {
  session$setInputs(source = "example", period = "year", large_loss = 50000, threshold_trend = 5, trend_periods = NA, exclude = "2020", level = 90, published = NA,
                    ahead = 3, own_inflation = NA, own_frequency = NA, exposure_growth = 0, mix_trend = FALSE, projection_level = 80, measure = "Inflation",
                    header = TRUE, sep = ",", dec = ".", ...)
}

test_that("the columns are guessed from their names", {
  guess <- function(...) unname(cit_guess_columns(c(...)))
  expect_identical(guess("claim", "accident_date", "type", "region", "incurred"), c("accident_date", "incurred", "type", "claim"))
  expect_identical(guess("Claim Number", "Reported Date", "Loss Date", "Paid Amount", "Incurred Amount", "Peril"), c("Loss Date", "Incurred Amount", "Peril", "Claim Number"))
  expect_identical(guess("AccidentYear", "ClaimCost", "Class"), c("AccidentYear", "ClaimCost", "Class", ""))
  expect_identical(guess("Policy Inception Date", "Date of Loss", "Cause of Loss", "Outstanding Reserve", "Gross Claim"), c("Date of Loss", "Gross Claim", "Cause of Loss", ""))
  expect_identical(guess("a", "b"), c("", "", "", ""))
})

test_that("the rows of a claim are added up", {
  cols <- c(date = "d", amount = "a", type = "t", claim = "id")
  df <- data.frame(id = c("x", "y", "x", "", ""), d = c("2023-03-01", "2023-01-01", "2023-02-01", "2023-01-05", "2023-01-06"), a = c("1,000", "20", "300", "5", "6"), t = c("late", "b", "early", "c", "c"))
  x <- cit_claims(df, cols)
  expect_equal(x$amount, c(1300, 20, 5, 6))
  expect_identical(x$type, c("early", "b", "c", "c"))
  expect_identical(format(x$date[1]), "2023-02-01")
  expect_equal(attr(x, "added"), 1)
  expect_null(attr(cit_claims(df[2:4, ], cols), "added"))
  # years as numbers or as text
  expect_equal(cit_claims(data.frame(d = c("2021", "2022"), a = 1:2), c(date = "d", amount = "a", type = "", claim = ""))$date, 2021:2022)
})

test_that("the example gives the figures of the functions", {
  skip_server_on_cran()
  shiny::testServer(claims_inflation_tool_Server, {
    cit_page_inputs(session)
    d <- NetSimR::motor_claims_history
    x <- claims_inflation(data.frame(date = d$accident_date, amount = d$incurred, type = d$type), NetSimR::motor_exposure_history, large_loss = 50000,
                          threshold_trend = 0.05, exclude = "2020")
    expect_equal(result()$periods, x$periods)
    expect_equal(result()$trends, x$trends)
    expect_equal(projection()$projection, project_claims(x, 3)$projection)
    for (id in c("claims_stats", "period_inputs", "change_stats", "steps_table", "period_table", "trend_stats", "trend_table", "type_table", "size_table", "window_table",
                 "projection_stats", "projection_table", "projection_parts", "tool_files", "downloads")) expect_true(nzchar(output[[id]]$html), info = id)
    expect_match(output$steps_table$html, "Mix of claims", fixed = TRUE)
    session$setInputs(published = 3)
    expect_match(output$trend_stats$html, "Above published", fixed = TRUE)
    session$setInputs(own_inflation = 4, own_frequency = 0, mix_trend = TRUE)
    expect_equal(projection()$projection, project_claims(x, 3, 0, 0.04, mix_trend = TRUE)$projection)
    expect_match(output$projection_table$html, "your own", fixed = TRUE)
    # the exposure typed in is used
    session$setInputs(per_exposure_2025_ex = 14400)
    expect_equal(result()$periods$exposure[9], 14400)
    # quarters, with the example's exposure in four parts
    session$setInputs(exclude = "", period = "quarter")
    expect_equal(result()$periods$exposure[1], 1300)
    expect_length(labels(), 36)
    # what cannot be read is said
    session$setInputs(exclude = "2020")
    expect_error(result(), "written 2017 Q1")
    session$setInputs(exclude = "2020 q1; 2020 Q2")
    expect_false(any(result()$periods$used[13:14]))
    session$setInputs(level = 100)
    expect_error(result(), "below 100%")
    session$setInputs(level = 90, large_loss_unread = TRUE)
    expect_error(result(), "large losses")
  })
})

test_that("the settings file brings back the work, and the files for the other tools load in them", {
  skip_server_on_cran()
  dir <- {
    d <- tempfile("claims-inflation")
    dir.create(d)
    d
  }
  on.exit(unlink(dir, recursive = TRUE), add = TRUE)
  csv <- file.path(dir, "claims.csv")
  set.seed(2)
  write.csv(data.frame(loss_date = rep(c("2022-05-01", "2023-05-01", "2024-05-01"), each = 30), peril = rep(c("Fire", "Water"), 45),
                       cost = round(stats::rlnorm(90, 7 + rep(0:2, each = 30) * 0.1, 0.3))), csv, row.names = FALSE)
  upload <- list(name = "claims.csv", datapath = csv, size = 1, type = "text/csv")
  shiny::testServer(claims_inflation_tool_Server, {
    cit_page_inputs(session)
    session$setInputs(source = "upload", file = upload, exclude = "", large_loss = NA)
    expect_identical(unname(columns()), c("loss_date", "cost", "peril", ""))
    session$setInputs(per_exposure_2022 = 100, per_exposure_2023 = 110, per_exposure_2024 = 120, per_count_factor_2024 = 1.1)
    expect_equal(result()$periods$ultimate_claims, c(30, 30, 33))
    file.copy(output$save_settings, file.path(dir, "settings.txt"))
    file.copy(output$download_treaty, file.path(dir, "treaty.txt"))
    file.copy(output$download_reserve, file.path(dir, "reserve.txt"))
    file.copy(output$download_rates, file.path(dir, "rates.txt"))
    inflation <<- round(100 * projection()$inflation, 2)
    trend <<- round(100 * cit_claims_trend(projection()), 2)
    html <- paste(readLines(output$download_report, encoding = "UTF-8", warn = FALSE), collapse = "\n")
    expect_match(html, "Claims Inflation Report", fixed = TRUE)
    expect_match(html, "claims.csv", fixed = TRUE)
    expect_equal(nrow(read.csv(output$download_periods)), 3)
    if (netsimr_can_write_excel()) expect_gt(file.size(output$download_excel), 5000)
  })
  shiny::testServer(claims_inflation_tool_Server, {
    cit_page_inputs(session)
    session$setInputs(source = "upload", exclude = "", large_loss = NA)
    session$setInputs(load_settings = list(name = "settings.txt", datapath = file.path(dir, "settings.txt")))
    session$setInputs(file = upload)
    expect_equal(result()$periods$exposure, c(100, 110, 120))
    expect_equal(result()$periods$ultimate_claims, c(30, 30, 33))
  })
  loads <- function(server, file, ids) {
    sent <- new.env()
    shiny::testServer(server, {
      session$sendInputMessage <- function(inputId, message) assign(inputId, message$value, envir = sent)
      session$setInputs(load_settings = list(name = file, datapath = file.path(dir, file)))
    })
    unname(vapply(ids, function(id) as.numeric(sent[[id]]), numeric(1)))
  }
  expect_equal(loads(reinsurance_pricing_tool_Server, "treaty.txt", "inflation"), inflation)
  expect_equal(loads(reserving_tool_Server, "reserve.txt", c("inflation_past", "inflation_future")), rep(inflation, 2))
  expect_equal(loads(rate_change_tool_Server, "rates.txt", "plan_trend"), trend)
})

test_that("a blank row of the file is not a type of claim", {
  skip_slow_on_cran()
  csv <- tempfile(fileext = ".csv")
  on.exit(unlink(csv), add = TRUE)
  writeLines(c("Loss Date,Cost,Peril", "2022-05-01 08:00,100,Fire", "2022-06-01 09:30,150,Water", ",,", "2023-05-01 10:00,120,Fire", "2023-06-01 11:00,170,Water"), csv)
  shiny::testServer(claims_inflation_tool_Server, {
    cit_page_inputs(session)
    session$setInputs(source = "upload", file = list(name = "claims.csv", datapath = csv, size = 1, type = "text/csv"), exclude = "", large_loss = NA)
    tiles <- gsub("\\s+", " ", gsub("<[^>]+>", " ", output$claims_stats$html))
    expect_match(tiles, "Claims 4 From 2022 to 2023 Types 2 ")
    expect_match(tiles, "Left out 1 1 without a date")
  })
})

test_that("a trend loaded in another tool leaves the work on its page alone", {
  skip_slow_on_cran()
  file <- function(values, tool, version) {
    path <- tempfile(fileext = ".txt")
    write_settings_file(values, path, tool, version)
    list(name = "trend.txt", datapath = path)
  }
  # what a load tells the page to change
  sent <- new.env()
  listen <- function(inputId, message) assign(inputId, message$value, envir = sent)
  changed <- function() {
    out <- ls(sent)
    rm(list = out, envir = sent)
    out
  }
  shiny::testServer(reinsurance_pricing_tool_Server, {
    tail <- data.frame(threshold = 1e6, alpha = 2)
    prog_slices(tail)
    session$flushReact()
    session$sendInputMessage <- listen
    session$setInputs(load_settings = file(list(inflation = 5.1), xlp_settings_tool, xlp_settings_version))
    expect_identical(changed(), "inflation")
    expect_identical(prog_slices(), tail)
    session$setInputs(load_settings = file(list(profile_type = "property", curve = "bg", curve_b = 3, curve_g = 30), xlp_settings_tool, xlp_settings_version))
    expect_setequal(changed(), c("profile_type", "curve", "curve_b", "curve_g"))
    expect_identical(prog_slices(), tail)
  })
  shiny::testServer(reserving_tool_Server, {
    session$setInputs(data_source = "example", example = "raa", average = "volume", periods = "all", tail_method = "none")
    set_entered(c("1-2" = 3), character(0))
    before <- entered()
    session$sendInputMessage <- listen
    session$setInputs(load_settings = file(list(inflation_past = 5.1, inflation_future = 5.1), rsv_settings_tool, rsv_settings_version))
    expect_identical(changed(), c("inflation_future", "inflation_past"))
    expect_identical(entered(), before)
  })
  shiny::testServer(rate_change_tool_Server, {
    session$sendInputMessage <- listen
    session$setInputs(load_settings = file(list(plan_trend = 1.9), rch_settings_tool, rch_settings_version))
    expect_identical(changed(), "plan_trend")
  })
})

test_that("your own frequency trend counts without the exposure", {
  claims <- data.frame(date = rep(2020:2023, each = 3), amount = rep(c(100, 110, 121, 133.1), each = 3))
  x <- claims_inflation(claims)
  measured <- project_claims(x)
  expect_true(is.na(measured$frequency_trend))
  expect_equal(cit_claims_trend(measured), 0.1)
  own <- project_claims(x, frequency_trend = -0.03)
  expect_equal(cit_claims_trend(own), 1.1 * 0.97 - 1)
  expect_match(cit_projection_note(own), "frequency trend of -3.0% (your own)", fixed = TRUE)
  expect_output(print(own), "frequency trend of -3.0%")
})

test_that("the exposure of the example is not that of a file, nor its large loss and year left out", {
  skip_server_on_cran()
  path <- tempfile(fileext = ".csv")
  utils::write.csv(data.frame(loss_date = paste0(rep(2020:2024, each = 4), "-06-01"), incurred = 100), path, row.names = FALSE)
  shiny::testServer(claims_inflation_tool_Server, {
    sent <- list()
    session$sendInputMessage <- function(inputId, message) sent[[inputId]] <<- message
    cit_page_inputs(session)
    example <- periods()
    session$setInputs(file = list(datapath = path, name = "own.csv"))
    #(an empty box, as shiny writes it)
    expect_identical(sent$large_loss$value, "NA")
    expect_identical(sent$exclude$value, "")
    session$setInputs(source = "upload", large_loss = NA, exclude = "")
    expect_true(all(is.na(periods()$exposure)))
    session$setInputs(source = "example")
    expect_equal(periods()$exposure, example$exposure)
  })
})

test_that("claims of one type are not called claims without types", {
  one <- cit_change_figures(claims_inflation(data.frame(date = rep(2021:2023, each = 3), type = "Fire", amount = 100)))
  none <- cit_change_figures(claims_inflation(data.frame(date = rep(2021:2023, each = 3), amount = 100)))
  notes <- function(x) vapply(x, function(f) f$note, "")
  expect_true("The claims are of one type" %in% notes(one))
  expect_true("No types were given" %in% notes(none))
})
