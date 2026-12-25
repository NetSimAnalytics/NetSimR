elt <- data.frame(event = c("A", "B", "C"), rate = c(0.1, 0.04, 0.01), mean_loss = c(2e6, 1e7, 4e7), sd = c(1e6, 6e6, 2e7), exposure = c(5e7, 2e8, 5e8))

test_that("a year loss table gives its exceedance curves", {
  d <- data.frame(year = c(7, 1, 3, 1), day = c(5, 200, 9, 30), loss = c("60", "1,020", "8", "5"))
  y <- cat_loss_table(d, "ylt", loss = "loss", year = "year", years = 10, order = "day")
  expect_equal(y$annual, c(1025, 0, 8, 0, 0, 0, 60, 0, 0, 0))
  expect_equal(y$events$loss, c(5, 1020, 8, 60))
  x <- cat_exceedance(y, c(2, 5, 10, 20))
  expect_equal(x$curve$oep, c(0, 60, 1020, NA))
  expect_equal(x$curve$aep, c(0, 60, 1025, NA))
  expect_equal(x$curve$aep_tvar[2], (1025 + 60) / 2)
  expect_equal(x$aal[["mean"]], 109.3)
  expect_output(print(x), "Average annual loss")
})

test_that("an event loss table is sampled at its rates", {
  y <- cat_loss_table(elt, "elt", loss = "mean_loss", rate = "rate", sd = "sd", exposure = "exposure", event = "event", years = 1e5, seed = 1)
  sd <- sqrt(sum(elt$rate * (elt$mean_loss^2 + elt$sd^2)))
  expect_lt(abs(mean(y$annual) - sum(elt$rate * elt$mean_loss)), 4 * sd / sqrt(1e5))
  expect_equal(stats::sd(y$annual), sd, tolerance = 0.05)
  b <- y$events$loss[y$events$event == "B"]
  expect_equal(c(mean(b), stats::sd(b)), c(1e7, 6e6), tolerance = 0.05)
  expect_lte(max(b), 2e8)
  expect_identical(y, cat_loss_table(elt, "elt", loss = "mean_loss", rate = "rate", sd = "sd", exposure = "exposure", event = "event", years = 1e5, seed = 1))
})

test_that("a layer is reinstated in the order of the events and its premium balances", {
  d <- data.frame(year = c(1, 1, 1, 2, 4), loss = c(30, 25, 40, 12, 100))
  y <- cat_loss_table(d, "ylt", loss = "loss", year = "year", years = 5)
  l <- cat_layer(y, retention = 10, limit = 20, reinstatements = 1, sd_load = 0.2, expenses = 0.1)
  expect_equal(l$annual$recovery, c(40, 2, 0, 20, 0))
  expect_equal(l$annual$reinstated_share, c(1, 0.1, 0, 1, 0))
  s <- l$summary
  expect_equal((s[["upfront_premium"]] + s[["reinstatement_premium"]]) * 0.9, s[["expected_recovery"]] + 0.2 * s[["sd"]])
  expect_equal(c(s[["attachment"]], s[["exhaustion"]], s[["loss_on_line"]]), c(0.6, 0.2, 62 / 5 / 20))
  expect_equal(cat_layer(y, 10, 20, 1, aggregate_deductible = 5)$annual$recovery, c(40, 0, 0, 15, 0))
  expect_equal(cat_layer(y, 10, 20, Inf)$annual$recovery, c(55, 2, 0, 20, 0))
  capital <- cat_layer(y, 10, 20, 1, coc_rate = 0.1, level = 0.8)$summary
  expect_equal(capital[["load"]], 0.1 * (40 - 62 / 5))
  expect_output(print(l), "Rate on line")
})

test_that("a table that cannot be right is refused", {
  expect_error(cat_loss_table(elt, "elt", loss = "nothing", rate = "rate"), "loss must be the name")
  expect_error(cat_loss_table(elt, "elt", loss = "mean_loss", rate = "rate", sd = "sd"), "exposure")
  expect_error(cat_loss_table(transform(elt, exposure = 1e7), "elt", loss = "mean_loss", rate = "rate", sd = "sd", exposure = "exposure"), "row 3")
  expect_error(cat_loss_table(transform(elt, sd = 1e9), "elt", loss = "mean_loss", rate = "rate", sd = "sd", exposure = "exposure"), "row 1")
  expect_error(cat_loss_table(data.frame(year = 12, loss = 1), "ylt", loss = "loss", year = "year", years = 10), "beyond")
  expect_error(cat_loss_table(data.frame(year = 0.5, loss = 1), "ylt", loss = "loss", year = "year"), "whole numbers")
  expect_error(cat_loss_table(data.frame(year = 1, loss = "x"), "ylt", loss = "loss", year = "year"), "row 1")
  expect_error(cat_exceedance(elt), "cat_loss_table")
})

test_that("a catastrophe table's years are a line of a portfolio", {
  y <- cat_loss_table(elt, "elt", loss = "mean_loss", rate = "rate", years = 5000, seed = 1)
  p <- simulate_portfolio(list(cat = y$annual, motor = list(frequency = "Poisson", frequency_params = 50, severity = "Gamma", severity_params = c(2, 1e4))),
                          0.2, n = 5000, seed = 1)
  expect_equal(p$summary$mean[1], mean(y$annual))
})

test_that("the columns of the models' tables are found by their names, and one not found is left to choose", {
  ylt <- cat_guess_columns(c("Year", "EventID", "Day", "GrossLoss"), c("Year", "EventID", "Day", "GrossLoss"), "ylt")
  expect_identical(ylt[c("cat_year_col", "cat_event_col", "cat_loss_col", "cat_rate_col")],
                   list(cat_year_col = "Year", cat_event_col = "EventID", cat_loss_col = "GrossLoss", cat_rate_col = ""))
  elt <- c("EventID", "Rate", "PerspValue", "StdDevI", "StdDevC", "ExpValue")
  guess <- cat_guess_columns(elt, elt, "elt")
  expect_identical(unlist(guess[c("cat_event_col", "cat_rate_col", "cat_loss_col", "cat_sd_col", "cat_sd2_col", "cat_exposure_col")], use.names = FALSE), elt)
  expect_identical(guess$cat_year_col, "")
  #no name says the year: it is not guessed from the day, nor the loss
  odd <- cat_guess_columns(c("Yr", "Day", "Damage"), c("Yr", "Day", "Damage"), "ylt")
  expect_identical(odd$cat_year_col, "")
  expect_identical(odd$cat_loss_col, "")
  expect_identical(cat_guess_columns(c("Year", "Damage"), c("Year", "Damage"), "ylt")$cat_loss_col, "Damage")
})

test_that("the order of a year's events changes no recovery, and text that is not a number is refused", {
  d <- data.frame(year = c(1, 1, 1, 2), day = c(30, 200, 100, 5), loss = c(50, 400, 300, 120))
  by_day <- cat_loss_table(d, "ylt", loss = "loss", year = "year", years = 3, order = "day")
  by_row <- cat_loss_table(d, "ylt", loss = "loss", year = "year", years = 3)
  expect_equal(cat_layer(by_day, 100, 150, 1)$annual, cat_layer(by_row, 100, 150, 1)$annual)
  d$loss <- c("1,200", "400", "1234,5", "120")
  expect_error(cat_loss_table(d, "ylt", loss = "loss", year = "year", years = 3), "not a number \\(row 3\\)")
  d$loss[3] <- "300"
  expect_equal(cat_loss_table(d, "ylt", loss = "loss", year = "year", years = 3)$annual, c(1900, 120, 0))
})

test_that("a table of more years than the simulations keeps its mean and its tail", {
  set.seed(7)
  annual <- rpois(1e5, 0.3) * 1e6 * runif(1e5)^(-1 / 1.3)
  tvar <- function(x) mean(sort(x, decreasing = TRUE)[seq_len(length(x) / 200)])
  for (n in c(2000, 20000, 33400)) {
    spread <- cat_years_spread(annual, n)
    expect_length(spread, n)
    expect_equal(mean(spread), mean(annual))
    expect_equal(tvar(spread), tvar(annual), tolerance = 1e-9)
    expect_false(is.unsorted(spread))
  }
  expect_equal(cat_years_spread(c(3, 0, 9), 2), c(1, 7))
  #as before with no more years than simulations
  expect_identical(cat_years_spread(c(3, 1, 2), 3), c(3, 1, 2))
  expect_identical(cat_years_spread(c(3, 1, 2), 6), c(1, 1, 2, 2, 3, 3))
})

test_that("the columns of a settings file are chosen in a table that is already uploaded", {
  path <- tempfile(fileext = ".csv")
  utils::write.csv(data.frame(Year = 1:3, GrossLoss = c(5, 6, 7), NetLoss = c(1, 2, 3)), path, row.names = FALSE)
  shown <- list()
  local_mocked_bindings(updateSelectizeInput = function(session, inputId, ..., selected) shown[[inputId]] <<- selected)
  file <- tempfile(fileext = ".txt")
  write_settings_file(list(cat_loss_col = "NetLoss"), file, "A tool", 1)
  refused <- tempfile(fileext = ".txt")
  write_settings_file(list(cat_loss_col = "Year"), refused, "Another tool", 1)
  server <- function(input, output, session) {
    loaded <- new.env()
    cat <- cat_table_server(input, output, session, function(id) loaded$columns[[id]])
    observeEvent(input$load_settings, {
      v <- load_settings_values(input$load_settings$datapath, "A tool", 1)
      if (!is.null(v)) loaded$columns <- v
    })
  }
  shiny::testServer(server, {
    session$setInputs(cat_source = "upload", cat_type = "ylt", cat_header = TRUE, cat_sep = ",", cat_dec = ".", cat_file = list(datapath = path, name = "a.csv"))
    session$setInputs(cat_loss_col = shown$cat_loss_col, cat_year_col = "Year")
    expect_identical(shown$cat_loss_col, "GrossLoss")
    session$setInputs(load_settings = list(datapath = file, name = "s.txt"))
    expect_identical(shown$cat_loss_col, "NetLoss")
    expect_identical(shown$cat_year_col, "Year")
    #the user's own choice stays with a file that is refused, and goes when the settings are loaded again
    session$setInputs(cat_loss_col = "GrossLoss")
    session$setInputs(load_settings = list(datapath = refused, name = "r.txt"))
    expect_identical(shown$cat_loss_col, "GrossLoss")
    session$setInputs(load_settings = list(datapath = file, name = "s2.txt"))
    expect_identical(shown$cat_loss_col, "NetLoss")
  })
})
