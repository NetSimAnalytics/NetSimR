#the model card of the GLM fitting tool

card_data <- function(n = 3000, seed = 8) {
  set.seed(seed)
  d <- data.frame(age = sample(20:60, n, TRUE), region = sample(c("N", "S", "-E"), n, TRUE, c(5, 3, 2)), exposure = stats::runif(n, 0.3, 1),
                  group = sample(c("a", "b"), n, TRUE), stringsAsFactors = FALSE)
  d$claims <- stats::rpois(n, d$exposure * exp(-1 - 0.01 * (d$age - 40) + 0.3 * (d$region == "S")))
  d
}

test_that("a saved rate table reads back, and against its own rates nothing changed", {
  d <- card_data()
  m <- stats::glm(claims ~ offset(log(exposure)) + age + region, stats::poisson(), d)
  rates <- glm_rate_table(m, d)
  path <- tempfile(fileext = ".csv")
  on.exit(unlink(path))
  utils::write.csv(csv_safe(glm_rate_table_long(rates)), path, row.names = FALSE)
  previous <- glm_read_rate_table(path)
  same <- glm_compare_previous(rates, previous)
  expect_true("-E" %in% previous$factors$region$level)
  expect_equal(same$table$change, rep(0, nrow(same$table)), tolerance = 1e-8)
  expect_equal(same$base[["previous"]], same$base[["now"]], tolerance = 1e-8)
  expect_identical(glm_compare_summary(same)$status, c("Unchanged", "Unchanged"))
  #a level without text, an empty cell of the workbook
  skip_if_not_installed("readxl")
  skip_if_not_installed("writexl")
  d$region[d$region == "N"] <- ""
  blank <- glm_rate_table(stats::glm(claims ~ offset(log(exposure)) + age + region, stats::poisson(), d), d)
  book <- tempfile(fileext = ".xlsx")
  on.exit(unlink(book), add = TRUE)
  netsimr_write_excel(list(`Rate table` = glm_rate_table_long(blank)), book)
  expect_identical(glm_compare_summary(glm_compare_previous(blank, glm_read_rate_table(book)))$status, c("Unchanged", "Unchanged"))
  utils::write.csv(d, path, row.names = FALSE)
  expect_error(glm_read_rate_table(path), "not a rate table saved by this tool")
})

test_that("a change of base alone is no change, and new, removed and changed factors are said", {
  d <- card_data()
  old <- stats::glm(claims ~ offset(log(exposure)) + age + region, stats::poisson(), d)
  #more of S, so it is the base in the other data; the same coefficients
  other <- d[d$region != "N" | seq_len(nrow(d)) %% 8 == 0, ]
  a <- glm_rate_table(old, d)
  b <- glm_rate_table(old, other)
  expect_false(identical(a$base$region, b$base$region))
  as_previous <- function(rates) {
    t <- glm_rate_table_long(rates)
    list(kind = t$rating_factor[1], constant = t$effect[1], factors = lapply(split(t[-1, ], factor(t$rating_factor[-1], unique(t$rating_factor[-1]))), function(f) f[c("level", "effect")]))
  }
  c1 <- glm_compare_previous(b, as_previous(a))
  expect_equal(c1$table$change, rep(0, nrow(c1$table)), tolerance = 1e-8)
  expect_equal(c1$base[["previous"]], c1$base[["now"]], tolerance = 1e-8)
  new <- stats::glm(claims ~ offset(log(exposure)) + age + group, stats::poisson(), d)
  s <- glm_compare_summary(glm_compare_previous(glm_rate_table(new, d), as_previous(a)))
  expect_identical(s$status[match(c("age", "group", "region"), s$rating_factor)], c("Changed", "New", "Removed"))
  odds <- stats::glm(claims > 0 ~ age, stats::binomial(), d)
  expect_error(glm_compare_previous(glm_rate_table(odds, d), as_previous(a)), "cannot be compared")
})

test_that("actual against expected is by hand, and the rows without either are left out", {
  t <- glm_experience_table(c("a", "a", "b", "b", NA), c(1, 2, 3, NA, 4), c(1, 1, 2, 5, 2), exposure = c(1, 1, 2, 1, 1), weight = c(1, 1, 1, 1, 2))
  expect_identical(t$level, c("a", "b", "Missing"))
  expect_equal(t$actual, c(3, 3, 8))
  expect_equal(t$expected, c(2, 2, 4))
  expect_equal(t$actual_to_expected, c(1.5, 1.5, 2))
  expect_equal(t$actual_rate, (c(3, 3, 8) / c(2, 2, 2)) / (14 / 6))
  expect_error(glm_experience_table("a", NA_real_, 1), "no row has")
})

test_that("the reasons are read by rating factor", {
  expect_identical(glm_card_reasons("age: Falls: with experience\n\n\"a: b\": Yes"), c(age = "Falls: with experience", `a: b` = "Yes"))
  expect_error(glm_card_reasons("age"), "needs a rating factor")
})

test_that("the tab checks the rates on new experience and by group, and the report and settings keep the card", {
  skip_server_on_cran()
  shiny::testServer(GLMFittingToolServer, {
    session$setInputs(data_source = "Example", submit = 1)
    session$setInputs(glm_distribution = "poisson", link_function = "log", response_variable = "claim_count", offset = "exposure", offset_log = TRUE,
                      weights = "None", formula = "ns(age, df = 4) + region", holdout_share = "0", rate_values = 100, refine_refit = TRUE, refinements = "",
                      csv_header = TRUE, csv_sep = ",", csv_dec = ".", csv_quote = "\"", fit_model = 1)
    expect_error(comparison(), "Upload the rate table of the previous model")
    expect_error(experience_total(), "Upload policies with their claims")
    expect_error(group_table(), "Choose a column")
    #on the rows it was fitted to the model gives 100%, with the same base rate
    files <- c(tempfile(fileext = ".csv"), tempfile(fileext = ".csv"))
    on.exit(unlink(files))
    utils::write.csv(motor_policies, files[1], row.names = FALSE)
    file.copy(output$download_rate_table, files[2])
    session$setInputs(experience_file = list(datapath = files[1], name = "claims.csv"))
    expect_equal(experience_total()$actual_to_expected, 1, tolerance = 1e-8)
    session$setInputs(card_experience_by = "region")
    expect_equal(experience_table()$table$actual_to_expected, rep(1, 4), tolerance = 1e-6)
    session$setInputs(previous_file = list(datapath = files[2], name = "rates.csv"), refinements = "region: East = 0.7 | Agreed")
    s <- glm_compare_summary(comparison())
    expect_identical(s$level[s$rating_factor == "region"], "East")
    expect_equal(s$now[s$rating_factor == "region"], 0.7)
    #the groups are priced with the tariff, by a column the model does not use
    session$setInputs(card_group = "vehicle")
    g <- group_table()
    expect_false(g$used)
    expect_equal(sum(g$table$expected), sum(motor_policies$claim_count), tolerance = 1e-8)
    session$setInputs(card_purpose = "Frequency for 2027", card_reasons = "age: Experience", card_period = "", card_limitations = "")
    html <- paste(readLines(output$download_glm_report, warn = FALSE), collapse = "\n")
    for (text in c('id="model-card"', "Frequency for 2027", "No reason written", "Against the previous rates", "New experience by region", "Customers by vehicle")) {
      expect_match(html, text, fixed = TRUE)
    }
    saved <- read_settings_file(output$DownloadDataHandlerConf, glm_settings_tool)$values
    expect_identical(saved$card_purpose, "Frequency for 2027")
    expect_identical(saved$refinements, "region: East = 0.7 | Agreed")
    session$setInputs(experience_file = list(datapath = files[2], name = "rates.csv"))
    expect_error(experience_total(), "has no column 'claim_count'", fixed = TRUE)
  })
})

test_that("the same model on another base is unchanged with an interaction, and codes are matched as they are", {
  path <- tempfile(fileext = ".csv")
  on.exit(unlink(path))
  saved <- function(rates) {
    utils::write.csv(csv_safe(glm_rate_table_long(rates)), path, row.names = FALSE)
    glm_read_rate_table(path)
  }
  d <- motor_policies
  other <- d[order(d$region != "East", d$age)[1:3000], ]
  for (terms in c("region * vehicle", "age * region + vehicle", "region * cut(age, c(0, 30, 60, 99))")) {
    m <- stats::glm(stats::as.formula(paste("claim_count ~ offset(log(exposure)) +", terms)), stats::poisson(), d)
    before <- glm_rate_table(m, d)
    now <- glm_rate_table(m, other)
    expect_false(identical(before$base$region, now$base$region))
    c1 <- glm_compare_previous(now, saved(before))
    expect_equal(c1$table$change, rep(0, nrow(c1$table)), tolerance = 1e-8)
    expect_equal(c1$base[["previous"]], c1$base[["now"]], tolerance = 1e-8)
  }
  #a new territory has no previous relativity, and one no longer there is listed
  d$territory <- match(d$region, c("East", "North", "South", "West"))
  rates_of <- function(rows) glm_rate_table(stats::glm(claim_count ~ offset(log(exposure)) + factor(territory), stats::poisson(), rows), rows)
  three <- rates_of(d[d$territory != 3, ])
  four <- rates_of(d)
  added <- glm_compare_previous(four, saved(three))$table
  expect_true(is.na(added$previous[added$level == "3"]))
  gone <- glm_compare_previous(three, saved(four))$table
  expect_equal(gone$previous[gone$level == "3"], four$factors$territory$relativity[3])
  expect_true(is.na(gone$now[gone$level == "3"]))
})

test_that("bands compare with the rate table of an earlier version, by value, and with other bands", {
  path <- tempfile(fileext = ".csv")
  on.exit(unlink(path))
  d <- motor_policies
  rates_of <- function(breaks, ...) {
    m <- stats::glm(stats::as.formula(paste0("claim_count ~ offset(log(exposure)) + cut(vehicle_value, c(-Inf, ", breaks, ", Inf))")), stats::poisson(), d)
    glm_rate_table(m, d, ...)
  }
  saved <- function(rates) {
    utils::write.csv(csv_safe(glm_rate_table_long(rates)), path, row.names = FALSE)
    glm_read_rate_table(path)
  }
  now <- rates_of("15200, 23500")
  by_value <- rates_of("15200, 23500", points = "vehicle_value")
  expect_identical(glm_compare_summary(glm_compare_previous(now, saved(by_value)))$status, "Unchanged")
  expect_identical(glm_compare_summary(glm_compare_previous(by_value, saved(now)))$status, "Unchanged")
  two <- rates_of("23500")
  against <- glm_compare_previous(now, saved(two))$table
  expect_equal(against$previous, c(1, 1, two$factors$vehicle_value$relativity[2]))
})

test_that("a text column of many values is no group of customers, and a settings file that names one says so", {
  skip_server_on_cran()
  file <- tempfile(fileext = ".txt")
  on.exit(unlink(file))
  write_settings_file(list(card_group = "policy_id"), file, glm_settings_tool, glm_settings_version)
  shiny::testServer(GLMFittingToolServer, {
    sent <- list()
    notes <- character(0)
    session$sendInputMessage <- function(inputId, message) sent[[inputId]] <<- message
    session$sendNotification <- function(type, message) notes <<- c(notes, as.character(message$html))
    #before the data and after it
    session$setInputs(load_config = list(datapath = file, name = "settings.txt"))
    session$setInputs(data_source = "Example", submit = 1)
    expect_identical(sent$card_group$value, "None")
    expect_match(paste(notes, collapse = " "), "'policy_id', has 10,000 different values", fixed = TRUE)
    notes <- character(0)
    session$setInputs(load_config = list(datapath = file, name = "again.txt"))
    expect_match(paste(notes, collapse = " "), "'policy_id', has 10,000 different values", fixed = TRUE)
    session$setInputs(glm_distribution = "poisson", link_function = "log", response_variable = "claim_count", offset = "exposure", offset_log = TRUE,
                      weights = "None", formula = "region", holdout_share = "0", refinements = "", card_group = "policy_id", fit_model = 1)
    expect_error(group_table(), "too many different values")
  })
})

test_that("a rate table saved with fewer values of a curve shows no change of the same model", {
  d <- motor_policies
  m <- stats::glm(stats::as.formula("claim_count ~ offset(log(exposure)) + ns(vehicle_value, 4) * region", env = glm_formula_env()), stats::poisson(), d)
  now <- glm_rate_table(m, d)
  read <- function(rates) {
    path <- tempfile(fileext = ".csv")
    utils::write.csv(csv_safe(glm_rate_table_long(rates)), path, row.names = FALSE)
    glm_read_rate_table(path)
  }
  # its own table: every value compared, none without a rate
  own <- glm_compare_previous(now, read(now))$table
  expect_equal(nrow(own), sum(vapply(now$factors, nrow, integer(1))))
  expect_equal(own$change, rep(0, nrow(own)), tolerance = 1e-9)
  # one of an earlier version, with the values at quantiles only: the added ones would show changes of the reading
  earlier <- NULL
  local({
    local_mocked_bindings(glm_filled_values = function(values, ...) values)
    earlier <<- glm_rate_table(m, d)
  })
  expect_lt(sum(vapply(earlier$factors, nrow, integer(1))), nrow(own))
  then <- glm_compare_previous(now, read(earlier))
  expect_equal(then$table$change, rep(0, nrow(then$table)), tolerance = 1e-9)
  expect_identical(unique(glm_compare_summary(then)$status), "Unchanged")
})
