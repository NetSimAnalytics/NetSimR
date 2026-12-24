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
