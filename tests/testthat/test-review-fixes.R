test_that("every simulation takes the same seeds", {
  message <- "seed must be a whole number from -2,147,483,647 to 2,147,483,647, or NULL."
  events <- data.frame(loss = c(1e6, 2e6), rate = c(0.1, 0.05))
  losses <- c(0.1, 0.2, 0.4, 0.6, 1)
  for (seed in list(1.5, 1e10, NA_real_, "a", c(1, 2))) {
    expect_error(bootstrap_chain_ladder(raa_triangle, n = 10, seed = seed), message, fixed = TRUE)
    expect_error(cat_loss_table(events, "elt", loss = "loss", rate = "rate", years = 100, seed = seed), message, fixed = TRUE)
    expect_error(simulate_claim_histories(2020, 2, 5, seed = seed), message, fixed = TRUE)
    expect_error(fit_mbbefd(losses, boot = 10, seed = seed), message, fixed = TRUE)
  }
  #and the random numbers of the session go on as they were
  set.seed(1)
  before <- .Random.seed
  suppressWarnings(fit_mbbefd(losses, boot = 5, seed = 3))
  expect_identical(.Random.seed, before)
})

test_that("a column that is not a year is named, not simulated", {
  expect_error(cat_loss_table(data.frame(loss = 1:2, year = c(1, 2e9)), "ylt", loss = "loss", year = "year"), "The largest simulated year")
})

test_that("claim histories have dates without claims, and past the year 9999", {
  none <- simulate_claim_histories(2020, 2, 0.0001, seed = 1)
  expect_identical(nrow(none$claims), 0L)
  expect_true(any(vapply(none$claims, inherits, logical(1), "Date")))
  slow <- simulate_claim_histories(2020, 2, 20, settlement_speed = 0.00001, seed = 1)
  expect_gt(nrow(slow$claims), 0)
  #the dates of ordinary years are the calendar's, leap years too
  plain <- simulate_claim_histories(2019, 3, 300, seed = 2)$claims
  day <- Filter(function(x) inherits(x, "Date"), plain)[[1]]
  expect_true(all(day >= as.Date("2019-01-01") & day <= as.Date("2021-12-31")))
})

test_that("a reason in a list of refinements can have one quote", {
  changes <- list(pipe = list(max = 1.5, reason = "limit of 6\" pipes"))
  expect_equal(refinement_read(refinement_write(changes)), changes)
  expect_error(refinement_read("\"pipe: max 1.5"), "not closed")
})

test_that("a column is used only by its full name", {
  renewals <- data.frame(expiring_premium = c(100, 200), renewing_premium = c(110, 210), class_code = c("a", "b"))
  expect_false("class" %in% names(rate_change(renewals)$policies) && "a" %in% rate_change(renewals)$policies[["class"]])
  expect_false("a" %in% unlist(lapply(rate_change(renewals)$by_class, as.character)))
})

test_that("a rate change by group with every policy left out has no groups", {
  renewals <- data.frame(expiring_premium = c(NA, NA_real_), renewing_premium = c(110, 210), region = c("North", "South"))
  expect_error(suppressWarnings(rate_change(renewals, by = "region")), NA)
})

test_that("the pages read the same through one reader", {
  page <- shiny::tagList(shiny::selectInput("x", "Pick <one>", c("A & B" = "a&b", "None" = "")), shiny::radioButtons("y", "Why", c("Yes" = "1", "No" = "0")))
  expect_identical(page_input_choices(page), list(x = c("a&b", ""), y = c("1", "0")))
  labels <- page_input_labels(page)
  expect_identical(labels$choices$x[["a&b"]], "A & B")
  expect_identical(labels$labels$x, "Pick <one>")
  expect_identical(labels$choices$y[["0"]], "No")
})

test_that("every class of the style sheets that a tool names is used by its code", {
  skip_slow_on_cran()
  #(a class whose name the code builds from parts counts by its first part)
  code <- paste(unlist(lapply(Filter(is.function, mget(ls(asNamespace("NetSimR"), all.names = TRUE), asNamespace("NetSimR"))), deparse)), collapse = "\n")
  #(those of the tables that take a paste are in their script)
  code <- paste(code, netsimr_js("paste-grid"))
  sheets <- c("results", "analysis", "claims-inflation", "data-check", "glm", "portfolio", "rate-change", "reinsurance", "reserving", "simulator-histories", "simulator-settings")
  rules <- gsub("\\{[^}]*\\}", " ", gsub("/\\*.*?\\*/", "", paste(vapply(sheets, netsimr_css, character(1)), collapse = "\n"), perl = TRUE))
  classes <- unique(unlist(regmatches(rules, gregexpr("(?<=\\.)(dft|glm|pfo|rch|xlp|rsv|cit|netsimr)-[a-z0-9-]+", rules, perl = TRUE))))
  used <- vapply(classes, function(x) grepl(x, code, fixed = TRUE) || grepl(paste0(sub("[^-]*$", "", x), "\""), code, fixed = TRUE), logical(1))
  expect_gt(length(classes), 80)
  expect_identical(classes[!used], character(0))
})

test_that("the renewal pack gives each layer's own weight of the experience", {
  expect_identical(rnw_weights_text(c(First = 0.5, Second = 0.5)), "50%")
  expect_identical(rnw_weights_text(c(First = 0.5, Second = 0)), "First 50%, Second 0%")
})
