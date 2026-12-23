#the roll-forward from the previous valuation, its record in a settings file and its tab in NetReserve

#a triangle as it stood `h` calendar periods ago
as_at <- function(triangle, h) reserving_cut_triangle(triangle, h)

rf_motor <- function() as_triangle(simulated_motor_claims, "accident_year", "development_year", "paid", cumulative = FALSE)
rf_premium <- function() unique(simulated_motor_claims[c("accident_year", "earned_premium")])$earned_premium

#every line of the walk is claims + IBNR = ultimate, and the lines add up to this valuation
expect_reconciles <- function(r) {
  w <- r$walk
  n <- nrow(w)
  expect_equal(w$claims + w$ibnr, w$ultimate)
  expect_equal(unname(colSums(w[-n, -1])), unname(unlist(w[n, -1])))
  b <- r$by_origin
  steps <- c("experience", "updated_factors", "changed_factors", "changed_premiums", "changed_methods")
  expect_equal(rowSums(b[steps], na.rm = TRUE), ifelse(is.na(b$change), 0, b$change))
  invisible(r)
}

test_that("a valuation holds the ultimates of the methods selected", {
  tri <- rf_motor()
  premium <- rf_premium()
  method <- c(rep("chain ladder", 9), "cape cod", "benktander", "bornhuetter-ferguson")
  v <- reserving_valuation(tri, method, premium, 0.7, average = "simple", tail = "exponential")
  cl <- chain_ladder(tri, average = "simple", tail = "exponential")
  expect_equal(v$by_origin$ultimate[1:9], cl$by_origin$ultimate[1:9])
  expect_equal(v$by_origin$ultimate[10], cape_cod(cl, premium)$by_origin$ultimate[10])
  expect_equal(v$by_origin$ultimate[11], bornhuetter_ferguson(cl, premium, 0.7, iterations = 2)$by_origin$ultimate[11])
  expect_equal(v$by_origin$ultimate[12], bornhuetter_ferguson(cl, premium, 0.7)$by_origin$ultimate[12])
  expect_equal(v$total[["ibnr"]], sum(v$by_origin$ultimate) - v$total[["latest"]])
  expect_output(print(v), "12 origins, 2014 to 2025")
  expect_error(reserving_valuation(tri, "bornhuetter-ferguson"), "premium must have a positive premium")
  expect_error(reserving_valuation(tri, premium = 1:3), "a value for each origin")
  expect_error(reserving_valuation(tri, loss_ratio = 1:3), "one for each origin")
})

test_that("the expected development, its standard error and the steps are those worked by hand", {
  then <- reserving_valuation(as_at(raa_triangle, 1), average = "simple")
  now <- reserving_valuation(raa_triangle, periods = 5)
  r <- expect_reconciles(roll_forward(now, then))
  cl <- then$chain_ladder
  b <- r$by_origin
  #1989 had one period and 3,133 of claims
  expect_equal(b$expected[9], 3133 * (cl$factors[[1]] - 1))
  expect_equal(b$actual[9], 5395 - 3133)
  expect_equal(b$se[9], sqrt(cl$sigma[[1]]^2 * 3133^2 + 3133^2 * cl$factor_se[[1]]^2))
  expect_equal(b$z, b$difference / b$se)
  #its ultimate by the previous factors on the new claims, then by simple averages of the new
  #triangle, then by this valuation's factors
  expect_equal(b$experience[9], 5395 * cl$cdf[[2]] - 3133 * cl$cdf[[1]])
  again <- chain_ladder(raa_triangle, average = "simple")
  expect_equal(b$updated_factors[9], 5395 * (again$cdf[[2]] - cl$cdf[[2]]))
  expect_equal(b$changed_factors[9], 5395 * (now$chain_ladder$cdf[[2]] - again$cdf[[2]]))
  expect_equal(b$changed_methods[1:9], rep(0, 9))
  #1990 is new, and 1981 went past the previous triangle, which had no tail
  expect_identical(r$new_origins, "1990")
  expect_true(is.na(b$expected[10]))
  expect_equal(b$expected[1], 0)
  expect_true(is.na(b$z[1]))
  expect_equal(r$walk$claims[r$walk$item == "New origins"], 2063)
  expect_output(print(r), "Factors updated with the new claims")
})

test_that("rebuilt from the triangle, it expects what actual_vs_expected() does", {
  ave <- actual_vs_expected(raa_triangle)
  r <- expect_reconciles(roll_forward(reserving_valuation(raa_triangle)))
  expect_true(r$rebuilt)
  expect_equal(r$by_origin$expected[2:9], ave$by_origin$expected[2:9])
  expect_equal(r$by_origin$se, ave$by_origin$se)
  expect_equal(r$total[["se"]], ave$total[["se"]])
  expect_equal(r$total[["z"]], ave$total[["z"]])
  #it has this valuation's choices
  expect_equal(r$walk$ultimate[grepl("^Changed", r$walk$item)], rep(0, 3))
  expect_output(print(r), "rebuilt from this triangle")
  expect_error(roll_forward(reserving_valuation(raa_triangle), 9), "too small to take back")
  expect_error(roll_forward(reserving_valuation(raa_triangle), 0), "whole number of periods")
  expect_error(roll_forward(reserving_valuation(raa_triangle), "then"), "whole number of periods")
  expect_error(roll_forward(raa_triangle), "current must be")
})

test_that("every method and number of periods adds up, and claims just as expected move no ultimate", {
  tri <- rf_motor()
  premium <- rf_premium()
  for (method in unname(rsv_method_names)) {
    now <- reserving_valuation(tri, method, premium, 0.7, tail = "exponential")
    for (h in c(1, 3)) expect_reconciles(roll_forward(now, h))
  }
  #claims that develop by the previous factors, by the chain ladder and Bornhuetter-Ferguson
  old <- as_at(tri, 1)
  for (method in c("chain ladder", "bornhuetter-ferguson")) {
    then <- reserving_valuation(old, method, premium[1:11], 0.7, tail = 1.02)
    next_tri <- tri
    r <- roll_forward(reserving_valuation(tri, method, premium, 0.7, tail = 1.02), then)
    for (i in 1:11) next_tri[i, 13 - i] <- old[i, 12 - i] + r$by_origin$expected[i]
    r <- expect_reconciles(roll_forward(reserving_valuation(next_tri, method, premium, 0.7, tail = 1.02), then))
    expect_equal(r$total[["experience"]], 0, tolerance = 1e-6)
    expect_equal(r$total[["actual_to_expected"]], 1)
  }
})

test_that("each changed choice is in its own step", {
  tri <- rf_motor()
  premium <- rf_premium()
  step <- function(r, item) r$walk$ultimate[r$walk$item == item]
  bf <- c(rep("chain ladder", 9), rep("bornhuetter-ferguson", 3))
  then <- reserving_valuation(as_at(tri, 1), bf[1:11], premium[1:11], 0.7)
  same <- roll_forward(reserving_valuation(tri, bf, premium, 0.7), then)
  for (item in c("Changed factors and tail", "Changed premiums and loss ratios", "Changed methods")) expect_equal(step(same, item), 0)
  #a higher loss ratio: the share of 2023's and 2024's premiums still to develop
  r <- expect_reconciles(roll_forward(reserving_valuation(tri, bf, premium, 0.8), then))
  cl <- chain_ladder(tri)
  expect_equal(step(r, "Changed premiums and loss ratios"), sum(0.1 * premium[10:11] * (1 - 1 / cl$cdf[3:2])))
  expect_equal(step(r, "Changed methods"), 0)
  #the chain ladder for every origin
  r <- expect_reconciles(roll_forward(reserving_valuation(tri), then))
  expect_equal(step(r, "Changed premiums and loss ratios"), 0)
  expect_equal(step(r, "Changed methods"), sum(cl$by_origin$ultimate[10:11]) - sum(bornhuetter_ferguson(cl, premium, 0.7)$by_origin$ultimate[10:11]))
  #a tail
  r <- expect_reconciles(roll_forward(reserving_valuation(tri, bf, premium, 0.7, tail = 1.05), then))
  expect_gt(step(r, "Changed factors and tail"), 0)
  #link ratios left out and factors entered stay with the choices
  exclude <- matrix(FALSE, 11, 10)
  exclude[3, 2] <- TRUE
  then <- reserving_valuation(as_at(tri, 1), exclude = exclude, factors = c("1-2" = 1.8), periods = 6)
  exclude <- matrix(FALSE, 12, 11)
  exclude[3, 2] <- TRUE
  r <- expect_reconciles(roll_forward(reserving_valuation(tri, exclude = exclude, factors = c("1-2" = 1.8), periods = 6), then))
  expect_equal(step(r, "Changed factors and tail"), 0)
})

test_that("the previous tail is spread over the periods after its triangle", {
  old <- as_at(raa_triangle, 2)
  #along its curve
  then <- reserving_valuation(old, tail = "exponential")
  r <- expect_reconciles(roll_forward(reserving_valuation(raa_triangle, tail = "exponential"), then))
  curve <- then$chain_ladder$tail_curve
  expect_equal(r$by_origin$expected[1], old[1, 8] * (prod(curve$fitted(8:9)) - 1))
  #a tail entered, as the exponential curve of the factors decays: all of it in the end
  then <- reserving_valuation(old, tail = 1.05)
  steps <- log(curve$fitted(8:107))
  r <- expect_reconciles(roll_forward(reserving_valuation(raa_triangle, tail = 1.05), then))
  expect_equal(r$by_origin$expected[1], old[1, 8] * (1.05^(sum(steps[1:2]) / sum(steps)) - 1))
  #where the factors do not decay, none is expected, which is said
  flat <- outer(rep(100, 4), 1.1^(0:3))
  flat[row(flat) + col(flat) > 5] <- NA
  then <- reserving_valuation(as_at(flat, 1), tail = 1.05)
  r <- expect_reconciles(roll_forward(reserving_valuation(flat, tail = 1.05), then))
  expect_equal(r$by_origin$expected[1], 0)
  expect_match(r$notes, "could not be spread")
})

test_that("restated claims, origins left out and choices that no longer apply are told", {
  tri <- raa_triangle
  then <- reserving_valuation(as_at(tri, 1))
  tri[5, 1:6] <- tri[5, 1:6] + 100
  r <- expect_reconciles(roll_forward(reserving_valuation(tri), then))
  expect_match(r$notes, "recorded then for 1985 \\(\\+100 in all\\)")
  #the oldest origin dropped
  r <- expect_reconciles(roll_forward(reserving_valuation(raa_triangle[-1, 1:9]), then))
  expect_match(r$notes, "No longer in the triangle: 1981", all = FALSE)
  expect_equal(r$walk$claims[2], -raa_triangle[1, 9])
  #a tail curve that cannot be fitted to the new factors
  then <- reserving_valuation(as_at(raa_triangle, 1), tail = "exponential")
  then$choices$tail_from <- 9
  r <- expect_reconciles(roll_forward(reserving_valuation(raa_triangle), then))
  expect_true("Factors updated and changed" %in% r$walk$item)
  expect_match(r$notes, "are one step", all = FALSE)
})

test_that("valuations that do not follow each other are refused", {
  now <- reserving_valuation(raa_triangle)
  expect_error(roll_forward(now, now), "of the same date")
  then <- reserving_valuation(as_at(raa_triangle, 1))
  expect_error(roll_forward(then, now), "more development periods")
  expect_error(roll_forward(now, reserving_valuation(rf_motor()[1:9, 1:9])), "no origin in common")
  other <- as_at(raa_triangle, 1)
  colnames(other) <- 12 * 1:9
  expect_error(roll_forward(now, reserving_valuation(other)), "different development periods")
  then$by_origin$ultimate[3] <- NA
  expect_error(roll_forward(now, then), "previous valuation has no ultimate for 1983")
  #the Cape Cod needs the premium of the new origin too
  premium <- rf_premium()
  then <- reserving_valuation(as_at(rf_motor(), 1), "cape cod", premium[1:11])
  expect_error(roll_forward(reserving_valuation(rf_motor()), then), "every origin's premium: 2025 has none")
})

test_that("years developed by quarter are compared at their own ages", {
  listing <- expand.grid(year = 2021:2024, quarter = 1:16)
  listing$paid <- round(1000 * exp(-listing$quarter / 4) * (1 + listing$year %% 3 / 10))
  listing <- listing[4 * (listing$year - 2021) + listing$quarter <= 14, ]
  tri <- as_triangle(listing, "year", "quarter", "paid", cumulative = FALSE)
  #(as_triangle() takes a period per diagonal: the later cells it fills in are taken out)
  tri[4 * (row(tri) - 1) + col(tri) > 14] <- NA
  r <- expect_reconciles(roll_forward(reserving_valuation(tri), 2))
  expect_equal(r$by_origin$previous_periods, c(12, 8, 4, NA))
  expect_equal(r$by_origin$periods, c(14, 10, 6, 2))
  expect_equal(unname(r$by_origin$previous_latest[2]), unname(tri[2, 8]))
})

test_that("a valuation kept in a settings file gives the same roll-forward", {
  tri <- rf_motor()
  premium <- rf_premium()
  exclude <- matrix(FALSE, 11, 10)
  exclude[3, 2] <- TRUE
  then <- reserving_valuation(as_at(tri, 1), c(rep("chain ladder", 9), rep("cape cod", 2)), premium[1:11], c(rep(NA, 10), 0.6), decay = 0.8,
                              exclude = exclude, factors = c("1-2" = 1.8), periods = 7, tail = "inverse power", tail_from = 2)
  now <- reserving_valuation(tri, "chain ladder", premium, tail = 1.01)
  file <- tempfile(fileext = ".txt")
  on.exit(unlink(file), add = TRUE)
  write_settings_file(rsv_valuation_values(then, "valuation", as.Date("2026-12-31")), file, rsv_settings_tool, rsv_settings_version)
  values <- read_settings_file(file, rsv_settings_tool)$values
  found <- rsv_recorded_valuations(values)
  expect_length(found, 1)
  expect_equal(roll_forward(now, found[[1]])[c("walk", "by_origin", "total", "notes")], roll_forward(now, then)[c("walk", "by_origin", "total", "notes")])
  expect_match(rsv_valuation_label(found[[1]]), "2014 to 2024, claims of .*, saved on 2026-12-31")
  #a file changed by hand into something that is not a valuation has none
  for (change in list(list(valuation_latest = 1), list(valuation_method = rep("magic", 11)), list(valuation_tail = -1),
                      list(valuation_ages = rep(99, 11)), list(valuation_average = "median"), list(valuation_tail_choice = "linear"),
                      list(valuation_later = "a"), list(valuation_origins = NULL))) {
    changed <- values
    changed[names(change)] <- change
    expect_length(rsv_recorded_valuations(changed), 0)
  }
})

test_that("the roll-forward's tables and charts show its figures", {
  then <- reserving_valuation(as_at(raa_triangle, 1), average = "simple")
  r <- roll_forward(reserving_valuation(raa_triangle, periods = 5), then)
  walk <- rsv_roll_walk_cells(r)
  expect_identical(walk$IBNR[nrow(walk)], netsimr_amount(r$current$total[["ibnr"]]))
  origins <- rsv_roll_origin_cells(r)
  expect_identical(origins$Origin[11], "Total")
  expect_identical(origins$`Your changes`[1:10], netsimr_amount(r$by_origin$changed_factors))
  #a rebuilt valuation has this one's choices, so no steps for them
  rebuilt <- roll_forward(reserving_valuation(raa_triangle))
  expect_false(any(grepl("Changed", rsv_roll_walk_cells(rebuilt)$Step)))
  expect_null(rsv_roll_origin_cells(rebuilt)$`Your changes`)
  expect_identical(netsimr_percent(c(-0.0001, 0, -0.0006)), c("0.0%", "0.0%", "-0.1%"))
  #the waterfall ends at this valuation's IBNR
  for (dark in c(FALSE, TRUE)) {
    chart <- rsv_roll_walk_chart(r, dark)
    expect_s3_class(chart, "netsimr_chart")
    ends <- chart$layers[[1]]
    expect_equal(ends$y1, c(then$total[["ibnr"]], r$current$total[["ibnr"]]))
    expect_equal(ends$y0, c(0, 0))
    steps <- do.call(rbind, lapply(chart$layers[-1], function(l) data.frame(x = l$x0, low = l$y0, high = l$y1, value = l$values)))
    steps <- steps[order(steps$x), ]
    expect_equal(steps$high - steps$low, abs(steps$value))
    last <- steps[nrow(steps), ]
    expect_equal(if (last$value > 0) last$high else last$low, r$current$total[["ibnr"]])
    pdf(NULL)
    print(chart)
    print(rsv_roll_development_chart(r, dark))
    print(rsv_roll_ultimate_chart(r, dark))
    dev.off()
  }
})

test_that("NetReserve compares a new triangle with the settings file of the previous valuation", {
  skip_server_on_cran()
  tri <- rf_motor()
  premium <- rf_premium()
  csv <- function(tri) {
    file <- tempfile(fileext = ".csv")
    utils::write.csv(data.frame(year = rownames(tri), premium = premium[seq_len(nrow(tri))], unclass(tri), check.names = FALSE), file, row.names = FALSE, na = "")
    list(datapath = file, name = "motor.csv")
  }
  upload <- function(session, tri) {
    session$setInputs(data_source = "upload", layout = "wide", data_includes_header = TRUE, sep = ",", dec = ".", quote = "\"",
                      cumulative = "cumulative", origin_col = "year", premium_col = "premium", loss_ratio_col = "none", file1 = csv(tri))
  }
  last_year <- tempfile(fileext = ".txt")
  this_year <- tempfile(fileext = ".txt")
  on.exit(unlink(c(last_year, this_year)), add = TRUE)

  #last year: simple averages, Bornhuetter-Ferguson for the latest year
  shiny::testServer(reserving_tool_Server, {
    session$setInputs(prior_loss_ratio = 70, method_all = "cl", decay = 1, average = "simple", tail_method = "none")
    upload(session, as_at(tri, 1))
    do.call(session$setInputs, stats::setNames(list("bf"), paste0("method_", generation(), "_11")))
    #a file with an origin without an ultimate keeps no valuation
    do.call(session$setInputs, stats::setNames(list(NA), paste0("premium_", generation(), "_11")))
    expect_length(rsv_recorded_valuations(read_settings_file(output$save_settings, rsv_settings_tool)$values), 0)
    expect_error(rolled(), "needs an ultimate for every origin")
    do.call(session$setInputs, stats::setNames(list(premium[11]), paste0("premium_", generation(), "_11")))
    file.copy(output$save_settings, last_year)
  })
  then <- reserving_valuation(as_at(tri, 1), c(rep("chain ladder", 10), "bornhuetter-ferguson"), premium[1:11], 0.7, average = "simple")

  shiny::testServer(reserving_tool_Server, {
    session$setInputs(prior_loss_ratio = 70, method_all = "cl", decay = 1, average = "volume", tail_method = "none", roll_source = "rebuilt", roll_back = 1)
    upload(session, tri)
    #rebuilt until a file is loaded
    expect_true(rolled()$rebuilt)
    expect_match(as.character(output$roll_previous$html), "not what was estimated")
    expect_no_match(paste(readLines(output$download_report, warn = FALSE), collapse = "\n"), "id=\"roll-forward\"", fixed = TRUE)
    session$setInputs(roll_source = "file")
    expect_error(rolled(), "Load the settings file saved")
    session$setInputs(roll_file = list(datapath = last_year, name = "2024.txt"))
    expected <- roll_forward(reserving_valuation(tri, premium = premium, loss_ratio = 0.7), then)
    expect_equal(rolled()$walk, expected$walk)
    expect_equal(rolled()$by_origin, expected$by_origin)
    #the comparison changes no choice
    expect_identical(cl()$average, "volume")
    expect_match(as.character(output$roll_stats$html), netsimr_amount(then$total[["ibnr"]]), fixed = TRUE)
    expect_match(as.character(output$roll_walk_table$html), "Changed methods", fixed = TRUE)
    expect_match(as.character(output$roll_origin_table$html), "without 2025", fixed = TRUE)
    expect_equal(utils::read.csv(output$download_roll)$expected, expected$by_origin$expected)
    html <- paste(readLines(output$download_report, warn = FALSE), collapse = "\n")
    expect_match(html, "id=\"roll-forward\"", fixed = TRUE)
    #saved again, the file has both valuations
    file.copy(output$save_settings, this_year)
    session$setInputs(roll_source = "rebuilt", roll_back = 1.5)
    expect_error(rolled(), "how many development periods")
  })

  #this year's file opened again still compares with last year's valuation, not with itself
  found <- rsv_recorded_valuations(read_settings_file(this_year, rsv_settings_tool)$values)
  expect_length(found, 2)
  shiny::testServer(reserving_tool_Server, {
    session$setInputs(prior_loss_ratio = 70, method_all = "cl", decay = 1, average = "volume", tail_method = "none")
    session$setInputs(load_settings = list(datapath = this_year, name = "2025.txt"))
    session$setInputs(data_source = "upload")
    #(saved before its data is uploaded, it keeps them)
    expect_length(rsv_recorded_valuations(read_settings_file(output$save_settings, rsv_settings_tool)$values), 2)
    upload(session, tri)
    session$setInputs(roll_source = "file")
    expect_equal(rolled()$previous$total, then$total)
    #a file without estimates is refused, and one of another triangle says why
    bare <- tempfile(fileext = ".txt")
    write_settings_file(list(average = "simple"), bare, rsv_settings_tool, rsv_settings_version)
    session$setInputs(roll_file = list(datapath = bare, name = "bare.txt"))
    expect_length(recorded(), 2)
    session$setInputs(data_source = "example", example = "raa")
    expect_error(rolled(), "no origin in common")
  })
})
