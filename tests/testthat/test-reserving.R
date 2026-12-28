#Claims reserving: the chain ladder with Mack's standard errors, the expected loss ratio methods,
#the bootstrap and building triangles. The reference values are those of the ChainLadder
#package's MackChainLadder() (version 0.2.21) on the same triangles and settings; the totals of
#the Taylor and Ashe triangle with Mack's rule are those of Mack's 1993 paper.

expect_mack <- function(fit, ultimate, se, total_se) {
  expect_equal(fit$by_origin$ultimate, ultimate, tolerance = 1e-8)
  expect_equal(fit$by_origin$se, se, tolerance = 1e-8)
  expect_equal(fit$total[["se"]], total_se, tolerance = 1e-10)
}

test_that("the chain ladder of the RAA triangle has Mack's standard errors", {
  fit <- chain_ladder(raa_triangle)
  expect_s3_class(fit, "netsimr_chain_ladder")
  expect_equal(unname(fit$factors), c(2.9993586513, 1.6235227538, 1.270888115, 1.1716746331, 1.1133848862, 1.0419346379,
                                      1.0332635538, 1.016936481, 1.0092165899), tolerance = 1e-10)
  expect_mack(fit,
              c(18834, 16857.9539, 24083.3709, 28703.1422, 28926.7363, 19501.1032, 17749.3026, 24019.1925, 16044.9841, 18402.4425),
              c(0, 142.9317, 592.1483, 712.8539, 1452.0903, 1994.9878, 2203.8385, 5354.3405, 6331.543, 24565.7757),
              26880.740330)
  expect_equal(fit$total[["process_se"]], 24917.265747, tolerance = 1e-10)
  expect_equal(fit$total[["parameter_se"]], 10084.843499, tolerance = 1e-10)
  expect_equal(fit$total[["ibnr"]], fit$total[["ultimate"]] - sum(fit$by_origin$latest))
  expect_equal(fit$total[["ibnr"]], 52135.2283, tolerance = 1e-8)
  #the factor of 9-10 has one link ratio: its sigma is extrapolated
  expect_match(fit$notes, "Sigma of 9-10", all = FALSE)
  #the projected triangle keeps the observed values and ends with the ultimate
  expect_identical(fit$full_triangle[, 1:10][!is.na(raa_triangle)], raa_triangle[!is.na(raa_triangle)])
  expect_equal(unname(fit$full_triangle[, "Ultimate"]), fit$by_origin$ultimate)
  #the cumulative factors to ultimate, and the share developed of each origin
  expect_equal(unname(fit$cdf), rev(cumprod(rev(c(unname(fit$factors), 1)))))
  expect_equal(fit$by_origin$developed, fit$by_origin$latest / fit$by_origin$ultimate)
})

test_that("Mack's rule gives the standard errors of Mack's paper for the Taylor and Ashe triangle", {
  fit <- chain_ladder(taylor_ashe_triangle, sigma = "Mack")
  expect_mack(fit,
              c(3901463, 5433718.8145, 5378826.2901, 5297905.8208, 4858199.639, 5111171.4577, 5660770.6201, 6784799.012,
                5642266.2633, 4969824.6944),
              c(0, 75535.0408, 121698.5616, 133548.853, 261406.4493, 411009.7039, 558316.8581, 875327.5119, 971257.8065,
                1363154.9117),
              2447094.860835)
  expect_equal(fit$total[["ibnr"]], 18680855.61, tolerance = 1e-9)
})

test_that("simple averages, a fitted tail, left out link ratios and recent periods match MackChainLadder", {
  expect_mack(chain_ladder(taylor_ashe_triangle, average = "simple", sigma = "Mack"),
              c(3901463, 5433718.8145, 5369820.5279, 5283340.0897, 4838368.371, 5124540.4532, 5710060.848, 6818274.0899,
                5664341.215, 5097235.9411),
              c(0, 81817.4698, 129868.1915, 142372.8258, 261454.3444, 431380.8556, 597193.7119, 1009595.8557, 1020971.3316,
                1363261.5393),
              2547153.726794)

  tail <- chain_ladder(raa_triangle, tail = "exponential")
  expect_equal(tail$tail, 1.0094357516, tolerance = 1e-9)
  expect_mack(tail,
              c(19011.7129, 17017.0214, 24310.6156, 28973.9779, 29199.6818, 19685.1107, 17916.7806, 24245.8316, 16196.3806,
                18576.0834),
              c(149.2059, 200.2565, 623.0468, 746.4404, 1479.3088, 2019.5891, 2229.2607, 5407.7101, 6392.7021, 24798.0078),
              27153.693539)

  exclude <- matrix(FALSE, 10, 9)
  exclude[2, 1] <- TRUE
  exclude[5, 3] <- TRUE
  left_out <- chain_ladder(raa_triangle, exclude = exclude, sigma = "Mack")
  expect_equal(unname(left_out$factors[c(1, 3)]), c(2.8167380196, 1.2410992856), tolerance = 1e-10)
  expect_false(any(left_out$used[exclude]))
  expect_mack(left_out,
              c(18834, 16857.9539, 24083.3709, 28703.1422, 28926.7363, 19501.1032, 17749.3026, 23456.1975, 15668.8996, 16876.9022),
              c(0, 206.2201, 623.3767, 747.1752, 1469.4571, 2001.8569, 2209.2421, 5618.8082, 6386.5421, 15664.009),
              19276.066790)

  recent <- chain_ladder(raa_triangle, periods = 5, sigma = "Mack")
  expect_equal(unname(recent$factors[1:2]), c(4.2338477635, 1.7482092806), tolerance = 1e-10)
  expect_mack(recent,
              c(18834, 16857.9539, 24083.3709, 28703.1422, 28926.7363, 19501.1032, 17802.596, 23603.8709, 16978.4938, 27487.939),
              c(0, 206.2201, 623.3767, 747.1752, 1469.4571, 2001.8569, 2279.7871, 3952.8168, 6278.9902, 19530.2777),
              22290.072827)
})

test_that("the chain ladder takes a triangle with more origins than development periods", {
  #three older origins, fully developed, above the Taylor and Ashe triangle
  older <- rbind(taylor_ashe_triangle[1, ] * 0.9, taylor_ashe_triangle[1, ] * 1.1, taylor_ashe_triangle[1, ] * 0.95)
  tall <- rbind(older, taylor_ashe_triangle)
  rownames(tall) <- 1:13
  fit <- chain_ladder(tall, sigma = "Mack")
  expect_equal(fit$by_origin$ibnr[1:4], rep(0, 4))
  #(MackChainLadder gives 2,073,312.37)
  expect_equal(fit$total[["se"]], 2073312.37, tolerance = 1e-8)
})

test_that("the tail curves fit the factors above 1 and extrapolate them", {
  factors <- 1 + 0.5 * exp(-0.7 * (1:9))
  exponential <- reserving_tail_curve(factors, "exponential")
  expect_equal(exponential$tail, prod(1 + 0.5 * exp(-0.7 * (10:109))), tolerance = 1e-12)
  expect_equal(exponential$fitted(3), factors[3])
  power <- 1 + 0.8 * (1:9)^-2.5
  expect_equal(reserving_tail_curve(power, "inverse power")$tail, prod(1 + 0.8 * (10:109)^-2.5), tolerance = 1e-12)
  #fitted from a later factor, the curve leaves out the earlier ones
  expect_identical(reserving_tail_curve(factors, from = 4)$used, 4:9)
  #factors that do not fall towards 1, or a tail over 2, are refused
  expect_error(reserving_tail_curve(1 + 0.01 * (1:9)), "do not fall towards 1")
  expect_error(reserving_tail_curve(1 + 2 * exp(-0.05 * (1:9))), "over 2")
  expect_error(reserving_tail_curve(c(0.9, 0.95, 1.2)), "at least two development factors above 1")
  #last factors at or below 1: the development has stopped, and the tail is 1
  stopped <- reserving_tail_curve(c(1.5, 0.9, 0.95))
  expect_equal(stopped$tail, 1)
  expect_true(stopped$stopped)
  #an entered tail factor scales every ultimate
  expect_equal(chain_ladder(raa_triangle, tail = 1.05)$by_origin$ultimate,
               chain_ladder(raa_triangle)$by_origin$ultimate * 1.05)
})

test_that("the chain ladder refuses triangles and settings it cannot use", {
  expect_error(chain_ladder("a"), "numeric matrix")
  expect_error(chain_ladder(matrix(1:3, 3, 1)), "two development periods")
  gap <- raa_triangle
  gap[2, 3] <- NA
  expect_error(chain_ladder(gap), "Origin 1982 has a gap")
  empty <- raa_triangle
  empty[10, 1] <- NA
  expect_error(chain_ladder(empty), "Origin 1990 has no values")
  expect_error(chain_ladder(raa_triangle[, 1:10][-1, ]), "last development period has no values")
  all_out <- matrix(FALSE, 10, 9)
  all_out[1, 9] <- TRUE
  expect_error(chain_ladder(raa_triangle, exclude = all_out), "9-10 has no link ratios")
  expect_error(chain_ladder(raa_triangle, exclude = matrix(FALSE, 2, 2)), "logical matrix")
  expect_error(chain_ladder(raa_triangle, periods = 0), "whole number")
  expect_error(chain_ladder(raa_triangle, tail = "spline"), "tail must be")
  expect_error(chain_ladder(raa_triangle, tail = -1), "tail must be")
  #a link ratio from claims of zero is left out, not divided by
  zero <- raa_triangle
  zero[2, 1] <- 0
  fit <- chain_ladder(zero)
  expect_true(is.na(fit$link_ratios[2, 1]))
  expect_true(all(is.finite(fit$factors)))
  #and the note says so, with the factor that has the origin's claims in both sums
  whole <- sum(zero[1:9, 2]) / sum(zero[1:9, 1])
  expect_match(fit$notes[1], paste0("1-2 leaves out ", rownames(zero)[2], ", with no claims above 0"), fixed = TRUE)
  expect_match(fit$notes[1], paste0("it would be ", format(round(whole, 3), nsmall = 3), " and not ", format(round(fit$factors[[1]], 3), nsmall = 3)), fixed = TRUE)
  expect_no_match(paste(chain_ladder(zero, average = "simple")$notes, collapse = " "), "it would be")
  more <- zero
  more[3, 1:2] <- 0
  expect_match(chain_ladder(more)$notes[1], "1 later factor leaves origins out too.", fixed = TRUE)
  expect_no_match(paste(chain_ladder(raa_triangle)$notes, collapse = " "), "leaves out")
  #nothing is said of an origin that the user left out, or that is older than the periods used
  out <- matrix(FALSE, 10, 9)
  out[2, 1] <- TRUE
  expect_no_match(paste(chain_ladder(zero, exclude = out)$notes, chain_ladder(zero, periods = 5)$notes, collapse = " "), "leaves out")
})

test_that("Bornhuetter-Ferguson, Benktander and Cape Cod follow their formulas", {
  premium <- seq(50000, 68000, by = 2000)
  cl <- chain_ladder(raa_triangle)
  latest <- cl$by_origin$latest
  developed <- 1 / cl$cdf[cl$latest_period]
  bf <- bornhuetter_ferguson(cl, premium, loss_ratio = 0.35)
  expect_equal(bf$by_origin$ultimate, unname(latest + (1 - developed) * premium * 0.35))
  expect_equal(bf$total[["ibnr"]], sum(bf$by_origin$ultimate - latest))
  expect_equal(bf$by_origin$ultimate_loss_ratio, bf$by_origin$ultimate / premium)
  #the same with the triangle and the chain ladder's settings
  expect_equal(bornhuetter_ferguson(raa_triangle, premium, 0.35)$by_origin, bf$by_origin)
  #a loss ratio for each origin
  ratios <- seq(0.3, 0.39, by = 0.01)
  expect_equal(bornhuetter_ferguson(cl, premium, ratios)$by_origin$prior_ultimate, premium * ratios)
  #Benktander: Bornhuetter-Ferguson with the Bornhuetter-Ferguson ultimate as the prior
  bk <- bornhuetter_ferguson(cl, premium, 0.35, iterations = 2)
  expect_identical(bk$method, "Benktander")
  expect_equal(bk$by_origin$ultimate, unname(latest + (1 - developed) * bf$by_origin$ultimate))
  #many iterations tend to the chain ladder
  expect_equal(bornhuetter_ferguson(cl, premium, 0.35, iterations = 2000)$by_origin$ultimate, cl$by_origin$ultimate,
               tolerance = 1e-6)

  cc <- cape_cod(cl, premium)
  loss_ratio <- sum(latest) / sum(premium * developed)
  expect_equal(cc$total[["loss_ratio"]], loss_ratio)
  expect_equal(cc$by_origin$ultimate, unname(latest + (1 - developed) * premium * loss_ratio))
  #with decay 0 each origin's loss ratio is its own: the chain ladder
  expect_equal(cape_cod(cl, premium, decay = 0)$by_origin$ultimate, cl$by_origin$ultimate)
  #with decay between, the loss ratios weigh the nearby origins most
  decayed <- cape_cod(cl, premium, decay = 0.5)$by_origin$loss_ratio
  weights <- 0.5^abs(outer(1:10, 1:10, "-"))
  expect_equal(decayed, as.vector((weights %*% latest) / (weights %*% (premium * developed))))

  expect_error(bornhuetter_ferguson(cl, premium[-1], 0.35), "one for each origin")
  expect_error(bornhuetter_ferguson(cl, premium, -0.1), "non-negative")
  expect_error(bornhuetter_ferguson(cl, premium, 0.35, iterations = 0), "iterations")
  expect_error(cape_cod(cl, premium, decay = 2), "decay")
})

test_that("the bootstrap is reproducible, keeps the session's random numbers and centres on the chain ladder", {
  set.seed(99)
  before <- stats::runif(1)
  set.seed(99)
  first <- bootstrap_chain_ladder(raa_triangle, n = 500, seed = 1)
  #the session's stream goes on as if the bootstrap had not run
  expect_identical(stats::runif(1), before)
  expect_identical(bootstrap_chain_ladder(raa_triangle, n = 500, seed = 1)$total_reserves, first$total_reserves)
  expect_false(identical(bootstrap_chain_ladder(raa_triangle, n = 500, seed = 2)$total_reserves, first$total_reserves))
  expect_equal(dim(first$reserves), c(500, 10))
  expect_equal(first$total_reserves, rowSums(first$reserves))
  #the oldest origin is fully developed: no reserve
  expect_true(all(first$reserves[, 1] == 0))
  expect_named(first$total, c("latest", "ultimate", "ibnr", "se", "cv", "p75", "p90", "p95", "p99", "p99.5"))

  #the scale parameter: the Pearson residuals' sum of squares over N - p (55 values, 19 parameters)
  cl <- chain_ladder(raa_triangle)
  fitted <- first$fitted
  observed <- !is.na(raa_triangle)
  increments <- cbind(raa_triangle[, 1], raa_triangle[, -1] - raa_triangle[, -10])
  pearson <- (increments - fitted) / sqrt(abs(fitted))
  expect_equal(first$scale, sum(pearson[observed]^2) / (55 - 19))
  expect_equal(first$residuals[observed], pearson[observed] * sqrt(55 / 36))

  #the mean reserve is near the chain ladder's; its standard deviation is that of the
  #over-dispersed Poisson model, near 3.0 million (ChainLadder's BootChainLadder gives 3.00
  #million with 20,000 simulations, against Mack's 2.44 million)
  big <- bootstrap_chain_ladder(taylor_ashe_triangle, n = 20000, seed = 3)
  mack <- chain_ladder(taylor_ashe_triangle)
  expect_equal(big$total[["ibnr"]], mack$total[["ibnr"]], tolerance = 0.03)
  expect_equal(big$total[["se"]], 3.0e6, tolerance = 0.06)
  expect_true(all(diff(unlist(big$total[c("p75", "p90", "p95", "p99", "p99.5")])) > 0))
  odp <- bootstrap_chain_ladder(taylor_ashe_triangle, n = 20000, process = "odp", seed = 3)
  expect_equal(odp$total[["ibnr"]], mack$total[["ibnr"]], tolerance = 0.03)
  #an over-dispersed Poisson draw is a multiple of the scale parameter
  expect_equal(odp$reserves[1:50, 10] / odp$scale, round(odp$reserves[1:50, 10] / odp$scale))
})

test_that("the bootstrap applies a tail factor and refuses what it cannot use", {
  plain <- bootstrap_chain_ladder(raa_triangle, n = 200, seed = 4)
  tailed <- bootstrap_chain_ladder(raa_triangle, n = 200, tail = 1.05, seed = 4)
  latest <- plain$by_origin$latest
  expect_equal(tailed$reserves, (rep(latest, each = 200) + plain$reserves) * 1.05 - rep(latest, each = 200))
  expect_error(bootstrap_chain_ladder(raa_triangle, n = 1), "at least 2")
  expect_error(bootstrap_chain_ladder(raa_triangle, n = 10, seed = 1.5), "seed")
  expect_error(bootstrap_chain_ladder(raa_triangle, n = 10, probs = 2), "probs")
  expect_error(bootstrap_chain_ladder(raa_triangle[9:10, 1:2], n = 10), "too few values")
})

test_that("a triangle is built from a long or a wide table", {
  long <- data.frame(year = c(2020, 2020, 2020, 2021, 2021, 2022), dev = c(1, 2, 3, 1, 2, 1), paid = c(10, 5, 1, 12, 6, 15))
  cumulative <- as_triangle(long, "year", "dev", "paid", cumulative = FALSE)
  expect_equal(unname(cumulative), matrix(c(10, 12, 15, 15, 18, NA, 16, NA, NA), 3))
  expect_identical(dimnames(cumulative), list(origin = c("2020", "2021", "2022"), development = c("1", "2", "3")))
  #payments of the same cell are added up, in any order; a cell of the past without any is zero
  payments <- data.frame(year = c(2022, 2020, 2020, 2020, 2021, 2020), dev = c(1, 1, 2, 1, 1, 3), paid = c(15, 4, 5, 6, 12, 1))
  expect_equal(unname(as_triangle(payments, "year", "dev", "paid", cumulative = FALSE)),
               matrix(c(10, 12, 15, 15, 12, NA, 16, NA, NA), 3))
  #cumulative values, development periods as ages in months
  ages <- data.frame(o = c("A", "A", "B"), age = c(12, 24, 12), v = c(10, 15, 12))
  expect_equal(unname(as_triangle(ages, "o", "age", "v")), matrix(c(10, 12, 15, NA), 2))
  expect_error(as_triangle(rbind(ages, ages[1, ]), "o", "age", "v"), "more than one value")
  expect_error(as_triangle(ages[-1, ], "o", "age", "v"), "no value at development period 12")
  expect_error(as_triangle(ages, "o", "age", "missing"), "no column missing")

  #the wide form, with the origin in a column
  wide <- data.frame(origin = c("2020", "2021"), d1 = c(10, 12), d2 = c(15, NA))
  expect_equal(unname(as_triangle(wide, "origin", NULL, NULL)), matrix(c(10, 12, 15, NA), 2))
  expect_equal(unname(as_triangle(wide, "origin", NULL, NULL, cumulative = FALSE)), matrix(c(10, 12, 25, NA), 2))
  #the simulated motor claims make a twelve-year triangle, the RAA triangle is its own wide form
  motor <- as_triangle(simulated_motor_claims, "accident_year", "development_year", "paid", cumulative = FALSE)
  expect_equal(dim(motor), c(12, 12))
  expect_equal(sum(motor[cbind(1:12, 12:1)]), sum(simulated_motor_claims$paid))
  raa <- data.frame(origin = rownames(raa_triangle), raa_triangle, check.names = FALSE)
  expect_equal(unname(as_triangle(raa, "origin", NULL, NULL)), unname(raa_triangle))
})

test_that("a triangle's origins are in time order and its gaps are kept", {
  # period labels sort by period, not alphabetically
  labels <- c("Q1 2024", "Q2 2024", "Q3 2024", "Q4 2024", "Q1 2025", "Q2 2025")
  cells <- expand.grid(i = 1:6, j = 1:6)
  cells <- cells[cells$i + cells$j <= 7, ]
  claims <- data.frame(quarter = labels[cells$i], dev = cells$j, paid = 100 * (7 - cells$j))
  quarterly <- as_triangle(claims, "quarter", "dev", "paid", cumulative = FALSE)
  expect_identical(rownames(quarterly), labels)
  expect_equal(chain_ladder(quarterly)$total[["ibnr"]], 3500)
  months <- c("2025-7", "2025-8", "2025-9", "2025-10", "2025-11", "2025-12")
  expect_identical(rownames(as_triangle(transform(claims, quarter = months[cells$i]), "quarter", "dev", "paid", cumulative = FALSE)),
                   months)
  expect_error(as_triangle(transform(claims, quarter = c("2025-1", "2025-2", "2025-3", "2025-5", "2025-6", "2025-7")[cells$i]),
                           "quarter", "dev", "paid", cumulative = FALSE), "skip a period after 2025-3")
  named <- c("Nov 2024", "Dec 2024", "Jan 2025", "Feb 2025", "Mar 2025", "Apr 2025")
  expect_identical(rownames(as_triangle(transform(claims, quarter = named[cells$i]), "quarter", "dev", "paid", cumulative = FALSE)), named)
  # a factor keeps its levels' order; other text is in natural order
  expect_identical(rownames(as_triangle(transform(claims, quarter = factor(quarter, levels = rev(labels))), "quarter", "dev", "paid",
                                        cumulative = FALSE)), rev(labels))
  expect_identical(rownames(as_triangle(transform(claims, quarter = paste0("AY", cells$i + 7)), "quarter", "dev", "paid",
                                        cumulative = FALSE)), paste0("AY", 8:13))
  # an origin or a development period without rows is kept, with no claims
  motor <- simulated_motor_claims
  expect_warning(gap <- as_triangle(motor[motor$accident_year != 2020, ], "accident_year", "development_year", "paid",
                                    cumulative = FALSE), "Origin 2020 has no rows")
  expect_identical(rownames(gap), as.character(2014:2025))
  expect_equal(unname(gap["2020", 1:6]), rep(0, 6))
  expect_equal(unname(rowSums(!is.na(gap))), 12:1)
  cumulative <- transform(motor, paid = ave(paid, accident_year, FUN = cumsum))
  expect_error(as_triangle(cumulative[cumulative$accident_year != 2020, ], "accident_year", "development_year", "paid"),
               "Origin 2020 has no rows")
  long <- expand.grid(ay = 2018:2022, dy = 1:5)
  long <- long[long$ay + long$dy <= 2023 & long$dy != 3, ]
  long$paid <- 100
  expect_warning(no_three <- as_triangle(long, "ay", "dy", "paid", cumulative = FALSE), "Development period 3 has no rows")
  expect_identical(colnames(no_three), as.character(1:5))
  expect_equal(unname(no_three["2019", ]), c(100, 200, 200, 300, NA))
  # unevenly spaced ages and year-month numbers are taken as they are
  uneven <- data.frame(o = c(1, 1, 1, 1, 2, 2, 2, 3, 3, 4), a = c(3, 6, 12, 24, 3, 6, 12, 3, 6, 3), v = 1)
  expect_identical(colnames(as_triangle(uneven, "o", "a", "v", cumulative = FALSE)), c("3", "6", "12", "24"))
  monthly <- data.frame(o = rep(c(202311, 202312, 202401, 202402), 2), dev = rep(1:2, each = 4), v = 1)
  expect_identical(rownames(as_triangle(monthly, "o", "dev", "v", cumulative = FALSE)), c("202311", "202312", "202401", "202402"))
})

test_that("text dates order the origins by date, whichever way they are written", {
  # (the names of the months in English, as the package reads them)
  in_locale <- Sys.getlocale("LC_TIME")
  on.exit(Sys.setlocale("LC_TIME", in_locale))
  Sys.setlocale("LC_TIME", "C")
  # quarter ends of the ABC-like triangle below, written as a spreadsheet exports them
  ends <- seq(as.Date("2021-07-01"), by = "quarter", length.out = 6) - 1
  cells <- expand.grid(i = 1:6, j = 1:6)
  cells <- cells[cells$i + cells$j <= 7, ]
  claims <- data.frame(dev = cells$j, paid = 100 * (7 - cells$j) + cells$i)
  iso <- as_triangle(transform(claims, origin = format(ends)[cells$i]), "origin", "dev", "paid", cumulative = FALSE)
  for (form in c("%d/%m/%Y", "%m/%d/%Y", "%d/%m/%y", "%Y/%m/%d", "%d.%m.%Y", "%d-%b-%Y", "%d-%b-%y", "%d %B %Y", "%B %d, %Y")) {
    labels <- format(ends, form)
    shuffled <- transform(claims, origin = labels[cells$i])[sample(nrow(claims)), ]
    tri <- as_triangle(shuffled, "origin", "dev", "paid", cumulative = FALSE)
    expect_identical(rownames(tri), labels, label = form)
    expect_equal(unname(tri), unname(iso), label = form)
  }
  # 30/06/2021 before 31/03/2022: as text it came after, with zeros filling the cells out of place
  expect_equal(chain_ladder(as_triangle(transform(claims, origin = format(ends, "%d/%m/%Y")[cells$i]), "origin", "dev", "paid",
                                        cumulative = FALSE))$total, chain_ladder(iso)$total)
  # months with a two-digit year are periods: a gap is an error
  months <- format(seq(as.Date("2020-11-01"), by = "month", length.out = 6), "%b-%y")
  expect_identical(reserving_origin_levels(rev(months)), months)
  expect_error(reserving_origin_levels(months[-3]), "skip a period after Dec-20")
  # the first of each quarter reads the same either way round; dates that do not are refused
  firsts <- format(seq(as.Date("2021-01-01"), by = "quarter", length.out = 6), "%d/%m/%Y")
  expect_identical(reserving_origin_levels(rev(firsts)), firsts)
  expect_error(reserving_origin_levels(c("01/01/2021", "01/02/2021", "02/01/2021")), "day or the month comes first")
  # other labels are as before
  expect_identical(reserving_origin_levels(c("2022-23", "2021-22")), c("2021-22", "2022-23"))
  expect_identical(reserving_origin_levels(c("AY10", "AY9")), c("AY9", "AY10"))
  # accents as a file has them, in the session's own encoding, which text read from a file is not marked with
  file <- tempfile(fileext = ".csv")
  on.exit(unlink(file))
  writeBin(charToRaw(enc2utf8("origin,dev,paid\nAnn\u00e9e 10,1,120\nAnn\u00e9e 9,1,100\nAnn\u00e9e 9,2,150\n")), file)
  expect_identical(enc2utf8(unname(rownames(as_triangle(netsimr_read_data(file), "origin", "dev", "paid")))), c("Ann\u00e9e 9", "Ann\u00e9e 10"))
})

test_that("a triangle's values and development periods are read as numbers or refused", {
  motor <- simulated_motor_claims
  plain <- as_triangle(motor, "accident_year", "development_year", "paid", cumulative = FALSE)
  # text with thousands separators, and a factor of ages, are read by their labels
  text <- transform(motor, paid = format(paid, big.mark = ",", trim = TRUE))
  expect_equal(as_triangle(text, "accident_year", "development_year", "paid", cumulative = FALSE), plain)
  ages <- transform(motor, development_year = factor(as.character(development_year * 12)))
  aged <- as_triangle(ages, "accident_year", "development_year", "paid", cumulative = FALSE)
  expect_identical(colnames(aged), as.character(seq(12, 144, by = 12)))
  expect_equal(unname(aged), unname(plain))
  # text that is not a number is an error, not a dropped row; blanks are left out
  bad <- transform(motor, development_year = as.character(development_year))
  bad$development_year[5] <- "5+"
  expect_error(as_triangle(bad, "accident_year", "development_year", "paid", cumulative = FALSE), "\"5\\+\" \\(row 5\\) is not a number")
  blank <- transform(motor, paid = as.character(paid))
  blank$paid[5] <- ""
  expect_silent(as_triangle(blank, "accident_year", "development_year", "paid", cumulative = FALSE))
  expect_error(as_triangle(transform(motor, development_year = as.Date("2020-01-01") + development_year), "accident_year",
                           "development_year", "paid", cumulative = FALSE), "not dates")
})

test_that("a wide triangle's rows are put in time order", {
  newest_first <- data.frame(origin = rownames(raa_triangle), raa_triangle, check.names = FALSE)[10:1, ]
  expect_equal(as_triangle(newest_first, "origin", NULL, NULL), raa_triangle, ignore_attr = TRUE)
  expect_identical(rownames(as_triangle(newest_first, "origin", NULL, NULL)), rownames(raa_triangle))
  expect_error(as_triangle(data.frame(origin = c(2019, 2021, 2022), d1 = 1:3, d2 = c(1, 2, NA)), "origin", NULL, NULL),
               "Origin 2020 has no row")
  expect_error(as_triangle(data.frame(origin = c(2019, 2019), d1 = 1:2, d2 = c(1, NA)), "origin", NULL, NULL),
               "Origin 2019 has more than one row")
})

test_that("a reserving result prints its table with a total", {
  printed <- utils::capture.output(print(chain_ladder(raa_triangle)))
  expect_match(printed[1], "Chain ladder")
  expect_match(printed, "Total 160,987", all = FALSE)
  premium <- seq(50000, 68000, by = 2000)
  expect_match(utils::capture.output(print(cape_cod(raa_triangle, premium))), "Total", all = FALSE)
  expect_match(utils::capture.output(print(bootstrap_chain_ladder(raa_triangle, n = 100, seed = 1))), "Total", all = FALSE)
})

test_that("the reserving tool guesses the origin and development columns from their names", {
  guess <- function(columns) unname(rsv_guess_columns(columns, columns))
  expect_identical(guess(c("development_year", "accident_year", "paid")), c("accident_year", "development_year"))
  expect_identical(guess(c("Development Year", "Accident Year", "paid")), c("Accident Year", "Development Year"))
  expect_identical(guess(c("dev_period", "origin_period", "paid")), c("origin_period", "dev_period"))
  expect_identical(guess(c("payments", "accident_year", "dev")), c("accident_year", "dev"))
  expect_identical(guess(c("AY", "lag", "paid")), c("AY", "lag"))
  expect_identical(guess(c("uwy", "age", "paid")), c("uwy", "age"))
  expect_identical(guess(c("a", "b", "c")), c("a", NA_character_))
})

test_that("a first period with a single link ratio is said to have no sigma, and is not used for the others'", {
  last <- matrix(FALSE, 10, 9)
  last[2:9, 1] <- TRUE
  cl <- chain_ladder(taylor_ashe_triangle, exclude = last, sigma = "Mack")
  expect_identical(cl$sigma[["1-2"]], 0)
  expect_match(cl$notes, "Sigma of 1-2 (a single link ratio) has none before it", fixed = TRUE, all = FALSE)
  expect_match(cl$notes, "Sigma of 9-10 (a single link ratio) set by Mack's rule.", fixed = TRUE, all = FALSE)
  # 3-4 with a single ratio too: it takes the sigma of 2-3, not the 0 that stands for 1-2's
  last[2:7, 3] <- TRUE
  cl <- chain_ladder(taylor_ashe_triangle, exclude = last, sigma = "Mack")
  expect_equal(cl$sigma[["3-4"]], cl$sigma[["2-3"]])
  # a triangle with no other note keeps the one it had
  expect_identical(chain_ladder(taylor_ashe_triangle, sigma = "Mack")$notes, "Sigma of 9-10 (a single link ratio) set by Mack's rule.")
})

test_that("a spread that is only rounding is no spread", {
  # the first two origins of a period with the same link ratio, but for the last digit of one
  same <- raa_triangle
  same[1:2, 9] <- same[1:2, 8] * 1.02
  rounded <- same
  rounded[2, 9] <- same[2, 9] * (1 + 4e-16)
  expect_equal(chain_ladder(rounded)$sigma, chain_ladder(same)$sigma)
  expect_identical(reserving_deviation(c(1, 1 + 1e-15, 1.001, NA), 1) == 0, c(TRUE, TRUE, FALSE, NA))
})
