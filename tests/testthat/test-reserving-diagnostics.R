#Mack's tests, the Bondy tail, Berquist-Sherman and the case outstanding method

test_that("Mack's tests reproduce ChainLadder's cyEffTest() and dfCorTest() on RAA", {
  t <- mack_tests(raa_triangle)
  expect_equal(t$calendar$z, 14)
  expect_equal(t$calendar$expected, 12.875, tolerance = 1e-12)
  expect_equal(t$calendar$variance, 3.978516, tolerance = 1e-6)
  expect_equal(t$calendar$range, c(8.965613, 16.784387), tolerance = 1e-6)
  expect_true(t$calendar$passed)
  expect_equal(t$correlation$t, 0.06955782, tolerance = 1e-6)
  expect_equal(t$correlation$variance, 1 / 28, tolerance = 1e-12)
  expect_equal(t$correlation$range, c(-0.1274666, 0.1274666), tolerance = 1e-6)
  expect_true(t$correlation$passed)
  expect_identical(nrow(t$calendar$table), 8L)
  # a chain ladder result gives the same; the levels change the ranges
  expect_equal(mack_tests(chain_ladder(raa_triangle, exclude = NULL))$calendar$z, 14)
  wide <- mack_tests(raa_triangle, calendar_level = 0.99, correlation_level = 0.9)
  expect_gt(diff(wide$calendar$range), diff(t$calendar$range))
  expect_output(print(t), "Calendar period effects: Z = 14")
})

test_that("Mack's tests find a calendar effect and correlated factors where there are some", {
  # every other diagonal's link ratios 10% higher: each diagonal mostly large or mostly small
  set.seed(3)
  n <- 10
  f <- 1 + 2 * 0.6^(0:(n - 2))
  tri <- matrix(NA_real_, n, n)
  tri[, 1] <- 1000
  for (i in 1:n) for (j in 2:n) if (i + j <= n + 1) {
    tri[i, j] <- tri[i, j - 1] * f[j - 1] * exp(stats::rnorm(1, 0, 0.005)) * (if ((i + j) %% 2 == 0) 1.1 else 1)
  }
  expect_false(mack_tests(tri)$calendar$passed)
  # factors that move together: each origin's development faster or slower throughout
  speed <- seq(0.8, 1.2, length.out = n)
  tri2 <- matrix(NA_real_, n, n)
  tri2[, 1] <- 1000
  for (i in 1:n) for (j in 2:n) if (i + j <= n + 1) tri2[i, j] <- tri2[i, j - 1] * (1 + (f[j - 1] - 1) * speed[i])
  expect_false(mack_tests(tri2)$correlation$passed)
  expect_equal(mack_tests(tri2)$correlation$t, 1)
  # a triangle with fewer development periods than origins
  expect_silent(mack_tests(raa_triangle[, 1:6]))
  expect_error(mack_tests(raa_triangle[, 1:3]), "at least three columns of link ratios")
  expect_error(mack_tests(raa_triangle, calendar_level = 1), "calendar_level must be a probability between 0 and 1")
})

test_that("the Bondy tail fits f^(B^j) and gives the last factor when B is a half", {
  factors <- 1.5^(0.5^(1:6))
  curve <- reserving_tail_curve(factors, "bondy")
  expect_equal(exp(curve$slope), 0.5, tolerance = 1e-10)
  expect_equal(curve$tail, factors[6], tolerance = 1e-10)
  expect_equal(curve$fitted(3), factors[3], tolerance = 1e-10)
  cl <- chain_ladder(raa_triangle, tail = "bondy")
  b <- exp(cl$tail_curve$slope)
  expect_true(b > 0 && b < 1)
  # the curve's own last factor to the power B / (1 - B), over the 100 periods
  expect_equal(cl$tail, cl$tail_curve$fitted(9)^(b / (1 - b)), tolerance = 1e-6)
  expect_equal(cl$tail, 1.0118, tolerance = 1e-4)
  expect_error(chain_ladder(raa_triangle, tail = "bondi"), "\"bondy\"")
})

test_that("the case outstanding method projects payments and case reserves from the case reserves", {
  paid <- rbind(c(100, 150, 180), c(120, 170, NA), c(90, NA, NA))
  incurred <- rbind(c(200, 200, 190), c(220, 210, NA), c(180, NA, NA))
  co <- case_outstanding(paid, incurred)
  expect_equal(unname(co$paid_to_case), c(0.5, 0.6))
  expect_equal(unname(co$case_to_case), c(0.45, 0.2))
  expect_equal(co$by_origin$ultimate, c(190, 202, 167.4))
  expect_equal(co$by_origin$ibnr, c(0, -8, -12.6))
  expect_equal(co$by_origin$unpaid, c(10, 32, 77.4))
  expect_equal(co$total[["ultimate"]], 559.4)
  simple <- case_outstanding(paid, incurred, average = "simple")
  expect_equal(unname(simple$paid_to_case), c(0.5, 0.6))
  # the latest calendar period only: origin 2's ratios
  latest <- case_outstanding(paid, incurred, periods = 1)
  expect_equal(unname(latest$case_to_case), c(0.4, 0.2))
  expect_s3_class(case_outstanding(quarg_mack_paid, quarg_mack_incurred), "netsimr_reserve")
  expect_error(case_outstanding(paid, incurred[, 1:2]), "same cells")
  expect_error(case_outstanding(paid, paid), "cannot be estimated")
})

test_that("Berquist-Sherman keeps the latest diagonal and restates the past", {
  paid <- rbind(c(1000, 2500, 3500, 4000), c(1200, 3200, 4500, NA), c(1600, 4000, NA, NA), c(1900, NA, NA, NA))
  incurred <- rbind(c(2800, 3800, 4200, 4300), c(3300, 4600, 5100, NA), c(4200, 5600, NA, NA), c(4800, NA, NA, NA))
  reported <- rbind(c(60, 80, 84, 85), c(62, 82, 86, NA), c(64, 84, NA, NA), c(66, NA, NA, NA))
  settled <- rbind(c(20, 50, 70, 80), c(24, 56, 76, NA), c(30, 62, NA, NA), c(34, NA, NA, NA))
  bs <- berquist_sherman(paid, incurred, reported, settled, trend = 0.05)
  diagonal <- cbind(1:4, 4:1)
  expect_equal(bs$paid[diagonal], paid[diagonal])
  expect_equal(bs$incurred[diagonal], incurred[diagonal])
  # the latest average case reserve at development 1, (4800 - 1900) / 32, trended back
  expect_equal(unname(bs$average_case[, 1]), 2900 / 32 / 1.05^(3:0))
  expect_equal(unname(bs$incurred[1, 1]), 1000 + 2900 / 32 / 1.05^3 * 40)
  # the settled claims at the latest disposal rates, of the chain ladder's ultimate counts
  ultimate <- chain_ladder(reported)$by_origin$ultimate
  expect_equal(unname(bs$ultimate_reported), ultimate)
  expect_equal(unname(bs$disposal_rate[1]), 34 / ultimate[4])
  expect_equal(unname(bs$settled[1, 1]), 34 / ultimate[4] * ultimate[1])
  # the paid claims read off origin 1's paid against settled claims: between 20 and 50 settled
  s <- bs$settled[1, 1]
  expect_equal(unname(bs$paid[1, 1]), 1000 + (s - 20) / 30 * 1500)
  expect_output(print(bs), "Berquist-Sherman adjustments")
  # with the same rates and case reserves throughout, nothing changes
  flat_paid <- rbind(c(100, 200, 300), c(100, 200, NA), c(100, NA, NA))
  flat_incurred <- flat_paid + rbind(c(200, 100, 50), c(200, 100, NA), c(200, NA, NA))
  flat_reported <- rbind(c(20, 20, 20), c(20, 20, NA), c(20, NA, NA))
  flat_settled <- rbind(c(10, 15, 18), c(10, 15, NA), c(10, NA, NA))
  flat <- berquist_sherman(flat_paid, flat_incurred, flat_reported, flat_settled)
  expect_equal(flat$paid, flat_paid, ignore_attr = TRUE)
  expect_equal(flat$incurred, flat_incurred, ignore_attr = TRUE)
  # more origins than development periods: the note names those complete before the latest diagonal
  tall <- berquist_sherman(paid[, 1:3], incurred[, 1:3], reported[, 1:3], settled[, 1:3])
  expect_match(tall$notes, "last values of origin 1 are before the latest diagonal", all = FALSE)
  expect_false(any(grepl("last values of origin", bs$notes)))
  expect_error(berquist_sherman(paid, incurred, reported, reported + 1), "More claims are settled than reported")
  expect_error(berquist_sherman(paid, incurred, reported, settled, trend = -1), "trend must be a number above -1")
  expect_error(berquist_sherman(paid, incurred[, 1:3], reported, settled), "incurred triangle must have values")
})

test_that("diagonals more even than chance are not said to be mostly high or low", {
  x <- mack_tests(raa_triangle)
  x$calendar$z <- x$calendar$range[2] + 1
  x$calendar$passed <- FALSE
  expect_output(print(x), "more even than chance makes them (Z above the range)", fixed = TRUE)
  expect_match(rsv_mack_test_rows(x)[[1]][[4]], "more evenly than chance")
  x$calendar$z <- x$calendar$range[1] - 1
  expect_output(print(x), "Z below the range")
  expect_match(rsv_mack_test_rows(x)[[1]][[4]], "mostly high or mostly low")
})
