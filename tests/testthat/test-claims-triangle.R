#claims_triangle(): triangles from a dated claims listing

claims_listing <- function(n = 400, seed = 1) {
  set.seed(seed)
  loss <- as.Date("2021-01-01") + sample(0:1825, n, replace = TRUE)
  data.frame(claim = seq_len(n), class = ifelse(seq_len(n) %% 3 == 0, "Motor", "Property"), loss_date = loss,
             payment_date = loss + round(stats::rexp(n, 1 / 400)), paid = round(stats::rlnorm(n, 8, 1.2)),
             stringsAsFactors = FALSE)
}

test_that("an annual triangle is as_triangle() of the hand-made periods, and its latest diagonal every payment to date", {
  tx <- claims_listing()
  tri <- suppressWarnings(claims_triangle(tx, "loss_date", "payment_date", "paid", valuation_date = "2025-12-31"))
  ay <- as.integer(format(tx$loss_date, "%Y"))
  k <- tx$payment_date <= as.Date("2025-12-31")
  ref <- as_triangle(data.frame(o = ay[k], d = as.integer(format(tx$payment_date[k], "%Y")) - ay[k] + 1, v = tx$paid[k]),
                     "o", "d", "v", cumulative = FALSE)
  expect_equal(tri, ref, ignore_attr = TRUE)
  expect_identical(rownames(tri), as.character(2021:2025))
  expect_identical(attr(tri, "valuation_date"), as.Date("2025-12-31"))
  latest <- tri[cbind(1:5, 5:1)]
  expect_equal(sum(latest), sum(tx$paid[k]))
  # the transactions after the valuation date are left out, with a warning
  expect_warning(claims_triangle(tx, "loss_date", "payment_date", "paid", valuation_date = "2025-12-31"),
                 "dated after the valuation date 2025-12-31 are left out")
})

test_that("quarters and months: the periods, the labels and development shorter than the origins", {
  one <- data.frame(loss = as.Date("2024-02-10"), paid_on = as.Date("2024-05-05"), amount = 100)
  tri <- claims_triangle(one, "loss", "paid_on", "amount", origin_period = "quarter", valuation_date = "2024-12-31")
  expect_identical(rownames(tri), c("2024 Q1", "2024 Q2", "2024 Q3", "2024 Q4"))
  expect_equal(unname(tri[1, ]), c(0, 100, 100, 100))
  expect_equal(unname(tri[4, ]), c(0, NA, NA, NA))
  months <- claims_triangle(one, "loss", "paid_on", "amount", origin_period = "month", valuation_date = "2024-05-31")
  expect_identical(rownames(months), c("Feb 2024", "Mar 2024", "Apr 2024", "May 2024"))
  expect_equal(unname(months[1, ]), c(0, 0, 0, 100))
  halves <- claims_triangle(one, "loss", "paid_on", "amount", origin_period = "half", valuation_date = "2024-12-31")
  expect_identical(rownames(halves), c("2024 H1", "2024 H2"))
  # accident years developed by quarter: 4 more development periods for each older year
  tx <- claims_listing()
  yq <- suppressWarnings(claims_triangle(tx, "loss_date", "payment_date", "paid", development_period = "quarter",
                                         valuation_date = "2025-12-31"))
  expect_identical(dim(yq), c(5L, 20L))
  expect_identical(as.integer(rowSums(!is.na(yq))), c(20L, 16L, 12L, 8L, 4L))
  expect_true(is.finite(chain_ladder(yq)$total[["ultimate"]]))
  expect_error(claims_triangle(tx, "loss_date", "payment_date", "paid", origin_period = "quarter", development_period = "year"),
               "as long as the origin periods or shorter")
  # a valuation date within a period: the latest diagonal is part of one
  expect_warning(claims_triangle(one, "loss", "paid_on", "amount", origin_period = "quarter", valuation_date = "2024-11-15"),
                 "not the last day of a development period \\(2024-12-31\\)")
})

test_that("snapshots become movements, and large losses are capped or left out", {
  snap <- data.frame(claim = c(1, 1, 1, 2, 2), loss = "2024-02-10",
                     date = c("2024-03-01", "2024-06-30", "2025-01-15", "2024-05-01", "2025-02-01"), incurred = c(100, 150, 120, 50, 80))
  tri <- claims_triangle(snap, "loss", "date", "incurred", values = "snapshots", claim = "claim", valuation_date = "2025-12-31")
  expect_equal(unname(tri[1, ]), c(200, 200))
  capped <- claims_triangle(snap, "loss", "date", "incurred", values = "snapshots", claim = "claim", valuation_date = "2025-12-31",
                            large_loss = 100)
  expect_equal(unname(capped[1, ]), c(150, 180))
  expect_message(left <- claims_triangle(snap, "loss", "date", "incurred", values = "snapshots", claim = "claim",
                                         valuation_date = "2025-12-31", large_loss = 100, large_losses = "exclude"),
                 "1 claim above 100 left out")
  expect_equal(unname(left[1, ]), c(50, 80))
  expect_error(claims_triangle(snap, "loss", "date", "incurred", values = "snapshots"), "need the claim column")
  expect_error(claims_triangle(snap, "loss", "date", "incurred", large_loss = 100), "need the claim column")
})

test_that("by gives a triangle per value, on the origins of the whole listing", {
  tx <- claims_listing()
  all <- suppressWarnings(claims_triangle(tx, "loss_date", "payment_date", "paid", valuation_date = "2025-12-31"))
  by <- suppressWarnings(claims_triangle(tx, "loss_date", "payment_date", "paid", valuation_date = "2025-12-31", by = "class"))
  expect_identical(names(by), c("Motor", "Property"))
  expect_equal(by$Motor + by$Property, all, ignore_attr = TRUE)
})

test_that("dates are read in their usual forms, and what is not dates is refused", {
  in_locale <- Sys.getlocale("LC_TIME")
  on.exit(Sys.setlocale("LC_TIME", in_locale))
  Sys.setlocale("LC_TIME", "C")
  base <- data.frame(loss = as.Date(c("2024-01-15", "2024-07-01")), paid_on = as.Date(c("2024-03-01", "2025-02-01")), amount = c(10, 20))
  expected <- claims_triangle(base, "loss", "paid_on", "amount", valuation_date = "2025-12-31")
  for (f in c("%d/%m/%Y", "%Y-%m-%d", "%d %b %Y")) {
    text <- transform(base, loss = format(loss, f), paid_on = format(paid_on, f))
    expect_equal(claims_triangle(text, "loss", "paid_on", "amount", valuation_date = "2025-12-31"), expected, info = f)
  }
  times <- transform(base, loss = as.POSIXct(loss), paid_on = as.POSIXct(paid_on))
  expect_equal(claims_triangle(times, "loss", "paid_on", "amount", valuation_date = as.Date("2025-12-31")), expected)
  expect_error(claims_triangle(transform(base, loss = 45000), "loss", "paid_on", "amount"), "holds numbers, not dates")
  expect_error(claims_triangle(transform(base, loss = c("soon", "later")), "loss", "paid_on", "amount"), "is not dates of one form")
  # a payment dated before its loss is counted in the first period, with a warning
  early <- transform(base, paid_on = as.Date(c("2023-12-01", "2025-02-01")))
  expect_warning(tri <- claims_triangle(early, "loss", "paid_on", "amount", valuation_date = "2025-12-31"), "dated before its origin date")
  expect_equal(unname(tri[1, ]), c(10, 30))
  # rows without a date or an amount are left out, with a warning
  blank <- rbind(base, data.frame(loss = as.Date(NA), paid_on = as.Date("2024-05-01"), amount = 5))
  expect_warning(claims_triangle(blank, "loss", "paid_on", "amount", valuation_date = "2025-12-31"), "1 row without a date or an amount")
  # as_triangle() of dated rows points here
  expect_error(as_triangle(base, "loss", "paid_on", "amount", cumulative = FALSE), "use claims_triangle\\(\\)")
})

test_that("snapshots whose changes cannot be read say so", {
  snap <- data.frame(claim = "7", class = c("A", "A", "B", "B"), loss = "2023-03-01",
                     date = c("2023-06-30", "2024-06-30", "2023-07-31", "2024-07-31"), incurred = c(100, 150, 40, 60))
  build <- function(data, ...) {
    claims_triangle(data, "loss", "date", "incurred", values = "snapshots", claim = "claim", valuation_date = "2024-12-31", ...)
  }
  expect_warning(build(snap, by = "class"), "1 claim \\(7\\) has values in more than one group of class")
  expect_warning(build(transform(snap[1:2, ], date = "2023-06-30")), "different values on the same date: the last one")
  expect_warning(build(transform(snap[1:2, ], loss = c("2023-03-01", "2024-01-01"))), "more than one origin period")
  # the same value twice, or claims told apart by group, are fine
  expect_no_warning(build(snap[c(1, 1, 2), ]))
  by <- expect_no_warning(build(transform(snap, claim = paste(claim, class)), by = "class"))
  expect_equal(unname(by$B[1, ]), c(40, 60))
})

test_that("a blank claim is not a claim, and claim numbers are written in full", {
  d <- data.frame(claim = c("", "", "7"), loss = "2023-01-05", date = c("2023-02-01", "2024-02-01", "2024-03-01"), value = c(10, 20, 5))
  build <- function(data, ...) claims_triangle(data, "loss", "date", "value", claim = "claim", valuation_date = "2024-12-31", ...)
  expect_error(build(d, values = "snapshots"), "blanks, the first in row 1")
  expect_error(build(d), "can be built without a claim column")
  numbers <- transform(d, claim = c(100000, 100000, 2000000))
  expect_equal(unname(build(numbers, values = "snapshots")[1, ]), c(10, 25))
  expect_identical(large_losses(numbers, "loss", "date", "value", "claim", 8)$claims$claim, "100000")
})

test_that("dates written with a time of day are their dates", {
  read <- function(...) format(claims_listing_dates(c(...), "date"))
  expect_identical(read("2024-03-31 10:15", "2024-04-01T23:59:59Z", "2024-04-02 00:00:00.000", "2024-04-03"),
                   c("2024-03-31", "2024-04-01", "2024-04-02", "2024-04-03"))
  expect_identical(read("31/03/2024 9:05 AM", "01/04/2024 11:30 PM"), c("2024-03-31", "2024-04-01"))
  expect_identical(read("2024-03-31T10:15:00+02:00", ""), c("2024-03-31", NA))
  expect_error(read("10:15", "11:20"), "not dates")
})
