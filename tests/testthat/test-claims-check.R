#checking a claims listing (check_claims()) and fixing it (clean_claims())

messy_columns <- c(claim = "ClaimNo", policy = "PolicyNo", loss_date = "LossDate", report_date = "Reported", close_date = "Closed", policy_start = "PolicyStart",
                   policy_end = "PolicyEnd", status = "Status", type = "Cause", paid = "Paid", outstanding = "Outstanding", incurred = "Incurred")
found <- function(x) stats::setNames(x$issues$rows, x$issues$id)
fixed <- function(data, columns, fixes, ...) clean_claims(check_claims(data, columns, as_at = "2025-12-31", ...), fixes)

test_that("every error put into the example is found, and nothing else is called one", {
  planted <- dget(test_path("messy_claims_errors.txt"))
  check <- check_claims(messy_claims, messy_columns, as_at = "2025-12-31")
  same <- function(id, error) expect_identical(sort(check$rows[[id]]), planted[[error]], info = id)
  pairs <- c("spelling:type" = "spelling", "typo:type" = "typo", "missing:type" = "missing_type", report_first = "report_first", "strange:close_date" = "strange",
             "order:loss_date" = "order", "unread:loss_date" = "unread_date", "future:close_date" = "future", outside_policy = "outside_policy", not_adding = "not_adding",
             "negative:paid" = "negative", "negative:incurred" = "negative", closed_reserve = "closed_reserve", "unread:paid" = "unread_number", "missing:paid" = "missing_paid",
             large = "large", copy = "copy", repeated = "repeated", total_row = "total_row")
  for (id in names(pairs)) same(id, pairs[[id]])
  #the misspelt cause is rare as well
  expect_identical(check$rows[["rare:type"]], check$rows[["typo:type"]])
  expect_setequal(check$issues$id, c(names(pairs), "rare:type"))
  #the errors come first, and the fixes of each problem are listed
  expect_false(is.unsorted(match(check$issues$severity, c("error", "warning", "note"))))
  expect_true(all(vapply(check$issues$id, function(id) all(c("leave", "accept", "remove") %in% check$fixes[[id]]), logical(1))))
  expect_output(print(check), "1,225 rows, 1,201 claims")
})

test_that("clean claims have no error", {
  d <- motor_claims_history
  check <- check_claims(d, c(claim = "claim", loss_date = "accident_date", type = "type", incurred = "incurred"), as_at = "2025-12-31")
  expect_false("error" %in% check$issues$severity)
  expect_output(print(check_claims(data.frame(a = c("x", "y")), c(claim = "a"))), "No problem found")
  clean <- clean_claims(check)
  expect_equal(clean$data, d, ignore_attr = TRUE)
  expect_equal(nrow(clean$changes) + nrow(clean$removed), 0)
})

test_that("dates of every form are read, each on its own", {
  read <- function(x, ...) format(claims_check_dates(x, ...)$date)
  expect_identical(read(c("2024-03-31", "2024/3/31", "20240331", "31/03/2024", "31.3.24", "31 Mar 2024", "31-Mar-24", "March 31, 2024", "2024-03-31 10:15", "45382")), rep("2024-03-31", 10))
  expect_identical(read(as.POSIXct("2024-03-31 23:30", tz = "UTC")), "2024-03-31")
  expect_identical(read(20240331), "2024-03-31")
  bad <- claims_check_dates(c("31/02/2024", "2024", "soon", "", "n/a", "-", NA, "31 Foo 2024", "20241301"))
  expect_true(all(is.na(bad$date)))
  expect_identical(bad$unread, c(TRUE, TRUE, TRUE, FALSE, FALSE, FALSE, FALSE, TRUE, TRUE))
  #the column tells the order; a date that can only be the other way round is marked
  x <- claims_check_dates(c("25/12/2024", "26/12/2024", "03/04/2024", "12/25/2024"))
  expect_identical(format(x$date), c("2024-12-25", "2024-12-26", "2024-04-03", "2024-12-25"))
  expect_identical(x$order, c(FALSE, FALSE, FALSE, TRUE))
  expect_identical(format(claims_check_dates(c("12/25/2024", "03/04/2024"))$date), c("2024-12-25", "2024-03-04"))
  #nothing tells: day first, and counted, but not a date that is the same either way
  x <- claims_check_dates(c("03/04/2024", "05/05/2024"))
  expect_identical(format(x$date), c("2024-04-03", "2024-05-05"))
  expect_equal(x$either, 1)
  expect_identical(read("03/04/2024", day_first = FALSE), "2024-03-04")
  expect_equal(claims_check_dates("03/04/2024", day_first = FALSE)$either, 0)
  expect_identical(claims_check_dates(c("45382", "2024-03-31"))$serial, c(TRUE, FALSE))
  check <- check_claims(data.frame(d = c("03/04/2024", "05/06/2024")), c(loss_date = "d"))
  expect_equal(check$either_order, c(loss_date = 2))
  expect_output(print(check), "read as day first")
})

test_that("the fixes do what they say, and the record adds up", {
  skip_slow_on_cran()
  check <- check_claims(messy_claims, messy_columns, as_at = "2025-12-31")
  #every fix of every problem runs, and what it did to the totals is the difference of the totals
  for (k in 1:4) {
    fixes <- vapply(check$issues$id, function(id) {
      f <- setdiff(check$fixes[[id]], c("leave", "accept"))
      f[min(k, length(f))]
    }, character(1))
    x <- clean_claims(check, fixes)
    for (figure in c("claims", "paid", "outstanding", "incurred")) {
      expect_equal(sum(x$log[[figure]]), diff(x$totals[[figure]]), info = paste(k, figure))
    }
    expect_equal(sum(x$log$removed), nrow(x$removed))
    expect_equal(nrow(x$data) + nrow(x$removed), nrow(messy_claims))
    expect_equal(sum(x$data$Incurred, na.rm = TRUE), x$totals$incurred[2])
    #the clean listing is the file without the rows removed, with the cells changed as the record has them
    again <- check_claims(messy_claims, messy_columns, as_at = "2025-12-31")
    s <- claims_check_state(again$data, again$columns, again$settings)
    s <- claims_check_keep(s, !s$row %in% x$removed$row)
    last <- x$changes[!duplicated(x$changes[c("row", "column")], fromLast = TRUE) & !x$changes$row %in% x$removed$row, ]
    for (field in names(messy_columns)) {
      value <- s$v[[field]]
      value <- if (inherits(value, "Date")) format(value) else claims_listing_ids(value)
      mine <- last[last$column == messy_columns[[field]], ]
      value[match(mine$row, s$row)] <- mine$to
      shown <- x$data[[messy_columns[[field]]]]
      expect_identical(value, if (inherits(shown, "Date")) format(shown) else claims_listing_ids(shown), info = paste(k, field))
    }
    #what a cell was is what the file has
    first <- x$changes[!duplicated(x$changes[c("row", "column")]), ]
    raw <- mapply(function(r, col) messy_claims[r, col], first$row, first$column)
    expect_identical(first$from, as.character(ifelse(nzchar(trimws(raw)), trimws(raw), NA)))
  }
})

test_that("each fix gives the figures worked out by hand", {
  cols <- c(claim = "id", loss_date = "loss", report_date = "rep", status = "st", type = "ty", paid = "p", outstanding = "o", incurred = "i")
  d <- data.frame(id = c("a", "b", "b", "c", "d", "e"), loss = c("2024-05-02", "2024-01-05", "2024-01-05", "2024-02-01", "2024-03-01", "2024-03-02"),
                  rep = c("2024-05-01", "2024-01-06", "2024-01-06", "2024-02-02", "2024-03-02", "2024-03-03"), st = c("Open", "Open", "Open", "Closed", "Open", "Open"), ty = "Fire",
                  p = c("10", "20", "30", "40", "-5", ""), o = c("5", "1", "2", "4", "15", "3"), i = c("15", "21", "32", "44", "10", "10"))
  run <- function(fixes, ...) fixed(d, cols, fixes, ...)
  expect_identical(found(check_claims(d, cols, as_at = "2025-12-31"))[c("repeated", "report_first", "negative:paid", "missing:paid", "closed_reserve")],
                   c(repeated = 2L, report_first = 1L, `negative:paid` = 1L, `missing:paid` = 1L, closed_reserve = 1L))
  x <- run(c(report_first = "swap"))$data
  expect_identical(format(c(x$loss[1], x$rep[1])), c("2024-05-01", "2024-05-02"))
  expect_equal(run(c(repeated = "first"))$data$i, c(15, 21, 44, 10, 10))
  expect_equal(run(c(repeated = "last"))$data$i, c(15, 32, 44, 10, 10))
  x <- run(c(repeated = "add_up"))$data
  expect_equal(unlist(x[2, c("p", "o", "i")], use.names = FALSE), c(50, 3, 53))
  #the incurred goes with a paid amount changed, where the two parts added up to it
  x <- run(c("negative:paid" = "zero"))$data
  expect_equal(c(x$p[5], x$i[5]), c(0, 15))
  x <- run(c("negative:paid" = "positive"))$data
  expect_equal(c(x$p[5], x$i[5]), c(5, 20))
  expect_equal(run(c("missing:paid" = "work_out"))$data$p[6], 7)
  x <- run(c(closed_reserve = "zero"))$data
  expect_equal(c(x$o[4], x$i[4]), c(0, 40))
  expect_equal(run(c("missing:paid" = "zero"))$remaining$rows[run(c("missing:paid" = "zero"))$remaining$id == "not_adding"], 1)
  d$i[1] <- "99"
  expect_equal(run(c(not_adding = "incurred"))$data$i[1], 15)
  expect_equal(run(c(not_adding = "outstanding"))$data$o[1], 89)
  #accepted: nothing changes, with the reason in the record
  x <- clean_claims(check_claims(d, cols, as_at = "2025-12-31"), c(not_adding = "accept"), reasons = c(not_adding = "fees"))
  expect_equal(x$data$i[1], 99)
  expect_identical(x$log$reason[x$log$id == "not_adding"], "fees")
  expect_identical(x$remaining$fix[x$remaining$id == "not_adding"], "accept")
})

test_that("the control totals are compared with the clean totals", {
  check <- check_claims(messy_claims, messy_columns, as_at = "2025-12-31")
  plain <- clean_claims(check)
  expect_null(plain$reconciliation)
  x <- clean_claims(check, controls = c(claims = 1200, incurred = plain$totals$incurred[2] + 5, paid = NA))
  expect_identical(x$reconciliation$figure, c("claims", "incurred"))
  expect_equal(x$reconciliation$difference, c(0, -5))
  expect_identical(x$reconciliation$agrees, c(TRUE, FALSE))
  expect_true(all(clean_claims(check, controls = c(incurred = plain$totals$incurred[2] + 5), control_tolerance = 5)$reconciliation$agrees))
  expect_output(print(x), "Control totals")
  #by hand: the rows but the total and the copies
  number <- suppressWarnings(as.numeric(gsub(",", "", messy_claims$Incurred)))[-c(1201:1218, 1225)]
  expect_equal(plain$totals$incurred, c(sum(as.numeric(gsub(",", "", messy_claims$Incurred))), sum(number)))
  expect_equal(sum(plain$years$cost_clean), sum(number))
  expect_equal(sum(plain$years$claims_clean), 1200)
})

test_that("with several rows for a claim, the claims that contradict themselves are found", {
  d <- data.frame(id = c("a", "a", "b", "b", "c"), loss = c("2024-01-01", "2024-01-01", "2024-02-01", "2024-02-03", "2024-03-01"), ty = c("Fire", "Water", "Fire", "Fire", "Fire"),
                  paid = c(100, 100, 50, -80, 10))
  cols <- c(claim = "id", loss_date = "loss", type = "ty", paid = "paid")
  check <- check_claims(d, cols, several_rows = TRUE, as_at = "2025-12-31")
  expect_identical(found(check)[c("differs:loss_date", "differs:type", "negative_claim")], c(`differs:loss_date` = 2L, `differs:type` = 2L, negative_claim = 2L))
  expect_false(any(c("repeated", "negative:paid") %in% check$issues$id))
  expect_equal(check$totals$claims, 3)
  x <- clean_claims(check, c("differs:loss_date" = "earliest", "differs:type" = "last"))$data
  expect_identical(format(x$loss[3:4]), c("2024-02-01", "2024-02-01"))
  expect_identical(x$ty[1:2], c("Water", "Water"))
  #a second payment like the first is no error to be removed unasked
  d$ty <- "Fire"
  again <- check_claims(d, cols, several_rows = TRUE, as_at = "2025-12-31")
  expect_identical(again$issues[again$issues$id == "copy", "suggested"], "leave")
  expect_equal(nrow(clean_claims(again)$data), 5)
  #nor are two rows alike without a claim number
  expect_identical(check_claims(d[c("loss", "paid")][c(1, 1), ], c(loss_date = "loss", paid = "paid"))$issues$suggested[1], "leave")
})

test_that("groups are told by their words, and numbers in them are kept apart", {
  x <- c(rep("Fire", 40), "fire ", "FIRE", rep("Third-party damage", 30), "third party damage", rep("Class 1", 40), "Class 2", "Fires", "Third party dmaage")
  expect_identical(which(!is.na(claims_check_group(x, "spelling"))), c(41L, 42L, 73L))
  expect_identical(unique(stats::na.omit(claims_check_group(x, "spelling"))), c("Fire", "Third-party damage"))
  typo <- claims_check_group(x, "typo")
  expect_identical(typo[!is.na(typo)], c("Fire", "Third-party damage"))
  expect_true(is.na(typo[114]))
  expect_true(all(is.na(claims_check_group(rep("a", 5), "spelling"))))
})

test_that("rows alike are found as R finds them", {
  set.seed(4)
  d <- data.frame(a = sample(c("x", "y", NA), 400, TRUE), b = sample(c(1.5, 2, NA), 400, TRUE), c = as.Date("2024-01-01") + sample(0:3, 400, TRUE), d = sample(letters[1:4], 400, TRUE))
  expect_identical(duplicated(claims_check_same(as.list(d))), duplicated(d))
})

test_that("a clean listing goes into the other functions", {
  check <- check_claims(messy_claims, messy_columns, as_at = "2025-12-31")
  x <- clean_claims(check, c(total_row = "remove", copy = "remove", repeated = "last", "unread:loss_date" = "remove", "missing:loss_date" = "remove", report_first = "swap", "spelling:type" = "use"))
  t <- suppressWarnings(claims_triangle(x$data, "LossDate", "Reported", "Incurred", valuation_date = "2025-12-31"))
  expect_equal(sum(t[cbind(1:5, 5:1)]), sum(x$data$Incurred))
  expect_identical(anyNA(x$data$LossDate), FALSE)
  y <- claims_inflation(data.frame(date = x$data$LossDate, amount = x$data$Incurred, type = x$data$Cause))
  expect_equal(sum(y$periods$claims), sum(x$data$Incurred > 0))
  #and through a file
  file <- tempfile(fileext = ".csv")
  on.exit(unlink(file))
  netsimr_write_csv(x$data, file, na = "")
  back <- netsimr_read_data(file)
  expect_equal(back$Incurred, x$data$Incurred)
  expect_equal(claims_listing_dates(back$LossDate, "x"), x$data$LossDate)
  again <- found(check_claims(back, messy_columns, as_at = "2025-12-31"))
  #(what could not be read is now empty, and the dates the other way round are written like the others)
  left <- stats::setNames(x$remaining$rows, x$remaining$id)
  expect_equal(again[["missing:paid"]], left[["missing:paid"]] + left[["unread:paid"]])
  others <- setdiff(names(left), c("missing:paid", "unread:paid", "order:loss_date"))
  expect_identical(again[others], left[others])
  expect_length(again, length(others) + 1)
})

test_that("odd files are taken: factors, blanks, one row, other columns", {
  d <- data.frame(id = factor(c("a", "", "")), amount = c("1.234,5", "", "x"), other = c("", "", "k"))
  check <- check_claims(d, list(claim = "id", incurred = "amount"), dec = ",")
  expect_equal(check$totals$incurred, 1234.5)
  expect_identical(found(check)[["empty_row"]], 1L)
  expect_identical(check$rows$empty_row, 2L)
  expect_identical(found(check)[["unread:incurred"]], 1L)
  x <- clean_claims(check)
  expect_equal(nrow(x$data), 2)
  #text that cannot be read is empty in the clean listing, and the record has it
  expect_identical(x$changes[x$changes$id == "unread:incurred", c("row", "from", "to")], data.frame(row = 3L, from = "x", to = NA_character_), ignore_attr = TRUE)
  expect_identical(x$data$other, c("", "k"))
  one <- clean_claims(check_claims(data.frame(id = "a", p = 5), c(claim = "id", paid = "p")))
  expect_equal(one$data$p, 5)
  #everything removed
  none <- clean_claims(check_claims(data.frame(id = "a", p = -5), c(claim = "id", paid = "p")), c("negative:paid" = "remove"))
  expect_equal(nrow(none$data), 0)
  expect_equal(none$totals$claims, c(1, 0))
  #a type of claim called Total is a type
  d <- data.frame(id = c("a", "b"), loss = "2024-01-01", ty = c("Total", "Part"), i = 1:2)
  expect_false("total_row" %in% check_claims(d, c(claim = "id", loss_date = "loss", type = "ty", incurred = "i"))$issues$id)
})

test_that("what is not right in the arguments is said", {
  d <- data.frame(id = c("a", "a"), p = c(1, 2))
  expect_error(check_claims(d[0, ], c(claim = "id")), "at least one row")
  expect_error(check_claims(d, "id"), "must name the columns")
  expect_error(check_claims(d, c(number = "id")), "none of claim")
  expect_error(check_claims(d, c(claim = "nr")), "no column \"nr\"")
  expect_error(check_claims(d, c(claim = "id", policy = "id")), "given for two things")
  expect_error(check_claims(d, c(claim = "id"), as_at = "soon"), "as_at")
  expect_error(check_claims(d, c(claim = "id"), tolerance = -1), "tolerance")
  expect_error(check_claims(d, c(claim = "id"), dec = ";"), "dec")
  check <- check_claims(d, c(claim = "id", paid = "p"))
  expect_error(clean_claims(d), "result of check_claims")
  expect_error(clean_claims(check, c(repeated = "swap")), "is no fix of repeated")
  expect_error(clean_claims(check, c(not_adding = "zero")), "no problem \"not_adding\"")
  expect_error(clean_claims(check, "remove"), "named by the id")
  expect_error(clean_claims(check, controls = c(incurred = 5)), "no column for the control total of the incurred")
  expect_error(clean_claims(check, controls = c(rows = 5)), "named by any of")
})

test_that("with valuations the totals are of the latest of each claim", {
  d <- data.frame(id = c("a", "a", "b", "b", "b"), at = c("2024-12-31", "2023-12-31", "2022-12-31", "2024-12-31", "2023-12-31"), loss = "2022-03-01", incurred = c(300, 100, 10, 30, 20))
  columns <- c(claim = "id", loss_date = "loss", incurred = "incurred")
  payments <- check_claims(d, columns, several_rows = TRUE, as_at = "2025-01-01")
  expect_equal(payments$totals$incurred, 460)
  valuations <- check_claims(d, c(columns, valued = "at"), several_rows = TRUE, as_at = "2025-01-01")
  expect_equal(valuations$totals$incurred, 330)
  expect_equal(valuations$totals$rows, 5)
  clean <- clean_claims(valuations)
  expect_equal(clean$years$cost_clean, 330)
  expect_equal(clean$years$claims_clean, 2)
})

test_that("values that differ by a sign are not one value, and codes are not typing errors", {
  use <- function(x, what = "spelling") {
    out <- claims_check_group(x, what)
    ifelse(is.na(out), x, out)
  }
  signs <- rep(c("Aged <25", "Aged >25", "A+", "A-", "A", "Own damage >5k", "Own damage <5k"), 3)
  expect_identical(use(signs), signs)
  expect_identical(use(c("Own-damage", "Own-damage", "own damage", "OWN DAMAGE.")), rep("Own-damage", 4))
  typo <- function(common, rare) use(c(rep(common, 100), rare), "typo")[101]
  for (pair in list(c("Class A", "Class B"), c("Zone N", "Zone S"), c("Band I", "Band II"))) expect_identical(typo(pair[1], pair[2]), pair[2])
  expect_identical(typo("Theft of vehicle", "Theft of vehilce"), "Theft of vehicle")
  expect_identical(typo("Own damage", "Owndamage"), "Own damage")
})

test_that("what a fix brings about is fixed too", {
  d <- data.frame(id = c("a", "b", "c"), p = c(100, 50, 10), o = c(20, 0, 5), i = c(80, 50, 15))
  check <- check_claims(d, c(claim = "id", paid = "p", outstanding = "o", incurred = "i"))
  clean <- clean_claims(check, c(not_adding = "outstanding", `negative:outstanding` = "zero"))
  expect_equal(clean$data$o, c(0, 0, 5))
  expect_equal(nrow(clean$remaining[clean$remaining$severity == "error", ]), 0)
  expect_equal(clean$log$rows[clean$log$id == "negative:outstanding"], 1)
  expect_equal(sum(clean$log$incurred), diff(clean$totals$incurred))
  #an open claim closed, whose outstanding is then an error
  d <- data.frame(id = letters[1:4], st = c("Open", "Closed", "Closed", "Open"), cl = c("2024-05-01", "2024-05-01", "2024-05-01", ""), o = c(100, 0, 0, 40))
  check <- check_claims(d, c(claim = "id", status = "st", close_date = "cl", outstanding = "o"), as_at = "2025-12-31")
  clean <- clean_claims(check, c(open_closed = "close", closed_reserve = "zero"))
  expect_equal(clean$data$o, c(0, 0, 0, 40))
  #the large ones are judged once
  d <- data.frame(id = 1:200, i = c(100 * 1.02^(1:195), 1e6, 1e7, 1e8, 1e9, 1e10))
  check <- check_claims(d, c(claim = "id", incurred = "i"))
  expect_identical(clean_claims(check, c(large = "remove"))$removed$row, check$rows$large)
})

test_that("a sum of the rows of a claim is a number, also where one could not be read", {
  d <- data.frame(id = c("a", "a", "b"), i = c("x", "300.5", "10"))
  clean <- clean_claims(check_claims(d, c(claim = "id", incurred = "i")), c(repeated = "add_up"))
  expect_equal(clean$data$i, c(300.5, 10))
  expect_false("unread:incurred" %in% clean$remaining$id)
  expect_identical(clean$changes$to, "300.5")
})

test_that("a column whose dates do not tell their order is read as the others", {
  d <- data.frame(id = 1:4, loss = c("03/25/2024", "04/02/2024", "05/30/2024", "06/06/2024"), start = c("01/01/2024", "04/01/2024", "05/01/2024", "02/01/2024"))
  columns <- c(claim = "id", loss_date = "loss", policy_start = "start")
  check <- check_claims(d, columns, as_at = "2025-01-01")
  expect_length(check$either_order, 0)
  expect_equal(clean_claims(check)$data$start[2], as.Date("2024-04-01"))
  #nothing tells: the day first, as it says
  alone <- check_claims(d, columns[-2], as_at = "2025-01-01")
  expect_equal(alone$either_order, c(policy_start = 3))
  expect_equal(clean_claims(alone)$data$start[2], as.Date("2024-01-04"))
})

test_that("thousands read as decimals are pointed out", {
  european <- c("1.245", "12.300", "850", "105.250", "2.001", "3.999", "7.125")
  check <- check_claims(data.frame(id = 1:7, i = european), c(claim = "id", incurred = "i"))
  expect_identical(check$rows$`thousands:incurred`, c(1L, 2L, 4:7))
  expect_match(check$notes$`thousands:incurred`[1], "Read as 1.245", fixed = TRUE)
  expect_equal(clean_claims(check, c(`thousands:incurred` = "thousand"))$data$i, c(1245, 12300, 850, 105250, 2001, 3999, 7125))
  #neither amounts with cents nor those above 1,000
  for (i in list(c(1.25, 12.3, 105.25, 2.01, 3.99, 7.12), c(1.245, 12.301, 105.255, 2.001, 3.999, 1200))) {
    expect_false("thousands:incurred" %in% check_claims(data.frame(id = 1:6, i = i), c(claim = "id", incurred = "i"))$issues$id)
  }
})

test_that("the first word of a status says whether the claim is closed", {
  closed <- function(x) claims_check_closed(list(v = list(status = x), row = seq_along(x)))
  expect_true(all(closed(c("Closed without payment", "Closed - Nil", "CWP", "Declined", "Withdrawn", "Settled - paid", "Closed (Paid)"))))
  expect_false(any(closed(c("Open - litigated", "Re-Open", "Reopened", "Closed, re-opened"))))
  expect_true(all(is.na(closed(c("Reserved", "Unclosed", "Openreach", NA)))))
})

test_that("rows of totals are found by their name, also in the date's column, or by their sum", {
  of <- function(...) {
    d <- data.frame(id = c("a", "b", "c", ""), loss = c(rep("2024-01-01", 3), ""), type = c(rep("Fire", 3), ""), i = c("1", "2", "3", "6"), stringsAsFactors = FALSE)
    for (name in names(list(...))) d[4, name] <- list(...)[[name]]
    check_claims(d, c(claim = "id", loss_date = "loss", type = "type", incurred = "i"), as_at = "2025-01-01")$rows$total_row
  }
  expect_identical(of(id = "Total claims", i = "7"), 4L)
  expect_identical(of(id = "Total (3)", i = "7"), 4L)
  expect_identical(of(loss = "Total", i = "7"), 4L)
  expect_identical(of(i = "6"), 4L)
  #an amount of its own is a claim without a number
  expect_null(of(i = "9"))
  expect_null(of(type = "Total loss", i = "5"))
})

test_that("alike rows without a claim number are no copies, and a closed claim needs no outstanding", {
  d <- data.frame(id = c("a", "a", "", ""), st = c("Closed", "Closed", "Open", "Open"), p = c(10, 10, 5, 5), o = c("", "", "", ""))
  check <- check_claims(d, c(claim = "id", status = "st", paid = "p", outstanding = "o"))
  expect_identical(check$rows$copy, 2L)
  expect_identical(check$rows$`missing:outstanding`, 3:4)
  #the cost of a row is what is known of it
  expect_equal(check$issues$amount[check$issues$id == "missing:claim"], 10)
})

test_that("text for nothing stays in the clean file, and the values called Other are not rare", {
  d <- data.frame(id = 1:40, type = c(rep("Bodily", 33), "None", "None", "N/A", "Fire", "Hail", "Hail", "Flood"), i = 100)
  check <- check_claims(d, c(claim = "id", type = "type", incurred = "i"))
  clean <- clean_claims(check, c(`rare:type` = "other"))
  expect_identical(clean$data$type[34:40], c("None", "None", "N/A", rep("Other", 4)))
  expect_false("rare:type" %in% clean$remaining$id)
})

test_that("several rows of a claim at one valuation are added up, and the date of the valuation is checked", {
  d <- data.frame(claim = c("A", "A", "A", "B", "B", "C"), valued = c("2024-12-31", "2025-12-31", "2025-12-31", "2025-12-31", "2052-12-31", NA), paid = c(80, 100, 50, 30, 40, 5))
  x <- check_claims(d, c(claim = "claim", valued = "valued", paid = "paid"), several_rows = TRUE, as_at = "2025-12-31")
  expect_equal(x$totals$paid, 100 + 50 + 40 + 5)
  expect_equal(x$rows$same_valuation, 2:3)
  expect_equal(x$rows$`future:valued`, 5)
  expect_equal(x$rows$`missing:valued`, 6)
})

test_that("round thousands, currencies and totals by currency are found", {
  written <- c("1.245", "30.000", "2.500", "7.125", "3.333", "9.876", "12", "5.000")
  d <- data.frame(claim = c(1:8, "Total GBP", "Subtotal EUR"), loss = c(rep("2024-01-05", 8), NA, NA), paid = c(written, "59.091", "12"))
  x <- check_claims(d, c(claim = "claim", loss_date = "loss", paid = "paid"), as_at = "2025-12-31")
  expect_equal(x$rows$total_row, 9:10)
  expect_equal(x$rows$`thousands:paid`, c(1:6, 8))
  clean <- clean_claims(x, c(total_row = "remove", `thousands:paid` = "thousand"))
  expect_equal(clean$data$paid, c(1245, 30000, 2500, 7125, 3333, 9876, 12, 5000))
  # a type of claim that begins with the word, and a policyholder with a claim number, are no totals
  d <- data.frame(claim = 1:3, loss = c(NA, NA, "2024-01-01"), type = c("Total loss", "Theft", "Theft"), holder = c("A", "Total Energy Ltd", "B"), paid = 1:3)
  expect_null(check_claims(d, c(claim = "claim", loss_date = "loss", type = "type", paid = "paid"))$rows$total_row)
  d <- data.frame(claim = 1:4, paid = c("$1,000", "USD 500", paste0(intToUtf8(8364), "2,000"), "300"))
  expect_equal(check_claims(d, c(claim = "claim", paid = "paid"))$rows$`currency:paid`, 3)
})

test_that("a tolerance of 0 allows for the rounding of cents, and two fixes do not undo each other for ever", {
  set.seed(1)
  paid <- round(runif(500, 1, 1e4), 2)
  outstanding <- round(runif(500, 1, 1e4), 2)
  d <- data.frame(claim = 1:500, paid = paid, outstanding = outstanding, incurred = round(paid + outstanding, 2))
  d$incurred[7] <- d$incurred[7] + 0.01
  columns <- c(claim = "claim", paid = "paid", outstanding = "outstanding", incurred = "incurred")
  expect_equal(check_claims(d, columns, tolerance = 0)$rows$not_adding, 7)
  d <- data.frame(claim = 1:2, paid = c(-100, 1), outstanding = c(0, 1), incurred = c(-100, 2))
  clean <- clean_claims(check_claims(d, columns), c(`negative:incurred` = "zero", not_adding = "incurred"))
  expect_equal(nrow(clean$changes), 2)
  expect_equal(clean$data$incurred, c(-100, 2))
})
