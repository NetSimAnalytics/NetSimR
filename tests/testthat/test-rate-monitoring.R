#the risk-adjusted rate change, rate_change(), and plan_against_actual()

test_that("the rate change is the premium over last year's rate for this year's risk", {
  r <- rate_change(data.frame(expiring_premium = 100000, renewing_premium = 110000, expiring_exposure = 10, renewing_exposure = 11,
                              other_change = 0.05))
  expect_s3_class(r, "netsimr_rate_change")
  expect_equal(r$total$as_if_premium, 100000 * 1.1 * 1.05)
  expect_equal(r$total$rate_change, 110000 / (100000 * 1.1 * 1.05) - 1)
  expect_equal(r$total$premium_change, 0.1)
  #an unchanged risk: the whole change is the rate
  expect_equal(rate_change(data.frame(expiring_premium = 200, renewing_premium = 230))$total$rate_change, 0.15)
})

test_that("changes of cover are valued as an independent calculation does", {
  policy <- data.frame(expiring_premium = 1000, renewing_premium = 1100, expiring_exposure = 5e6, renewing_exposure = 6e6,
                       expiring_limit = 2e6, renewing_limit = 3e6, expiring_deductible = 1e5, renewing_deductible = 2e5)
  value <- function(terms) rate_change(policy, terms = terms)$policies$as_if_premium
  #Swiss Re's curve with c = 3, written out here
  b <- exp(3.1 - 0.15 * 3 * 4)
  g <- exp((0.78 + 0.12 * 3) * 3)
  G <- function(x) log(((g - 1) * b + (1 - g * b) * b^x) / (1 - b)) / log(g * b)
  cover <- function(d, l, m) G((d + l) / m) - G(d / m)
  expect_equal(value(list(curve = "Y3")), 1000 * 1.2 * cover(2e5, 3e6, 6e6) / cover(1e5, 2e6, 5e6), tolerance = 1e-9)
  #Riebesell: twice the limit costs 20% more
  a <- log(1.2) / log(2)
  expect_equal(value(list(doubling = 0.2)), 1000 * 1.2 * (3.2e6^a - 2e5^a) / (2.1e6^a - 1e5^a), tolerance = 1e-9)
  first <- data.frame(expiring_premium = 1, renewing_premium = 1, expiring_limit = 1e6, renewing_limit = 2e6)
  expect_equal(rate_change(first, terms = list(doubling = 0.2))$total$as_if_premium, 1.2)
  #claim sizes: the integral of the survival function over the cover
  layer <- function(d, l, survival) stats::integrate(survival, d, d + l, rel.tol = 1e-10, subdivisions = 2000)$value
  lognormal <- function(x) stats::plnorm(x, 11, 2, lower.tail = FALSE)
  expect_equal(value(list(severity = "LogNormal", severity_params = c(11, 2))),
               1000 * 1.2 * layer(2e5, 3e6, lognormal) / layer(1e5, 2e6, lognormal), tolerance = 1e-6)
  pareto <- function(x) (x / 10000)^-1.5
  expect_equal(value(list(severity = "Pareto", severity_params = c(1.5, 10000))),
               1000 * 1.2 * layer(2e5, 3e6, pareto) / layer(1e5, 2e6, pareto), tolerance = 1e-6)
})

test_that("the steps add up to the renewing premium, in all and in each segment", {
  terms <- list(Property = list(curve = "Y3"), Liability = list(doubling = 0.2), Cyber = list(severity = "LogNormal", severity_params = c(11, 2)))
  r <- rate_change(renewal_book, terms = terms, by = c("class", "underwriter"))
  for (t in list(r$total, r$by)) {
    expect_equal(t$expiring_premium + t$exposure_effect + t$limit_effect + t$deductible_effect + t$other_effect, t$as_if_premium)
    expect_equal(t$as_if_premium + t$rate_effect, t$renewing_premium)
  }
  for (column in c("class", "underwriter")) {
    rows <- r$by[r$by$by == column, ]
    for (name in c("renewed", "new", "lapsed", "assessed", "renewing_premium", "technical_premium")) expect_equal(sum(rows[[name]]), r$total[[name]])
  }
  #the totals are those of the policies
  p <- r$policies
  expect_equal(r$total$rate_change, sum(p$renewing_premium[p$status == "renewed"]) / sum(p$as_if_premium, na.rm = TRUE) - 1)
  charged <- p$status != "lapsed"
  expect_equal(r$total$adequacy, sum(p$renewing_premium[charged]) / sum(p$technical_premium[charged]))
  expect_equal(r$total$retention, sum(p$expiring_premium[p$status == "renewed"]) / sum(p$expiring_premium, na.rm = TRUE))
  expect_equal(rate_change_steps(r$total)$amount[7], r$total$renewing_premium)
  #the order of the policies does not matter
  again <- rate_change(renewal_book[600:1, ], terms = terms)
  expect_equal(again$total, r$total)
})

test_that("a policy that cannot be compared is left out with its reason, and counted", {
  book <- data.frame(expiring_premium = c(100, 100, NA, 100, 100, -5, NA, 100), renewing_premium = c(110, NA, 90, 110, 110, 10, NA, 100),
                     expiring_exposure = c(1, 1, NA, NA, 1, 1, 1, 1), renewing_exposure = c(1, NA, 1, 1, 1, 1, 1, 1),
                     expiring_limit = c(10, 10, NA, 10, 10, 10, 10, 10), renewing_limit = c(10, NA, 10, 10, 20, 10, 10, NA))
  r <- rate_change(book)
  expect_identical(r$policies$status, c("renewed", "lapsed", "new", "renewed", "renewed", "left out", "left out", "renewed"))
  expect_identical(which(!is.na(r$policies$rate_change)), 1L)
  expect_match(r$policies$problem[4], "exposure is missing")
  expect_match(r$policies$problem[5], "no way to value it")
  expect_match(r$policies$problem[8], "limit is given for one year only")
  expect_equal(sum(r$problems$policies), 5)
  #the renewed ones still count for the retention
  expect_equal(r$total$retention, 400 / 500)
  expect_equal(r$total$rate_change, 0.1)
  #valued, the policy with twice the limit has a rate change
  expect_equal(rate_change(book, terms = list(doubling = 0.1))$policies$rate_change[5], 0)
})

test_that("the renewals and the terms are checked", {
  ok <- data.frame(expiring_premium = 1, renewing_premium = 1)
  expect_error(rate_change(ok["expiring_premium"]), "renewing_premium")
  expect_error(rate_change(cbind(ok, expiring_limit = 1)), "one year only")
  expect_error(rate_change(cbind(ok, other_change = -1)), "above -1")
  expect_error(rate_change(ok, by = "region"), "columns of renewals")
  expect_error(rate_change(ok, terms = list(doubling = 20)), "between 0 and 1")
  expect_error(rate_change(ok, terms = list(curve = "Y3", doubling = 0.2)), "one of curve")
  expect_error(rate_change(cbind(ok, class = "A"), terms = list(B = list(doubling = 0.2))), "'B'")
  expect_output(print(rate_change(ok)), "Risk-adjusted rate change")
})

test_that("the plan is compared with the actual as by hand", {
  r <- data.frame(year = 2023:2025, premium = c(100, 200, 300), plan_loss_ratio = c(0.6, 0.6, 0.5), actual_loss_ratio = c(0.7, 0.6, 0.55),
                  plan_rate_change = c(0, 0.05, 0.1), actual_rate_change = c(0, 0.02, 0.08))
  p <- plan_against_actual(r, trend = 0.04, next_rate_change = 0.03)
  y <- p$by_year
  expect_equal(y$difference, c(0.1, 0, 0.05))
  expect_equal(y$rate_effect[3], 0.5 * (1.1 / 1.08 - 1))
  expect_equal(y$rate_effect + y$claims_effect, y$difference)
  expect_equal(y$on_level_loss_ratio, c(0.7 * 1.04^2 / (1.02 * 1.08), 0.6 * 1.04 / 1.08, 0.55))
  b <- p$by_class
  expect_equal(b$actual_loss_ratio, (70 + 120 + 165) / 600)
  #on level: the claims at today's level over the premium at today's rates
  on_level <- (70 * 1.04^2 + 120 * 1.04 + 165) / (100 * 1.02 * 1.08 + 200 * 1.08 + 300)
  expect_equal(b$on_level_loss_ratio, on_level)
  expect_equal(b$next_loss_ratio, on_level * 1.04 / 1.03)
  #a year on plan is neither over nor under: 2 of 2 over has a chance of 1 in 4
  expect_equal(c(b$over, b$years), c(2, 3))
  expect_equal(b$chance, 0.25)
  expect_output(print(p), "2026")
})

test_that("several classes add up, and gaps in the years or the rates are told", {
  p <- plan_against_actual(plan_history, trend = 0.04)
  h <- plan_history
  expect_equal(p$all_years$premium, as.numeric(tapply(h$premium, h$year, sum)))
  expect_equal(p$all_years$actual_loss_ratio, as.numeric(tapply(h$premium * h$actual_loss_ratio, h$year, sum) / tapply(h$premium, h$year, sum)))
  expect_identical(utils::tail(p$by_class$class, 1), "Total")
  expect_error(plan_against_actual(h[h$year != 2020, ]), "follow each other")
  expect_error(plan_against_actual(h[!(h$year == 2025 & h$class == "Cyber"), ]), "same latest year")
  expect_error(plan_against_actual(rbind(h, h[1, ])), "one row a year")
  #without the rate changes there is no on-level loss ratio, and the rest stands
  bare <- plan_against_actual(h[c("year", "class", "premium", "plan_loss_ratio", "actual_loss_ratio")])
  expect_equal(bare$by_class$difference, p$by_class$difference)
  expect_true(all(is.na(bare$by_class$on_level_loss_ratio)))
})

test_that("new business without a technical premium is not in the premium priced, and is counted", {
  r <- rate_change(data.frame(expiring_premium = c(100, NA, NA), renewing_premium = c(110, 500, 50), technical_premium = c(100, NA, 40)))
  expect_equal(r$total$priced_premium, 160)
  expect_equal(r$total$priced_new_premium, 50)
  expect_equal(r$total$new_premium, 550)
  expect_equal(c(r$total$unpriced, r$total$unpriced_premium), c(1, 500))
  cells <- rch_adequacy_cells(rate_change_by(r$policies, c("a", "a", "a"), "x"), r$total, "x")
  expect_identical(cells[["Of it new business"]], c("50", "50"))
  figures <- rch_adequacy_figures(r)
  expect_identical(figures[[5]][c("label", "value")], list(label = "No technical premium", value = "1"))
  expect_match(figures[[5]]$note, "500")
  expect_length(rch_adequacy_figures(rate_change(data.frame(expiring_premium = 1, renewing_premium = 1, technical_premium = 1))), 4)
})

test_that("the policies without a class have a name in the figures by class", {
  book <- data.frame(expiring_premium = c(1, 1, 1), renewing_premium = c(1, 1, 1), class = c("b", "", NA))
  expect_identical(rate_change(book, by = "class")$by$level, c("b", "(no class)"))
  #numbers of classes stay in their order, and are not put in bands
  book <- data.frame(expiring_premium = rep(1, 12), renewing_premium = rep(1, 12), class = 12:1)
  expect_identical(rate_change(book, by = "class")$by$level, as.character(1:12))
})

test_that("the policies left out have the expiring premium they had", {
  r <- rate_change(data.frame(expiring_premium = c(100, 1000, -5, Inf), renewing_premium = c(110, -50, 10, 10)))
  expect_equal(r$problems$policies, 3)
  expect_equal(r$problems$expiring_premium, 1000)
})

test_that("a change of the share or the term is a step of its own, and no change of the rate", {
  whole <- data.frame(expiring_premium = c(100, 200), renewing_premium = c(110, 230), expiring_exposure = c(10, 20), renewing_exposure = c(11, 20))
  # the same policies with half the share of the first, and the second for 18 months in place of 12
  ours <- transform(whole, renewing_premium = renewing_premium * c(0.5, 1.5), expiring_share = c(0.2, 10), renewing_share = c(0.1, 10),
                    expiring_term = 12, renewing_term = c(12, 18))
  a <- rate_change(whole)
  b <- rate_change(ours)
  expect_equal(b$policies$rate_change, a$policies$rate_change)
  expect_equal(b$total$share_effect, -50 + 100)
  expect_equal(b$total$expiring_premium + b$total$share_effect + b$total$exposure_effect, b$total$as_if_premium)
  expect_identical(rate_change_steps(b$total)$step[2], "Share and term")
  expect_equal(sum(rate_change_steps(b$total)$amount[2:7]), b$total$renewing_premium - b$total$expiring_premium)
  expect_false("Share and term" %in% rate_change_steps(a$total)$step)
  ours$renewing_share[1] <- NA
  ours$renewing_term[2] <- 0
  expect_setequal(rate_change(ours)$problems$problem, c("a share is missing", "a term is not above 0"))
  expect_error(rate_change(ours[names(ours) != "renewing_term"]), "the term of one year only")
})

test_that("policies in several currencies are converted at one rate for both years", {
  book <- data.frame(expiring_premium = c(100, 200, 300), renewing_premium = c(110, 190, 330), expiring_limit = c(1e6, 2e6, 1e6), renewing_limit = c(2e6, 2e6, 1e6),
                     technical_premium = c(100, 200, 330), currency = c("GBP", "EUR", "USD"))
  terms <- list(severity = "LogNormal", severity_params = c(11, 2))
  expect_warning(rate_change(book, terms), "in 3 currencies")
  expect_no_warning(rate_change(book[1:2, names(book) != "currency"], terms))
  rates <- c(EUR = 0.8, GBP = 1, USD = 0.75)
  r <- rate_change(book, terms, exchange_rates = rates)
  by_hand <- book
  for (name in setdiff(names(book), "currency")) by_hand[[name]] <- book[[name]] * c(1, 0.8, 0.75)
  expect_equal(r$total, rate_change(by_hand[names(book) != "currency"], terms)$total)
  expect_equal(r$policies$renewing_premium, by_hand$renewing_premium)
  expect_equal(r$policies$exchange_rate, c(1, 0.8, 0.75))
  # one without a rate is in no figure
  r <- rate_change(book, terms, exchange_rates = rates[1:2])
  expect_identical(r$policies$status[3], "left out")
  expect_equal(r$total$renewing_premium, 110 + 0.8 * 190)
  expect_equal(r$total$priced_premium, 110 + 0.8 * 190)
  expect_match(r$problems$problem, "no exchange rate")
  expect_error(rate_change(book, exchange_rates = c(1, 2)), "named by its currency")
  expect_error(rate_change(book, exchange_rates = c(GBP = 0)), "above 0")
  expect_error(rate_change(book[names(book) != "currency"], exchange_rates = rates), "needs the column currency")
})

test_that("the rate index chains the rate changes, of each class and of all by their premium", {
  d <- data.frame(year = c(2020:2022, 2021:2022), class = rep(c("A", "B"), c(3, 2)), premium = c(100, 110, 121, 50, 60),
                  actual_rate_change = c(0.5, 0.1, -0.05, NA, 0.2), plan_rate_change = c(NA, 0.05, 0, NA, 0.1))
  x <- rate_index(d, trend = 0.03)
  a <- x[x$class == "A", ]
  expect_equal(a$index, 100 * c(1, 1.1, 1.1 * 0.95))
  expect_equal(a$plan_index, 100 * c(1, 1.05, 1.05))
  expect_equal(a$real_index, a$index / 1.03^(0:2))
  # a class that starts later is 100 in its first year, and is not in that year's total
  expect_equal(x$index[x$class == "B"], c(100, 120))
  total <- x[x$class == "Total", ]
  last_year <- 121 / 0.95 + 60 / 1.2
  expect_equal(total$rate_change, c(0.5, 0.1, (121 + 60) / last_year - 1))
  expect_equal(total$plan_index[3] / total$plan_index[2], (121 / 0.95 * 1 + 60 / 1.2 * 1.1) / last_year)
  # another base year moves the level only
  b <- rate_index(d, base_year = 2021)
  expect_equal(b$index[b$class == "A"], a$index / 1.1)
  # it is the on-level factor of plan_against_actual()
  h <- plan_against_actual(plan_history)$by_year
  i <- rate_index(h)
  expect_equal(h$on_level_loss_ratio, h$actual_loss_ratio * i$index[i$class != "Total"] / rep(i$index[i$class != "Total" & i$year == 2025], each = 9))
  # no index after a year without its change
  d$actual_rate_change[2] <- NA
  expect_identical(is.na(rate_index(d[1:3, ])$index), c(FALSE, TRUE, TRUE))
  expect_error(rate_index(d[-2, ]), "must follow each other")
  expect_error(rate_index(d[names(d) != "premium"]), "needs the column premium")
  expect_error(rate_index(d, base_year = 1999), "base_year")
})
