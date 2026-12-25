#the search for a reinsurance programme

search_of <- function(...) {
  args <- list(frequency = "Poisson", frequency_params = 200, severity = "LogNormal", severity_params = c(11, 1.5), premium = 60e6,
               retentions = c(0.5e6, 1e6, 2e6), limits = c(2e6, 4e6, 8e6), n = 3000, level = 0.99, seed = 1)
  do.call(optimise_reinsurance, utils::modifyList(args, list(...)))
}

test_that("the programmes tried have the figures of compare_reinsurance()", {
  x <- search_of(quota_shares = c(0, 0.2), commission = 0.25, reinstatements = c(1, Inf), limits = c(2e6, 4e6, Inf))
  p <- x$programmes
  expect_false(anyDuplicated(p$programme) > 0)
  expect_identical(p$programme[1], "No reinsurance")
  # an unlimited layer is tried once, whatever the reinstatements
  expect_identical(nrow(p), as.integer(2 + 2 * 3 * (2 * 2 + 1)))
  rows <- c(2, 3, 7, 20, nrow(p))
  same <- lapply(rows, function(i) {
    g <- p[i, ]
    c(if (g$quota_share > 0) list(quota_share = g$quota_share, commission = 0.25),
      if (!is.na(g$limit)) list(xl = list(deductible = g$retention, limit = g$limit, reinstatements = g$reinstatements)))
  })
  s <- compare_reinsurance("Poisson", 200, "LogNormal", c(11, 1.5), stats::setNames(same, p$programme[rows]), 60e6, n = 3000, level = 0.99, seed = 1)$summary
  expect_equal(p[c(1, rows), names(s)], s, tolerance = 1e-9, ignore_attr = TRUE)
})

test_that("a layer's price has its volatility and its lowest rate on line", {
  one <- function(...) search_of(retentions = 1e6, limits = 4e6, reinstatements = 1, ...)$programmes[2, ]
  plain <- one()
  # the recoveries of the layer by hand, on the same claims
  model <- gross_model("Poisson", 200, "LogNormal", c(11, 1.5), 60e6, 3000, 0.99, 0.25, NULL, NULL)
  set.seed(1, "Mersenne-Twister")
  claims <- gross_claims(model, 3000)
  year <- rep(seq_len(3000), claims$counts)
  recovery <- vapply(split(pmin(pmax(claims$sizes - 1e6, 0), 4e6), factor(year, seq_len(3000))), sum, numeric(1))
  recovery <- pmin(recovery, 8e6)
  used <- pmin(recovery / 4e6, 1)
  expect_equal(plain$layer_premium, mean(recovery) / 0.75 / (1 + mean(used)))
  expect_equal(one(sd_loading = 0.2)$layer_premium, (mean(recovery) + 0.2 * stats::sd(recovery)) / 0.75 / (1 + mean(used)))
  expect_equal(one(minimum_rate = 1.2)$layer_premium, 1.2 * 4e6)
  expect_equal(one(minimum_rate = 0.001)$layer_premium, plain$layer_premium)
})

test_that("the best is the best of those allowed, and the efficient ones are beaten by none", {
  x <- search_of(sd_loading = 0.1, reinstatements = 1)
  p <- x$programmes
  expect_identical(x$best, which.max(p$value))
  beaten <- vapply(seq_len(nrow(p)), function(i) any(p$margin <= p$margin[i] & p$capital <= p$capital[i] & (p$margin < p$margin[i] | p$capital < p$capital[i])), logical(1))
  expect_identical(p$efficient, !beaten)
  expect_true(p$close[x$best])
  expect_identical(x$check$programme[1], "No reinsurance")
  # the lowest margin for a capital
  most <- stats::median(p$capital)
  y <- search_of(sd_loading = 0.1, reinstatements = 1, objective = "margin", max_capital = most)
  allowed <- p$capital <= most
  expect_identical(y$best, which(allowed)[which.min(p$margin[allowed])])
  expect_false(any(y$programmes$close & !y$programmes$allowed))
  # and the lowest capital for a premium
  z <- search_of(sd_loading = 0.1, reinstatements = 1, objective = "capital", max_premium = 5e6)
  allowed <- p$reinsurance_premium <= 5e6
  expect_identical(z$best, which(allowed)[which.min(p$capital[allowed])])
  # none
  none <- search_of(max_capital = 1)
  expect_identical(none$best, NA_integer_)
  expect_null(none$check)
  expect_output(print(none), "No programme is within")
  # too few years for each part to reach the level
  expect_true(all(is.na(search_of(n = 500)$programmes$close)))
})

test_that("a best at the edge of what was tried is said to be there", {
  x <- structure(list(programmes = data.frame(retention = c(NA, 1, 1, 2, 2), limit = c(NA, 5, Inf, 5, Inf)), best = 4), class = "netsimr_programme_search")
  expect_identical(search_edges(x), c("the highest retention", "the lowest limit"))
  x$best <- 3
  expect_identical(search_edges(x), "the lowest retention")
  x$best <- 1
  expect_length(search_edges(x), 0)
})

test_that("what cannot be tried is refused in words", {
  expect_error(search_of(retentions = -1), "retentions must be amounts of at least 0")
  expect_error(search_of(limits = 0), "limits must be amounts above 0")
  expect_error(search_of(quota_shares = 1), "quota_shares must be shares from 0 to below 1")
  expect_error(search_of(reinstatements = 1.5), "whole numbers")
  expect_error(search_of(commission = 2), "commission must be a share")
  expect_error(search_of(sd_loading = -1), "sd_loading must be one number of at least 0")
  expect_error(search_of(retentions = 1:50 * 1e5, limits = 1:50 * 1e5), "2,500 programmes to try.*at most 2,000")
})
