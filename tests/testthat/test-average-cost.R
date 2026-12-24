#reserves from claim numbers and average costs

test_that("payments per claim are those worked out by hand", {
  counts <- rbind(c(10, 20, 20), c(20, 40, NA), c(15, NA, NA))
  paid <- rbind(c(100, 300, 500), c(300, 800, NA), c(240, NA, NA))
  dimnames(counts) <- dimnames(paid) <- list(c("2020", "2021", "2022"), 1:3)
  r <- average_cost_reserve(counts, paid)
  #ultimate claims 20, 40, 30; payments per claim 640/90, 700/60, 200/20
  expect_equal(r$by_origin$ultimate_claims, c(20, 40, 30))
  expect_equal(unname(r$averages), c(640 / 90, 700 / 60, 10))
  expect_equal(r$by_origin$ibnr, c(0, 40 * 10, 30 * (700 / 60 + 10)))
  expect_equal(r$total[["ibnr"]], 400 + 650)
  #with 10% inflation the past is restated and the future inflated
  i <- average_cost_reserve(counts, paid, past = 0.1, future = 0.2)
  inc <- rbind(c(100 * 1.21, 200 * 1.1, 200), c(300 * 1.1, 500, NA), c(240, NA, NA))
  per <- c(sum(inc[, 1]) / 90, sum(inc[1:2, 2]) / 60, inc[1, 3] / 20)
  expect_equal(unname(i$averages), per)
  expect_equal(i$by_origin$ibnr, c(0, 40 * per[3] * 1.2, 30 * (per[2] * 1.2 + per[3] * 1.44)))
  expect_equal(i$by_origin$ibnr_today, c(0, 40 * per[3], 30 * (per[2] + per[3])))
  #the latest period only, and simple averages
  expect_equal(unname(average_cost_reserve(counts, paid, periods = 1, average = "simple")$averages), c(8, 12.5, 10))
  expect_equal(average_cost_reserve(counts, paid, tail = 1.1)$by_origin$ultimate[1], 550)
})

test_that("with every claim known at once the average cost is the simple chain ladder", {
  counts <- raa_triangle
  counts[!is.na(counts)] <- 7
  a <- average_cost_reserve(counts, raa_triangle, "average cost", average = "simple")
  expect_equal(a$by_origin$ultimate, chain_ladder(raa_triangle, average = "simple")$by_origin$ultimate)
  expect_s3_class(a, "netsimr_reserve")
  expect_output(print(a), "Average cost per claim")
})

test_that("the inflation of the average cost is that of the chain ladder for claims inflation", {
  counts <- raa_triangle
  counts[!is.na(counts)] <- 3
  a <- average_cost_reserve(counts, raa_triangle, "average cost", past = 0.05, future = 0.08, average = "simple")
  b <- inflation_adjusted_chain_ladder(raa_triangle, past = 0.05, future = 0.08, average = "simple")
  expect_equal(a$total[c("ibnr", "ibnr_today")], b$total[c("ibnr", "ibnr_today")])
})

test_that("counts that do not belong to the amounts are refused", {
  expect_error(average_cost_reserve(taylor_ashe_triangle[1:9, 1:9], raa_triangle), "same origins")
  zero <- raa_triangle
  zero[2, !is.na(zero[2, ])] <- 0
  expect_error(average_cost_reserve(zero, raa_triangle), "no claims in counts")
  expect_error(average_cost_reserve(raa_triangle, raa_triangle, past = c(0.1, 0.2)), "past must be")
  expect_error(average_cost_reserve(raa_triangle, raa_triangle, periods = 0), "periods")
})

test_that("the costs per claim keep the names of the triangle, by either method", {
  h <- simulate_claim_histories(seed = 1)
  for (method in c("payments per claim", "average cost")) {
    a <- average_cost_reserve(h$counts, h$paid, method)
    expect_identical(unname(dimnames(a$per_claim)), unname(dimnames(h$paid)))
  }
})
