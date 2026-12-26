#backtest_development(): development factor choices scored on held-out diagonals

test_that("each choice predicts the next diagonal from the triangle cut back to before it", {
  bt <- backtest_development(raa_triangle, diagonals = 2)
  expect_s3_class(bt, "netsimr_backtest")
  # by hand: the volume-weighted factors of RAA without its latest diagonal
  X <- reserving_cut_triangle(raa_triangle, 1)
  expect_identical(dim(X), c(9L, 9L))
  f <- chain_ladder(X)$factors
  cells <- bt$cells[bt$cells$choice == "Volume-weighted, all periods" & bt$cells$holdout == 1, ]
  # origins 1982 to 1989 on X's latest diagonal (1981 is at X's last development period)
  expect_equal(cells$expected, unname(X[cbind(2:9, 8:1)] * (f[8:1] - 1)))
  expect_equal(cells$actual, unname(raa_triangle[cbind(2:9, 9:2)] - X[cbind(2:9, 8:1)]))
  row <- bt$table[bt$table$choice == "Volume-weighted, all periods", ]
  all_cells <- bt$cells[bt$cells$choice == "Volume-weighted, all periods", ]
  expect_equal(row$cells, nrow(all_cells))
  expect_equal(row$actual_to_expected, sum(all_cells$actual) / sum(all_cells$expected))
  expect_equal(row$rmse, sqrt(mean((all_cells$actual - all_cells$expected)^2)))
  expect_equal(row$ibnr, chain_ladder(raa_triangle)$total[["ibnr"]])
  # ranked by RMSE, the IBNR range from the top three
  expect_false(is.unsorted(bt$table$rmse[!is.na(bt$table$rank)]))
  expect_equal(bt$ibnr_range, range(bt$table$ibnr[1:3]))
  expect_output(print(bt), "Back-test of development factor selections on the latest 2 diagonals")
})

test_that("the claims development result compares the projections before and after each diagonal", {
  bt <- backtest_development(raa_triangle, diagonals = 1, average = "volume", periods = NA, high_low = FALSE)
  X <- reserving_cut_triangle(raa_triangle, 1)
  before <- chain_ladder(X)$full_triangle[, 9]
  after <- chain_ladder(raa_triangle)$full_triangle[rownames(X), 9]
  expect_equal(bt$table$cdr, abs(sum(before - after)))
  expect_identical(nrow(bt$table), 1L)
})

test_that("the highest and lowest link ratios, a selection by hand, the periods and the ranking choices", {
  ex <- reserving_high_low(raa_triangle)
  ratios <- reserving_link_ratios(raa_triangle)
  expect_true(ex[which.max(ratios[, 1]), 1] && ex[which.min(ratios[, 1]), 1])
  expect_identical(sum(ex[, 1]), 2L)
  expect_identical(sum(ex[, 8]), 0L)  # two ratios only
  latest5 <- reserving_high_low(raa_triangle, 5)
  expect_false(any(latest5 & !reserving_recent_ratios(ratios, rowSums(!is.na(raa_triangle)), 5), na.rm = TRUE))
  # a selection with the 1982 outlier left out by hand, carried into the cut triangles
  exclude <- matrix(FALSE, 10, 9, dimnames = dimnames(ratios))
  exclude["1982", 1] <- TRUE
  bt <- backtest_development(raa_triangle, selected = list(average = "volume", periods = NULL, exclude = exclude, label = "Mine"))
  mine <- bt$table[bt$table$selected, ]
  expect_identical(mine$choice, "Mine")
  expect_equal(mine$ibnr, chain_ladder(raa_triangle, exclude = exclude)$total[["ibnr"]])
  # 8 latest periods are more than the smallest cut triangle's 6, so they are dropped
  expect_false(any(backtest_development(raa_triangle, periods = c(NA, 8))$table$periods %in% 8))
  by_bias <- backtest_development(raa_triangle, rank_by = "bias")
  expect_false(is.unsorted(abs(by_bias$table$actual_to_expected - 1)))
  expect_error(backtest_development(raa_triangle, diagonals = 9), "too few values")
  expect_error(backtest_development(raa_triangle, average = "median"), "average must be")
  expect_error(backtest_development(raa_triangle, selected = list(periods = 3)), "selected must be a list")
})

test_that("a number of choices that is not whole is refused", {
  expect_error(backtest_development(taylor_ashe_triangle, top = 1.5), "top must be a whole number of at least 1.", fixed = TRUE)
})
