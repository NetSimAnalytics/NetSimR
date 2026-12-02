#charts as data (R/chart_model.R): the tools' chart functions return charts, which print()
#draws on the pages and netsimr_chart_spec() turns into the reports' interactive charts

#draws a chart into a PNG file and returns the file's size
drawn_size <- function(chart, width = 800) {
  file <- tempfile(fileext = ".png")
  on.exit(unlink(file))
  grDevices::png(file, width = width, height = 440, bg = "transparent")
  print(chart)
  grDevices::dev.off()
  file.size(file)
}

layer_types <- function(chart) vapply(chart$layers, `[[`, "", "type")

test_that("the primitives return charts, which print() draws", {
  line <- netsimr_line_chart(list(list(name = "A", x = 1:10, y = (1:10)^2, colour = netsimr_palette[1]),
                                  list(name = "B", x = c(1, NA, 3), y = c(1, 2, Inf), colour = "muted")),
                             "x", "y", vlines = c(2, NA))
  expect_s3_class(line, "netsimr_chart")
  expect_identical(layer_types(line), c("vline", "line", "line"))
  #points that cannot be drawn are left out
  expect_identical(line$layers[[3]]$x, 1)
  expect_length(line$legend, 2)
  expect_gt(drawn_size(line), 1000)

  bars <- netsimr_category_chart(c("a", "b", "c"), bars = list(name = "Rows", values = c(5, 10, 2), colour = "band_bar", y2 = "Rows"),
                                 lines = list(list(name = "Actual", values = c(1, 2, 3), colour = "empirical")), "x", "y")
  expect_identical(layer_types(bars), c("rects", "line"))
  expect_identical(bars$x_labels, c("a", "b", "c"))
  #bars on the secondary axis keep their own values for the tooltip, in their own format
  expect_identical(bars$layers[[1]]$values, c(5, 10, 2))
  expect_identical(bars$layers[[1]]$format, list(type = "num"))
  expect_true(bars$layers[[2]]$markers)
  expect_gt(drawn_size(bars), 1000)

  hist <- netsimr_histogram_chart(0:4, c(1, 3, 2, 1), "x", "Count")
  expect_identical(hist$layers[[1]]$x0, c(0, 1, 2, 3))
  expect_gt(drawn_size(hist, 360), 1000)
  #plot() draws it too
  file <- tempfile(fileext = ".png")
  grDevices::png(file)
  expect_identical(plot(hist), hist)
  grDevices::dev.off()
  unlink(file)
})

test_that("a chart becomes the spec of a report chart, with both themes' colours", {
  chart <- function(dark) {
    netsimr_category_chart(c("a", "b"), bars = list(name = "Rows", values = c(300, 600), colour = "band_bar", y2 = "Rows"),
                           lines = list(list(name = "Actual", values = c(1000, 1003), colour = "empirical"),
                                        list(name = "Fixed", values = c(1001, 1002), colour = netsimr_palette[2])),
                           "Band", "Rate", dark = dark)
  }
  spec <- netsimr_chart_spec(chart(FALSE), chart(TRUE))
  #theme colours become their light and dark values; fixed colours stay one
  expect_identical(spec$layers[[1]]$color, list(l = netsimr_plot_colours(FALSE)$band_bar, d = netsimr_plot_colours(TRUE)$band_bar))
  expect_identical(spec$layers[[3]]$color, netsimr_palette[2])
  expect_identical(spec$xcats, I(c("a", "b")))
  expect_false(spec$xgrid)
  expect_identical(spec$y2label, "Rows")
  #the secondary axis's ticks sit at positions on the left axis
  expect_true(all(spec$y2ticks$at >= spec$ymin & spec$y2ticks$at <= spec$ymax))
  #a scalar base is repeated for each bar
  expect_length(spec$layers[[1]]$y0, 2)
  expect_identical(spec$layers[[1]]$fmt, list(type = "num"))

  line <- function(dark) netsimr_line_chart(list(list(name = "A", x = c(10, 1000), y = c(0.1, 0.9), colour = "muted")),
                                            "Size", "Share", dark = dark, x_log = TRUE)
  spec <- netsimr_chart_spec(line(FALSE), line(TRUE), height = 300)
  expect_identical(spec$height, 300)
  #the x axis covers 4% beyond the data either side, on the log scale, with its ticks inside
  expect_lt(spec$xmin, 10)
  expect_gt(spec$xmax, 1000)
  expect_true(all(spec$xticks$at >= spec$xmin & spec$xticks$at <= spec$xmax))
  expect_true(spec$xgrid)
  expect_null(spec$xcats)
  #what the chart is, and what it is not, survives the trip to JSON
  json <- netsimr_json(spec)
  expect_match(json, "\"xlog\":true", fixed = TRUE)
  expect_match(json, "\"yfmt\":{\"type\":\"num\"}", fixed = TRUE)

  expect_error(netsimr_chart_spec(line(FALSE), chart(TRUE)), "differ in more than their colours")
})

test_that("every chart function of the tools returns a chart that draws and becomes a spec", {
  cl <- chain_ladder(raa_triangle, tail = "exponential")
  boot <- bootstrap_chain_ladder(raa_triangle, n = 200, seed = 1)
  r <- rsv_method_results(cl, seq(50000, 68000, by = 2000), rep(0.35, 10), 1, rep("cl", 10))
  set.seed(1)
  total <- rlnorm(2000, 10, 1)
  detail <- data.frame(year = c(2019, 2019, 2020, 2021), indexed = c(5e5, 2e6, 3e6, 8e5))
  charts <- list(
    development = function(dark) rsv_development_chart(cl, dark),
    link_ratios = function(dark) rsv_link_ratio_chart(cl, dark),
    tail = function(dark) rsv_tail_chart(cl, dark),
    ultimates = function(dark) rsv_ultimate_chart(r$origin, r$latest, r$ibnr, list(`Chain ladder` = r$chain_ladder), dark),
    bootstrap = function(dark) rsv_bootstrap_chart(boot$total_reserves, boot$total[["ibnr"]], c(`75th percentile` = boot$total[["p75"]]), dark),
    residuals = function(dark) rsv_residual_chart(boot$residuals, "calendar", dark),
    losses = function(dark) xlp_losses_chart(detail, 2019:2021, 1e6, 2e6, dark),
    total = function(dark) pfo_total_chart(total, 1e5, 1.2e5, dark),
    ranks = function(dark) pfo_rank_chart(total, rev(total), "A", "B", dark)
  )
  for (name in names(charts)) {
    light <- charts[[name]](FALSE)
    expect_s3_class(light, "netsimr_chart")
    expect_gt(drawn_size(light), 1000)
    expect_gt(drawn_size(charts[[name]](TRUE)), 1000)
    spec <- netsimr_chart_spec(light, charts[[name]](TRUE))
    expect_type(spec, "list")
    #every legend entry names the layers it hides, shows and highlights in the page
    layer_keys <- vapply(spec$layers, function(l) if (!is.null(l$key)) l$key else if (!is.null(l$name)) l$name else "", "")
    for (entry in vapply(spec$legend, `[[`, "", "name")) expect_true(entry %in% layer_keys, label = paste(name, entry))
  }
  #the development lines are named by origin, and belong to the legend's Observed and Projected
  development <- netsimr_chart_spec(charts$development(FALSE), charts$development(TRUE))
  expect_setequal(unique(vapply(development$layers, `[[`, "", "key")), c("Observed", "Projected"))
  expect_true(all(vapply(development$layers, `[[`, "", "name") %in% rownames(raa_triangle)))
  #the link ratios name each ratio by its origin, and those beyond the axis keep their values
  ratios <- rsv_link_ratio_chart(cl)
  used <- Filter(function(l) identical(l$name, "Used") && l$pch == 19, ratios$layers)[[1]]
  expect_true(all(used$labels %in% rownames(raa_triangle)))
  edges <- Filter(function(l) l$type == "points" && isTRUE(l$edge), ratios$layers)
  for (l in edges) expect_true(all(l$values > ratios$ylim[2] | l$values < ratios$ylim[1]))
  #the ultimates stack the IBNR on the latest, and the tooltip gives the IBNR itself
  ultimates <- charts$ultimates(FALSE)
  expect_equal(ultimates$layers[[2]]$values, r$ibnr[is.finite(r$latest + r$ibnr)])
})

test_that("the reports' charts are drawn by the page, from the charts of the tools", {
  cl <- chain_ladder(raa_triangle)
  card <- as.character(netsimr_report_chart(function(dark) rsv_development_chart(cl, dark), "Development",
                                            title = "Development", height = 4))
  expect_match(card, "class=\"ichart\"", fixed = TRUE)
  expect_match(card, "\"height\":360", fixed = TRUE)
  expect_match(card, "\"xcats\":[", fixed = TRUE)
  expect_false(grepl("<img", card, fixed = TRUE))
  #building the chart draws nothing on a device that is open
  file <- tempfile(fileext = ".png")
  grDevices::png(file)
  before <- grDevices::dev.cur()
  netsimr_report_chart(function(dark) rsv_development_chart(cl, dark), "Development")
  expect_identical(grDevices::dev.cur(), before)
  grDevices::dev.off()
  unlink(file)
})

test_that("an axis of shares shows percentages, on the axis and in the tooltip", {
  chart <- function(dark) {
    netsimr_line_chart(list(list(name = "Fit", x = c(0, 0.5, 1), y = c(0, 0.7, 1), colour = "muted")),
                       "Empirical probability", "Fitted probability", dark, x_percent = TRUE, y_percent = TRUE)
  }
  spec <- netsimr_chart_spec(chart(FALSE), chart(TRUE))
  expect_true(all(grepl("%$", unlist(spec$xticks$labels))))
  expect_true(all(grepl("%$", unlist(spec$yticks$labels))))
  expect_identical(spec$xfmt, list(type = "pct", digits = 1))
  expect_identical(spec$yfmt, list(type = "pct", digits = 1))
  #print() draws it too
  expect_gt(drawn_size(chart(FALSE)), 1000)
  #other axes are unchanged
  plain <- netsimr_line_chart(list(list(name = "A", x = 1:3, y = 1:3, colour = "muted")), "x", "y")
  expect_identical(netsimr_chart_spec(plain, plain)$xfmt, list(type = "num"))
})

test_that("an outlying link ratio sits at the edge of the axis instead of flattening the others", {
  #RAA's 1982 ratio of 40.4 from period 1 to 2, among ratios under 9
  cl <- chain_ladder(raa_triangle)
  expect_gt(max(cl$link_ratios, na.rm = TRUE), 40)
  chart <- rsv_link_ratio_chart(cl)
  expect_lt(chart$ylim[2], 15)
  edge <- Filter(function(l) l$type == "points" && isTRUE(l$edge), chart$layers)
  expect_true(any(vapply(edge, function(l) any(l$values > 40), logical(1))))
  #the factors stay on the axis
  expect_true(all(cl$factors >= chart$ylim[1] & cl$factors <= chart$ylim[2]))
})
