#the interactive charts of the reports (R/report_charts.R, inst/js/charts.js)

test_that("values are written as JSON", {
  expect_identical(netsimr_json(list(a = 1, b = "x", c = TRUE)), "{\"a\":1,\"b\":\"x\",\"c\":true}")
  #one value is a scalar unless wrapped in I(), which keeps it an array
  expect_identical(netsimr_json(list(y = 2.5, z = I(2.5))), "{\"y\":2.5,\"z\":[2.5]}")
  expect_identical(netsimr_json(c(1, Inf, NA, -Inf)), "[1,null,null,null]")
  expect_identical(netsimr_json(c(TRUE, NA)), "[true,null]")
  #a control character (a vertical tab in a cell of a workbook) made the chart unreadable
  expect_identical(netsimr_json("a\vb\001c\td"), "\"a b c\\td\"")
  expect_identical(netsimr_json(list(1, "a")), "[1,\"a\"]")
  #NULL entries are left out
  expect_identical(netsimr_json(list(a = NULL, b = 1)), "{\"b\":1}")
  expect_identical(netsimr_json(1234567.891234), "1234567.89123")
})

test_that("strings in JSON cannot close the script that holds them", {
  json <- netsimr_json("a \"quote\", a \\ and </script><!--")
  expect_false(grepl("<", json, fixed = TRUE))
  expect_identical(json, "\"a \\\"quote\\\", a \\\\ and \\u003c/script>\\u003c!--\"")
  expect_identical(netsimr_json(paste0("line", "\n", "next")), "\"line\\nnext\"")
})

test_that("a chart that fails shows its message and warns", {
  expect_warning(card <- netsimr_report_ichart(function() stop("nothing to draw"), "A chart"), "nothing to draw")
  html <- as.character(card)
  expect_match(html, "\"message\":\"nothing to draw\"", fixed = TRUE)
  expect_match(html, "aria-label=\"A chart\"", fixed = TRUE)
})

test_that("the simulator report holds its charts as data, with the script that draws them", {
  settings <- layered_settings(numOfSimulations = 2000)
  file <- tempfile(fileext = ".html")
  on.exit(unlink(file), add = TRUE)
  expect_no_warning(write_simulation_report(file, settings, do.call(simulate_function, settings)))
  html <- paste(readLines(file, warn = FALSE, encoding = "UTF-8"), collapse = "\n")
  #the comparison by return period, claims per period, the histogram, return periods and the
  #cumulative distribution
  expect_identical(lengths(regmatches(html, gregexpr("class=\"ichart\"", html, fixed = TRUE))), 5L)
  #the script that draws them
  expect_match(html, "ichart-plot", fixed = TRUE)
  expect_match(html, "\"xfmt\":{\"type\":\"rp\"}", fixed = TRUE)
  expect_match(html, "\"name\":\"1 in 200 (99.5%)\"", fixed = TRUE)
  expect_false(grepl("<img", html, fixed = TRUE))
  expect_false(grepl("data:image/png", html, fixed = TRUE))
})

test_that("each simulator chart spec has the axes and data the script draws", {
  q <- function(x, p) stats::quantile(x, p, names = FALSE)
  layer_types <- function(spec) vapply(spec$layers, `[[`, "", "type")
  rp <- sim_report_return_period_spec(list(Gross = list(values = c(1:1000), col = "grey", lty = 2, lwd = 2, digits = 0)),
                                      "Loss", 100, q)
  expect_true(rp$xlog)
  expect_identical(rp$xmax, 100)
  #below 1 in 200, no marker at it
  expect_identical(layer_types(rp), "line")
  expect_length(rp$layers[[1]]$y, 300)
  expect_identical(rp$layers[[1]]$dash, "6 4")
  expect_identical(rp$layers[[1]]$color, sim_report_colours$grey)
  rp <- sim_report_return_period_spec(list(T = list(values = c(1:5000), col = "blue", lty = 1, lwd = 2)), "Loss", 500, q)
  expect_identical(layer_types(rp), c("vline", "line"))
  expect_identical(rp$legend[[2]]$name, "1 in 200 (99.5%)")
  #infinite losses everywhere: the axes and a message
  inf <- sim_report_return_period_spec(list(T = list(values = rep(Inf, 100), col = "blue", lty = 1, lwd = 2)), "Loss", 10, q)
  expect_match(inf$message, "infinite")

  hist <- sim_report_histogram_spec(c(1, 2, 2, 3), 2, Inf, "Total", function(x) format(x), 0, 4)
  bars <- hist$layers[[1]]
  expect_identical(bars$type, "rects")
  expect_identical(sum(bars$y1), 4L)
  expect_identical(bars$total, 4)
  #an infinite VaR has no place on the axis but stays in the legend
  expect_identical(layer_types(hist), c("rects", "vline"))
  expect_match(hist$legend[[2]]$name, "VaR 99.5%")
  expect_match(sim_report_histogram_spec(numeric(0), NA, NA, "Total", format, 0, 0)$message, "infinite")

  counts <- sim_report_counts_spec(c(0, 1, 1, 2, 9), q)
  expect_identical(counts$layers[[1]]$labels[1:2], I(c("0 claims", "1 claim")))
  expect_equal(sum(counts$layers[[1]]$y1), 5)
  set.seed(1)
  many <- sim_report_counts_spec(stats::rpois(2000, 400), q)
  expect_match(many$layers[[1]]$labels[1], "^[0-9,]+ (to [0-9,]+ )?claims$")

  #a heavy tail ends the charts a fifth beyond VaR 99.5%, or beyond the mean where it is larger still
  expect_identical(sim_report_chart_end(c(1, 1e6), 100, c(20, 100)), 120)
  expect_identical(sim_report_chart_end(c(1, 1e6), 100, c(2000, 100)), 2400)
  expect_identical(sim_report_chart_end(c(1, 200), 100, c(20, 100)), Inf)
  ends <- sim_report_histogram_spec(c(1, 2, 3, 1000), 2, 3, "Total", format, 0, 4, end = 4)
  expect_equal(sum(ends$layers[[1]]$y1), 3)
  expect_lte(ends$xmax, 4)
  cdf <- sim_report_cdf_spec(c(0, 0, 5, 1000), 5, "Ceded", function(x, p) quantile(x, p, names = FALSE), format, 0, end = 10)
  expect_equal(cdf$xmax, 10)
  expect_equal(max(cdf$layers[[2]]$x), 10)

  cdf <- sim_report_cdf_spec(c(0, 0, 5, 10), 10, "Ceded", q, format, 0)
  expect_identical(layer_types(cdf), c("vline", "line"))
  expect_true(cdf$layers[[2]]$step)
  expect_identical(cdf$ymax, 1)
  expect_identical(cdf$yfmt$type, "pct")
})

test_that("the summary statistics and the percentiles give whole amounts in the headline style", {
  settings <- base_settings(numOfSimulations = 2000)
  file <- tempfile(fileext = ".html")
  on.exit(unlink(file), add = TRUE)
  write_simulation_report(file, settings, do.call(simulate_function, settings))
  html <- paste(readLines(file, warn = FALSE, encoding = "UTF-8"), collapse = "\n")
  stats <- regmatches(html, regexpr("<section id=\"statistics\">.*?Simulation accuracy", html))
  cells <- regmatches(stats, gregexpr("<td class=\"num\">[^<]*</td>", stats))[[1]]
  amounts <- gsub("<[^>]+>", "", cells)
  #the amounts in thousands (not the coefficient of variation or the count of simulations)
  amounts <- amounts[grepl("^[0-9]{1,3}(,[0-9]{3})+([.][0-9]+)?$", amounts) & amounts != "2,000"]
  expect_gt(length(amounts), 10)
  #the totals run to thousands, so no amount has decimals
  expect_false(any(grepl(".", amounts, fixed = TRUE)))
})

test_that("the reports fill the window", {
  css <- netsimr_css("report")
  layout <- regmatches(css, regexpr("[.]report-layout \\{[^}]*\\}", css))
  expect_false(grepl("max-width", layout, fixed = TRUE))
})

test_that("every legend entry of the simulator's charts names the layers it hides and highlights", {
  #the dashed markers (the mean, the VaR, 1 in 200) used to have no name, so their legend entries
  #could not hide them
  settings <- layered_settings(numOfSimulations = 2000)
  file <- tempfile(fileext = ".html")
  on.exit(unlink(file), add = TRUE)
  write_simulation_report(file, settings, do.call(simulate_function, settings))
  html <- paste(readLines(file, warn = FALSE, encoding = "UTF-8"), collapse = "\n")
  specs <- regmatches(html, gregexpr("<script type=\"application/json\">.*?</script>", html, perl = TRUE))[[1]]
  specs <- lapply(sub("</script>$", "", sub("^<script type=\"application/json\">", "", specs)), function(s) {
    jsonlite::fromJSON(gsub("\u003c", "<", s, fixed = TRUE), simplifyVector = FALSE)
  })
  entry <- function(x) if (!is.null(x$key)) x$key else if (!is.null(x$name)) x$name else ""
  entries <- 0
  for (spec in specs) {
    keys <- vapply(spec$layers, entry, "")
    for (l in spec$legend) {
      expect_true(l$name %in% keys, label = paste(spec$ylabel, l$name))
      entries <- entries + 1
    }
  }
  expect_gt(entries, 5)
  #and the Compare tab's
  runs <- lapply(1:2, function(id) {
    s <- base_settings(numOfSimulations = 2500, seedValue = id)
    sim_tab_compare_entry(list(id = id, settings = s, data = do.call(simulate_function, s), finished = Sys.time()))
  })
  compare <- sim_tab_return_period_spec(runs, c("Run 1", "Run 2"))
  keys <- vapply(compare$layers, entry, "")
  expect_true(all(vapply(compare$legend, `[[`, "", "name") %in% keys))
})
