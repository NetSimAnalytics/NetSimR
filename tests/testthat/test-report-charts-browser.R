#the reports' chart script (inst/js/report-charts.js) in headless Chrome: it draws every chart,
#shows the values under the pointer and redraws in the theme the page switches to

test_that("the page draws every chart of a report and shows the values under the pointer", {
  skip_if_no_app_browser()
  cl <- chain_ladder(raa_triangle, tail = "exponential")
  file <- tempfile(fileext = ".html")
  on.exit(unlink(file), add = TRUE)
  charts <- tagList(
    netsimr_report_chart(function(dark) rsv_development_chart(cl, dark), "Development", title = "Development"),
    netsimr_report_chart(function(dark) rsv_link_ratio_chart(cl, dark), "Link ratios", title = "Link ratios"),
    netsimr_report_chart(function(dark) netsimr_histogram_chart(0:4, c(1, 3, 2, 1), "Size", "Claims", dark), "Sizes",
                         title = "Sizes"),
    netsimr_report_chart(function(dark) {
      netsimr_line_chart(list(list(name = "Share", x = c(10, 100, 1000), y = c(0.2, 0.5, 0.9), colour = "muted")), "Size", "Share",
                         dark, x_log = TRUE)
    }, "Shares", title = "Shares")
  )
  netsimr_write_report(file, "Chart Test", "NetSimR", list(list(id = "charts", title = "Charts", content = charts)))

  session <- chromote::ChromoteSession$new(width = 1200, height = 900)
  on.exit(session$close(), add = TRUE)
  loaded <- session$Page$loadEventFired(wait_ = FALSE)
  session$Page$navigate(paste0("file:///", normalizePath(file, winslash = "/")), wait_ = FALSE)
  session$wait_for(loaded)
  js <- function(code) session$Runtime$evaluate(code, returnByValue = TRUE, awaitPromise = TRUE)$result$value
  #hovers the middle of the n-th chart (from 0) and returns its tooltip's text
  hover <- function(n, at = 0.5) {
    js(sprintf("(function () {
      var card = document.querySelectorAll('.chart-card')[%d];
      var hit = card.querySelector('rect[style*=\"crosshair\"]');
      var r = hit.getBoundingClientRect();
      hit.dispatchEvent(new PointerEvent('pointermove', {clientX: r.left + r.width * %f, clientY: r.top + r.height / 2, bubbles: true}));
      var tip = card.querySelector('.ichart-tip');
      return tip.style.display === 'block' ? tip.innerText : '';
    })()", n, at))
  }

  expect_equal(js("document.querySelectorAll('.ichart-plot > svg').length"), 4)
  #categories: the development period, with each origin's claims
  development <- hover(0, 0.55)
  expect_match(development, rownames(raa_triangle)[1], fixed = TRUE)
  expect_match(development, colnames(raa_triangle)[ncol(raa_triangle) %/% 2 + 1], fixed = TRUE)
  #the link ratios: the selected factor at the development factor under the pointer
  #(or, when a ratio's marker is under the pointer, that ratio)
  expect_match(hover(1), "Selected factor|Link ratio")
  #a histogram: the bin under the pointer, with its count
  expect_match(hover(2, 0.4), "1 to 2\\s+Claims\\s+3")
  #a log axis: the nearest point of the line
  expect_match(hover(3, 0.5), "Size 100\\s+Share\\s+0.5")
  #the legend is drawn, and switching the theme redraws the charts in the other theme's colours
  expect_match(js("document.querySelectorAll('.ichart-legend')[0].innerText"), "Observed", fixed = TRUE)
  fill <- "document.querySelectorAll('.chart-card')[2].querySelector('.ichart-plot svg rect[style*=\"fill:#\"]').getAttribute('style')"
  light <- js(fill)
  #(the page redraws when it sees the change, after the script that makes it)
  js("var root = document.documentElement;
      root.setAttribute('data-theme', root.getAttribute('data-theme') === 'dark' ? 'light' : 'dark');
      new Promise(function (r) { setTimeout(r, 100); })")
  expect_false(identical(js(fill), light))
})
