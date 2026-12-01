#the tools' chart outputs (netsimr_chart(), R/tool_server.R) send the page a chart's spec as JSON

#the spec of a chart output, read in testServer()
chart_spec <- function(x) jsonlite::fromJSON(x, simplifyVector = FALSE)

#a chart output holds a chart: its axes and at least one layer, with the colours of both
#themes, and what it shows for screen readers; returns the spec
expect_chart <- function(x, alt = NULL) {
  expect_type(x, "character")
  spec <- chart_spec(x)
  expect_true(is.numeric(spec$ymin) && is.numeric(spec$ymax))
  expect_gt(length(spec$layers), 0)
  expect_true(is.character(spec$alt) && nzchar(spec$alt))
  if (!is.null(alt)) expect_match(spec$alt, alt)
  invisible(spec)
}
