##############
#Interactive charts of the reports
##############

# A chart of a report that the page draws itself (inst/js/report-charts.js), as SVG in the
# colours of its theme, showing the values under the pointer. The chart is a list (its spec)
# written into the page as JSON:
#   kind        "line" or "bars"
#   height      the height in pixels at full width
#   xmin, xmax, ymin, ymax, xlog
#   xticks, yticks   list(at = , labels = )
#   xlabel, ylabel   the axis titles
#   xfmt, yfmt  how the tooltip writes values: list(type = "amount", digits = ), "pct",
#               "count" or "rp" (a return period, "1 in 200 (99.5%)")
#   xname, yname     the names the tooltip gives the x value and a single series' values
#   x           the x values the series share
#   series      list(name, color, dash, width, step, x, y, digits, nokey)
#   bars        list(x0, x1, y, labels, total, color)
#   vlines      list(x, name, color, dash)
#   message     text shown in the middle of the chart (e.g. nothing to draw)
# Colours are names of the theme's chart colours: blue, navy, red or grey. Vectors that must
# stay arrays when they have one value are wrapped in I().

# A string as JSON. "<" is written as < so no text can close the script that holds it.
netsimr_json_string <- function(x) {
  vapply(x, function(one) {
    if (is.na(one)) return("null")
    one <- enc2utf8(one)
    one <- gsub("\\", "\\\\", one, fixed = TRUE)
    one <- gsub("\"", "\\\"", one, fixed = TRUE)
    one <- gsub("\n", "\\n", one, fixed = TRUE)
    one <- gsub("\r", "\\r", one, fixed = TRUE)
    one <- gsub("\t", "\\t", one, fixed = TRUE)
    one <- gsub("<", "\\u003c", one, fixed = TRUE)
    paste0("\"", one, "\"")
  }, character(1), USE.NAMES = FALSE)
}

# An R value as JSON: named lists as objects, other lists and vectors of other than one value
# (or wrapped in I()) as arrays; numbers with 12 significant digits, and infinite or missing
# values as null, which the charts leave out.
netsimr_json <- function(x) {
  if (is.null(x)) return("null")
  if (is.list(x)) {
    x <- x[!vapply(x, is.null, logical(1))]
    if (length(x) && !is.null(names(x))) {
      parts <- vapply(names(x), function(k) paste0(netsimr_json_string(k), ":", netsimr_json(x[[k]])), character(1))
      return(paste0("{", paste(parts, collapse = ","), "}"))
    }
    return(paste0("[", paste(vapply(x, netsimr_json, character(1)), collapse = ","), "]"))
  }
  array <- inherits(x, "AsIs") || length(x) != 1
  values <- if (is.character(x) || is.factor(x)) {
    netsimr_json_string(as.character(x))
  } else if (is.logical(x)) {
    ifelse(is.na(x), "null", ifelse(x, "true", "false"))
  } else {
    x <- as.numeric(x)
    ifelse(is.finite(x), sprintf("%.12g", x), "null")
  }
  if (array) paste0("[", paste(values, collapse = ","), "]") else values
}

# The card of an interactive chart: `spec` is a function that returns the chart's spec (see
# above). A chart whose spec fails shows the error in its place and warns, once, as
# netsimr_report_chart() does, so the rest of the report is still written.
netsimr_report_ichart <- function(spec, alt, title = NULL, note = NULL) {
  spec <- tryCatch(spec(), error = function(e) {
    warning("A chart of the report could not be drawn: ", conditionMessage(e), call. = FALSE)
    list(message = conditionMessage(e))
  })
  div(class = "chart-card",
      if (!is.null(title)) tags$h3(title),
      if (!is.null(note)) tags$p(class = "chart-note", note),
      div(class = "ichart", role = "img", `aria-label` = alt,
          tags$script(type = "application/json", HTML(netsimr_json(spec)))))
}

# The script that draws the interactive charts, from inst/js.
netsimr_report_charts_js <- function() {
  file <- system.file("js", "report-charts.js", package = "NetSimR")
  if (!nzchar(file)) stop("The chart script of NetSimR is missing: reinstall the package.", call. = FALSE)
  paste(readLines(file, encoding = "UTF-8", warn = FALSE), collapse = "\n")
}
