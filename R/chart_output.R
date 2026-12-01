##############
#Interactive charts of the tools
##############

# The reports' charts (R/report_charts.R) in a tool's page: the server sends a chart's spec, and
# the page draws it as SVG with the script and styles of the reports (inst/js/charts.js,
# inst/css/charts.css), in the colours of the page's theme and with the values under the
# pointer. The spec holds the colours of both themes, so switching the theme redraws the chart
# in the page without asking the server.

#' Output of an interactive chart in a tool's page
#'
#' The page's copy of the chart script and its styles comes with the first chart output.
#' @param id The output's id.
#' @param alt A description of the chart for screen readers, unless the chart's spec has
#'   its own (as netsimr_chart() gives it).
#' @param height The height of the plot in pixels at full width, in place of the spec's: a
#'   page sets the size of its charts.
#' @return A tag list.
#' @noRd
netsimr_chart_output <- function(id, alt = NULL, height = NULL) {
  tagList(
    shiny::singleton(tags$head(
      tags$style(HTML(netsimr_css("charts"))),
      tags$script(HTML(netsimr_charts_js()))
    )),
    div(id = id, class = "netsimr-chart", `data-alt` = alt, `data-height` = height)
  )
}

#' Render function of an interactive chart
#'
#' @param expr An expression that returns the chart's spec (see R/report_charts.R), or NULL to
#'   draw nothing; validate() and req() work as in the other render functions.
#' @param env The environment to evaluate `expr` in.
#' @param quoted Whether `expr` is already quoted.
#' @return A render function for netsimr_chart_output().
#' @noRd
netsimr_render_chart <- function(expr, env = parent.frame(), quoted = FALSE) {
  if (!quoted) expr <- substitute(expr)
  func <- shiny::exprToFunction(expr, env, quoted = TRUE)
  shiny::createRenderFunction(
    func,
    function(value, session, name, ...) if (!is.null(value)) netsimr_json(value),
    netsimr_chart_output
  )
}
