##############
#Interactive charts of the reports and the tools
##############

# A chart that the page draws itself (inst/js/charts.js), in a report or a tool (see
# netsimr_chart_output(), R/chart_output.R), as SVG in the colours of its theme, showing the
# values under the pointer. The chart is a list (its spec) written into the page as JSON:
#   height      the height in pixels at full width
#   xmin, xmax, ymin, ymax, xlog   the ranges the plot covers
#   xticks, yticks   list(at = , labels = ); y2ticks a secondary axis on the right, at
#               positions on the left axis, with y2label its title
#   xcats       category labels at 1, 2, ..., for an x axis of categories
#   xgrid       whether to draw vertical grid lines at the x ticks
#   xlabel, ylabel   the axis titles
#   xfmt, yfmt  how the tooltip writes values: list(type = "amount", digits = ), "pct",
#               "count", "num" (as many digits as the value needs) or "rp" (a return period,
#               "1 in 200 (99.5%)")
#   xname, yname     the names the tooltip gives the x value and a single line's values
#   legend      list(name, color, type = "line", "bar", "marker" or "point", dash, shape)
#   layers      drawn in order, each a list with a type:
#                 line    x, y, name, color, width, dash, step, markers, msize, digits
#                 points  x, y, name, color, shape ("dot", "ring", "up", "down"), size,
#                         values (what the tooltip shows for y), labels
#                 rects   x0, x1, y0, y1, name, color, border, border_auto, values, labels, total,
#                         fmt (the format of the values, when not yfmt)
#                 hline, vline   at, color, width, dash
#               with tip = FALSE to leave a layer out of the tooltip
#   message     text shown in the middle of the chart (e.g. nothing to draw)
# A colour is "#rrggbb" (or with an alpha, "#rrggbbaa"), or list(l = , d = ): its light and dark
# theme colours. Vectors that must stay arrays when they have one value are wrapped in I().
# The tools' charts (netsimr_chart_model(), R/chart_model.R) become specs with
# netsimr_chart_spec(); the simulator's report builds its own (R/simulator_report.R).

# A string as JSON. Every "<" is escaped, so no text can close the script that holds it.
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
    # (a cell of a workbook may hold other control characters, which JSON does not take)
    if (grepl("[\001-\037]", one)) one <- gsub("[\001-\037]", " ", one)
    paste0("\"", one, "\"")
  }, character(1), USE.NAMES = FALSE)
}

# An R value as JSON: named lists as objects, other lists and vectors of other than one value
# (or wrapped in I()) as arrays; numbers with 12 significant digits, and infinite or missing
# values as null, which the charts leave out. NULL entries of a list are left out.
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

# The dash pattern of a line type (2 dashed, 3 dotted), or NULL for a solid line.
netsimr_dash_pattern <- function(lty) {
  if (is.null(lty) || identical(as.numeric(lty), 1)) return(NULL)
  if (identical(as.numeric(lty), 3)) "2 3" else "6 4"
}

# The shape of a marker symbol (pch): a ring (1), triangles up (2) and down (6), or a dot.
netsimr_marker_shape <- function(pch) {
  if (is.null(pch)) return("dot")
  switch(as.character(pch), "1" = "ring", "2" = "up", "6" = "down", "dot")
}

#' The spec of a report chart from a chart of the tools
#'
#' @param light,dark The chart (netsimr_chart_model()) built for the light and the dark theme:
#'   the same chart, whose colours differ. Its data, axes and names come from `light`.
#' @param height The height of the chart in pixels at full width.
#' @return The spec that netsimr_report_ichart() writes into the page.
#' @noRd
netsimr_chart_spec <- function(light, dark, height = 380) {
  same_shape <- length(light$layers) == length(dark$layers) && length(light$legend) == length(dark$legend) &&
    identical(vapply(light$layers, `[[`, "", "type"), vapply(dark$layers, `[[`, "", "type"))
  if (!same_shape) stop("the chart's light and dark versions differ in more than their colours", call. = FALSE)
  theme <- list(l = netsimr_plot_colours(FALSE), d = netsimr_plot_colours(TRUE))
  colour <- function(l, d) {
    if (is.null(l) || is.na(l[1])) return(NULL)
    l <- netsimr_series_colour(l, theme$l)
    d <- netsimr_series_colour(d, theme$d)
    if (identical(l, d)) l else list(l = l, d = d)
  }
  each <- function(x, n) I(rep_len(as.numeric(x), n))
  layer_spec <- function(a, b) {
    common <- list(type = a$type, name = a$name, key = if (!identical(a$key, a$name)) a$key,
                   color = colour(a$colour, b$colour), tip = a$tip)
    extra <- switch(
      a$type,
      line = list(x = I(a$x), y = I(a$y), width = a$lwd, dash = netsimr_dash_pattern(a$lty), step = a$step,
                  markers = a$markers, msize = a$marker_size),
      points = list(x = I(a$x), y = I(a$y), shape = netsimr_marker_shape(a$pch), size = a$size,
                    values = if (!is.null(a$values)) I(a$values),
                    labels = if (!is.null(a$labels)) I(as.character(a$labels))),
      rects = {
        n <- max(length(a$x0), length(a$x1), length(a$y0), length(a$y1))
        list(x0 = each(a$x0, n), x1 = each(a$x1, n), y0 = each(a$y0, n), y1 = each(a$y1, n),
             border = colour(a$border, b$border), border_auto = a$border_auto,
             values = if (!is.null(a$values)) I(a$values),
             labels = if (!is.null(a$labels)) I(as.character(a$labels)), total = a$total, fmt = a$format)
      },
      list(at = I(a$at), width = a$lwd, dash = netsimr_dash_pattern(a$lty))
    )
    c(common, extra)
  }
  legend_spec <- function(a, b) {
    list(name = a$label, color = colour(a$colour, b$colour), type = a$type, dash = netsimr_dash_pattern(a$lty),
         shape = netsimr_marker_shape(a$pch))
  }

  categories <- !is.null(light$x_labels)
  x_range <- if (categories) light$xlim else netsimr_x_range(light$xlim, light$x_log)
  x_at <- if (!categories) netsimr_x_ticks(x_range, light$x_log)
  y_at <- netsimr_y_ticks(light$ylim)
  y2 <- light$y2
  y2_at <- if (!is.null(y2)) netsimr_y_ticks(y2$lim, n = 5)
  y_format <- if (!is.null(light$y_format)) {
    light$y_format
  } else if (light$y_percent) {
    list(type = "pct", digits = 1)
  } else {
    list(type = "num")
  }
  list(
    height = height,
    xmin = x_range[1], xmax = x_range[2], ymin = light$ylim[1], ymax = light$ylim[2], xlog = light$x_log,
    xticks = if (!categories) list(at = I(x_at), labels = I(netsimr_axis_labels(x_at, isTRUE(light$x_percent)))),
    xcats = if (categories) I(as.character(light$x_labels)),
    xgrid = !categories,
    yticks = list(at = I(y_at), labels = I(netsimr_axis_labels(y_at, light$y_percent))),
    y2ticks = if (!is.null(y2)) list(at = I(netsimr_to_y2(y2_at, light$ylim, y2$lim)), labels = I(netsimr_axis_labels(y2_at))),
    y2label = y2$title,
    xlabel = light$x_title, ylabel = light$y_title,
    #the tooltip names an x value with the axis title ("Claim size 25,000"); a category is its own name
    xname = if (!categories) light$x_title,
    xfmt = if (!is.null(light$x_format)) {
      light$x_format
    } else if (isTRUE(light$x_percent)) {
      list(type = "pct", digits = 1)
    } else {
      list(type = "num")
    },
    yfmt = y_format,
    legend = unname(Map(legend_spec, light$legend, dark$legend)),
    layers = unname(Map(layer_spec, light$layers, dark$layers))
  )
}

# The card of an interactive chart: `spec` is a function that returns the chart's spec (see
# above). A chart whose spec fails shows the error in its place and warns, once, so the rest of
# the report is still written.
netsimr_report_ichart <- function(spec, alt, title = NULL, note = NULL) {
  spec <- tryCatch(spec(), error = function(e) {
    warning("A chart of the report could not be drawn: ", conditionMessage(e), call. = FALSE)
    list(message = conditionMessage(e))
  })
  div(class = "chart-card",
      if (!is.null(title)) tags$h3(title),
      if (!is.null(note)) tags$p(class = "chart-note", note),
      div(class = "ichart", role = "group", `aria-label` = alt,
          tags$script(type = "application/json", HTML(netsimr_json(spec)))))
}

# The spec of a chart function of the tools, for the reports and the tools' pages alike:
# `draw(dark)` returns the chart (netsimr_chart_model()) in the colours of a theme, and the spec
# keeps the colours of both, so the page switches theme without asking for the chart again.
# `height` is the chart's height in pixels at full width. The errors of `draw()`, such as
# validate()'s, are passed on.
netsimr_chart_spec_of <- function(draw, height = 380) {
  # the chart functions draw nothing, but may measure text: a null device keeps that off any
  # device that is open
  grDevices::pdf(NULL)
  on.exit(grDevices::dev.off(), add = TRUE)
  charts <- lapply(c(FALSE, TRUE), draw)
  if (!all(vapply(charts, inherits, logical(1), "netsimr_chart"))) {
    stop("the chart function did not return a chart", call. = FALSE)
  }
  netsimr_chart_spec(charts[[1]], charts[[2]], height = height)
}

# A chart of a report from a chart function of the tools (see netsimr_chart_spec_of()).
# `height` is in inches, as the reports' charts were sized, and becomes the chart's height in
# pixels at full width.
netsimr_report_chart <- function(draw, alt, title = NULL, note = NULL, height = 4.2) {
  netsimr_report_ichart(function() netsimr_chart_spec_of(draw, height = round(90 * height)), alt,
                        title = title, note = note)
}

# The script that draws the interactive charts.
netsimr_charts_js <- function() netsimr_js("charts")
