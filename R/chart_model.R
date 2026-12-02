##############
#Charts as data
##############

# A chart of the tools is a description, not a drawing: its axes and its layers (lines,
# points, rectangles and reference lines), built by the tools' chart functions with the
# constructors below. Two renderers draw it:
#   - netsimr_chart_spec() (R/report_charts.R) turns it into the data the tools' pages and the
#     reports draw in the page as SVG, with the values under the pointer;
#   - print() draws it in R with base graphics, with netsimr_plot_frame().
# A chart function takes `dark` and resolves its colours for that theme; the pages and the
# reports build the light and the dark chart and keep both colours.

#' A chart of the tools
#'
#' @param xlim,ylim The ranges the axes cover (an x axis of categories covers c(0.4, n + 0.6)).
#' @param x_title,y_title The axis titles.
#' @param layers Layers, from netsimr_layer_line(), netsimr_layer_points(),
#'   netsimr_layer_rects(), netsimr_layer_hline() and netsimr_layer_vline(), drawn in order.
#' @param legend Legend entries: lists with a label, a colour and a type ("line", "point",
#'   "marker" or "bar"), and optionally lty and pch.
#' @param dark Whether the colours are those of the dark theme.
#' @param x_log Whether the x axis is logarithmic.
#' @param x_labels Category labels at 1, 2, ..., for an x axis of categories.
#' @param x_percent,y_percent Whether the x or the y axis shows shares as percentages.
#' @param y2 A secondary axis on the right: a list with lim and title.
#' @param x_format,y_format How the tooltips write x and y values: NULL for the default (a
#'   number, or a percentage on a percent axis), or a list such as
#'   list(type = "amount", digits = 0), list(type = "pct", digits = 1) or list(type = "count").
#' @return A list of class netsimr_chart.
#' @noRd
netsimr_chart_model <- function(xlim, ylim, x_title, y_title, layers = list(), legend = NULL, dark = FALSE,
                                x_log = FALSE, x_labels = NULL, y_percent = FALSE, y2 = NULL,
                                x_format = NULL, y_format = NULL, x_percent = FALSE) {
  structure(list(xlim = xlim, ylim = ylim, x_title = x_title, y_title = y_title,
                 layers = Filter(Negate(is.null), layers), legend = legend, dark = isTRUE(dark),
                 x_log = isTRUE(x_log), x_labels = x_labels, x_percent = isTRUE(x_percent),
                 y_percent = isTRUE(y_percent), y2 = y2, x_format = x_format, y_format = y_format),
            class = "netsimr_chart")
}

# The layers of a chart. `colour` is a colour, or the name of a colour of the theme
# (netsimr_plot_colours(), e.g. "muted" or "bar"); `name` is what the tooltip calls the layer;
# `key` names the legend entry it belongs to, which highlights it, and hides or shows it, in
# the page (by default its name: the lines of a chart named by origin belong to "Observed");
# `tip = FALSE` leaves it out of the tooltip.

# A line through the points (x, y); NA breaks it. `step` draws a step line (an empirical cdf),
# `markers` a dot at each point (the lines of a chart by category).
netsimr_layer_line <- function(x, y, colour, name = NULL, lwd = 2, lty = 1, step = FALSE, markers = FALSE,
                               marker_size = 0.95, tip = TRUE, key = name) {
  list(type = "line", x = as.numeric(x), y = as.numeric(y), colour = colour, name = name, lwd = lwd, lty = lty,
       step = isTRUE(step), markers = isTRUE(markers), marker_size = marker_size, tip = isTRUE(tip), key = key)
}

# Markers at the points (x, y), of symbol `pch` (19 a dot, 1 a ring, 2 and 6 triangles up and
# down). `edge` draws them over the edge of the plot, which would otherwise cut them in half;
# `values` are what the tooltip shows for y, when the markers stand in for values beyond the
# axis, and `labels` name each point in it.
netsimr_layer_points <- function(x, y, colour, name = NULL, pch = 19, size = 0.85, lwd = 1.5, edge = FALSE,
                                 values = NULL, labels = NULL, tip = TRUE, key = name) {
  list(type = "points", x = as.numeric(x), y = as.numeric(y), colour = colour, name = name, pch = pch, size = size,
       lwd = lwd, edge = isTRUE(edge), values = values, labels = labels, tip = isTRUE(tip), key = key)
}

# Rectangles from (x0, y0) to (x1, y1): bars, the bins of a histogram, a band. `colour` fills
# them (NA for none); `border` outlines them, only while they are wide enough to need it when
# `border_auto`. `values` are what the tooltip shows (the rectangles' heights by default), in
# `format` when not the y axis's (bars on a secondary axis), and `labels` name each rectangle
# in it (a histogram's bins are named by their range); with a `total`, it also gives each
# value's share of it.
netsimr_layer_rects <- function(x0, x1, y0, y1, colour, name = NULL, border = NA, border_auto = TRUE, lwd = 1,
                                values = NULL, labels = NULL, total = NULL, format = NULL, tip = TRUE, key = name) {
  list(type = "rects", x0 = as.numeric(x0), x1 = as.numeric(x1), y0 = as.numeric(y0), y1 = as.numeric(y1),
       colour = colour, name = name, border = border, border_auto = isTRUE(border_auto), lwd = lwd,
       values = values, labels = labels, total = total, format = format, tip = isTRUE(tip), key = key)
}

# Reference lines across the plot, at the y values `at` or the x values `at`.
netsimr_layer_hline <- function(at, colour, lty = 2, lwd = 1.2, key = NULL) {
  list(type = "hline", at = as.numeric(at), colour = colour, lty = lty, lwd = lwd, tip = FALSE, key = key)
}
netsimr_layer_vline <- function(at, colour, lty = 2, lwd = 1.2, key = NULL) {
  list(type = "vline", at = as.numeric(at), colour = colour, lty = lty, lwd = lwd, tip = FALSE, key = key)
}

# Draws a layer with base graphics on a chart opened by netsimr_plot_frame(), whose theme
# colours are `colours`.
netsimr_draw_layer <- function(layer, colours) {
  colour <- if (is.na(layer$colour[1])) NA else netsimr_series_colour(layer$colour, colours)
  switch(
    layer$type,
    line = {
      graphics::lines(layer$x, layer$y, type = if (layer$step) "s" else "l", col = colour, lwd = layer$lwd, lty = layer$lty)
      if (layer$markers) graphics::points(layer$x, layer$y, pch = 19, cex = layer$marker_size, col = colour)
    },
    points = graphics::points(layer$x, layer$y, pch = layer$pch, col = colour, cex = layer$size, lwd = layer$lwd,
                              xpd = if (layer$edge) NA else FALSE),
    rects = {
      border <- if (is.na(layer$border[1])) NA else netsimr_series_colour(layer$border, colours)
      # a border separates bars while they are wide enough
      if (layer$border_auto && !is.na(border[1]) && graphics::par("pin")[1] / max(1, length(layer$x0)) <= 0.06) border <- NA
      graphics::rect(layer$x0, layer$y0, layer$x1, layer$y1, col = colour, border = border, lwd = layer$lwd)
    },
    hline = graphics::abline(h = layer$at, col = colour, lty = layer$lty, lwd = layer$lwd),
    vline = graphics::abline(v = layer$at, col = colour, lty = layer$lty, lwd = layer$lwd)
  )
  invisible(NULL)
}

#' Draw a chart of the tools
#'
#' Draws the chart on the current graphics device, with base graphics, to look at a chart of
#' the tools in R (the pages and the reports draw it themselves, R/chart_output.R).
#' @param x A chart, from netsimr_chart_model().
#' @param ... Not used.
#' @return The chart, invisibly.
#' @export
#' @keywords internal
print.netsimr_chart <- function(x, ...) {
  colours <- netsimr_plot_frame(x$xlim, x$ylim, x$x_title, x$y_title, x$dark, x$x_log, x$legend,
                                x$x_labels, x$y_percent, x$y2, isTRUE(x$x_percent))
  for (layer in x$layers) netsimr_draw_layer(layer, colours)
  invisible(x)
}

#' @rdname print.netsimr_chart
#' @export
plot.netsimr_chart <- function(x, ...) print(x, ...)
