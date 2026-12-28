#shiny modules for the Report and Compare tabs of the claims simulator
#
#both modules read the latest run from a reactive (last_run) that holds NULL until the
#first successful run and then list(id, settings, data, finished)

# ---------------------------------------------------------------- helpers

#' Empty-state card used by the Report and Compare tabs
#'
#' @param icon_name Font Awesome icon name.
#' @param title Short title.
#' @param text Explanation shown under the title.
#' @param ... Optional buttons shown under the text.
#' @noRd
sim_tab_empty_state <- function(icon_name, title, text, ...) {
  bslib::card(
    class = "sim-empty-card",
    bslib::card_body(
      div(class = "sim-empty-icon", icon(icon_name)),
      div(class = "sim-empty-title", title),
      p(class = "sim-empty-text", text),
      ...
    )
  )
}

#' Button that opens the Claims Simulator tab
#'
#' Clicks the navbar link in the browser, so it works from any module.
#' @noRd
sim_tab_open_simulator_button <- function() {
  tags$button(
    type = "button",
    class = "btn btn-primary",
    onclick = "var l = document.querySelector('.navbar a[data-value=\"simulator\"]'); if (l) l.click();",
    icon("play"), " Open the simulator"
  )
}

#' Format an amount with thousands separators
#'
#' @param x A number.
#' @param digits Decimal places; chosen from the size of \code{x} when NULL.
#' @return A string, or a dash when \code{x} is missing.
#' @noRd
sim_tab_fmt_amount <- function(x, digits = NULL) {
  if (is.null(x) || length(x) == 0 || is.na(x[1]) || !is.numeric(x)) return(intToUtf8(8212))
  if (is.null(digits)) digits <- display_digits(x[1])
  sim_fmt_amount(x[1], digits)
}

#' Show an infinite number as signed infinity
#'
#' Every figure of the compare tab shows an infinite value as "Inf" or "-Inf", as the
#' report does, and keeps the dash for values that are undefined (NaN) or missing.
#' @noRd
sim_tab_fmt_infinite <- function(x) if (x > 0) "Inf" else "-Inf"

#' Format a whole number with thousands separators
#' @noRd
sim_tab_fmt_int <- function(x) {
  if (is.null(x) || length(x) == 0 || is.na(x[1])) return(intToUtf8(8212))
  if (is.infinite(x[1])) return(sim_tab_fmt_infinite(x[1]))
  formatC(round(as.numeric(x[1])), format = "d", big.mark = ",")
}

#' Format a probability as a percentage
#' @noRd
sim_tab_fmt_pct <- function(p, digits = 1) {
  if (is.null(p) || length(p) == 0 || is.na(p[1])) return(intToUtf8(8212))
  p <- as.numeric(p[1])
  #small probabilities get an extra decimal so they do not round to zero
  if (is.finite(p) && p > 0 && p < 0.01 && digits < 2) digits <- 2
  sim_fmt_percent(p, digits)
}

#' Short description of a run's settings, e.g. for the compare tab
#'
#' @param s The list of \code{simulate_function} arguments.
#' @return A single string such as
#'   "Poisson (lamda = 5) / Log-Normal (mu = 8, sigma = 1.5), EEL Limited Layer 200,000 xs 50,000, AL none".
#' @noRd
sim_tab_describe_settings <- function(s) {
  fmt <- function(x) if (is_number(x)) sim_fmt_entered(x) else "?"
  #as the report writes them, without thousands separators
  fmt_param <- function(x) gsub(",", "", sim_fmt_entered(x, 4), fixed = TRUE)

  distr_text <- function(options, id, values) {
    known <- is.character(id) && length(id) == 1 && id %in% names(options)
    label <- if (known) options[[id]]@distr_label else if (is.character(id) && length(id) == 1) gsub("_", " ", id) else "?"
    values <- suppressWarnings(as.numeric(unlist(values)))
    if (length(values) == 0 || anyNA(values)) return(label)
    #labels such as "lambda (mean claims)" are shortened to their first word
    labels <- if (known) sub("\\s*\\(.*$", "", options[[id]]@param_labels) else NULL
    #in the order the app shows them (the Pareto's x_m before alpha)
    shown <- if (length(labels) == length(values)) {
      order <- param_display_positions(options[[id]])
      paste(labels[order], "=", fmt_param(values)[order])
    } else {
      fmt_param(values)
    }
    paste0(label, " (", paste(shown, collapse = ", "), ")")
  }

  structure_text <- function(kind, deductible, limit) {
    if (!is.character(kind) || length(kind) != 1 || kind == "No Reinsurance Structure") return("none")
    switch(
      kind,
      "Unlimited Layer" = paste("Unlimited Layer xs", fmt(deductible)),
      "Limited Layer" = paste("Limited Layer", fmt(limit), "xs", fmt(deductible)),
      "Exclude Layer" = paste("Exclude Layer", fmt(limit), "xs", fmt(deductible)),
      kind
    )
  }

  eel <- structure_text(s$reinsuranceStructureEEL, s$reinsurance_structure_eel_deductible_amount,
                        s$reinsurance_structure_eel_limit_amount)
  if (identical(s$reinsuranceStructureEEL, "Limited Layer") &&
      isTRUE(s$reinsuranceStructureLimitedReinstatements) &&
      is_number(s$reinsuranceStructureReinstatementLimit)) {
    eel <- paste0(eel, " (", fmt(s$reinsuranceStructureReinstatementLimit), " reinst.)")
    #the premium prices those reinstatements, and stays in the settings of other layers unused
    if (is_number(s$reinsurance_structure_eel_premium) && s$reinsurance_structure_eel_premium > 0) {
      rates <- or_default(s$reinsurance_structure_eel_reinstatement_rates, 1)
      eel <- paste0(eel, ", premium ", fmt(s$reinsurance_structure_eel_premium),
                    ", reinstated at ", paste0(signif(100 * rates, 6), "%", collapse = ", "))
    }
  }
  al <- structure_text(s$reinsuranceStructureAL, s$reinsurance_structure_al_deductible_amount,
                       s$reinsurance_structure_al_limit_amount)

  #only the Normal distribution can be truncated at zero; older settings lists lack the field
  severity <- distr_text(sev_dist_options, s$sevDistr, s$sev_params)
  if (isTRUE(s$sevTruncateAtZero) && identical(s$sevDistr, "Normal")) severity <- paste(severity, "truncated at zero")

  #each slice's threshold and alpha, so that runs of a tail sensitivity can be told apart
  slices <- if (isTRUE(s$paretoSlice) && is_number(s$pareto_slice_times)) {
    k <- as.integer(s$pareto_slice_times)
    alphas <- unlist(s$slice_pareto_alphas)
    thresholds <- unlist(s$slice_pareto_x_ms)
    each <- vapply(seq_len(k), function(j) {
      if (j <= length(thresholds) && j <= length(alphas) && is_number(thresholds[j]) && is_number(alphas[j])) {
        paste0(fmt(thresholds[j]), " ", intToUtf8(945), " ", fmt_param(alphas[j]))
      } else {
        "?"
      }
    }, character(1))
    paste0(if (k == 1) "Pareto slice " else "Pareto slices ", paste(each, collapse = "; "))
  }
  cap <- if (isTRUE(s$sevCapBinary)) paste("cap", fmt(s$sev_cap_amount))
  seed <- if (isTRUE(s$seedSetBinary) && is_number(s$seedValue)) paste("seed", fmt(s$seedValue))

  parts <- c(
    paste(distr_text(freq_dist_options, s$freqDistr, s$freq_params), "/", severity),
    slices, cap, paste("EEL", eel), paste("AL", al), seed
  )
  paste(parts, collapse = ", ")
}

#' Return periods at which the compare chart evaluates every run
#'
#' A fixed log-spaced grid, so curves of different runs line up point for point.
#' @noRd
sim_tab_return_period_grid <- exp(seq(log(2), log(1e6), length.out = 700))

#' Losses by return period for one run
#'
#' Uses the same quantile approach as the report: the loss at return period r is the
#' quantile of the totals at probability 1 - 1/r. Return periods stop at n/10, so at
#' least 10 simulations lie beyond each point. A run of 20 simulations or fewer has no
#' curve: its only return period would be 2, a single point that a line cannot show.
#' @param totals Numeric vector of simulated totals.
#' @param grid The return periods; the longest the run has is added.
#' @return A data frame with columns rp and value (empty, or with at least two rows).
#' @noRd
sim_tab_return_period_curve <- function(totals, grid = sim_tab_return_period_grid) {
  totals <- totals[!is.na(totals)]
  max_rp <- length(totals) / 10
  if (max_rp <= 2) return(data.frame(rp = numeric(0), value = numeric(0)))
  rps <- c(grid[grid < max_rp], max_rp)
  data.frame(rp = rps, value = stats::quantile(totals, 1 - 1 / rps, names = FALSE))
}

#' The return periods of the compare tab's Excel download
#' @noRd
sim_tab_return_periods <- c(2, 5, 10, 20, 25, 50, 100, 200, 250, 500, 1000, 2000, 5000, 10000, 100000)

#' The sheets of the compare tab's Excel download
#'
#' The figures are unrounded, for a chart or a check of the reader's own.
#' @param entries List of the compare entries included.
#' @param names Display names, one per entry.
#' @return A list of data frames: the runs, their metrics side by side, and their losses at the
#' return periods each has.
#' @noRd
sim_tab_compare_sheets <- function(entries, names) {
  names <- make.unique(names, sep = " ")
  labels <- c(n = "Simulations", undefined = "Undefined (NaN) totals", mean = "Mean", sd = "Standard deviation", median = "Median",
              var99 = "VaR 99%", var995 = "VaR 99.5%", tvar995 = "TVaR 99.5%", hit_prob = "Chance the layers are hit", loss_on_line = "Loss on line",
              upfront_premium = "Premium", reinstatement_premium = "Expected reinstatement premium", total_premium = "Expected total premium",
              loss_ratio = "Expected loss ratio")
  metrics <- lapply(entries, function(e) unname(vapply(e$metrics[names(labels)], as.numeric, numeric(1))))
  known <- Reduce(`|`, lapply(metrics, function(x) !is.na(x)))
  #each run stops at its own longest return period (at most a tenth of its simulations)
  periods <- sort(unique(unlist(lapply(entries, function(e) e$points$rp))))
  losses <- lapply(entries, function(e) e$points$value[match(periods, e$points$rp)])
  side_by_side <- function(first, columns) data.frame(c(first, stats::setNames(columns, names)), check.names = FALSE, stringsAsFactors = FALSE)
  list(
    Runs = data.frame(run = names, result = vapply(entries, function(e) e$modelled_label, character(1)),
                      settings = vapply(entries, function(e) e$description, character(1)), stringsAsFactors = FALSE),
    Metrics = side_by_side(list(metric = unname(labels)), metrics)[known, , drop = FALSE],
    `Return periods` = if (length(periods)) side_by_side(list(return_period = periods), losses)
  )
}

#' Everything the compare tab keeps for one run
#'
#' Metrics come from summarise_simulation; only the return-period curve is kept for the
#' chart, not the simulated totals, so six stored runs stay small.
#' @param run A last_run value: list(id, settings, data, finished).
#' @return A list with id, name, description, modelled_label, digits, metrics, the curve, and its
#' points at the return periods of the Excel download.
#' @noRd
sim_tab_compare_entry <- function(run) {
  summary <- summarise_simulation(run$settings, run$data)
  totals <- summary$totals
  if (is.null(totals)) totals <- run$data$total_claims
  totals <- as.numeric(totals)
  totals <- totals[!is.na(totals)]

  pick <- function(x, name) {
    value <- if (is.list(x)) x[[name]] else NULL
    if (is.null(value) || length(value) == 0) NA_real_ else as.numeric(value[1])
  }
  stats <- summary$stats
  layer <- summary$layer
  n <- if (!is.null(summary$n)) as.integer(summary$n[1]) else length(totals)

  list(
    id = run$id,
    name = paste("Run", run$id),
    description = sim_tab_describe_settings(run$settings),
    modelled_label = if (is.character(summary$modelled_label)) summary$modelled_label[1] else "Total claims",
    #headline amounts of a run share one decimal style, set by the scale of its results
    digits = display_digits(totals),
    metrics = list(
      n = n,
      #simulations whose total is undefined (NaN), left out of the other metrics
      undefined = if (is.null(summary$undefined)) 0 else as.numeric(summary$undefined[1]),
      mean = pick(stats, "mean"),
      sd = pick(stats, "sd"),
      median = pick(stats, "median"),
      var99 = pick(stats, "var99"),
      var995 = pick(stats, "var995"),
      tvar995 = pick(stats, "tvar995"),
      hit_prob = pick(layer, "hit_prob"),
      loss_on_line = pick(layer, "loss_on_line"),
      #of a layer with a premium
      upfront_premium = pick(layer, "upfront_premium"),
      reinstatement_premium = pick(layer, "expected_reinstatement_premium"),
      total_premium = pick(layer, "expected_total_premium"),
      loss_ratio = pick(layer, "expected_loss_ratio")
    ),
    curve = sim_tab_return_period_curve(totals),
    points = sim_tab_return_period_curve(totals, sim_tab_return_periods),
    finished = run$finished
  )
}

#' Side-by-side metrics table for the compare tab
#'
#' @param entries List of compare entries (see sim_tab_compare_entry) to show as columns.
#' @param names Display names, one per entry.
#' @return An HTML table built with shiny tags, followed by a note on what Inf and the dash
#'   mean when a run has infinite totals.
#' @noRd
sim_tab_metrics_table <- function(entries, names) {
  amount_row <- function(label, key) {
    tags$tr(
      tags$td(label),
      lapply(entries, function(e) tags$td(sim_tab_fmt_amount(e$metrics[[key]], e$digits)))
    )
  }
  has_value <- function(key) any(vapply(entries, function(e) !is.na(e$metrics[[key]]), logical(1)))
  #infinite totals give infinite figures, and undefined ones where +Inf meets -Inf (the mean)
  #or where the spread of infinite totals is taken (the standard deviation)
  amount_keys <- c("mean", "sd", "median", "var99", "var995", "tvar995")
  any_infinite <- any(vapply(entries, function(e) {
    any(is.infinite(unlist(e$metrics[amount_keys], use.names = FALSE)))
  }, logical(1)))
  infinite_note <- if (any_infinite) {
    p(class = "sim-muted small mt-2 mb-0", paste0(
      "Inf and -Inf are infinite values. A dash is a value that is undefined or does not apply, such as ",
      "the standard deviation of infinite totals, or the mean of totals that include both +Inf and -Inf."
    ))
  }

  table <- tags$table(
    class = "sim-compare-table",
    tags$thead(tags$tr(
      tags$th("Metric"),
      lapply(seq_along(entries), function(i) tags$th(
        div(class = "sim-run-name", names[i]),
        div(class = "sim-run-desc", entries[[i]]$description)
      ))
    )),
    tags$tbody(
      tags$tr(tags$td("Modelled result"), lapply(entries, function(e) tags$td(e$modelled_label))),
      tags$tr(tags$td("Simulations"), lapply(entries, function(e) tags$td(sim_tab_fmt_int(e$metrics$n)))),
      #the metrics rest on the simulations with a defined total; undefined ones are counted apart
      if (any(vapply(entries, function(e) isTRUE(e$metrics$undefined > 0), logical(1)))) tags$tr(
        tags$td(title = "Simulations whose total is undefined (NaN), left out of the other metrics",
                "Undefined (NaN) totals"),
        lapply(entries, function(e) tags$td(sim_tab_fmt_int(e$metrics$undefined)))
      ),
      amount_row("Mean", "mean"),
      amount_row("Standard deviation", "sd"),
      amount_row("Median", "median"),
      amount_row("VaR 99%", "var99"),
      amount_row("VaR 99.5%", "var995"),
      amount_row("TVaR 99.5%", "tvar995"),
      if (has_value("hit_prob")) tags$tr(
        tags$td("Chance the layers are hit"),
        lapply(entries, function(e) tags$td(sim_tab_fmt_pct(e$metrics$hit_prob)))
      ),
      if (has_value("loss_on_line")) tags$tr(
        tags$td("Loss on line"),
        lapply(entries, function(e) tags$td(sim_tab_fmt_pct(e$metrics$loss_on_line, 2)))
      ),
      if (has_value("upfront_premium")) tagList(
        amount_row("Premium", "upfront_premium"),
        amount_row("Expected reinstatement premium", "reinstatement_premium"),
        amount_row("Expected total premium", "total_premium"),
        tags$tr(tags$td("Expected loss ratio"), lapply(entries, function(e) tags$td(sim_tab_fmt_pct(e$metrics$loss_ratio))))
      )
    )
  )
  tagList(table, infinite_note)
}

#' Tick marks of the y axis of the compare chart
#'
#' Span zero and every finite value, so runs with negative totals (a Normal severity with
#' a negative mean, say) are drawn too; infinite values are left out.
#' @param values Numeric vector of the losses drawn.
#' @return Increasing tick values; the axis runs from the first to the last.
#' @noRd
sim_tab_y_ticks <- function(values) {
  y_range <- range(c(values, 0), finite = TRUE)
  #runs whose totals are all zero still need an axis
  if (y_range[1] == y_range[2]) y_range[2] <- 1
  pretty(y_range, n = 5)
}

#' Title of the y axis of the compare chart
#'
#' What the drawn runs model ("Total claims", "Ceded", "Net" or "After structures", see
#' summarise_simulation) when they all model the same thing, and "Loss" when they differ.
#' @param entries List of the compare entries drawn.
#' @return A single string.
#' @noRd
sim_tab_y_label <- function(entries) {
  labels <- unique(vapply(entries, function(e) e$modelled_label, character(1)))
  if (length(labels) == 1) labels else "Loss"
}

#' Overlaid return-period chart for the compare tab
#'
#' The spec of an interactive chart (R/report_charts.R) for netsimr_render_chart(): a curve
#' per run, in colours that read well in both themes, up to a tenth of the smallest run, with
#' a dashed line at 1 in 200 when the chart reaches it. A run whose curve is cut down to a
#' single point there is left out, legend and all. The page draws it in the colours of its
#' theme, with the losses of every run at the return period under the pointer.
#' @param entries List of compare entries to draw.
#' @param names Display names, one per entry.
#' @return The chart's spec.
#' @noRd
sim_tab_return_period_spec <- function(entries, names) {
  #the chart stops where the smallest run stops
  max_rp <- min(vapply(entries, function(e) e$metrics$n, numeric(1))) / 10
  palette <- c("#3b82f6", "#f97316", "#10b981", "#a855f7", "#ef4444", "#eab308")
  series_colours <- palette[(seq_along(entries) - 1) %% length(palette) + 1]

  #a curve needs two points to be drawn
  curves <- lapply(entries, function(e) e$curve[e$curve$rp <= max_rp * (1 + 1e-9), , drop = FALSE])
  drawn <- vapply(curves, nrow, integer(1)) >= 2
  lines <- lapply(which(drawn), function(i) {
    list(type = "line", name = names[i], color = series_colours[i], width = 2.5, digits = entries[[i]]$digits,
         x = I(curves[[i]]$rp), y = I(curves[[i]]$value))
  })

  #the losses on the y axis span zero and every finite loss drawn
  y_ticks <- sim_tab_y_ticks(unlist(lapply(curves[drawn], `[[`, "value"), use.names = FALSE))
  x_ticks <- return_period_axis_ticks[return_period_axis_ticks <= max_rp]
  marker <- if (200 <= max_rp) sim_report_marker(200, "1 in 200 (99.5%)", "red")
  keys <- lapply(lines, function(l) list(name = l$name, color = l$color, type = "line"))
  list(height = 400, xlog = TRUE, xgrid = TRUE, xlabel = "Return period", ylabel = sim_tab_y_label(entries[drawn]),
       xmin = 2, xmax = max_rp, ymin = min(y_ticks), ymax = max(y_ticks),
       xticks = list(at = I(x_ticks), labels = I(paste("1 in", formatC(x_ticks, format = "d", big.mark = ",")))),
       yticks = list(at = I(y_ticks), labels = I(axis_amount_labels(y_ticks))),
       xfmt = list(type = "rp"), yfmt = list(type = "amount", digits = 0),
       legend = c(keys, if (!is.null(marker)) list(marker$key)),
       #the runs in the order of the legend, which the tooltip follows
       layers = c(if (!is.null(marker)) list(marker$layer), lines))
}

# ---------------------------------------------------------------- styles and scripts

#' Script that sizes the in-app report frame, keeps its theme in step with the app and its
#' contents in view
#'
#' The report is shown in a srcdoc iframe, which is same-origin, so the frame document
#' can be reached from the page. The load event of frames does not bubble but can be
#' captured at the document level, which also covers frames rendered later by shiny.
#' @noRd
sim_report_frame_js <- "
(function () {
  function appTheme() {
    return document.documentElement.getAttribute('data-bs-theme') === 'dark' ? 'dark' : 'light';
  }

  function frameDocument(frame) {
    try {
      return frame.contentDocument || (frame.contentWindow && frame.contentWindow.document) || null;
    } catch (e) {
      return null;
    }
  }

  /* the report has its own switch; inside the app it follows the app theme instead */
  function syncTheme(frame) {
    var doc = frameDocument(frame);
    if (!doc || !doc.documentElement) return;
    var theme = appTheme();
    if (doc.documentElement.getAttribute('data-theme') !== theme) {
      doc.documentElement.setAttribute('data-theme', theme);
    }
  }

  /* the frame takes the height of its content, so the page has a single scrollbar */
  function syncHeight(frame) {
    var doc = frameDocument(frame);
    if (!doc || !doc.documentElement) return;
    var height = Math.max(
      doc.documentElement.scrollHeight || 0,
      doc.body ? doc.body.scrollHeight || 0 : 0
    );
    if (height > 0) frame.style.height = (height + 2) + 'px';
  }

  /* the report's contents stay in view as the page scrolls. They are sticky in the report, but
     the frame is as tall as the report and never scrolls itself, so they are moved down by
     hand: as far as the top of the window (below the navbar when it is pinned there), and no
     further than the end of the report's sections. Narrow reports show the contents as a
     block above the sections, which is left where it is. */
  var NAV_GAP = 16;
  function pinnedTop() {
    var navbar = document.querySelector('.navbar');
    if (!navbar) return 0;
    var position = window.getComputedStyle(navbar).position;
    return position === 'fixed' || position === 'sticky' ? Math.max(0, navbar.getBoundingClientRect().bottom) : 0;
  }

  function syncNav(frame) {
    var doc = frameDocument(frame);
    var nav = doc && doc.querySelector('.report-nav');
    var main = nav && nav.nextElementSibling;
    if (!nav || !main) return;
    var shift = 0;
    if (frame.offsetParent && doc.defaultView.getComputedStyle(nav).position === 'sticky') {
      var current = nav.simShift || 0;
      var top = nav.getBoundingClientRect().top - current;
      var room = main.getBoundingClientRect().bottom - top - nav.offsetHeight;
      shift = Math.max(0, Math.min(pinnedTop() + NAV_GAP - frame.getBoundingClientRect().top - top, room));
    }
    shift = Math.round(shift);
    if (shift === (nav.simShift || 0)) return;
    nav.simShift = shift;
    nav.style.transform = shift ? 'translateY(' + shift + 'px)' : '';
  }

  var navQueued = false;
  function queueNav() {
    if (navQueued) return;
    navQueued = true;
    window.requestAnimationFrame(function () {
      navQueued = false;
      var frames = document.querySelectorAll('iframe.sim-report-frame');
      for (var i = 0; i < frames.length; i++) syncNav(frames[i]);
    });
  }
  /* (capture, so the scrolling of any element of the page counts) */
  document.addEventListener('scroll', queueNav, true);

  function setupFrame(frame) {
    var doc = frameDocument(frame);
    if (!doc || !doc.documentElement) return;

    if (!doc.getElementById('sim-report-frame-style')) {
      var style = doc.createElement('style');
      style.id = 'sim-report-frame-style';
      style.textContent = '.theme-switch{display:none!important}';
      (doc.head || doc.documentElement).appendChild(style);
    }

    syncTheme(frame);
    syncHeight(frame);
    syncNav(frame);

    if (window.ResizeObserver && !frame.simResizeObserver) {
      var observer = new ResizeObserver(function () { syncHeight(frame); queueNav(); });
      observer.observe(doc.documentElement);
      if (doc.body) observer.observe(doc.body);
      frame.simResizeObserver = observer;
    }

    /* the frame never scrolls, so links to report sections scroll the app page instead */
    if (!frame.simLinksBound) {
      frame.simLinksBound = true;
      doc.addEventListener('click', function (event) {
        var link = event.target && event.target.closest ? event.target.closest('a[href^=\"#\"]') : null;
        if (!link) return;
        var id = link.getAttribute('href').slice(1);
        var target = id ? doc.getElementById(id) : null;
        if (!target || !target.scrollIntoView) return;
        event.preventDefault();
        target.scrollIntoView({ behavior: 'smooth', block: 'start' });
      });
    }
  }

  document.addEventListener('load', function (event) {
    var el = event.target;
    if (el && el.classList && el.classList.contains('sim-report-frame')) setupFrame(el);
  }, true);

  function syncAll() {
    var frames = document.querySelectorAll('iframe.sim-report-frame');
    for (var i = 0; i < frames.length; i++) {
      syncTheme(frames[i]);
      syncHeight(frames[i]);
    }
  }

  if (window.MutationObserver) {
    new MutationObserver(syncAll).observe(document.documentElement, {
      attributes: true,
      attributeFilter: ['data-bs-theme']
    });
  }
  window.addEventListener('resize', function () { syncAll(); queueNav(); });
  /* the Report tab is shown again */
  document.addEventListener('shown.bs.tab', queueNav);
})();
"

#' Prepare a report file for display inside the app
#'
#' Reads the HTML written by write_simulation_report and adds, at the end of its head,
#' a style that hides the report's own theme switch and a script that keeps the
#' report's data-theme equal to the app's data-bs-theme from the first paint.
#' @param file Path of the report file.
#' @return The HTML as a single string.
#' @noRd
sim_tab_report_frame_html <- function(file) {
  html <- paste(readLines(file, encoding = "UTF-8", warn = FALSE), collapse = "\n")
  inject <- paste0(
    "<style>.theme-switch{display:none!important}</style>\n",
    "<script>(function(){",
    "function parentTheme(){try{var p=window.parent&&window.parent!==window?window.parent.document:null;",
    "return p?p.documentElement.getAttribute('data-bs-theme'):null;}catch(e){return null;}}",
    "function sync(){var t=parentTheme();if(!t)return;",
    "if(document.documentElement.getAttribute('data-theme')!==t)document.documentElement.setAttribute('data-theme',t);}",
    "sync();document.addEventListener('DOMContentLoaded',sync);",
    "if(window.MutationObserver){new MutationObserver(sync).observe(document.documentElement,{attributes:true,attributeFilter:['data-theme']});}",
    "})();</script>\n"
  )
  if (grepl("</head>", html, fixed = TRUE)) {
    sub("</head>", paste0(inject, "</head>"), html, fixed = TRUE)
  } else {
    paste0(inject, html)
  }
}

# ---------------------------------------------------------------- report tab

#' UI of the Report tab
#'
#' @param id Module id.
#' @return A \code{bslib::nav_panel} for the simulator's navbar.
#' @noRd
sim_report_tab_ui <- function(id) {
  ns <- NS(id)
  bslib::nav_panel(
    title = "Report",
    value = "report",
    icon = icon("file-lines"),
    shiny::singleton(tags$head(tags$style(HTML(netsimr_css("simulator-tabs"))))),
    tags$script(HTML(sim_report_frame_js)),
    div(
      class = "sim-tab-header",
      div(
        h2(class = "sim-page-title", "Report"),
        p(class = "sim-page-subtitle", "The full report of the latest run, ready to read here or to download.")
      ),
      uiOutput(ns("download_ui"))
    ),
    uiOutput(ns("outdated_note")),
    uiOutput(ns("report_view"))
  )
}

#' Server of the Report tab
#'
#' Builds the report of the latest run with write_simulation_report, but only while the
#' tab is showing and only once per run, and shows it in a frame sized to its content.
#'
#' @param id Module id.
#' @param last_run Reactive holding NULL, or list(id, settings, data, finished) of the latest run.
#' @param navbar_input Reactive returning the selected navbar tab value.
#' @param sign_off The sign-off of the session (\code{netsimr_sign_off_server}), or NULL.
#' @param outdated Function: whether the settings have changed since the run.
#' @noRd
sim_report_tab_server <- function(id, last_run, navbar_input, sign_off = NULL, outdated = function() FALSE) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns

    #the report of one run: list(id, file, html, error). Its id is that of the run and of the
    #sign-off, which can change after the run
    built <- reactiveVal(NULL)
    sign_off_of <- function(run) if (!is.null(sign_off)) sign_off$report(run$made_with)
    report_id <- reactive({
      run <- last_run()
      if (is.null(run$id)) return(NULL)
      if (!is.null(sign_off)) sign_off$watch()
      digest::digest(list(run$id, sign_off_of(run)))
    })

    #remove the temporary report file when the session ends
    session$onSessionEnded(function() {
      current <- isolate(built())
      if (!is.null(current$file)) unlink(current$file)
    })

    build_report <- function(run) {
      file <- tempfile("simulation_report_", fileext = ".html")
      shiny::withProgress(message = "Building report", value = 0.3, detail = "Preparing charts and tables", {
        #the report is assembled in R (see write_simulation_report), so no pandoc is needed
        write_simulation_report(file = file, settings = run$settings, results = run$data, sign_off = sign_off_of(run))
        incProgress(0.7, detail = "Done")
      })
      list(id = isolate(report_id()), file = file, html = sim_tab_report_frame_html(file), error = NULL)
    }

    #build lazily: only while the tab is showing and only once per run and sign-off
    observe({
      run <- last_run()
      if (is.null(run) || is.null(run$id)) return(NULL)
      if (!identical(navbar_input(), "report")) return(NULL)
      current <- isolate(built())
      #(read before anything is built, so that this follows a sign-off that changes later)
      wanted <- report_id()
      if (!is.null(current) && identical(current$id, wanted)) return(NULL)

      result <- tryCatch(
        build_report(run),
        error = function(cond) {
          showNotification(
            paste("The report could not be created:", conditionMessage(cond)),
            type = "error",
            duration = NULL
          )
          list(id = isolate(report_id()), file = NULL, html = NULL, error = conditionMessage(cond))
        }
      )
      if (!is.null(current$file)) unlink(current$file)
      built(result)
    })

    output$report_view <- renderUI({
      run <- last_run()
      if (is.null(run)) {
        return(sim_tab_empty_state(
          "file-lines", "No report yet",
          "Run a simulation to see its report here.",
          sim_tab_open_simulator_button()
        ))
      }
      current <- built()
      if (is.null(current) || !identical(current$id, report_id())) {
        return(div(
          class = "sim-report-building",
          tags$span(class = "spinner-border spinner-border-sm", role = "status", `aria-hidden` = "true"),
          "Building the report..."
        ))
      }
      if (!is.null(current$error)) {
        return(sim_tab_empty_state(
          "triangle-exclamation", "The report could not be created", current$error
        ))
      }
      div(
        class = "sim-report-frame-wrap",
        tags$iframe(
          class = "sim-report-frame",
          title = "Simulation report",
          srcdoc = current$html
        )
      )
    })

    output$outdated_note <- renderUI(if (outdated()) netsimr_changed_note("run", "Run Simulations"))

    output$download_ui <- renderUI({
      req(last_run())
      netsimr_report_button(ns("download_report"), "Download report", icon = icon("download"), class = "btn-outline-primary")
    })
    #the empty container has no size, so Shiny would treat it as hidden and never render the button
    outputOptions(output, "download_ui", suspendWhenHidden = FALSE)

    output$download_report <- downloadHandler(
      filename = "simulation_report.html",
      content = function(file) {
        run <- isolate(last_run())
        req(run)
        showNotification(
          "Preparing report, save dialog will appear shortly...",
          type = "message",
          duration = 3
        )
        #the report shown in the tab is the same file, so reuse it when it is current
        current <- isolate(built())
        if (!is.null(current) && identical(current$id, isolate(report_id())) &&
            !is.null(current$file) && file.exists(current$file)) {
          file.copy(current$file, file, overwrite = TRUE)
          return(invisible(file))
        }
        tryCatch(
          write_simulation_report(file = file, settings = run$settings, results = run$data, sign_off = sign_off_of(run)),
          error = function(cond) {
            #without this the download just fails, with the reason only in the R console
            showNotification(
              paste("The report could not be created:", conditionMessage(cond)),
              type = "error",
              duration = NULL
            )
            stop(cond)
          }
        )
      }
    )
  })
}

# ---------------------------------------------------------------- compare tab

#' UI of the Compare tab
#'
#' @param id Module id.
#' @return A \code{bslib::nav_panel} for the simulator's navbar.
#' @noRd
sim_compare_tab_ui <- function(id) {
  ns <- NS(id)
  bslib::nav_panel(
    title = "Compare",
    value = "compare",
    icon = icon("scale-balanced"),
    shiny::singleton(tags$head(tags$style(HTML(netsimr_css("simulator-tabs"))))),
    div(
      class = "sim-tab-header",
      div(
        h2(class = "sim-page-title", "Compare runs"),
        p(class = "sim-page-subtitle", textOutput(ns("stored_note"), inline = TRUE))
      )
    ),
    uiOutput(ns("empty_state")),
    conditionalPanel(
      condition = "output.has_comparison",
      ns = ns,
      bslib::layout_columns(
        col_widths = bslib::breakpoints(sm = 12, lg = c(4, 8), xxl = c(3, 9)),

        bslib::card(
          netsimr_card_header("list-check", "Stored runs", "Tick the runs to compare, rename or remove them."),
          bslib::card_body(
            uiOutput(ns("run_list")),
            div(
              class = "sim-run-list-actions",
              actionButton(ns("clear_all"), "Clear all", icon = icon("trash-can"), class = "btn-outline-secondary btn-sm")
            )
          )
        ),

        div(
          class = "sim-compare-main",
          bslib::card(
            netsimr_card_header("table-list", "Metrics side by side", "One column per included run."),
            bslib::card_body(div(class = "sim-compare-table-wrap", uiOutput(ns("metrics_table"))),
                             div(class = "d-flex", netsimr_excel_button(ns("download"), "Runs included (Excel)", class = "btn-outline-primary")))
          ),
          bslib::card(
            netsimr_card_header("chart-line", "Losses by return period",
                            "Loss exceeded once in the given number of periods, up to a tenth of the smallest run."),
            bslib::card_body(
              div(class = "sim-compare-chart",
                  netsimr_chart_output(ns("return_period_chart"), "Losses by return period for the included runs"))
            )
          ),
          div(
            class = "sim-compare-note",
            icon("circle-info"),
            tags$span(
              "Results differ between runs partly because of simulation noise, ",
              "unless the runs have the same custom seed, claim count distribution and number of simulations, as when layers are ",
              "compared: with another claim count, the same seed draws other claims. Differences at long return periods are the noisiest."
            )
          )
        )
      )
    )
  )
}

#' Server of the Compare tab
#'
#' Stores the latest runs of the session (up to \code{max_runs}) with their metrics,
#' computed once each with summarise_simulation, and compares the included runs.
#'
#' @param id Module id.
#' @param last_run Reactive holding NULL, or list(id, settings, data, finished) of the latest run.
#' @param max_runs Number of runs kept; the oldest is dropped beyond it.
#' @param default_included Number of latest runs included by default.
#' @noRd
sim_compare_tab_server <- function(id, last_run, max_runs = 6, default_included = 3) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns

    #stored runs in the order they were added (see sim_tab_compare_entry)
    runs <- reactiveVal(list())
    #per-run state keyed by run id: display name, included flag, and whether the user
    #chose the included flag (an automatic default may only change untouched runs)
    state <- reactiveValues(name = list(), include = list(), touched = list())
    #observers that copy each run's inputs into the state, destroyed with the run
    handles <- new.env(parent = emptyenv())

    run_ids <- function(entries) vapply(entries, function(e) as.numeric(e$id), numeric(1))

    drop_runs <- function(ids) {
      if (length(ids) == 0) return(invisible(NULL))
      for (key in as.character(ids)) {
        if (!is.null(handles[[key]])) {
          lapply(handles[[key]], function(h) h$destroy())
          rm(list = key, envir = handles)
        }
        state$name[[key]] <- NULL
        state$include[[key]] <- NULL
        state$touched[[key]] <- NULL
      }
      current <- runs()
      runs(current[!(run_ids(current) %in% ids)])
    }

    watch_inputs <- function(id) {
      key <- as.character(id)
      include_id <- paste0("include_", id)
      name_id <- paste0("name_", id)
      handles[[key]] <- list(
        observe({
          value <- input[[include_id]]
          if (is.null(value)) return(NULL)
          isolate({
            #a value that already matches is the browser showing the state, not a choice
            if (!identical(isTRUE(value), isTRUE(state$include[[key]]))) {
              state$include[[key]] <- isTRUE(value)
              state$touched[[key]] <- TRUE
            }
          })
        }),
        observe({
          value <- input[[name_id]]
          if (is.null(value)) return(NULL)
          isolate({
            if (!identical(value, state$name[[key]])) state$name[[key]] <- value
          })
        })
      )
    }

    #store every new run once, with its metrics
    observeEvent(last_run(), {
      run <- last_run()
      if (is.null(run$id) || is.null(run$data)) return(NULL)
      current <- runs()
      if (as.numeric(run$id) %in% run_ids(current)) return(NULL)

      entry <- tryCatch(
        sim_tab_compare_entry(run),
        error = function(cond) {
          showNotification(
            paste("The run could not be added to the comparison:", conditionMessage(cond)),
            type = "error",
            duration = NULL
          )
          NULL
        }
      )
      if (is.null(entry)) return(NULL)

      key <- as.character(run$id)
      state$name[[key]] <- entry$name
      state$include[[key]] <- TRUE
      state$touched[[key]] <- FALSE
      watch_inputs(run$id)

      current <- c(current, list(entry))
      #drop the oldest beyond the limit
      if (length(current) > max_runs) {
        dropped <- run_ids(current)[seq_len(length(current) - max_runs)]
        drop_runs(dropped)
        current <- current[!(run_ids(current) %in% dropped)]
      }
      #by default only the latest few runs are included; runs the user has chosen keep their choice
      ids <- run_ids(current)
      older <- ids[seq_len(max(0, length(ids) - default_included))]
      for (old_key in as.character(older)) {
        if (!isTRUE(state$touched[[old_key]])) state$include[[old_key]] <- FALSE
      }
      runs(current)
    })

    observeEvent(input$remove, {
      id <- suppressWarnings(as.numeric(input$remove))
      if (length(id) == 1 && !is.na(id)) drop_runs(id)
    })

    observeEvent(input$clear_all, {
      drop_runs(run_ids(runs()))
    })

    display_name <- function(entry) {
      name <- state$name[[as.character(entry$id)]]
      if (is.null(name) || !nzchar(trimws(name))) entry$name else trimws(name)
    }

    included <- reactive({
      Filter(function(e) isTRUE(state$include[[as.character(e$id)]]), runs())
    })

    included_names <- reactive({
      vapply(included(), display_name, character(1))
    })

    #renaming re-draws the chart, so wait for typing to pause
    chart_inputs <- debounce(reactive(list(entries = included(), names = included_names())), 300)

    #a plain output function (no render wrapper) sends a bare TRUE/FALSE to the conditionalPanel
    output$has_comparison <- function(shinysession, name, ...) {
      length(runs()) >= 2
    }
    outputOptions(output, "has_comparison", suspendWhenHidden = FALSE)

    output$stored_note <- renderText({
      count <- length(runs())
      if (count == 0) {
        paste0("Every run is stored here (up to ", max_runs, ") so its results can be compared.")
      } else {
        paste0(count, " of up to ", max_runs, " runs stored. Older runs are dropped as new ones are added.")
      }
    })

    output$empty_state <- renderUI({
      current <- runs()
      if (length(current) >= 2) return(NULL)
      if (length(current) == 0) {
        sim_tab_empty_state(
          "scale-balanced", "Nothing to compare yet",
          paste0("Each simulation run is stored in this tab (up to ", max_runs, " runs). ",
                 "Comparisons appear from the second run."),
          sim_tab_open_simulator_button()
        )
      } else {
        sim_tab_empty_state(
          "scale-balanced", "One run stored",
          "The comparison appears once a second run has finished. Change the settings and run again.",
          div(class = "sim-run-desc", paste0(display_name(current[[1]]), ": ", current[[1]]$description)),
          sim_tab_open_simulator_button()
        )
      }
    })

    output$run_list <- renderUI({
      current <- runs()
      if (length(current) == 0) return(NULL)
      div(
        class = "sim-run-list",
        lapply(current, function(entry) {
          key <- as.character(entry$id)
          div(
            class = "sim-run-item",
            div(
              class = "sim-run-item-top",
              tags$span(class = "sim-run-id", paste("Run", entry$id)),
              div(
                class = "sim-run-name-input",
                #the label is read out but not shown; the placeholder shows the default name
                netsimr_hidden_label(textInput(ns(paste0("name_", entry$id)), label = paste("Name of run", entry$id),
                                           value = isolate(state$name[[key]]), placeholder = entry$name))
              ),
              tags$button(
                type = "button",
                class = "btn btn-sm btn-outline-secondary sim-run-remove",
                title = "Remove this run",
                `aria-label` = paste("Remove run", entry$id),
                onclick = sprintf("Shiny.setInputValue('%s', %s, {priority: 'event'});", ns("remove"), entry$id),
                icon("xmark")
              )
            ),
            div(class = "sim-run-desc", entry$description),
            div(
              class = "mt-2",
              bslib::input_switch(ns(paste0("include_", entry$id)), "Include in comparison",
                                  value = isTRUE(isolate(state$include[[key]])))
            )
          )
        })
      )
    })

    output$metrics_table <- renderUI({
      entries <- included()
      if (length(entries) == 0) {
        return(p(class = "sim-muted mb-0", "Include at least one run to see its metrics."))
      }
      sim_tab_metrics_table(entries, included_names())
    })

    output$download <- downloadHandler(
      filename = function() "simulation_comparison.xlsx",
      content = function(file) {
        validate(need(length(included()) > 0, "Include at least one run to download."))
        netsimr_write_excel(sim_tab_compare_sheets(included(), included_names()), file)
      }
    )

    #drawn by the page (R/chart_output.R), in the colours of its theme and at its width, with
    #the losses of every run at the return period under the pointer
    output$return_period_chart <- netsimr_render_chart({
      inputs <- chart_inputs()
      validate(need(length(inputs$entries) > 0, "Include at least one run to draw the chart."))
      #the chart stops at a tenth of the smallest run; at 20 simulations that is return period
      #2 alone, a single point with no curve to draw (see sim_tab_return_period_curve)
      max_rp <- min(vapply(inputs$entries, function(e) e$metrics$n, numeric(1))) / 10
      validate(need(max_rp > 2, "The chart needs runs of more than 20 simulations."))
      sim_tab_return_period_spec(inputs$entries, inputs$names)
    })
  })
}
