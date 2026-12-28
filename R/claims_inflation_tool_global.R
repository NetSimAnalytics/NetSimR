#' Run the claims inflation application
#'
#' @description Opens NetInflation, a shiny application for the trends of claims: it splits the
#'   change of the average cost of a claim into inflation, the mix of the types of claim and the
#'   large losses; measures the trends of the frequency and of the cost, by type and by size, with
#'   their intervals; and projects the cost of the periods to come. The trends go to the reserving,
#'   reinsurance pricing and rate change tools as settings files.
#' @return A shiny app object. Printing it, as happens when the function is
#'   called at the console, opens the application; it can also be passed to
#'   \code{shiny::runApp()}.
#' @seealso \code{\link{claims_inflation}} and \code{\link{project_claims}}, the functions behind
#'   the application, and the package's other applications.
#' @export
#' @examples
#' if (interactive()) {
#'   run_shiny_claims_inflation_tool()
#' }
run_shiny_claims_inflation_tool <- function() {
  shinyApp(ui = claims_inflation_tool_UI, server = claims_inflation_tool_Server, onStart = shiny_tool_on_start)
}

# Internal helpers for the claims inflation tool.

# The columns of a file of claims the tool reads: the input that chooses each, its name and its label.
cit_columns <- data.frame(
  id = c("col_date", "col_amount", "col_type", "col_claim"),
  name = c("date", "amount", "type", "claim"),
  label = c("Date of the claim", "Cost", "Type of claim (optional)", "Claim number (optional)"),
  stringsAsFactors = FALSE
)

# A guess at the columns of a file of claims from their names, "" for one without a guess.
cit_guess_columns <- function(names) {
  is <- netsimr_name_finder(names)
  first <- function(fits) if (any(fits)) names[which(fits)[1]] else ""
  happened <- is("accident|occurr|incident|loss|event")
  date <- is("(^|_)date|date$|(^|_)year(_|$)") & !is("update|birth|policy|incept|expir|model|manufact|built")
  date <- netsimr_best_fits(date & happened, netsimr_best_fits(date & !is("report|notif|open|clos|settl|paid|payment"), date))
  not_cost <- date | is("type|code|cause|peril|status|currency|(^|_)(id|no|nr|number|count|ratio|limit|deductible|excess|reserve|outstanding)(_|$)|sum_insured|premium")
  money <- is("incurred|gross|paid|amount|cost|(^|_)loss(_|$)|ultimate|(^|_)claims?(_|$)|severity|value") & !not_cost
  amount <- netsimr_best_fits(money & is("ultimate"), netsimr_best_fits(money & is("incurred"), netsimr_best_fits(
    money & is("amount|cost|gross|severity"), money)))
  type <- is("peril|cause|(^|_)type(_|$)|claim_?type|loss_?type|cover(age)?(_|$)|category|(^|_)head(_|$)") & !date & !amount & !is("policy|vehicle|body|fuel|report")
  type <- netsimr_best_fits(type, is("(^|_)(class|lob|product)(_|$)") & !date & !amount)
  claim <- is("claim_?(id|no|nr|num|number|ref|reference)(_|$)|(^|_)(claim|reference)$") & !date & !amount & !type
  c(date = first(date), amount = first(amount), type = first(type), claim = first(claim))
}

# The claims as claims_inflation() reads them, from the file `df` and its columns `cols`: with a claim number,
# the rows of a claim added up, at its first date and type. A column of years is read as numbers.
cit_claims <- function(df, cols, dec = ".") {
  date <- df[[cols[["date"]]]]
  if (is.character(date) && all(grepl("^\\s*(19|20)[0-9]{2}\\s*$", date) | is.na(date) | !nzchar(trimws(date)))) date <- suppressWarnings(as.numeric(date))
  if (!is.numeric(date)) date <- claims_listing_dates(date, cols[["date"]])
  out <- data.frame(date = date, amount = reserving_numbers(df[[cols[["amount"]]]], cols[["amount"]], dec))
  if (nzchar(cols[["type"]])) out$type <- as.character(df[[cols[["type"]]]])
  if (nzchar(cols[["claim"]])) {
    ids <- claims_listing_ids(df[[cols[["claim"]]]])
    # (a row without a number is a claim of its own)
    blank <- is.na(ids)
    ids[blank] <- paste0("\r", which(blank))
    if (anyDuplicated(ids)) {
      order <- order(match(ids, ids), out$date)
      out <- out[order, , drop = FALSE]
      ids <- ids[order]
      group <- factor(ids, levels = unique(ids))
      total <- as.numeric(rowsum(ifelse(is.na(out$amount), 0, out$amount), group, reorder = FALSE))
      known <- as.numeric(rowsum(as.numeric(!is.na(out$amount)), group, reorder = FALSE))
      rows <- nrow(out)
      out <- out[!duplicated(ids), , drop = FALSE]
      out$amount <- ifelse(known > 0, total, NA_real_)
      attr(out, "added") <- rows - nrow(out)
    }
  }
  out
}

# The figures of a period typed in: their columns in claims_inflation()'s periods, with what they are.
cit_fields <- c(exposure = "Exposure", count_factor = "Claims factor", amount_factor = "Cost factor")
# the input of a period's figure, by the period's label; the example has inputs of its own
cit_period_id <- function(field, label, example = FALSE) paste0("per_", field, "_", gsub("[^0-9A-Za-z]", "_", label), if (example) "_ex")
cit_max_periods <- 80L

# What Try the example sets beside the source: its large losses, and the year of lockdowns left out.
cit_example_choices <- list(large_loss = 50000, exclude = "2020")

# The example's figures for periods of other lengths than a year: its exposure in equal parts.
cit_example_periods <- function(labels, period) {
  x <- NetSimR::motor_exposure_history
  at <- match(substr(labels, 1, 4), as.character(x$period))
  parts <- inflation_periods_a_year(period)
  data.frame(period = labels, exposure = x$exposure[at] / parts, count_factor = x$count_factor[at], amount_factor = x$amount_factor[at])
}

cit_colours <- list(up = "#d97706", down = "#0d9488", total = "#a16207", other = "#2563eb")

# ---- Charts, shared by the page and the report ----

# The steps from the average cost of the first period to that of the last.
cit_steps_chart <- function(x, dark = FALSE) {
  s <- inflation_total(x)
  p <- x$periods$period[x$periods$claims > 0]
  netsimr_steps_chart(c(s$inflation, s$mix, s$large), s$from, c("1" = s$from, "5" = s$to),
                      c(p[1], "Inflation", "Mix of claims", "Large losses", p[length(p)]), c(cit_colours[c("up", "down")], list(total = cit_colours$other)),
                      "Average cost", "What changed", "Average cost of a claim", dark)
}

# The index of inflation and the average cost, both 100 in the last period with claims.
cit_index_chart <- function(x, dark = FALSE) {
  p <- x$periods
  last <- max(which(p$claims > 0))
  chart <- netsimr_category_chart(p$period, lines = list(
    list(name = "Average cost", values = 100 * p$average_cost / p$average_cost[last], colour = cit_colours$other),
    list(name = "Inflation only", values = 100 * p$index, colour = cit_colours$total)
  ), x_title = "Period", y_title = paste0("Index, ", p$period[last], " = 100"), dark = dark)
  chart$layers <- c(chart$layers, list(netsimr_layer_hline(100, "muted", lty = 2)))
  chart
}

# What the trends call the measures: the column of the periods, the title of the axis and how it is written.
cit_measures <- list(
  Inflation = list(column = "index", title = "Index of inflation"),
  `Average cost` = list(column = "average_cost", title = "Average cost of a claim"),
  Frequency = list(column = "frequency", title = "Claims per unit of exposure"),
  `Claims cost` = list(column = "claims_cost", title = "Claims cost per unit of exposure")
)

# A measure by period with its trend: the periods left out are rings.
cit_line_chart <- function(x, measure, dark = FALSE) {
  p <- x$periods
  m <- cit_measures[[measure]]
  y <- p[[m$column]]
  line <- inflation_line(x, m$column)
  at <- seq_along(y)
  chart <- netsimr_category_chart(p$period, lines = list(list(name = "Trend", values = line, colour = cit_colours$total)), x_title = "Period", y_title = m$title, dark = dark)
  chart$ylim <- netsimr_zero_range(c(y, line))
  chart$layers[[1]]$markers <- FALSE
  out <- !p$used & is.finite(y)
  chart$layers <- c(chart$layers, Filter(Negate(is.null), list(
    netsimr_layer_points(at[p$used], y[p$used], cit_colours$other, measure, size = 1.2),
    if (any(out)) netsimr_layer_points(at[out], y[out], "muted", "Left out of the trend", pch = 1, size = 1.2))))
  chart$legend <- c(list(list(label = measure, colour = cit_colours$other, type = "point"), list(label = "Trend", colour = cit_colours$total, type = "line")),
                    if (any(out)) list(list(label = "Left out of the trend", colour = "muted", type = "point")))
  chart
}

# The trends of a table with their intervals, a bar for each of its rows.
cit_interval_chart <- function(labels, table, x_title, level, dark = FALSE) {
  shown <- is.finite(table$trend)
  table <- table[shown, , drop = FALSE]
  k <- seq_len(nrow(table))
  chart <- netsimr_category_chart(labels[shown], bars = list(name = "Change a year", values = table$trend, colour = cit_colours$total),
                                  x_title = x_title, y_title = "Change a year", dark = dark, y_percent = TRUE)
  ends <- c(table$lower, table$upper)
  chart$ylim <- netsimr_zero_range(c(table$trend, ends[is.finite(ends)]))
  name <- paste(netsimr_percent_typed(level), "interval")
  known <- is.finite(table$lower) & is.finite(table$upper)
  chart$layers <- c(chart$layers, list(netsimr_layer_hline(0, "muted", lty = 1, lwd = 1)),
                    lapply(k[known], function(i) netsimr_layer_line(c(i, i), c(table$lower[i], table$upper[i]), cit_colours$other, name = name, lwd = 3, tip = FALSE)),
                    if (any(known)) list(netsimr_layer_points(k[known], table$lower[known], cit_colours$other, "From", size = 0.8, key = name),
                                         netsimr_layer_points(k[known], table$upper[known], cit_colours$other, "To", size = 0.8, key = name)))
  chart$legend <- list(list(label = "Change a year", colour = cit_colours$total, type = "bar"), list(label = name, colour = cit_colours$other, type = "line"))
  chart
}
cit_type_chart <- function(x, dark = FALSE) {
  t <- utils::head(x$types, cit_chart_types)
  validate(need(any(is.finite(t$trend)), "No type of claim has enough periods for a trend."))
  cit_interval_chart(t$type, t, "Type of claim", x$level, dark)
}
cit_chart_types <- 12L
cit_size_chart <- function(x, dark = FALSE) {
  validate(need(any(is.finite(x$sizes$trend)), "There are not enough claims for the trends by size."))
  cit_interval_chart(cit_size_names(x$sizes$quantile), x$sizes, "Size of the claim", x$level, dark)
}
cit_size_names <- function(q) ifelse(q == 0.5, "Median", paste0(100 * q, "% are below"))

# The cost of the periods so far and those to come, with its interval.
cit_projection_chart <- function(x, projection, dark = FALSE) {
  p <- x$periods
  f <- projection$projection
  whole <- !is.null(f$claims_cost)
  past <- if (whole) p$claims_cost * p$exposure else p$average_cost
  column <- if (whole) "claims_cost" else "average_cost"
  n <- nrow(p)
  at <- n + seq_len(nrow(f))
  low <- f[[paste0(column, "_lower")]]
  high <- f[[paste0(column, "_upper")]]
  name <- paste(netsimr_percent_typed(projection$level), "interval")
  bars <- function(at, y, colour, name) netsimr_layer_rects(at - 0.42, at + 0.42, 0, y, colour, name = name, values = y)
  known <- which(is.finite(past))
  shown <- is.finite(low) & is.finite(high)
  netsimr_chart_model(c(0.4, max(at) + 0.6), netsimr_zero_range(c(past[known], f[[column]], high[shown])), "Period", if (whole) "Claims cost" else "Average cost of a claim", c(
    list(bars(known, past[known], cit_colours$other, "So far"), bars(at, f[[column]], cit_colours$total, "Projected")),
    lapply(which(shown), function(i) netsimr_layer_line(rep(at[i], 2), c(low[i], high[i]), "muted", name = name, lwd = 3, tip = FALSE)),
    if (any(shown)) list(netsimr_layer_points(at[shown], low[shown], "muted", "From", size = 0.8, key = name), netsimr_layer_points(at[shown], high[shown], "muted", "To", size = 0.8, key = name))
  ), list(list(label = "So far", colour = cit_colours$other, type = "bar"), list(label = "Projected", colour = cit_colours$total, type = "bar"), list(label = name, colour = "muted", type = "line")),
  dark, x_labels = c(p$period, f$period))
}

# ---- Tables and figures, shared by the page and the report ----

cit_signed <- function(x, scale = x) {
  text <- netsimr_amount(x, scale = scale)
  ifelse(is.finite(x) & x > 0 & grepl("[1-9]", text), paste0("+", text), text)
}
cit_rate <- function(x) ifelse(is.finite(x), formatC(x, format = "fg", digits = 4, big.mark = ","), netsimr_dash)

cit_steps_cells <- function(x) {
  s <- inflation_total(x)
  p <- x$periods$period[x$periods$claims > 0]
  change <- c(s$inflation, s$mix, s$large)
  scale <- c(s$from, s$to)
  data.frame(Step = c(paste("Average cost of", p[1]), "Inflation", "Mix of claims", "Large losses", paste("Average cost of", p[length(p)])),
             Amount = c(netsimr_amount(s$from, scale), cit_signed(change, scale), netsimr_amount(s$to, scale)),
             `Share of the first` = c("", netsimr_signed_percent(change / s$from), ""), check.names = FALSE, stringsAsFactors = FALSE)
}
cit_steps_note <- "Inflation is the change of the cost of the same claims; the mix is that of there being more of the dear types, or of the cheap ones."

cit_period_cells <- function(x) {
  p <- x$periods
  s <- x$steps[match(p$period, x$steps$period), ]
  out <- data.frame(Period = p$period, Claims = netsimr_count(p$claims), check.names = FALSE, stringsAsFactors = FALSE)
  if (any(is.finite(p$frequency))) out$Frequency <- cit_rate(p$frequency)
  out$`Average cost` <- netsimr_amount(p$average_cost)
  scale <- p$average_cost
  out$Inflation <- cit_signed(s$inflation, scale)
  out$Mix <- cit_signed(s$mix, scale)
  if (!is.null(x$large_loss)) {
    out$`Large losses` <- cit_signed(s$large_losses, scale)
    out$`Large claims` <- netsimr_count(p$large_claims)
  }
  out$`Inflation %` <- netsimr_signed_percent(p$inflation)
  if (any(is.finite(p$claims_cost))) out$`Claims cost per exposure` <- netsimr_amount(p$claims_cost)
  out
}
cit_period_note <- function(x) {
  paste0("Inflation, mix", if (!is.null(x$large_loss)) " and large losses", ": what each adds to the average cost of the period before, and Inflation % its rate. ",
         "The figures allow for the claims and cost factors. The parts from first to last compare those two periods alone, so they are not the sums of these.")
}

cit_trend_cells <- function(x) {
  t <- x$trends
  interval <- ifelse(is.finite(t$lower), paste(netsimr_signed_percent(t$lower), "to", netsimr_signed_percent(t$upper)), netsimr_dash)
  data.frame(Measure = t$measure, `Change a year` = netsimr_signed_percent(t$trend), Interval = interval, Periods = netsimr_count(t$periods), check.names = FALSE, stringsAsFactors = FALSE)
}
cit_trend_note <- function(x) {
  paste0("The ", netsimr_percent_typed(x$level), " interval is of the trend's line. The average cost has the inflation, the mix and the large losses in it.",
         if (!any(is.finite(x$periods$frequency))) " The frequency and the claims cost need the exposure of the periods.")
}

cit_type_cells <- function(x) {
  t <- x$types
  used <- x$periods$period[x$periods$used]
  scale <- c(t$first_cost, t$last_cost)
  out <- data.frame(Type = t$type, Claims = netsimr_count(t$claims), s0 = netsimr_percent(t$first_share), s1 = netsimr_percent(t$last_share),
                    c0 = netsimr_amount(t$first_cost, scale), c1 = netsimr_amount(t$last_cost, scale), `Inflation a year` = netsimr_signed_percent(t$trend),
                    Interval = ifelse(is.finite(t$lower), paste(netsimr_signed_percent(t$lower), "to", netsimr_signed_percent(t$upper)), netsimr_dash),
                    check.names = FALSE, stringsAsFactors = FALSE)
  ends <- c(used[1], used[length(used)])
  names(out)[3:6] <- c(paste("Share", ends), paste("Average", ends))
  out
}
cit_type_note <- function(x) {
  paste0(if (!is.null(x$large_loss)) "The averages leave out what claims cost above the large loss amount. ", "A type with few claims has a wide interval: its trend may be chance.",
         if (any(x$periods$amount_factor[x$periods$used] != 1)) " The cost factor of a period is the same for every type: a type that develops less than the others has a trend too high here.")
}

cit_unfinished_note <- function(x) paste(inflation_unfinished_words(x), "Enter it in Periods left out on the Trends tab.")

cit_size_cells <- function(x) {
  t <- x$sizes
  used <- x$periods$period[x$periods$used]
  scale <- c(t$first, t$last)
  out <- data.frame(Size = cit_size_names(t$quantile), c0 = netsimr_amount(t$first, scale), c1 = netsimr_amount(t$last, scale), `Change a year` = netsimr_signed_percent(t$trend),
                    Interval = ifelse(is.finite(t$lower), paste(netsimr_signed_percent(t$lower), "to", netsimr_signed_percent(t$upper)), netsimr_dash), check.names = FALSE, stringsAsFactors = FALSE)
  names(out)[2:3] <- c(used[1], used[length(used)])
  out
}
cit_size_note <- "The amounts that a quarter, half, three quarters and so on of the claims are below. A change of the mix moves them too: compare with the trends by type."

cit_window_cells <- function(x) {
  w <- x$windows
  data.frame(Periods = paste0("From ", w$from, " (", w$periods, ")"), Frequency = netsimr_signed_percent(w$frequency), Inflation = netsimr_signed_percent(w$inflation),
             `Average cost` = netsimr_signed_percent(w$average_cost), `Claims cost` = netsimr_signed_percent(w$claims_cost), check.names = FALSE, stringsAsFactors = FALSE)
}
cit_window_note <- "The change a year on fewer of the latest periods, without those left out. A trend that differs much between the rows is not steady: choose the periods most like those to come."

cit_projection_cells <- function(projection) {
  f <- projection$projection
  between <- function(column, format = netsimr_amount) ifelse(is.finite(f[[paste0(column, "_lower")]]), paste(format(f[[paste0(column, "_lower")]]), "to", format(f[[paste0(column, "_upper")]])), netsimr_dash)
  out <- data.frame(Period = f$period, check.names = FALSE, stringsAsFactors = FALSE)
  if (!is.null(f$claims_cost)) {
    out$Exposure <- netsimr_amount(f$exposure)
    out$Claims <- netsimr_count(f$claims)
  }
  out$`Average cost` <- netsimr_amount(f$average_cost)
  if (is.null(f$claims_cost)) {
    out$Interval <- between("average_cost")
  } else {
    out$`Claims cost` <- netsimr_amount(f$claims_cost)
    out$Interval <- between("claims_cost")
    out$`Per exposure` <- netsimr_amount(f$cost_per_exposure)
  }
  out
}
cit_parts_cells <- function(projection) {
  f <- projection$projection
  row <- function(what, column, format) {
    known <- is.finite(f[[paste0(column, "_lower")]])
    data.frame(Period = f$period, Figure = what, Projected = format(f[[column]]), From = ifelse(known, format(f[[paste0(column, "_lower")]]), netsimr_dash),
               To = ifelse(known, format(f[[paste0(column, "_upper")]]), netsimr_dash), stringsAsFactors = FALSE)
  }
  rbind(if (!is.null(f$frequency)) row("Frequency", "frequency", cit_rate), row("Average cost", "average_cost", netsimr_amount))
}
cit_projection_note <- function(projection) {
  own <- projection$own
  paste0("With inflation of ", netsimr_signed_percent(projection$inflation), " a year (", if (own[["inflation"]]) "your own" else "measured", ")",
         if (is.finite(projection$frequency_trend)) paste0(" and a frequency trend of ", netsimr_signed_percent(projection$frequency_trend), " (", if (own[["frequency"]]) "your own" else "measured", ")"),
         if (projection$mix_trend != 0) paste0(", a mix that adds ", netsimr_signed_percent(projection$mix_trend)),
         if (projection$exposure_growth != 0) paste0(", with exposure growing by ", netsimr_signed_percent(projection$exposure_growth)),
         if (own[["inflation"]] || own[["frequency"]]) ", from the level measured for the latest period",
         ". The interval is the ", netsimr_percent_typed(projection$level), " one of a period's figure. It does not allow for a trend that changes.")
}

# Headline figures, for the page and the report.
cit_change_figures <- function(x) {
  s <- inflation_total(x)
  p <- x$periods[x$periods$claims > 0, ]
  part <- function(label, value, icon, note) list(label = label, value = cit_signed(value, c(s$from, s$to)), icon = icon, note = note)
  list(
    list(label = "Average cost", value = netsimr_signed_percent(s$to / s$from - 1), icon = "coins", note = paste("From", netsimr_amount(s$from), "in", p$period[1], "to", netsimr_amount(s$to), "in", p$period[nrow(p)])),
    part("Inflation", s$inflation, "arrow-trend-up", paste0(netsimr_signed_percent(p$index[nrow(p)] / p$index[1] - 1), " on the same claims")),
    part("Mix of claims", s$mix, "layer-group", if (nrow(x$types) > 1) paste("Of", nrow(x$types), "types") else if (identical(x$types$type, "All claims")) "No types were given" else "The claims are of one type"),
    part("Large losses", s$large, "bolt", if (is.null(x$large_loss)) "No amount was given for them" else paste("Above", netsimr_amount(x$large_loss), "in", x$periods$period[nrow(x$periods)], "prices")))
}
cit_trend_figures <- function(x, published = NA_real_) {
  tile <- function(name, icon) {
    t <- x$trends[x$trends$measure == name, ]
    list(label = name, value = netsimr_signed_percent(t$trend), icon = icon,
         note = if (!is.finite(t$trend)) "Enter the exposure of the periods" else if (is.finite(t$lower)) paste(netsimr_signed_percent(t$lower), "to", netsimr_signed_percent(t$upper)) else "Too few periods for an interval")
  }
  inflation <- x$trends$trend[x$trends$measure == "Inflation"]
  out <- list(tile("Inflation", "arrow-trend-up"), tile("Frequency", "wave-square"), tile("Claims cost", "coins"))
  if (is.finite(published)) {
    out <- c(out, list(list(label = "Above published", value = netsimr_signed_percent((1 + inflation) / (1 + published) - 1), icon = "scale-unbalanced",
                            note = paste("Over published inflation of", netsimr_percent_typed(published), "a year"))))
  }
  out
}
cit_projection_figures <- function(projection) {
  f <- projection$projection[1, ]
  range <- function(column) if (is.finite(f[[paste0(column, "_lower")]])) paste(netsimr_amount(f[[paste0(column, "_lower")]]), "to", netsimr_amount(f[[paste0(column, "_upper")]]))
  Filter(Negate(is.null), list(
    if (!is.null(f$claims_cost)) list(label = paste("Claims cost of", f$period), value = netsimr_amount(f$claims_cost), icon = "coins", note = range("claims_cost")),
    if (!is.null(f$claims)) list(label = "Claims", value = netsimr_count(f$claims), icon = "file-lines", note = paste("Of an exposure of", netsimr_amount(f$exposure))),
    list(label = "Average cost", value = netsimr_amount(f$average_cost), icon = "receipt", note = range("average_cost")),
    if (!is.null(f$cost_per_exposure)) list(label = "Cost per exposure", value = netsimr_amount(f$cost_per_exposure), icon = "scale-balanced", note = "What a unit of exposure costs in claims")))
}

# The growth of the claims cost per unit of exposure of a projection: what NetRateChange calls the claims trend.
cit_claims_trend <- function(projection) {
  (1 + projection$inflation) * (1 + if (is.finite(projection$frequency_trend)) projection$frequency_trend else 0) * (1 + projection$mix_trend) - 1
}

# The settings file of the tool (see write_settings_file()): the inputs it keeps with their kind. The columns chosen and
# the periods' figures typed in are kept as vectors.
cit_settings_tool <- "Claims inflation tool"
cit_settings_version <- 1L
cit_settings_inputs <- c(
  source = "radio", header = "switch", sep = "radio", dec = "radio", period = "radio", first_period = "text", last_period = "text", large_loss = "numeric", threshold_trend = "numeric",
  trend_periods = "numeric", exclude = "text", level = "numeric", published = "numeric", ahead = "numeric", own_inflation = "numeric",
  own_frequency = "numeric", exposure_growth = "numeric", mix_trend = "switch", projection_level = "numeric"
)

cit_index_note <- "Where the average cost rises faster than the inflation, the claims themselves changed: more of the dear types, or large losses."
