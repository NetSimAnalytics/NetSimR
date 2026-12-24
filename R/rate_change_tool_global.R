#' Run the rate change monitoring application
#'
#' @description Opens NetRateChange, a shiny application for monitoring the rates of a book of
#'   renewals: it splits the change of the premium into exposure, limit, deductible and other
#'   terms, and the rate (the risk-adjusted rate change, RARC); compares the premium charged
#'   with the technical premium; and compares the planned loss ratios and rate changes with
#'   what happened. The figures are shown by class, underwriter, month or any other column,
#'   with charts, downloads and a report.
#' @return A shiny app object. Printing it, as happens when the function is
#'   called at the console, opens the application; it can also be passed to
#'   \code{shiny::runApp()}.
#' @seealso \code{\link{rate_change}} and \code{\link{plan_against_actual}}, the functions behind
#'   the application, and the package's other applications.
#' @export
#' @examples
#' if (interactive()) {
#'   run_shiny_rate_change_tool()
#' }
run_shiny_rate_change_tool <- function() {
  shinyApp(ui = rate_change_tool_UI, server = rate_change_tool_Server, onStart = shiny_tool_on_start)
}

# Internal helpers for the rate change tool.

# The columns of a file of renewals the tool reads: the input that chooses each, its label, and
# the name rate_change() has for it.
rch_columns <- data.frame(
  id = c("col_policy", "col_date", "col_class", "col_expiring_premium", "col_renewing_premium", "col_technical_premium",
         "col_expiring_exposure", "col_renewing_exposure", "col_expiring_limit", "col_renewing_limit",
         "col_expiring_deductible", "col_renewing_deductible", "col_other_change"),
  name = c("policy", "renewal_date", "class", "expiring_premium", "renewing_premium", "technical_premium", "expiring_exposure",
           "renewing_exposure", "expiring_limit", "renewing_limit", "expiring_deductible", "renewing_deductible", "other_change"),
  label = c("Policy number", "Renewal date", "Class", "Expiring premium", "Renewing premium", "Technical premium",
            "Expiring exposure", "Renewing exposure", "Expiring limit", "Renewing limit", "Expiring deductible",
            "Renewing deductible", "Other changes of the cover"),
  stringsAsFactors = FALSE
)

# The columns of a file of plans and results.
rch_plan_columns <- data.frame(
  id = c("plan_col_year", "plan_col_class", "plan_col_premium", "plan_col_plan_lr", "plan_col_actual_lr", "plan_col_plan_rate",
         "plan_col_actual_rate"),
  name = c("year", "class", "premium", "plan_loss_ratio", "actual_loss_ratio", "plan_rate_change", "actual_rate_change"),
  label = c("Underwriting year", "Class", "Premium", "Planned loss ratio", "Actual loss ratio", "Planned rate change",
            "Achieved rate change"),
  stringsAsFactors = FALSE
)

# For each column the tool uses, the first of a file's `names` that is its own name or, from `fits`,
# is one it could be; "" when there is none. `text` has the names in plain letters.
rch_first_fits <- function(wanted, names, text, fits) {
  vapply(wanted, function(name) c(names[text == name], names[fits[[name]]], "")[1], character(1))
}

# The column of a file that looks like each of the tool's, "" when none does: a name that is the
# tool's own first, then one whose words fit.
rch_guess_columns <- function(names) {
  text <- tolower(gsub("[^A-Za-z0-9]+", "_", names))
  old <- grepl("expir|prior|previous|last|(^|_)old|(^|_)ly(_|$)|before", text)
  new <- grepl("renew|(^|_)new|this_year|(^|_)ty(_|$)|current|after|quoted|charged", text) & !old
  technical <- grepl("technical|benchmark|walk_?away|model_|target", text)
  is <- function(pattern) grepl(pattern, text)
  premium <- is("premium|gwp|(^|_)price") & !technical
  exposure <- is("exposure|sum_insured|(^|_)tiv(_|$)|(^|_)si(_|$)|turnover|revenue|payroll")
  limit <- is("limit")
  deductible <- is("deductible|excess|retention|attachment")
  fits <- list(
    policy = is("policy|contract|reference|(^|_)umr") & !premium & !limit & !exposure & !deductible, renewal_date = is("date|inception|incept"),
    class = is("class|(^|_)lob(_|$)|line_of_business|product"), expiring_premium = premium & old, renewing_premium = premium & new,
    technical_premium = technical, expiring_exposure = exposure & old, renewing_exposure = exposure & new,
    expiring_limit = limit & old, renewing_limit = limit & new, expiring_deductible = deductible & old,
    renewing_deductible = deductible & new, other_change = is("other_change|terms_and_cond|coverage_change|breadth|t_c"))
  rch_first_fits(rch_columns$name, names, text, fits)
}
rch_guess_plan_columns <- function(names) {
  text <- tolower(gsub("[^A-Za-z0-9]+", "_", names))
  is <- function(pattern) grepl(pattern, text)
  plan <- is("plan|budget|target|expected")
  ratio <- is("loss_ratio|(^|_)u?lr(_|$)|gulr|ulr")
  rate <- is("rate_change|rarc|(^|_)rate")
  fits <- list(year = is("year|(^|_)uwy|(^|_)yoa"), class = is("class|(^|_)lob(_|$)|line_of_business|product"),
               premium = is("premium|gwp|income"), plan_loss_ratio = ratio & plan, actual_loss_ratio = ratio & !plan,
               plan_rate_change = rate & plan & !ratio, actual_rate_change = rate & !plan & !ratio)
  rch_first_fits(rch_plan_columns$name, names, text, fits)
}

# A column of a file as numbers, NA where it is empty or says so ("n/a", "none", "-"). Text that
# is not a number stops, naming it: a premium of "TBC" must not pass for a policy that lapsed.
# With `shares`, "5%" is 0.05, and so is 5 when the file writes percentages (`percent`).
rch_numbers <- function(x, name, dec = ".", shares = FALSE, percent = FALSE) {
  if (is.logical(x)) x <- as.numeric(x)
  signs <- rep(FALSE, length(x))
  if (is.numeric(x)) out <- as.numeric(x) else {
    text <- trimws(as.character(x))
    text[!validUTF8(text)] <- "?"
    empty <- is.na(text) | tolower(text) %in% c("", "-", "n/a", "na", "none", "nil", "null", intToUtf8(8211), intToUtf8(8212))
    if (shares) {
      signs <- !empty & grepl("%$", text)
      text <- trimws(sub("%$", "", text))
    }
    out <- netsimr_as_numeric(text, dec)
    out[empty] <- NA
    bad <- which(!empty & is.na(out))
    if (length(bad)) {
      stop("the column '", name, "' has ", if (length(bad) == 1) "a value that is not a number" else paste(length(bad), "values that are not numbers"),
           ", such as '", substr(as.character(x)[bad[1]], 1, 30), "' in row ", format(bad[1], big.mark = ","), " of the data.", call. = FALSE)
    }
  }
  if (shares) ifelse(signs | percent, out / 100, out) else out
}

# Whether the numbers of a file's loss ratios, or its other changes, look like percentages.
rch_looks_percent <- function(x, dec = ".", ratio = FALSE) {
  values <- tryCatch(rch_numbers(x, "", dec, shares = TRUE), error = function(e) NA_real_)
  values <- abs(values[is.finite(values)])
  if (!length(values)) return(FALSE)
  if (ratio) stats::median(values) > 3 else max(values) > 1
}

# What to say when the rate changes of a file of plans look written in another way than its loss ratios,
# as one setting, `percent`, says how both are; NULL when they do not. `results` has them as read.
rch_mixed_units <- function(results, percent) {
  if (!isTRUE(stats::median(results$plan_loss_ratio, na.rm = TRUE) <= 3)) return(NULL)
  for (x in list(results$plan_rate_change, results$actual_rate_change)) {
    most <- max(0, abs(x[is.finite(x)]))
    like <- if (!percent && most > 1) "percentages, and the loss ratios like shares" else
      if (percent && most > 0 && most < 0.01) "shares, and the loss ratios like percentages"
    if (!is.null(like)) {
      return(paste0("The rate changes of the file look like ", like, ": the largest rate change is read as ", netsimr_percent(most, 2),
                    ". Write both in the same way in the file."))
    }
  }
}

# The renewals as rate_change() takes them, from the columns chosen (named by `name`).
rch_renewals <- function(df, columns, dec = ".", percent = FALSE) {
  columns <- columns[nzchar(columns)]
  out <- list()
  for (name in intersect(rate_change_numbers, names(columns))) {
    out[[name]] <- rch_numbers(df[[columns[[name]]]], columns[[name]], dec, shares = name == "other_change", percent = percent)
  }
  if ("class" %in% names(columns)) out$class <- trimws(as.character(df[[columns[["class"]]]]))
  as.data.frame(out, stringsAsFactors = FALSE)
}

# The ways a class's changes of limit and deductible can be valued.
rch_methods <- c("Not valued" = "none", "Exposure curve (property)" = "curve", "% per doubling of the limit" = "doubling",
                 "LogNormal claim sizes" = "lognormal", "Pareto claim sizes" = "pareto")
rch_curves <- c("Swiss Re Y1" = "Y1", "Swiss Re Y2" = "Y2", "Swiss Re Y3" = "Y3", "Swiss Re Y4" = "Y4", "Lloyd's" = "Lloyds")
rch_max_classes <- 20L
# the fields of a class's method, with their defaults
rch_term_fields <- list(method = "none", curve = "Y3", doubling = 20, meanlog = 10, sdlog = 2, alpha = 1.5, minimum = 10000)
rch_example_terms <- list(Property = list(method = "curve", curve = "Y3"), Liability = list(method = "doubling", doubling = 20),
                          Cyber = list(method = "lognormal", meanlog = 11, sdlog = 2))

# The input of a field of a class's method: an id of its own for each class, whatever its name.
rch_term_id <- function(field, class) paste0("term_", field, "_", substr(digest::digest(enc2utf8(class), algo = "md5", serialize = FALSE), 1, 10))

# The entry of rate_change()'s terms for a class from its fields, NULL when it is not valued.
rch_term_entry <- function(v, class) {
  number <- function(field, what, above = 0) {
    x <- v[[field]]
    if (!is.numeric(x) || length(x) != 1 || !is.finite(x) || x <= above) stop("Enter ", what, " of ", class, ".", call. = FALSE)
    x
  }
  switch(v$method,
         curve = list(curve = v$curve),
         doubling = {
           z <- number("doubling", "the % per doubling")
           if (z >= 100) stop("The % per doubling of ", class, " must be below 100.", call. = FALSE)
           list(doubling = z / 100)
         },
         lognormal = list(severity = "LogNormal", severity_params = c(number("meanlog", "the meanlog", -Inf), number("sdlog", "the sdlog, above 0,"))),
         pareto = list(severity = "Pareto", severity_params = c(number("alpha", "the alpha, above 0,"), number("minimum", "the smallest claim, above 0,"))),
         NULL)
}

# The columns a file can be summed up by: not the numbers the tool reads, a policy number or text of
# very many values. The class comes first.
rch_segments <- function(df, columns) {
  taken <- unname(columns[setdiff(names(columns), "class")])
  first <- unname(columns["class"])
  names <- setdiff(netsimr_grouping_columns(df), taken)
  c(intersect(first, names), setdiff(names, first))
}

# The months of a column of dates, in order: "Jan 2026".
rch_months <- function(x) {
  date <- claims_listing_dates(x, "the renewal date")
  key <- format(date, "%Y-%m")
  levels <- sort(unique(key[!is.na(key)]))
  if (length(levels) == 0) return(factor(rep(NA_character_, length(x))))
  first <- as.Date(paste0(levels, "-01"))
  labels <- paste(c("Jan", "Feb", "Mar", "Apr", "May", "Jun", "Jul", "Aug", "Sep", "Oct", "Nov", "Dec")[as.integer(format(first, "%m"))],
                  format(first, "%Y"))
  factor(key, levels = levels, labels = labels)
}
# The choice of the renewal month beside the file's columns, whose `names` can have that name too.
rch_month_choice <- function(names) {
  stats::setNames("(month)", if ("renewal month" %in% tolower(names)) "Renewal month (from the date)" else "Renewal month")
}

# A difference of loss ratios in points: "+2.8 pts".
rch_points <- function(x) {
  out <- netsimr_signed_percent(x)
  sub("%$", " pts", out)
}

# ---- Charts ----

rch_colours <- list(up = "#10b981", down = "#ef4444", total = "#c026d3", plan = "#3b82f6", actual = "#f97316")

# From the expiring premium to the renewing one, each step as a share of the expiring premium.
rch_steps_chart <- function(total, dark = FALSE) {
  s <- rate_change_steps(total)[2:6, ]
  value <- s$amount / total$expiring_premium
  end <- cumsum(value)
  start <- c(0, end[-5])
  labels <- c(s$step, "Premium change")
  bar <- function(at, y0, y1, values, colour, name) {
    if (length(at)) netsimr_layer_rects(at - 0.38, at + 0.38, pmin(y0, y1), pmax(y0, y1), colour, name = name, values = values)
  }
  up <- which(value >= 0)
  down <- which(value < 0)
  layers <- list(bar(up, start[up], end[up], value[up], rch_colours$up, "Adds"),
                 bar(down, start[down], end[down], value[down], rch_colours$down, "Takes away"),
                 bar(6, 0, end[5], end[5], rch_colours$total, "In all"), netsimr_layer_hline(0, "muted", lty = 1, lwd = 1))
  legend <- list(list(label = "Adds", colour = rch_colours$up, type = "bar"), list(label = "Takes away", colour = rch_colours$down, type = "bar"),
                 list(label = "In all", colour = rch_colours$total, type = "bar"))
  netsimr_chart_model(c(0.4, 6.6), netsimr_zero_range(c(start, end)), "What changed", "Share of the expiring premium", layers, legend, dark,
                      x_labels = labels, y_percent = TRUE)
}

# The rate change of each value of a column, with the change of its premium.
rch_segment_chart <- function(table, name, dark = FALSE) {
  chart <- netsimr_category_chart(table$level, bars = list(name = "Risk-adjusted rate change", values = table$rate_change, colour = rch_colours$total),
                                  x_title = name, y_title = "Change", dark = dark, y_percent = TRUE)
  # points, not a line: classes and underwriters have no order
  chart$ylim <- netsimr_zero_range(c(table$rate_change, table$premium_change))
  chart$layers <- c(chart$layers, list(netsimr_layer_points(seq_len(nrow(table)), table$premium_change, rch_colours$actual, "Premium change", size = 1.3),
                                       netsimr_layer_hline(0, "muted", lty = 1, lwd = 1)))
  chart$legend <- list(list(label = "Risk-adjusted rate change", colour = rch_colours$total, type = "bar"),
                       list(label = "Premium change", colour = rch_colours$actual, type = "point"))
  chart
}

# The policies by their rate change, in bands of 2.5 points; those beyond 40% are in the end bands.
rch_spread_chart <- function(policies, dark = FALSE) {
  x <- policies$rate_change[!is.na(policies$rate_change)]
  step <- 0.025
  low <- max(-0.4, floor(min(x) / step + 1e-9) * step)
  high <- max(low + step, min(0.4, ceiling(max(x) / step - 1e-9) * step))
  breaks <- seq(low, high, by = step)
  if (utils::tail(breaks, 1) < high - 1e-9) breaks <- c(breaks, high)
  counts <- tabulate(findInterval(pmin(pmax(x, low), high), breaks, rightmost.closed = TRUE), length(breaks) - 1)
  chart <- netsimr_histogram_chart(breaks, counts, "Risk-adjusted rate change", "Policies", dark)
  chart$x_percent <- TRUE
  chart$layers[[1]]$colour <- rch_colours$total
  chart$layers <- c(chart$layers, list(netsimr_layer_vline(0, "muted", lty = 2)))
  chart
}

# The price adequacy of each value of a column, against the technical premium.
rch_adequacy_chart <- function(table, name, dark = FALSE) {
  chart <- netsimr_category_chart(table$level, bars = list(name = "Price adequacy", values = table$adequacy, colour = rch_colours$total),
                                  x_title = name, y_title = "Premium over technical premium", dark = dark, y_percent = TRUE)
  chart$ylim <- netsimr_zero_range(c(table$adequacy, 1))
  chart$layers <- c(chart$layers, list(netsimr_layer_hline(1, rch_colours$down, lty = 2, lwd = 1.6, key = "Technical premium")))
  chart$legend <- list(list(label = "Price adequacy", colour = rch_colours$total, type = "bar"),
                       list(label = "Technical premium", colour = rch_colours$down, type = "line", lty = 2))
  chart
}

# Each renewed policy by its rate change and its price adequacy: below the line and left of it are
# the policies under the technical premium whose rate fell. At most 5,000 are drawn.
rch_scatter_chart <- function(policies, dark = FALSE) {
  p <- policies[!is.na(policies$rate_change) & !is.na(policies$adequacy), , drop = FALSE]
  if (nrow(p) > 5000) p <- p[round(seq(1, nrow(p), length.out = 5000)), , drop = FALSE]
  # (the axes hold 98% of the policies: a few far off would squeeze the rest together)
  window <- function(x, at) range(stats::quantile(x, c(0.01, 0.99), names = FALSE), at)
  inside <- function(x, r) x >= r[1] & x <= r[2]
  xlim <- window(p$rate_change, 0) + c(-0.02, 0.02)
  ylim <- window(p$adequacy, 1) + c(-0.02, 0.02)
  p <- p[inside(p$rate_change, xlim) & inside(p$adequacy, ylim), , drop = FALSE]
  worst <- p$rate_change < 0 & p$adequacy < 1
  soft <- function(colour) paste0(colour, "99")
  points <- function(which, colour, name) if (any(which)) netsimr_layer_points(p$rate_change[which], p$adequacy[which], soft(colour), name, size = 0.6)
  netsimr_chart_model(xlim, ylim, "Risk-adjusted rate change", "Price adequacy",
                      list(netsimr_layer_vline(0, "muted"), netsimr_layer_hline(1, "muted"), points(!worst, rch_colours$plan, "Other policies"),
                           points(worst, rch_colours$down, "Below technical, and falling")),
                      legend = list(list(label = "Below technical, and falling", colour = rch_colours$down, type = "point"),
                                    list(label = "Other policies", colour = rch_colours$plan, type = "point")),
                      dark = dark, y_percent = TRUE, x_percent = TRUE)
}

# The planned, actual and on-level loss ratios of the years: `years` is a table of
# plan_against_actual().
rch_plan_chart <- function(years, dark = FALSE) {
  on_level <- if (all(is.finite(years$on_level_loss_ratio))) {
    list(list(name = "Actual, at the latest rates", values = years$on_level_loss_ratio, colour = rch_colours$total))
  }
  netsimr_category_chart(as.character(years$year),
                         lines = c(list(list(name = "Plan", values = years$plan_loss_ratio, colour = rch_colours$plan),
                                        list(name = "Actual", values = years$actual_loss_ratio, colour = rch_colours$actual)), on_level),
                         x_title = "Underwriting year", y_title = "Loss ratio", dark = dark, y_percent = TRUE)
}

# The difference between the actual and the planned loss ratios, and the part from the rates.
rch_difference_chart <- function(years, dark = FALSE) {
  rates <- if (any(is.finite(years$rate_effect))) list(list(name = "From rates other than planned", values = years$rate_effect, colour = rch_colours$plan))
  netsimr_category_chart(as.character(years$year), bars = list(name = "Actual less plan", values = years$difference, colour = rch_colours$actual),
                         lines = or_default(rates, list()), x_title = "Underwriting year", y_title = "Points of loss ratio", dark = dark,
                         y_percent = TRUE)
}

# ---- Tables, shared by the page and the report ----

# A total of rate_change() with the name of its row, below the rows of a table by a column.
rch_with_total <- function(table, total, name) {
  shown <- table[setdiff(names(table), "by")]
  rbind(shown, cbind(level = name, total))
}

rch_rate_cells <- function(table, total, name) {
  t <- rch_with_total(table, total, "Total")
  effect <- function(x) netsimr_signed_percent(x / t$expiring_premium)
  out <- data.frame(level = t$level, assessed = netsimr_count(t$assessed), expiring = netsimr_amount(t$expiring_premium),
                    renewing = netsimr_amount(t$renewing_premium), change = netsimr_signed_percent(t$premium_change),
                    exposure = effect(t$exposure_effect), terms = effect(t$limit_effect + t$deductible_effect + t$other_effect),
                    rate = netsimr_signed_percent(t$rate_change), retention = netsimr_percent(t$retention), stringsAsFactors = FALSE)
  names(out) <- c(name, "Policies", "Expiring", "Renewing", "Change", "Exposure", "Terms", "Rate change", "Retention")
  out
}
rch_rate_note <- paste("Policies renewed with a rate change, and their premiums. Exposure and terms (limit, deductible and other changes) as",
                       "shares of the expiring premium. The retention is of the expiring premium of all policies due.")

rch_adequacy_cells <- function(table, total, name) {
  t <- rch_with_total(table, total, "Total")
  out <- data.frame(level = t$level, charged = netsimr_amount(t$priced_premium), technical = netsimr_amount(t$technical_premium),
                    adequacy = netsimr_percent(t$adequacy), below = netsimr_percent(t$share_below), new = netsimr_amount(t$priced_new_premium),
                    stringsAsFactors = FALSE)
  names(out) <- c(name, "Premium", "Technical premium", "Price adequacy", "Written below technical", "Of it new business")
  out
}
rch_adequacy_note <- "Policies renewed and new, with a technical premium. Written below technical: the share of the premium that is on policies charged less than their technical premium."

rch_plan_year_cells <- function(years) {
  data.frame(`Underwriting year` = as.character(years$year), Premium = netsimr_amount(years$premium), Plan = netsimr_percent(years$plan_loss_ratio),
             Actual = netsimr_percent(years$actual_loss_ratio), Difference = rch_points(years$difference),
             `From rates` = rch_points(years$rate_effect), `From claims` = rch_points(years$claims_effect),
             `At latest rates` = netsimr_percent(years$on_level_loss_ratio), check.names = FALSE, stringsAsFactors = FALSE)
}
rch_plan_class_cells <- function(by_class, next_year) {
  out <- data.frame(Class = by_class$class, Plan = netsimr_percent(by_class$plan_loss_ratio), Actual = netsimr_percent(by_class$actual_loss_ratio),
                    Difference = rch_points(by_class$difference), over = paste(by_class$over, "of", by_class$years),
                    Chance = netsimr_percent(by_class$chance), latest = netsimr_percent(by_class$on_level_loss_ratio),
                    following = netsimr_percent(by_class$next_loss_ratio), stringsAsFactors = FALSE)
  names(out)[5:8] <- c("Years over plan", "By chance", "At latest rates", paste("Indicated for", next_year))
  out
}
rch_plan_note <- paste("From rates: what the achieved rate change, other than the planned one, did to the planned loss ratio; from claims: the rest.",
                       "At latest rates: the actual loss ratio with the later years' rate changes and claims trend.")
rch_class_note <- paste("Weighted by premium. By chance: the probability of at least as many years over plan if each year were as likely to be",
                        "over as under; a small one suggests that the plans are too low. The indicated loss ratio is the one at the latest rates,",
                        "with a year of claims trend and the planned rate change.")

# The headline figures, shared by the page and the report.
rch_figures <- function(result) {
  t <- result$total
  left <- sum(result$policies$status == "renewed") - t$assessed
  list(
    list(label = "Risk-adjusted rate change", value = netsimr_signed_percent(t$rate_change), icon = "scale-balanced",
         note = "The premium against last year's rate for this year's risk"),
    list(label = "Premium change", value = netsimr_signed_percent(t$premium_change), icon = "arrow-trend-up",
         note = paste("From", netsimr_amount(t$expiring_premium), "to", netsimr_amount(t$renewing_premium))),
    list(label = "Retention", value = netsimr_percent(t$retention), icon = "rotate",
         note = paste0("Of the expiring premium; ", netsimr_count(t$lapsed), " lapsed, ", netsimr_count(t$new), " new")),
    list(label = "Policies compared", value = netsimr_count(t$assessed), icon = "file-contract",
         note = if (left > 0) paste(netsimr_count(left), "renewed without a rate change: see Left out") else "All those renewed")
  )
}

# The policies with their figures: the columns of the file, then what the tool worked out, named so
# that no column of the file is lost.
rch_export <- function(data, result) {
  added <- result$policies[c("status", "exposure_effect", "limit_effect", "deductible_effect", "other_effect", "as_if_premium",
                             "premium_change", "rate_change", "adequacy", "problem")]
  netsimr_add_columns(data, added)
}

# The settings file of the tool (see write_settings_file()): the inputs it keeps with their kind. The
# columns chosen, each class's method and the plan typed in are kept as vectors.
rch_settings_tool <- "Rate change tool"
rch_settings_version <- 1L
rch_settings_inputs <- c(
  source = "radio", header = "switch", sep = "radio", dec = "radio", other_units = "radio",
  plan_source = "radio", plan_header = "switch", plan_sep = "radio", plan_dec = "radio", plan_units = "radio",
  plan_first = "numeric", plan_years = "numeric", plan_trend = "numeric", plan_next = "numeric"
)
rch_plan_fields <- c("premium", "plan_lr", "actual_lr", "plan_rate", "actual_rate")
rch_max_years <- 20L

# The steps of a rate_change() total in amounts, as a table.
rch_steps_cells <- function(total) {
  s <- rate_change_steps(total)
  middle <- 2:6
  share <- rep("", 7)
  share[middle] <- netsimr_signed_percent(s$amount[middle] / total$expiring_premium)
  amount <- netsimr_amount(s$amount)
  amount[middle] <- ifelse(round(s$amount[middle]) > 0, paste0("+", amount[middle]), amount[middle])
  data.frame(Step = s$step, Amount = amount, `Share of the expiring premium` = share, check.names = FALSE, stringsAsFactors = FALSE)
}

rch_adequacy_figures <- function(result) {
  t <- result$total
  p <- result$policies
  renewed <- p$status == "renewed" & !is.na(p$adequacy)
  new <- p$status == "new" & !is.na(p$adequacy)
  ratio <- function(which) if (any(which)) netsimr_percent(sum(p$renewing_premium[which]) / sum(p$technical_premium[which])) else netsimr_dash
  figures <- list(
    list(label = "Price adequacy", value = netsimr_percent(t$adequacy), icon = "bullseye",
         note = paste("Premium of", netsimr_amount(t$priced_premium), "against", netsimr_amount(t$technical_premium))),
    list(label = "Written below technical", value = netsimr_percent(t$share_below), icon = "arrow-down", note = "Of the premium with a technical premium"),
    list(label = "Renewals", value = ratio(renewed), icon = "rotate", note = paste(netsimr_count(sum(renewed)), "policies")),
    list(label = "New business", value = ratio(new), icon = "file-circle-plus", note = paste(netsimr_count(sum(new)), "policies"))
  )
  if (t$unpriced > 0) {
    figures <- c(figures, list(list(label = "No technical premium", value = netsimr_count(t$unpriced), icon = "circle-question",
                                    note = paste("Policies left out here, with a premium of", netsimr_amount(t$unpriced_premium)))))
  }
  figures
}

rch_plan_figures <- function(result) {
  t <- result$by_class[nrow(result$by_class), ]
  list(
    list(label = "Actual less plan", value = rch_points(t$difference), icon = "clipboard-list",
         note = paste(netsimr_percent(t$actual_loss_ratio), "against a plan of", netsimr_percent(t$plan_loss_ratio))),
    list(label = "Years over plan", value = paste(t$over, "of", t$years), icon = "calendar",
         note = if (is.finite(t$chance)) paste0("At least as many by chance: ", netsimr_percent(t$chance)) else "All on plan"),
    list(label = "From the rates", value = rch_points(t$rate_effect), icon = "scale-balanced",
         note = if (is.finite(t$rate_effect)) "Of the difference; the rest is claims" else "Needs the planned and achieved rate changes"),
    list(label = paste("Indicated for", result$next_year), value = netsimr_percent(t$next_loss_ratio), icon = "forward",
         note = if (is.finite(t$next_loss_ratio)) paste("At the latest rates:", netsimr_percent(t$on_level_loss_ratio)) else "Needs the achieved rate changes")
  )
}
