#' Run the data check application
#'
#' @description Opens NetDataCheck, a shiny application that checks a listing of claims before it is analysed: it finds
#'   values that cannot be read, claims that are there twice, dates that cannot be right, amounts that do not add up and
#'   classes written in several ways; makes the fixes you choose; compares the totals with those of the ledger; and
#'   gives the clean listing with a record of every change, and a report.
#' @return A shiny app object. Printing it, as happens when the function is
#'   called at the console, opens the application; it can also be passed to
#'   \code{shiny::runApp()}.
#' @seealso \code{\link{check_claims}} and \code{\link{clean_claims}}, the functions behind
#'   the application, and the package's other applications.
#' @export
#' @examples
#' if (interactive()) {
#'   run_shiny_data_check_tool()
#' }
run_shiny_data_check_tool <- function() {
  shinyApp(ui = data_check_tool_UI, server = data_check_tool_Server, onStart = shiny_tool_on_start)
}

# Internal helpers for the data check tool.

# The columns of a file of claims the tool reads: the input that chooses each, its name and its label.
dck_columns <- data.frame(id = paste0("col_", claims_check_fields$name), claims_check_fields[c("name", "label")], stringsAsFactors = FALSE)

# A guess at the columns of a file of claims from their names, "" for one without a guess.
dck_guess_columns <- function(names) {
  is <- netsimr_name_finder(names)
  free <- rep(TRUE, length(names))
  out <- stats::setNames(rep("", nrow(dck_columns)), dck_columns$name)
  # the first column still free that fits, of the ones that fit best
  take <- function(field, best, others = rep(FALSE, length(names))) {
    fits <- netsimr_best_fits(best & free, others & free)
    if (any(fits)) {
      out[[field]] <<- names[which(fits)[1]]
      free[which(fits)[1]] <<- FALSE
    }
  }
  # ("paid to date" is an amount)
  to_date <- is("to_?date|(^|_)[iy]?td(_|$)") & !is("policy|(^|_)pol(_|$)|cover|valid")
  day <- is("(^|_)(date|day|dt)(_|$)|date$|^date") & !to_date
  policy <- is("policy|(^|_)pol(_|$)|contract|cover|certificate|(^|_)cert(_|$)")
  start <- is("incept|start|(^|_)from(_|$)|effective|commence")
  end <- is("expir|(^|_)end(_|$)|(^|_)to(_|$)|renewal|terminat") & !to_date
  number <- is("(^|_)(id|no|nr|num|number|ref|reference|code)(_|$)|number$|^(claim|policy)(no|id|ref)$")
  take("policy_start", policy & start, start & !is("claim|loss"))
  take("policy_end", policy & end, end & !is("claim|loss"))
  take("close_date", is("clos(e|ed|ing|ure)|settle(d|ment)?|finali[sz]ed") & day, is("^(date_)?(closed|settled|closure)$"))
  take("report_date", is("report|notif|advis|register|opened") & day, is("^(date_)?(reported|notified|notification|advised|opened)$"))
  valued <- is("valu(ed|ation)|as_?at|extract|snapshot|evaluat")
  take("valued", valued & (day | is("^(as_?at|valued(_at)?|valuation)$")))
  happened <- is("accident|occurr|incident|loss|event")
  take("loss_date", happened & day, (day & !is("update|birth|paid|payment|valu|extract|model")) | is("^(accident|occurrence)$"))
  take("status", is("(^|_)(status|state)(_|$)|status$") & !is("policy"), is("status"))
  take("type", is("peril|cause|claim_?type|loss_?type"), is("(^|_)type(_|$)|category") & !is("policy|vehicle|body|fuel|report"))
  take("class", is("(^|_)(lob|class|line)(_|$)|line_of_business|class_of"), is("(^|_)(product|segment)(_|$)"))
  money <- !day & !number & !is("recover|limit|deduct|excess|premium|sum_insured|currency|count|ratio|year|month|time|handler|adjuster|status|desc")
  # (the whole of an amount before its parts, as the indemnity paid)
  whole <- function(x) if (any(x & free & (to_date | is("total")))) x & (to_date | is("total")) else x
  unpaid <- is("outstanding|(^|_)os(_|$)|o_s(_|$)")
  take("incurred", whole(is("incurred") & money), is("(^|_)(gross|total|ultimate)(_|$)|(loss|claim)_?(amount|cost)") & money & !unpaid & !is("paid|payment|reserve"))
  take("outstanding", whole(unpaid & money), whole(is("reserve|estimate") & money))
  take("paid", whole(is("paid|payment") & money))
  if (!any(nzchar(out[c("paid", "outstanding", "incurred")]))) take("incurred", is("amount|cost|severity|(^|_)(loss|claim)(_|$)") & money & !is("type|cause|peril"))
  take("policy", policy & number, policy & !start & !end & !day & !is("type|class|status|limit|premium"))
  take("claim", (is("claim|loss") & number) | is("^ucr$"), is("(^|_)(claim|reference|ref)$") | (is("^(id|number|no)$")))
  out
}

# How far above the others an amount is pointed out, by what the page calls it.
dck_unusual <- c("Fewer" = "6", "Normal" = "4.5", "More" = "3.5")
# How dates such as 03/04/2024 are read.
dck_day_orders <- c("Told from the dates" = "auto", "Day first (31/12)" = "day", "Month first (12/31)" = "month")

# The inputs of a problem's fix and of its reason. They have a number of their own for each start (a new file, a settings file): a box
# drawn again then does not have the value of the one before it.
dck_input_id <- function(part, id, start) paste0(part, "_", start, "_", gsub("[^a-z0-9]", "_", id))

# The result of clean_claims() with the reasons typed in.
dck_with_reasons <- function(clean, reasons) {
  clean$log$reason <- ifelse(clean$log$id %in% names(reasons), unlist(reasons)[clean$log$id], "")
  clean
}

dck_colours <- list(read = "#d97706", clean = "#0e7490")
dck_severities <- c(error = "Error", warning = "Look at it", note = "Worth knowing")

# ---- Charts, shared by the page and the report ----

# The amount the tool shows the totals of: the incurred, or else the paid or the outstanding.
dck_measure <- function(clean) {
  known <- Filter(function(x) !is.na(clean$totals[[x]][1]), c("incurred", "paid", "outstanding"))
  if (length(known)) known[1]
}

# What each fix added to the total or took away, the smaller ones together. The rows of totals removed are not claims, and would hide the others.
dck_moved_chart <- function(clean, dark = FALSE) {
  measure <- dck_measure(clean)
  validate(need(!is.null(measure), "There is no column of amounts."))
  moved <- clean$log[clean$log$id != "total_row" & abs(clean$log[[measure]]) > 0, , drop = FALSE]
  validate(need(nrow(moved) > 0, "No fix of a claim has changed the total."))
  moved <- moved[order(-abs(moved[[measure]])), ]
  change <- moved[[measure]]
  labels <- unname(dck_short_names[sub(":.*", "", moved$id)])
  if (length(change) > 8) {
    change <- c(change[1:7], sum(change[-(1:7)]))
    labels <- c(labels[1:7], "Others")
  }
  chart <- netsimr_category_chart(labels, bars = list(name = "Change", values = change, colour = dck_colours$clean), x_title = "Fix", y_title = paste("Change of the total", measure), dark = dark)
  chart$layers <- c(chart$layers, list(netsimr_layer_hline(0, "muted", lty = 1, lwd = 1)))
  chart
}
dck_moved_title <- function(clean) if (any(clean$log$id == "total_row" & clean$log$removed > 0)) "How the fixes of claims moved the total, without the rows of totals" else "How the fixes moved the total"
# (a problem in a word or two, for the axis of the chart)
dck_short_names <- c(
  empty_row = "Empty rows", total_row = "Totals", unread = "Not read", thousands = "Thousands", order = "Date order", serial = "Day numbers", strange = "No date", spelling = "Spelling", typo = "Typing",
  copy = "Copies", repeated = "Repeated", differs = "Differ", future = "Future", currency = "Currency", same_valuation = "One valuation", policy_dates = "Policy dates", report_first = "Reported first", closed_first = "Closed first",
  outside_policy = "Not covered", missing = "Missing", negative = "Below 0", not_adding = "Not adding", negative_claim = "Below 0", closed_reserve = "Closed", open_nothing = "Open, nil",
  open_closed = "Open, closed", closed_undated = "No date closed", status_unknown = "Status", large = "Large", nil = "Nil", rare = "Rare")

# The claims by year of loss, as read and clean.
dck_years_chart <- function(clean, dark = FALSE) {
  y <- clean$years
  validate(need(!is.null(y), "Choose the column of the date of loss for this."))
  chart <- netsimr_category_chart(y$year, bars = list(name = "Clean", values = y$claims_clean, colour = dck_colours$clean),
                                  lines = list(list(name = "As read", values = y$claims_read, colour = dck_colours$read)), x_title = "Year of loss", y_title = "Claims", dark = dark)
  chart
}

# ---- Tables and figures, shared by the page and the report ----

# The columns of the tables below that are text, which line up on the left.
dck_text_columns <- c("Problem", "Kind", "Fix", "Reason", "Read as", "Commonest", "Standing", "Claim", "Column", "From", "To", "Result")
# (the ends of a column's range are numbers for some columns)
dck_text_of <- function(cells) which(names(cells) %in% setdiff(dck_text_columns, if ("Filled" %in% names(cells)) c("From", "To")))
dck_table <- function(cells, note = NULL, stack = TRUE) {
  netsimr_html_table(names(cells), netsimr_cell_rows(cells), note = note, align = ifelse(seq_along(cells) %in% dck_text_of(cells), "left", ""), class = "dck-table", stack = stack)
}

dck_issue_cells <- function(issues) {
  data.frame(Problem = issues$problem, Kind = unname(dck_severities[issues$severity]), Rows = netsimr_count(issues$rows), `Of all` = netsimr_percent(issues$share),
             `Their cost` = netsimr_amount(issues$amount), check.names = FALSE, stringsAsFactors = FALSE)
}
dck_issue_note <- "Row 1 is the first row of data, below the column names. A row can have several problems. Their cost is what the claims of those rows cost, not how much is wrong."

dck_profile_cells <- function(p) {
  data.frame(Column = p$column, `Read as` = ifelse(nzchar(p$holds), p$holds, netsimr_dash), Filled = netsimr_percent(p$filled), Missing = netsimr_count(p$missing), Values = netsimr_count(p$values),
             From = ifelse(nzchar(p$lowest), p$lowest, netsimr_dash), To = ifelse(nzchar(p$highest), p$highest, netsimr_dash), Total = netsimr_amount(p$total),
             Commonest = ifelse(nzchar(p$commonest), p$commonest, netsimr_dash), check.names = FALSE, stringsAsFactors = FALSE)
}
dck_profile_note <- "A date or an amount that cannot be read counts as missing."

# The fixes made and those accepted, with what they did.
dck_log_cells <- function(clean) {
  log <- clean$log[clean$log$fix != "leave" & (clean$log$rows > 0 | clean$log$fix != "accept"), , drop = FALSE]
  measure <- dck_measure(clean)
  out <- data.frame(Problem = log$problem, Fix = unname(claims_check_fix_names[log$fix]), Rows = netsimr_count(log$rows), Removed = netsimr_count(log$removed), `Cells changed` = netsimr_count(log$cells),
                    Claims = dck_signed(log$claims), check.names = FALSE, stringsAsFactors = FALSE)
  if (!is.null(measure)) out[[claims_check_label(measure)]] <- dck_signed(log[[measure]])
  if (any(nzchar(log$reason))) out$Reason <- log$reason
  out
}
dck_signed <- function(x) ifelse(x > 0, paste0("+", netsimr_amount(x)), netsimr_amount(x))
dck_log_note <- "Claims and the amount: how the fix moved the number of claims and the total. The fixes are made in this order, each on what the ones before it left."

dck_open_cells <- function(clean) {
  r <- clean$remaining
  data.frame(Problem = r$problem, Kind = unname(dck_severities[r$severity]), Rows = netsimr_count(r$rows), Standing = ifelse(r$fix == "accept", "Accepted", "Open"), stringsAsFactors = FALSE)
}

# The totals as read and clean, with the control totals typed in.
dck_total_cells <- function(clean) {
  t <- clean$totals
  row <- function(label, field) {
    if (is.na(t[[field]][1])) return(NULL)
    r <- clean$reconciliation
    r <- r[r$figure == field, ]
    has <- length(r$control) == 1
    scale <- c(t[[field]], r$control)
    data.frame(Total = label, `As read` = netsimr_amount(t[[field]][1], scale), Clean = netsimr_amount(t[[field]][2], scale), Control = if (has) netsimr_amount(r$control, scale) else netsimr_dash,
               Difference = if (has) netsimr_amount(r$difference, scale) else netsimr_dash, Result = if (!has) "Not compared" else if (r$agrees) "Agrees" else "Differs",
               check.names = FALSE, stringsAsFactors = FALSE)
  }
  out <- rbind(row("Rows", "rows"), row("Claims", "claims"), row("Paid", "paid"), row("Outstanding", "outstanding"), row("Incurred", "incurred"))
  names(out)[1] <- "Figure"
  out
}

# (which rows of a claim the totals are of)
dck_total_note <- function(clean) {
  valued <- isTRUE(clean$settings$several_rows) && all(c("claim", "valued") %in% names(clean$columns))
  paste(c("Difference: the clean total less the control total.", if (valued) "The amounts are those of each claim's latest valuation, not of all its rows."), collapse = " ")
}

dck_year_cells <- function(clean) {
  y <- clean$years
  out <- data.frame(Year = y$year, `Claims read` = netsimr_count(y$claims_read), `Claims clean` = netsimr_count(y$claims_clean), check.names = FALSE, stringsAsFactors = FALSE)
  if (any(is.finite(y$cost_read))) {
    out$`Cost read` <- netsimr_amount(y$cost_read)
    out$`Cost clean` <- netsimr_amount(y$cost_clean)
  }
  out
}

dck_change_cells <- function(changes) {
  shown <- utils::head(changes, dck_shown)
  empty <- function(x) ifelse(is.na(x) | !nzchar(x), "(empty)", x)
  data.frame(Row = netsimr_count(shown$row), Claim = ifelse(is.na(shown$claim), netsimr_dash, shown$claim), Column = shown$column, From = empty(shown$from), To = empty(shown$to), stringsAsFactors = FALSE)
}
dck_shown <- 100L
dck_shown_note <- function(n) if (n > dck_shown) paste0("The first ", dck_shown, " of ", netsimr_count(n), ": the workbook has them all.")

dck_written_note <- "Rows are counted from the first row of data. In the clean file every date is written as year-month-day and every amount as a plain number, without the spaces around text. That is not counted as a change."

# Headline figures, for the page and the report.
dck_check_figures <- function(check) {
  issues <- check$issues
  touched <- function(kind) netsimr_count(length(unique(unlist(check$rows[issues$id[issues$severity == kind]]))))
  of <- function(kind) paste(touched(kind), "rows,", sum(issues$severity == kind), if (sum(issues$severity == kind) == 1) "problem" else "problems")
  count <- function(kind) sum(issues$severity == kind)
  list(
    list(label = "Rows", value = netsimr_count(check$totals$rows), icon = "table-list", note = paste(netsimr_count(check$totals$claims), "claims")),
    list(label = "Errors", value = as.character(count("error")), icon = "circle-exclamation", note = if (count("error")) paste("In", touched("error"), "rows") else "None found"),
    list(label = "To look at", value = as.character(count("warning")), icon = "magnifying-glass", note = if (count("warning")) paste("In", touched("warning"), "rows") else "None found"),
    list(label = "Worth knowing", value = as.character(count("note")), icon = "circle-info", note = if (count("note")) paste("In", touched("note"), "rows") else "None found"))
}
dck_clean_figures <- function(clean) {
  open <- clean$remaining[clean$remaining$fix != "accept", ]
  measure <- dck_measure(clean)
  r <- clean$reconciliation
  t <- clean$totals
  out <- list(
    list(label = "Claims", value = netsimr_count(t$claims[2]), icon = "file-lines", note = paste0(netsimr_count(nrow(clean$removed)), " rows removed, ", netsimr_count(length(unique(clean$changes$row))), " changed")),
    if (!is.null(measure)) list(label = claims_check_label(measure), value = netsimr_amount(t[[measure]][2]), icon = "coins", note = paste(netsimr_amount(t[[measure]][1]), "as read")),
    list(label = "Control totals", value = if (is.null(r)) netsimr_dash else if (all(r$agrees)) "Agree" else "Differ", icon = "scale-balanced",
         note = if (is.null(r)) "None entered" else paste(sum(r$agrees), "of", nrow(r), if (nrow(r) == 1) "agrees" else "agree")),
    list(label = "Still open", value = as.character(nrow(open)), icon = "list-check", note = if (nrow(open)) paste(sum(open$severity == "error"), "of them errors") else "Every problem is fixed or accepted"))
  Filter(Negate(is.null), out)
}

# What the page says of dates that could be read either way.
dck_either_note <- function(check) {
  e <- check$either_order
  if (!length(e)) return(NULL)
  paste0("The dates of ", paste(check$columns[names(e)], collapse = ", "), " do not tell whether the day or the month comes first: ", netsimr_count(sum(e)),
         " could be read either way, and are read as day first. Choose the order on the Data tab if it is the other.")
}

# The settings file of the tool (see write_settings_file()): the inputs it keeps with their kind. The columns chosen and
# the fixes with their reasons are kept as vectors.
dck_settings_tool <- "Data check tool"
dck_settings_version <- 1L
dck_settings_inputs <- c(
  source = "radio", header = "switch", sep = "radio", dec = "radio", layout = "radio", as_at = "text", day_order = "select", tolerance = "numeric", unusual = "radio", rare = "numeric",
  control_claims = "numeric", control_paid = "numeric", control_outstanding = "numeric", control_incurred = "numeric", control_tolerance = "numeric"
)
