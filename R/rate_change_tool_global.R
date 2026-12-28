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
         "col_expiring_deductible", "col_renewing_deductible", "col_other_change", "col_expiring_share", "col_renewing_share",
         "col_expiring_term", "col_renewing_term", "col_currency"),
  name = c("policy", "renewal_date", "class", "expiring_premium", "renewing_premium", "technical_premium", "expiring_exposure",
           "renewing_exposure", "expiring_limit", "renewing_limit", "expiring_deductible", "renewing_deductible", "other_change",
           "expiring_share", "renewing_share", "expiring_term", "renewing_term", "currency"),
  label = c("Policy number", "Renewal date", "Class", "Expiring premium", "Renewing premium", "Technical premium",
            "Expiring exposure", "Renewing exposure", "Expiring limit", "Renewing limit", "Expiring deductible",
            "Renewing deductible", "Other changes of the cover", "Expiring share", "Renewing share", "Expiring term", "Renewing term", "Currency"),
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
# is one it could be; "" when there is none.
rch_first_fits <- function(wanted, names, fits) {
  text <- tolower(gsub("[^A-Za-z0-9]+", "_", names))
  vapply(wanted, function(name) c(names[text == name], names[fits[[name]]], "")[1], character(1))
}

# The column of a file that looks like each of the tool's, "" when none does: a name that is the
# tool's own first, then one whose words fit.
rch_guess_columns <- function(names) {
  is <- netsimr_name_finder(names)
  # (a premium's change is not the premium, unless there is nothing better: "Premium before change")
  derived <- is("(^|_)(change|growth|ratio|adequacy|index)")
  pick <- function(fits) netsimr_best_fits(fits & !derived, fits)
  technical <- is("technical|benchmark|walk_?away") | (is("(^|_)(model|target)") & is("premium|gwp|price|cost"))
  premium <- is("premium|gwp|(^|_)price") & !technical
  old <- is("expir|prior|previous|last|(^|_)old|(^|_)ly(_|$)|before")
  new <- is("renew|(^|_)new|this_year|(^|_)ty(_|$)|current|after|quoted|charged") & !old
  exposure <- is("exposure|sum_insured|(^|_)tiv(_|$)|(^|_)t?si(_|$)|turnover|revenue|payroll")
  limit <- is("limit") & !is("limited")
  deductible <- is("deductible|excess|retention|attachment") & !limit
  # (a market share is not the policy's, and the text of its terms is not its length)
  share <- is("(^|_)share(_|$)|(signed|written|our)_line|(^|_)line_size|(^|_)line_(percent|pct)") & !is("market|loss|profit") & !premium & !limit & !exposure & !deductible
  term <- is("(^|_)(term|duration|months|policy_length|term_months)$|^(term|duration|months)(_|$)|policy_(term|period)|(term|period)_(months|days)") &
    !is("terms|other") & !premium & !limit & !exposure & !deductible & !share
  # (files whose columns are named by their years: "GWP 2025" and "GWP 2026")
  year <- suppressWarnings(as.numeric(sub("^.*?((19|20)[0-9]{2})([^0-9].*)?$", "\\1", names, perl = TRUE)))
  neither <- (premium | exposure | limit | deductible | share | term) & !old & !new & !derived
  years <- sort(unique(year[neither]))
  if (length(years) == 2) {
    old <- old | (neither & year %in% years[1])
    new <- new | (neither & year %in% years[2])
  }
  date <- is("(^|_)date|date$") & !is("update")
  policy <- is("policy|contract|reference|(^|_)umr") & !premium & !limit & !exposure & !deductible & !date &
    !is("incept|(^|_)(type|status|class|currency|year|period|term)")
  fits <- list(
    policy = netsimr_best_fits(policy & is("(^|_)(number|num|no|nr|ref|reference|id|umr)(_|$)"), policy),
    renewal_date = netsimr_best_fits(is("incept|renewal_date|(^|_)start_date|effective_date") & !premium, netsimr_best_fits(date & !is("birth|sign|bound|quot|creat"), date)),
    class = is("class|(^|_)lob(_|$)|line_of_business|product"), expiring_premium = pick(premium & old), renewing_premium = pick(premium & new),
    technical_premium = netsimr_best_fits(technical & !old & !derived, pick(technical)),
    expiring_exposure = pick(exposure & old), renewing_exposure = pick(exposure & new),
    expiring_limit = pick(limit & old), renewing_limit = pick(limit & new), expiring_deductible = pick(deductible & old),
    renewing_deductible = pick(deductible & new), other_change = is("other_change|terms_and_cond|coverage_change|breadth|(^|_)t_cs?(_|$)"),
    expiring_share = pick(share & old), renewing_share = pick(share & new), expiring_term = pick(term & old), renewing_term = pick(term & new),
    # ("Premium currency" when there is no plainer name)
    currency = netsimr_best_fits(is("(^|_)(currency|ccy|curr)(_|$)") & !premium & !limit & !exposure & !deductible & !is("rate"),
                                 is("(premium|gwp|price|limit|insured|deductible)_(currency|ccy|curr)$")))
  out <- rch_first_fits(rch_columns$name, names, fits)
  # (premiums of the whole policy, "GWP (100%)", do not change with the share)
  if (any(out[c("expiring_premium", "renewing_premium")] %in% names[is("(^|_)100(_|$)")])) out[c("expiring_share", "renewing_share")] <- ""
  out
}
rch_guess_plan_columns <- function(names) {
  is <- netsimr_name_finder(names)
  plan <- is("plan|budget|target|expected")
  ratio <- is("loss_ratio|(^|_)[a-z]{0,2}lr(_|$)|gulr|ulr")
  # (a rate's change, not its index, and its level only when there is nothing better)
  rate <- is("rate_change|rarc|(^|_)rate") & !is("index")
  change <- function(fits) netsimr_best_fits(fits & is("change|rarc|achieved"), fits)
  premium <- is("premium|gwp|income|(^|_)[eg]pi(_|$)")
  fits <- list(year = is("year|(^|_)uwy|(^|_)yoa"), class = is("class|(^|_)lob(_|$)|line_of_business|product"),
               premium = netsimr_best_fits(premium & !plan, premium), plan_loss_ratio = ratio & plan,
               actual_loss_ratio = netsimr_best_fits(ratio & !plan & is("ultimate|(^|_)g?ulr|(^|_)ult(_|$)"), ratio & !plan),
               plan_rate_change = change(rate & plan & !ratio), actual_rate_change = change(rate & !plan & !ratio))
  rch_first_fits(rch_plan_columns$name, names, fits)
}

# A column of a file as numbers, NA where it is empty or says so ("n/a", "none", "-"). Text that
# is not a number stops, naming it: a premium of "TBC" must not pass for a policy that lapsed.
# With `shares`, "5%" is 0.05, and so is 5 when the file writes percentages (`percent`). In a column of
# limits (`limits`) "Unlimited" is one too, and in one of deductibles (`deductibles`) "Nil" is 0.
rch_numbers <- function(x, name, dec = ".", shares = FALSE, percent = FALSE, limits = FALSE, deductibles = FALSE) {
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
    if (limits) out[tolower(text) %in% c("unlimited", "no limit")] <- Inf
    out[empty] <- NA
    if (deductibles) out[tolower(text) %in% c("nil", "none")] <- 0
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

# What to say of other changes near 1, read as the `unit` "share" or "percent": 1.05 could also be a factor, for
# 5% more. Which of them is not guessed, as 1.05% is possible too. NULL when they do not look like factors.
rch_factor_note <- function(x, dec, unit) {
  values <- rch_numbers(x, "", dec, shares = TRUE)
  values <- values[is.finite(values)]
  if (unit == "factor" || length(values) == 0 || any(values < 0.7 | values > 1.3)) return(NULL)
  paste0("The other changes of the cover are from ", format(min(values)), " to ", format(max(values)), ", and are read as ",
         if (unit == "percent") "percentages" else "shares", ". If they are factors, 1.05 for 5% more, choose Factors below their column.")
}

# What to say when the rate changes of a file of plans look written in another way than its loss ratios,
# as one setting, `percent`, says how both are; NULL when they do not. `results` has them as read.
rch_mixed_units <- function(results, percent) {
  if (!isTRUE(stats::median(results$plan_loss_ratio, na.rm = TRUE) <= 3)) return(NULL)
  for (x in list(results$plan_rate_change, results$actual_rate_change)) {
    # (NULL for a column the file does not have)
    most <- max(0, abs(as.numeric(x[is.finite(x)])))
    like <- if (!percent && most > 1) "percentages, and the loss ratios like shares" else
      if (percent && most > 0 && most < 0.01) "shares, and the loss ratios like percentages"
    if (!is.null(like)) {
      return(paste0("The rate changes of the file look like ", like, ": the largest rate change is read as ", netsimr_percent(most, 2),
                    ". Write both in the same way in the file."))
    }
  }
}

# The renewals as rate_change() takes them, from the columns chosen (named by `name`), the other changes
# written as `unit` says: as "share" (0.05), "percent" (5) or "factor" (1.05).
rch_renewals <- function(df, columns, dec = ".", unit = "share") {
  columns <- columns[nzchar(columns)]
  out <- list()
  for (name in intersect(rate_change_numbers, names(columns))) {
    # (a share as "50%" or 50 or 0.5: only its ratio to the other year's counts, and both are in one way)
    out[[name]] <- rch_numbers(df[[columns[[name]]]], columns[[name]], dec, shares = grepl("other_change|share", name),
                               percent = name == "other_change" && unit == "percent", limits = grepl("limit", name), deductibles = grepl("deductible", name))
  }
  if (!is.null(out$expiring_share) && !is.null(out$renewing_share)) {
    # (no book's shares grow twentyfold: "50%" in one column is 0.5, and a plain 50 in the other is not)
    ratio <- out$renewing_share / out$expiring_share
    ratio <- stats::median(ratio[is.finite(ratio) & ratio > 0])
    if (is.finite(ratio) && (ratio > 20 || ratio < 1 / 20)) {
      stop("The shares of '", columns[["expiring_share"]], "' and '", columns[["renewing_share"]], "' look written in two ways, one as 50 and the other as 50% or 0.5. ",
           "Write both in the same way in the file.", call. = FALSE)
    }
  }
  if (unit == "factor" && !is.null(out$other_change)) out$other_change <- out$other_change - 1
  for (name in intersect(c("class", "currency"), names(columns))) out[[name]] <- trimws(as.character(df[[columns[[name]]]]))
  as.data.frame(out, stringsAsFactors = FALSE)
}

# The ways a class's changes of limit and deductible can be valued.
rch_methods <- c("Not valued" = "none", "Exposure curve (property)" = "curve", "MBBEFD curve (b, g)" = "mbbefd", "% per doubling of the limit" = "doubling",
                 "LogNormal claim sizes" = "lognormal", "Pareto claim sizes" = "pareto")
rch_curves <- c("Swiss Re Y1" = "Y1", "Swiss Re Y2" = "Y2", "Swiss Re Y3" = "Y3", "Swiss Re Y4" = "Y4", "Lloyd's" = "Lloyds")
rch_max_classes <- 20L
# the fields of a class's method, with their defaults
# (b and g start as those of Swiss Re's Y3)
rch_term_fields <- list(method = "none", curve = "Y3", b = 3.67, g = 30.57, doubling = 20, meanlog = 10, sdlog = 2, alpha = 1.5, minimum = 10000)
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
         # (as NetDisFit fits one to a company's own losses)
         mbbefd = {
           b <- number("b", "the b, 0 or more,", -Inf)
           if (b < 0) stop("The b of ", class, " must be 0 or more.", call. = FALSE)
           list(curve = c(b = b, g = number("g", "the g, above 1,", 1)))
         },
         doubling = {
           z <- number("doubling", "the % per doubling")
           if (z >= 100) stop("The % per doubling of ", class, " must be below 100.", call. = FALSE)
           list(doubling = z / 100)
         },
         lognormal = list(severity = "LogNormal", severity_params = c(number("meanlog", "the meanlog", -Inf), number("sdlog", "the sdlog, above 0,"))),
         pareto = list(severity = "Pareto", severity_params = c(number("alpha", "the alpha, above 0,"), number("minimum", "the smallest claim, above 0,"))),
         NULL)
}

# The currencies of the renewals, the most frequent first, when there are several; the input of the exchange
# rate of one, whatever its name.
rch_currencies <- function(currency) {
  used <- names(sort(table(currency[!is.na(currency) & nzchar(currency)]), decreasing = TRUE))
  if (length(used) > 1) used
}
rch_max_currencies <- 40L

# What to say of a file with amounts in several currencies whose column is not chosen, NULL otherwise.
rch_currency_note <- function(df, columns) {
  if (nzchar(columns[["currency"]])) return(NULL)
  codes <- c("USD", "EUR", "GBP", "CHF", "JPY", "CAD", "AUD", "NZD", "SEK", "NOK", "DKK", "PLN", "CZK", "HUF", "RON", "BGN", "TRY", "ZAR", "INR", "CNY", "HKD", "SGD", "BRL",
             "MXN", "AED", "SAR", "ILS", "KRW", "THB", "MYR", "IDR", "PHP", "KES", "NGN", "EGP")
  for (name in setdiff(names(df), columns)) {
    x <- df[[name]]
    if (!is.character(x) && !is.factor(x)) next
    x <- unique(toupper(trimws(as.character(x))))
    x <- x[!is.na(x) & nzchar(x)]
    # (one code that the list does not have is a currency too, beside one that it has)
    if (length(x) > 1 && any(x %in% codes) && all(grepl("^[A-Z]{3}$", x))) {
      return(paste0("The column '", name, "' has ", length(x), " currencies, and their amounts are added as they are: choose it as the column of the currency to convert them."))
    }
  }
}
rch_exchange_id <- function(currency) paste0("exchange_", substr(digest::digest(enc2utf8(currency), algo = "md5", serialize = FALSE), 1, 10))

# The columns a file can be summed up by: not the numbers the tool reads, a policy number or text of
# very many values. The class comes first, also in a book so small that each policy nearly has its own.
rch_segments <- function(df, columns) {
  taken <- unname(columns[setdiff(names(columns), c("class", "currency"))])
  first <- unname(columns["class"])
  groups <- length(unique(df[[first]][!is.na(df[[first]])]))
  names <- union(setdiff(netsimr_grouping_columns(df), taken), if (groups > 1 && groups <= 100) first)
  c(intersect(first, names), setdiff(names, first))
}

# The months of a column of dates, called `name`, in order: "Jan 2026".
rch_months <- function(x, name = "renewal_date") {
  if (is.character(x) || is.factor(x)) {
    # (a date written with a time at midnight, as databases do)
    x <- sub("[ T]+00:00(:00([.]0+)?)?Z?$", "", trimws(as.character(x)))
    # Renewals on the first of a month, "04/01/2026", "07/01/2026" and "10/01/2026", have the month first: read
    # with the day first, they would all be in January (three or more, as two can be days of January)
    number <- function(part) as.numeric(sub("^([0-9]{1,2})[-/. ]([0-9]{1,2})[-/. ][0-9]{2,4}$", part, x[!is.na(x) & nzchar(x)]))
    if (all(suppressWarnings(number("\\2")) %in% 1) && length(unique(number("\\1"))) > 2) x <- sub("^([0-9]+)([-/. ])([0-9]+)", "\\3\\2\\1", x)
  }
  date <- claims_listing_dates(x, paste0("'", name, "'"))
  key <- format(date, "%Y-%m")
  levels <- sort(unique(key[!is.na(key)]))
  if (length(levels) == 0) return(factor(rep(NA_character_, length(x))))
  first <- as.Date(paste0(levels, "-01"))
  labels <- paste(c("Jan", "Feb", "Mar", "Apr", "May", "Jun", "Jul", "Aug", "Sep", "Oct", "Nov", "Dec")[as.integer(format(first, "%m"))],
                  format(first, "%Y"))
  factor(key, levels = levels, labels = labels)
}
# What to say of a file whose rows are not a policy each, NULL when nothing looks wrong: a row with the
# total of the others, and policy numbers (`ids`, NULL without a column of them) on more than one row.
rch_rows_note <- function(renewals, ids = NULL) {
  amounts <- lapply(renewals[c("expiring_premium", "renewing_premium")], function(x) ifelse(is.finite(x), x, 0))
  total <- if (nrow(renewals) > 2) {
    which(Reduce(`&`, lapply(amounts, function(x) x > 0 & abs(2 * x - sum(x)) <= 1e-6 * x)))
  }
  if (length(total)) total <- paste0("Row ", netsimr_count(total[1]), " of the data has the total of the others: remove it, as it is counted as a policy.")
  ids <- claims_listing_ids(ids)
  ids[is.na(ids)] <- ""
  repeated <- nzchar(ids) & ids %in% ids[duplicated(ids)]
  again <- unique(ids[repeated])
  # (a renewal in two rows: last year's premium in one, this year's in the other)
  split <- intersect(ids[repeated & amounts[[1]] > 0 & amounts[[2]] <= 0], ids[repeated & amounts[[1]] <= 0 & amounts[[2]] > 0])
  # (or one policy split in two, or two put in one: a row with both premiums and another with one of them)
  parts <- setdiff(intersect(ids[repeated & amounts[[1]] > 0 & amounts[[2]] > 0], ids[repeated & xor(amounts[[1]] > 0, amounts[[2]] > 0)]), split)
  c(if (length(total)) total,
    if (length(again)) paste0(if (length(again) == 1) "1 policy number is" else paste(netsimr_count(length(again)), "policy numbers are"),
                              " on more than one row, such as '", again[1], "': each row is taken as a policy."),
    if (length(split)) paste0(if (length(split) == 1) "1 of them has" else paste(netsimr_count(length(split)), "of them have"),
                              " the expiring premium on one row and the renewing premium on another, such as '", split[1],
                              "': it counts as lapsed and as new, not as renewed. Put both on one row."),
    if (length(parts)) paste0(if (length(parts) == 1) "1 of them has" else paste(netsimr_count(length(parts)), "of them have"),
                              " both premiums on one row and only one of them on another, such as '", parts[1],
                              "': the first row counts as renewed at its own premiums and the other as new or lapsed, so a policy split in two, or two put in one, ",
                              "passes for a change of rate. Put the policy on one row."))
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
  s <- rate_change_steps(total)
  s <- s[-c(1, nrow(s)), ]
  value <- s$amount / total$expiring_premium
  netsimr_steps_chart(value, 0, stats::setNames(sum(value), length(value) + 1), c(s$step, "Premium change"), rch_colours, "In all",
                      "What changed", "Share of the expiring premium", dark, y_percent = TRUE)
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
  low <- min(0.4 - step, max(-0.4, floor(min(x) / step + 1e-9) * step))
  high <- max(low + step, min(0.4, ceiling(max(x) / step - 1e-9) * step))
  breaks <- seq(low, high, by = step)
  if (utils::tail(breaks, 1) < high - 1e-9) breaks <- c(breaks, high)
  # (with a tolerance: 107.5 / 100 - 1 is a little below 0.075, and belongs with the changes of 7.5%)
  counts <- tabulate(findInterval(pmin(pmax(x, low), high) + 1e-9, breaks, all.inside = TRUE), length(breaks) - 1)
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

# The policies under the technical premium whose rate fell, by more than floating point does.
rch_worst <- function(policies) policies$rate_change < -1e-9 & policies$adequacy < 1 - 1e-9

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
  worst <- rch_worst(p)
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

# The index of the rates by year from rate_index(): of one class, with the planned index and the one after
# the claims trend; of several, of each and of their total.
rch_index_chart <- function(index, dark = FALSE) {
  classes <- unique(index$class)
  years <- sort(unique(index$year))
  line <- function(class, column, name, colour) {
    x <- index[index$class == class, ]
    values <- x[[column]][match(years, x$year)]
    if (any(is.finite(values))) list(name = name, values = values, colour = colour)
  }
  main <- classes[length(classes)]
  lines <- if (length(classes) == 1 || length(classes) > rch_index_classes) {
    list(line(main, "plan_index", "Planned", rch_colours$plan), line(main, "real_index", "After the claims trend", rch_colours$actual))
  } else lapply(seq_len(length(classes) - 1), function(i) line(classes[i], "index", classes[i], netsimr_palette[i]))
  lines <- Filter(Negate(is.null), c(lines, list(line(main, "index", if (main == "Total") "Total" else "Rates", rch_colours$total))))
  chart <- netsimr_category_chart(as.character(years), lines = lines, x_title = "Underwriting year", y_title = "Index of the rates", dark = dark)
  # (an index has no zero to show)
  spread <- range(100, unlist(lapply(lines, `[[`, "values")), finite = TRUE)
  chart$ylim <- spread + c(-1, 1) * max(1, 0.06 * diff(spread))
  chart$layers <- c(chart$layers, list(netsimr_layer_hline(100, "muted", lty = 2)))
  chart
}
# the most classes, with their total, that the index shows apart
rch_index_classes <- 9L

# ---- Tables, shared by the page and the report ----

# The rows of a table by a column with the most of `by`, in their order: at most `most` of them.
rch_largest_rows <- function(table, by, most) {
  if (nrow(table) > most) table[sort(order(-by)[seq_len(most)]), , drop = FALSE] else table
}
# What to say below a table whose chart draws `drawn` of its rows.
rch_drawn_note <- function(rows, drawn = rch_chart_rows) if (rows > drawn) paste0(" The chart shows the ", drawn, " with the most premium, of ", rows, ".")
rch_chart_rows <- 40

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
                    share = effect(t$share_effect),
                    exposure = effect(t$exposure_effect), terms = effect(t$limit_effect + t$deductible_effect + t$other_effect),
                    rate = netsimr_signed_percent(t$rate_change), retention = netsimr_percent(t$retention), stringsAsFactors = FALSE)
  names(out) <- c(name, "Policies", "Expiring", "Renewing", "Change", "Share and term", "Exposure", "Terms", "Rate change", "Retention")
  if (rate_change_shared(t)) out else out[-6]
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
# The index of the rates by year, of each class where there are few, and of all.
rch_index_cells <- function(index) {
  classes <- unique(index$class)
  main <- classes[length(classes)]
  years <- sort(unique(index$year))
  value <- function(class, column) {
    x <- index[index$class == class, ]
    x[[column]][match(years, x$year)]
  }
  shown <- function(x) ifelse(is.finite(x), formatC(x, format = "f", digits = 1), netsimr_dash)
  apart <- if (length(classes) <= rch_index_classes) lapply(stats::setNames(nm = utils::head(classes, -1)), function(class) shown(value(class, "index")))
  all <- list(`Rate change` = netsimr_signed_percent(value(main, "rate_change")), Index = shown(value(main, "index")),
              Planned = shown(value(main, "plan_index")), `After the claims trend` = shown(value(main, "real_index")))
  if (main == "Total") names(all) <- c("Rate change, total", "Index, total", "Planned, total", "After the claims trend, total")
  all$`Factor to the latest year` <- rch_index_factors(value(main, "index"))
  all$`Factor to the latest year` <- ifelse(is.finite(all[["Factor to the latest year"]]), formatC(all[["Factor to the latest year"]], format = "f", digits = 3), netsimr_dash)
  data.frame(c(list(`Underwriting year` = as.character(years)), apart, all), check.names = FALSE, stringsAsFactors = FALSE)
}
# What a premium of each year is multiplied by for the rates of the last one, from an index of the rates in order
rch_index_factors <- function(index) index[length(index)] / index
rch_index_note <- paste("The rate changes achieved, one after the other: 100 is the first year. Planned: had each year's planned change been achieved.",
                        "After the claims trend: the index over the growth of the claims; below 100, the rates have not kept up with it.",
                        "Factor to the latest year: what brings a premium of the year to the latest year's rates, which is the rate index NetTreaty asks for.")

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
# that no column of the file is lost. With several currencies the file's amounts are each in their own: those worked out are in
# the currency of the results, their names say so, and the premiums are there in it too.
rch_export <- function(data, result) {
  added <- result$policies[c("status", if (rate_change_shared(result$total)) "share_effect", "exposure_effect", "limit_effect", "deductible_effect", "other_effect", "as_if_premium",
                             "premium_change", "rate_change", "adequacy", "problem", intersect("exchange_rate", names(result$policies)))]
  if (!is.null(added$exchange_rate)) {
    amounts <- grepl("_effect$|_premium$", names(added))
    names(added)[amounts] <- paste0(names(added)[amounts], "_converted")
    premiums <- result$policies[intersect(c("expiring_premium", "renewing_premium", "technical_premium"), names(result$policies))]
    added <- cbind(added["status"], stats::setNames(premiums, paste0(names(premiums), "_converted")), added[-1])
  }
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
  middle <- seq(2, nrow(s) - 1)
  share <- rep("", nrow(s))
  share[middle] <- netsimr_signed_percent(s$amount[middle] / total$expiring_premium)
  amount <- netsimr_amount(s$amount)
  # (premiums can be in millions: 0.3 has its plus, and what is shown as zero has none)
  up <- s$amount[middle] > 0 & grepl("[1-9]", amount[middle])
  amount[middle] <- ifelse(up, paste0("+", amount[middle]), amount[middle])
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
         note = if (is.finite(t$rate_effect)) "Of the difference; the rest is claims" else "Needs the planned and achieved rate changes of every year"),
    list(label = paste("Indicated for", result$next_year), value = netsimr_percent(t$next_loss_ratio), icon = "forward",
         note = if (is.finite(t$next_loss_ratio)) paste("At the latest rates:", netsimr_percent(t$on_level_loss_ratio)) else "Needs the achieved rate changes")
  )
}

# The exchange rates used as a table, NULL without any.
rch_exchange_table <- function(rates) {
  if (length(rates)) data.frame(currency = names(rates), exchange_rate = unname(rates), stringsAsFactors = FALSE)
}
