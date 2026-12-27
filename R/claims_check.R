##############
#Checking and cleaning a claims listing
##############

# What the columns of a listing can hold: the names check_claims() takes, what they are called and their kind.
claims_check_fields <- data.frame(
  name = c("claim", "policy", "loss_date", "report_date", "close_date", "policy_start", "policy_end", "status", "type", "class", "paid", "outstanding", "incurred"),
  label = c("Claim number", "Policy number", "Date of loss", "Date reported", "Date closed", "Policy start", "Policy end", "Status", "Type of claim", "Class of business",
            "Paid", "Outstanding", "Incurred"),
  kind = c("id", "id", "date", "date", "date", "date", "date", "group", "group", "group", "amount", "amount", "amount"),
  stringsAsFactors = FALSE
)
claims_check_label <- function(field) claims_check_fields$label[match(field, claims_check_fields$name)]
claims_check_kind <- function(kind) claims_check_fields$name[claims_check_fields$kind == kind]

# Text that stands for nothing: blank, a dash, n/a, null.
claims_check_blank <- function(x) is.na(x) | grepl("^[[:space:]]*(-+|n/?a|null|none|#n/?a)?[[:space:]]*$", x, ignore.case = TRUE, useBytes = TRUE)

# TRUE where a condition holds, FALSE where it does not or cannot be told.
claims_check_yes <- function(x) !is.na(x) & x

# Dates that systems write for "no date", and years no claim is of.
claims_check_strange <- function(d) {
  year <- as.POSIXlt(d)$year + 1900
  claims_check_yes(d %in% as.Date(c("1970-01-01", "2099-12-31")) | year < 1950 | year >= 2100)
}

# The dates of a column, each value read on its own, as a listing with errors has dates of several forms: list(date,
# unread, order, serial, either). `unread` marks what is not a date, `order` the dates whose day and month can only be the other
# way round than in the rest of the column, and `serial` Excel's day numbers. `day_first` says which comes first in
# 03/04/2024; when NA, the dates with a part above 12 tell, and `either` counts those that nothing tells: they are read as
# day first.
claims_check_dates <- function(x, day_first = NA) {
  none <- rep(FALSE, length(x))
  if (inherits(x, c("Date", "POSIXt"))) {
    return(list(date = if (inherits(x, "Date")) x else as.Date(format(x, "%Y-%m-%d")), unread = none, order = none, serial = none, either = 0L))
  }
  text <- claims_listing_ids(x)
  text[claims_check_blank(text) | !validUTF8(text)] <- NA
  distinct <- unique(text[!is.na(text)])
  value <- tolower(claims_listing_day(distinct))
  out <- rep(as.Date(NA), length(distinct))
  order <- serial <- rep(FALSE, length(distinct))
  either <- character(0)
  day <- function(y, m, d) {
    text <- sprintf("%04d-%02d-%02d", as.integer(y), as.integer(m), as.integer(d))
    date <- as.Date(text, format = "%Y-%m-%d")
    # (30 February is no date)
    date[claims_check_yes(format(date) != text)] <- NA
    date
  }
  # the parts of the values with a pattern, and where they are
  parts <- function(pattern) {
    at <- grep(pattern, value, perl = TRUE)
    list(at = at, p = lapply(1:3, function(i) sub(pattern, paste0("\\", i), value[at], perl = TRUE)))
  }
  number <- function(x) suppressWarnings(as.numeric(x))
  full_year <- function(y) number(y) + ifelse(nchar(y) <= 2, ifelse(number(y) < 69, 2000, 1900), 0)
  month_of <- function(name) {
    k <- match(substr(name, 1, 3), tolower(month.abb))
    ifelse(!is.na(k) & startsWith(tolower(month.name)[ifelse(is.na(k), 1, k)], name), k, NA)
  }
  f <- parts("^([0-9]{4})[-/. ]([0-9]{1,2})[-/. ]([0-9]{1,2})$")
  out[f$at] <- day(number(f$p[[1]]), number(f$p[[2]]), number(f$p[[3]]))
  f <- parts("^((?:19|20)[0-9]{2})([01][0-9])([0-3][0-9])$")
  out[f$at] <- day(number(f$p[[1]]), number(f$p[[2]]), number(f$p[[3]]))
  f <- parts("^([0-9]{1,2})[-/. ]*([a-z]{3,9})\\.?[-/., ]*([0-9]{4}|[0-9]{2})$")
  out[f$at] <- day(full_year(f$p[[3]]), month_of(f$p[[2]]), number(f$p[[1]]))
  f <- parts("^([a-z]{3,9})\\.?[-/. ]*([0-9]{1,2})(?:st|nd|rd|th)?,?[-/. ]+([0-9]{4})$")
  out[f$at] <- day(number(f$p[[3]]), month_of(f$p[[1]]), number(f$p[[2]]))
  # (the day numbers of 1954 to 2119)
  at <- grep("^[0-9]{5}([.][0-9]+)?$", value)
  at <- at[number(value[at]) >= 20000 & number(value[at]) < 80000]
  out[at] <- as.Date(floor(number(value[at])), origin = "1899-12-30")
  serial[at] <- TRUE
  f <- parts("^([0-9]{1,2})[-/. ]([0-9]{1,2})[-/. ]([0-9]{4}|[0-9]{2})$")
  if (length(f$at)) {
    a <- number(f$p[[1]])
    b <- number(f$p[[2]])
    y <- full_year(f$p[[3]])
    rows <- as.numeric(table(factor(text, levels = distinct))[f$at])
    first <- if (is.na(day_first)) sum(rows[a > 12]) >= sum(rows[b > 12]) else isTRUE(day_first)
    if (is.na(day_first) && !any(a > 12 | b > 12)) either <- distinct[f$at][a != b]
    one <- if (first) day(y, b, a) else day(y, a, b)
    other <- if (first) day(y, a, b) else day(y, b, a)
    order[f$at] <- is.na(one) & !is.na(other)
    out[f$at] <- as.Date(ifelse(is.na(one), as.numeric(other), as.numeric(one)), origin = "1970-01-01")
  }
  k <- match(text, distinct)
  list(date = out[k], unread = !is.na(text) & is.na(out[k]), order = claims_check_yes(order[k]), serial = claims_check_yes(serial[k]), either = sum(text %in% either))
}

# A listing as the checks work on it: `v` the values of its columns by field, read as dates, numbers and trimmed text, `marks` what was
# found while reading them (as claims_check_dates() gives it), `rest` its other columns and `row` its rows' numbers in the file.
claims_check_state <- function(data, columns, settings) {
  text <- function(x) {
    x <- claims_listing_ids(x)
    x[claims_check_blank(x)] <- NA
    x
  }
  v <- marks <- list()
  for (field in names(columns)) {
    x <- data[[columns[[field]]]]
    if (is.factor(x)) x <- as.character(x)
    kind <- claims_check_fields$kind[match(field, claims_check_fields$name)]
    if (kind == "date") {
      read <- claims_check_dates(x, settings$day_first)
      v[[field]] <- read$date
      marks[[field]] <- read[c("unread", "order", "serial", "either")]
    } else if (kind == "amount") {
      value <- netsimr_as_numeric(x, settings$dec)
      value[!is.finite(value)] <- NA
      v[[field]] <- value
      marks[[field]] <- list(unread = is.na(value) & !claims_check_blank(as.character(x)))
    } else {
      v[[field]] <- text(x)
    }
  }
  rest <- data[setdiff(names(data), columns)]
  list(v = v, marks = marks, rest = rest, row = seq_len(nrow(data)), settings = settings)
}

# ---- What the checks and the fixes do to a listing ----

# The listing with only the rows `keep`.
claims_check_keep <- function(s, keep) {
  s$v <- lapply(s$v, function(x) x[keep])
  s$marks <- lapply(s$marks, function(m) lapply(m, function(x) if (length(x) == length(keep)) x[keep] else x))
  s$rest <- s$rest[keep, , drop = FALSE]
  s$row <- s$row[keep]
  s
}

# The listing with new values of a field in some rows, which are no longer marked as they were read.
claims_check_set <- function(s, field, rows, value) {
  s$v[[field]][rows] <- if (length(value) == 1) value else value[rows]
  s$marks[[field]] <- lapply(s$marks[[field]], function(x) if (length(x) == length(rows)) x & !rows else x)
  s
}

# The same for a value that others go with: the incurred of a row whose paid and outstanding added up to it goes
# with a change of either.
claims_check_put <- function(s, field, rows, value) {
  adds <- if (field %in% c("paid", "outstanding") && all(claims_check_kind("amount") %in% names(s$v))) {
    rows & claims_check_yes(abs(s$v$paid + s$v$outstanding - s$v$incurred) <= s$settings$tolerance)
  }
  s <- claims_check_set(s, field, rows, value)
  if (!is.null(adds)) s$v$incurred[adds] <- (s$v$paid + s$v$outstanding)[adds]
  s
}

# The rows whose date or amount could not be read; none for another field.
claims_check_unread <- function(s, field) or_default(s$marks[[field]]$unread, rep(FALSE, length(s$row)))

# Every claim's number, a number of its own for a row without one.
claims_check_ids <- function(s) {
  ids <- s$v$claim
  if (is.null(ids)) return(as.character(s$row))
  ifelse(is.na(ids), paste0("\r", s$row), ids)
}

# The cost of each row: the incurred, or the paid and outstanding together, or the one there is. NULL without amounts.
claims_check_cost <- function(s) {
  if (!is.null(s$v$incurred)) return(s$v$incurred)
  both <- c(paid = !is.null(s$v$paid), outstanding = !is.null(s$v$outstanding))
  if (all(both)) s$v$paid + s$v$outstanding else if (any(both)) s$v[[names(both)[both]]]
}

# A number for each row, the same for rows with the same values in every one of `columns`, a list of vectors. (duplicated() of a data
# frame writes every row as text, which took most of the time of the checks.)
claims_check_same <- function(columns) {
  out <- NULL
  for (x in columns) {
    k <- match(x, unique(x))
    # (as doubles, which hold the product exactly)
    out <- if (is.null(out)) k else {
      both <- (out - 1) * as.numeric(length(x)) + k
      match(both, unique(both))
    }
  }
  out
}

# The rows that are the same as an earlier one in every column.
claims_check_copies <- function(s) duplicated(claims_check_same(c(s$v, as.list(s$rest))))

# Whether each row's status says that its claim is open or closed, NA when it does not say.
claims_check_closed <- function(s) {
  if (is.null(s$v$status)) return(rep(NA, length(s$row)))
  word <- tolower(gsub("[[:space:][:punct:]]+", " ", s$v$status))
  ifelse(word %in% c("closed", "c", "settled", "final", "finalised", "finalized", "closed settled", "paid closed"), TRUE,
         ifelse(word %in% c("open", "o", "reopened", "re opened", "reopen", "outstanding", "pending", "in progress", "active"), FALSE, NA))
}

# For each row, the value of a group its own should be: the commonest spelling of the same words ("spelling"), or the common value that
# one a letter different looks like ("typo"). NA where the value stands.
claims_check_group <- function(x, what) {
  out <- rep(NA_character_, length(x))
  counts <- sort(table(x), decreasing = TRUE)
  if (length(counts) < 2) return(out)
  level <- names(counts)
  key <- trimws(tolower(gsub("[[:space:][:punct:]]+", " ", level)))
  key[!nzchar(key)] <- level[!nzchar(key)]
  main <- level[match(key, key)]
  if (what == "spelling") {
    target <- ifelse(main == level, NA, main)
  } else {
    total <- tapply(as.numeric(counts), factor(key, levels = unique(key)), sum)
    k <- unique(key)
    # (a column with hundreds of values is a description, not a group)
    if (length(k) < 2 || length(k) > 300) return(out)
    digits <- gsub("[^0-9]", "", k)
    sorted <- vapply(strsplit(k, ""), function(z) paste(sort(z), collapse = ""), character(1))
    distance <- utils::adist(k)
    like <- (distance == 1 | (distance == 2 & outer(sorted, sorted, `==`))) & outer(digits, digits, `==`) & outer(total, total, function(a, b) a <= 0.05 * b)
    like[nchar(k) < 5, ] <- FALSE
    best <- apply(like, 1, function(z) if (any(z)) which(z)[1] else NA)
    target <- level[match(k[best], key)][match(key, k)]
  }
  target[match(x, level)]
}

# The values of a group with fewer rows than the settings say, however they are spelt.
claims_check_rare <- function(s, field) {
  x <- s$v[[field]]
  same <- claims_check_group(x, "spelling")
  x <- ifelse(is.na(same), x, same)
  counts <- table(x)
  if (sum(counts) < 30 || length(counts) > 200) return(rep(FALSE, length(x)))
  x %in% names(counts)[counts < s$settings$rare]
}

# How far above the others the cost of each row is: the distance of its logarithm from the middle one, in standard deviations as the
# quartiles give them. The others are those of its type of claim, when there are 30 of them.
claims_check_distance <- function(s) {
  x <- claims_check_cost(s)
  y <- suppressWarnings(log(ifelse(claims_check_yes(x > 0), x, NA)))
  far <- function(y) {
    if (sum(!is.na(y)) < 30) return(rep(NA_real_, length(y)))
    q <- stats::quantile(y, c(0.25, 0.5, 0.75), na.rm = TRUE, names = FALSE)
    # (many equal amounts have no spread of their own)
    (y - q[2]) / max((q[3] - q[1]) / 1.349, 0.25)
  }
  out <- far(y)
  type <- s$v$type
  if (!is.null(type)) {
    of_type <- stats::ave(y, ifelse(is.na(type), "", tolower(type)), FUN = far)
    out <- ifelse(is.na(of_type), out, of_type)
  }
  out
}

# The claims whose rows have more than one value of a field: which rows are theirs.
claims_check_several <- function(s, field) {
  ids <- claims_check_ids(s)
  known <- !is.na(s$v[[field]])
  pairs <- !duplicated(claims_check_same(list(ids, s$v[[field]]))) & known
  ids %in% ids[pairs][duplicated(ids[pairs])]
}

# ---- The checks ----

# The checks of a listing, in the order in which their fixes are made: each a list of its `id`, the `fields` it looks at, a `title`, a
# `severity` ("error": results would be wrong; "warning": look at it; "note": worth knowing), `find`, which gives the rows it is about, `note`,
# a word on each of them, `fixes`, the functions that mend them, and `suggested`, the fix that cannot do harm, if there is one.
claims_check_rules <- function(s) {
  has <- function(...) all(c(...) %in% names(s$v))
  several <- s$settings$several_rows
  out <- list()
  add <- function(id, fields, title, severity, find, fixes = list(), suggested = NULL, note = NULL) {
    out[[id]] <<- list(id = id, fields = fields, title = title, severity = severity, find = find, fixes = fixes, suggested = or_default(suggested, "leave"), note = note)
  }
  clear <- function(field) function(s, rows) claims_check_put(s, field, rows, NA)
  of <- function(field) tolower(claims_check_label(field))
  dates <- intersect(claims_check_kind("date"), names(s$v))
  amounts <- intersect(claims_check_kind("amount"), names(s$v))
  groups <- intersect(c("status", "type", "class"), names(s$v))
  amount <- function(x) netsimr_amount(x, scale = 1.25)
  # an amount from the other two
  work_out <- function(field) function(s, rows) {
    v <- s$v
    value <- switch(field, paid = v$incurred - v$outstanding, outstanding = v$incurred - v$paid, incurred = v$paid + v$outstanding)
    claims_check_set(s, field, rows & !is.na(value), value)
  }
  three <- length(amounts) == 3

  # rows that are no claim
  add("empty_row", character(0), "Rows with nothing in the columns chosen", "error", function(s) Reduce(`&`, lapply(names(s$v), function(f) is.na(s$v[[f]]) & !claims_check_unread(s, f))),
      suggested = "remove")
  add("total_row", character(0), "Rows that look like a total", "error", function(s) {
    text <- c(s$v[setdiff(names(s$v), c(dates, amounts))], as.list(s$rest))
    total <- Reduce(`|`, lapply(text, function(x) if (is.character(x)) netsimr_is_total(x) else rep(FALSE, length(s$row))), rep(FALSE, length(s$row)))
    # (a type of claim may be called Total: a row of totals has no date of loss)
    total & if (has("loss_date")) is.na(s$v$loss_date) else netsimr_is_total(or_default(s$v$claim, rep("", length(s$row))))
  }, suggested = "remove")

  # what cannot be read, or not surely
  for (field in c(dates, amounts)) local({
    field <- field
    is_date <- field %in% dates
    add(paste0("unread:", field), field, paste0(claims_check_label(field), if (is_date) ": not a date" else ": not a number"), "error", function(s) s$marks[[field]]$unread,
        c(if (!is_date && three) list(work_out = work_out(field)), list(clear = clear(field))))
  })
  for (field in dates) local({
    field <- field
    add(paste0("order:", field), field, paste0(claims_check_label(field), ": day and month the other way round than in the rest"), "warning", function(s) s$marks[[field]]$order,
        list(clear = clear(field)), note = function(s) paste("Read as", format(s$v[[field]])))
    add(paste0("serial:", field), field, paste0(claims_check_label(field), ": Excel's day number instead of a date"), "note", function(s) s$marks[[field]]$serial,
        list(clear = clear(field)), note = function(s) paste("Read as", format(s$v[[field]])))
    add(paste0("strange:", field), field, paste0(claims_check_label(field), ": a date that stands for none, or before 1950"), "error", function(s) claims_check_strange(s$v[[field]]),
        list(clear = clear(field)))
  })
  for (field in groups) local({
    field <- field
    use <- function(what) function(s, rows) claims_check_put(s, field, rows, claims_check_group(s$v[[field]], what))
    say <- function(what) function(s) paste0("As \"", claims_check_group(s$v[[field]], what), "\"")
    add(paste0("spelling:", field), field, paste0(claims_check_label(field), ": the same value written in several ways"), "error", function(s) !is.na(claims_check_group(s$v[[field]], "spelling")),
        list(use = use("spelling")), "use", say("spelling"))
    add(paste0("typo:", field), field, paste0(claims_check_label(field), ": a rare value a letter away from a common one"), "warning", function(s) !is.na(claims_check_group(s$v[[field]], "typo")),
        list(use = use("typo")), note = say("typo"))
  })

  # rows that are there twice
  # (two payments of a claim on one day may be the same, and so may two claims without a number)
  sure <- has("claim") && !several
  add("copy", character(0), "Rows that repeat an earlier row in full", if (sure) "error" else "warning", claims_check_copies, suggested = if (sure) "remove")
  if (has("claim") && !several) {
    keep_one <- function(last) function(s, rows) {
      ids <- claims_check_ids(s)
      claims_check_keep(s, !(rows & duplicated(ids, fromLast = last)))
    }
    add("repeated", "claim", "Claim numbers on more than one row", "error", function(s) {
      ids <- claims_check_ids(s)
      ids[claims_check_copies(s)] <- NA
      !is.na(ids) & ids %in% ids[duplicated(ids)]
    }, list(first = keep_one(FALSE), last = keep_one(TRUE), add_up = function(s, rows) {
      ids <- claims_check_ids(s)
      for (field in amounts) {
        x <- s$v[[field]]
        known <- rows & !is.na(x)
        total <- rowsum(x[known], ids[known])
        at <- match(ids[rows], rownames(total))
        s$v[[field]][rows] <- total[at]
      }
      claims_check_keep(s, !(rows & duplicated(ids)))
    }), note = function(s) {
      ids <- claims_check_ids(s)
      paste("On", netsimr_count(as.numeric(table(ids)[ids])), "rows")
    })
  }
  if (has("claim") && several) for (field in intersect(c("loss_date", "policy", "type", "class"), names(s$v))) local({
    field <- field
    one <- function(best) function(s, rows) {
      ids <- claims_check_ids(s)
      x <- s$v[[field]]
      known <- which(rows & !is.na(x))
      if (best == "earliest") known <- known[order(x[known])]
      if (best == "last") known <- rev(known)
      claims_check_put(s, field, rows, x[known][match(ids, ids[known])])
    }
    add(paste0("differs:", field), c("claim", field), paste0("Claims with more than one ", of(field)), "error", function(s) claims_check_several(s, field),
        if (field == "loss_date") list(earliest = one("earliest")) else list(first = one("first"), last = one("last")))
  })

  # dates that cannot be right together
  for (field in intersect(c("loss_date", "report_date", "close_date"), dates)) local({
    field <- field
    add(paste0("future:", field), field, paste0(claims_check_label(field), ": after ", format(s$settings$as_at)), "error",
        function(s) claims_check_yes(s$v[[field]] > s$settings$as_at) & !claims_check_strange(s$v[[field]]), list(clear = clear(field)))
  })
  swap <- function(a, b) function(s, rows) {
    old <- s$v[[a]]
    s <- claims_check_put(s, a, rows, s$v[[b]])
    claims_check_put(s, b, rows, old)
  }
  days <- function(a, b) function(s) {
    n <- as.numeric(s$v[[b]] - s$v[[a]])
    paste(netsimr_count(n), ifelse(n == 1, "day", "days"))
  }
  good <- function(x) ifelse(claims_check_strange(x), NA, x)
  if (has("policy_start", "policy_end")) {
    add("policy_dates", c("policy_start", "policy_end"), "The policy ends before it starts", "error", function(s) claims_check_yes(good(s$v$policy_end) < good(s$v$policy_start)),
        list(swap = swap("policy_start", "policy_end")), note = days("policy_end", "policy_start"))
  }
  if (has("loss_date", "report_date")) {
    add("report_first", c("loss_date", "report_date"), "Reported before the loss", "error", function(s) claims_check_yes(good(s$v$report_date) < good(s$v$loss_date)),
        list(swap = swap("loss_date", "report_date"), clear = clear("report_date")), note = days("report_date", "loss_date"))
  }
  if (has("close_date") && any(has("loss_date"), has("report_date"))) {
    add("closed_first", intersect(c("loss_date", "report_date", "close_date"), dates), "Closed before it was reported or happened", "error", function(s) {
      start <- if (has("loss_date", "report_date")) pmax(good(s$v$loss_date), good(s$v$report_date), na.rm = TRUE) else good(or_default(s$v$loss_date, s$v$report_date))
      claims_check_yes(good(s$v$close_date) < start)
    }, list(clear = clear("close_date")))
  }
  if (has("loss_date") && any(has("policy_start"), has("policy_end"))) {
    add("outside_policy", intersect(c("policy", "loss_date", "policy_start", "policy_end"), names(s$v)), "The loss is outside the policy's period", "error", function(s) {
      loss <- good(s$v$loss_date)
      out <- rep(FALSE, length(loss))
      if (has("policy_start")) out <- out | claims_check_yes(loss < good(s$v$policy_start))
      if (has("policy_end")) out <- out | claims_check_yes(loss > good(s$v$policy_end))
      # (a policy that ends before it starts has no period)
      if (has("policy_start", "policy_end")) out <- out & !claims_check_yes(good(s$v$policy_end) < good(s$v$policy_start))
      out
    })
  }

  # amounts
  for (field in amounts) local({
    field <- field
    fixes <- list(zero = function(s, rows) claims_check_put(s, field, rows, 0))
    if (three) fixes <- c(list(work_out = work_out(field)), fixes)
    add(paste0("missing:", field), field, paste0(claims_check_label(field), ": missing"), "error", function(s) is.na(s$v[[field]]) & !s$marks[[field]]$unread, fixes)
    if (!several) {
      add(paste0("negative:", field), field, paste0(claims_check_label(field), ": below 0"), "error", function(s) claims_check_yes(s$v[[field]] < 0),
          list(zero = fixes$zero, positive = function(s, rows) claims_check_put(s, field, rows, abs(s$v[[field]]))))
    }
  })
  if (three) {
    add("not_adding", amounts, "Paid and outstanding do not add up to the incurred", "error", function(s) claims_check_yes(abs(s$v$paid + s$v$outstanding - s$v$incurred) > s$settings$tolerance),
        list(incurred = function(s, rows) claims_check_put(s, "incurred", rows, s$v$paid + s$v$outstanding),
             outstanding = work_out("outstanding")),
        note = function(s) paste("Out by", amount(s$v$paid + s$v$outstanding - s$v$incurred)))
  }
  if (has("claim") && several && length(amounts)) {
    add("negative_claim", c("claim", amounts), "Claims whose rows add up to less than 0", "warning", function(s) {
      cost <- claims_check_cost(s)
      ids <- claims_check_ids(s)
      total <- rowsum(ifelse(is.na(cost), 0, cost), ids)
      ids %in% rownames(total)[total < -s$settings$tolerance]
    })
  }

  # the status against the rest
  if (has("status")) {
    if (has("outstanding") && !several) {
      add("closed_reserve", c("status", "outstanding"), "Closed claims with an outstanding amount", "error", function(s) claims_check_yes(claims_check_closed(s) & abs(s$v$outstanding) > s$settings$tolerance),
          list(zero = function(s, rows) claims_check_put(s, "outstanding", rows, 0)))
      add("open_nothing", c("status", "outstanding"), "Open claims with nothing outstanding", "note", function(s) claims_check_yes(!claims_check_closed(s) & s$v$outstanding == 0))
    }
    if (has("close_date")) {
      add("open_closed", c("status", "close_date"), "Open claims with a date closed", "warning", function(s) claims_check_yes(!claims_check_closed(s) & !is.na(s$v$close_date)),
          c(list(clear = clear("close_date")), if (any(claims_check_yes(claims_check_closed(s)))) list(close = function(s, rows) {
            closed <- table(s$v$status[claims_check_yes(claims_check_closed(s))])
            claims_check_put(s, "status", rows, names(closed)[which.max(closed)])
          })))
      add("closed_undated", c("status", "close_date"), "Closed claims without a date closed", "warning", function(s) claims_check_yes(claims_check_closed(s)) & is.na(s$v$close_date) & !s$marks$close_date$unread)
    }
    add("status_unknown", "status", "Status: neither open nor closed", "note", function(s) {
      closed <- claims_check_closed(s)
      !is.na(s$v$status) & is.na(closed) & any(!is.na(closed))
    })
  }

  # what is missing (the amounts are above; a claim may be open, and a policy's period not known)
  for (field in intersect(c("claim", "loss_date", "report_date", "policy", groups), names(s$v))) local({
    field <- field
    add(paste0("missing:", field), field, paste0(claims_check_label(field), ": missing"), if (field %in% c("claim", "loss_date")) "error" else "warning",
        function(s) is.na(s$v[[field]]) & !claims_check_unread(s, field), if (field %in% groups) list(unknown = function(s, rows) claims_check_put(s, field, rows, "Unknown")))
  })

  # worth a look
  if (length(amounts)) {
    add("large", c(if (has("type")) "type", amounts), "Amounts far above the others", "warning", function(s) claims_check_yes(claims_check_distance(s) > s$settings$unusual), note = function(s) {
      x <- claims_check_cost(s)
      ratio <- x / stats::median(x[claims_check_yes(x > 0)])
      paste(netsimr_fmt(ratio, 2), "times the middle claim")
    })
    if (has("incurred") && !several) add("nil", "incurred", "Claims that cost nothing", "note", function(s) claims_check_yes(s$v$incurred == 0))
  }
  for (field in intersect(c("type", "class"), groups)) local({
    field <- field
    add(paste0("rare:", field), field, paste0(claims_check_label(field), ": values with fewer than ", s$settings$rare, " rows"), "note", function(s) claims_check_rare(s, field),
        list(other = function(s, rows) claims_check_put(s, field, rows, "Other")))
  })
  out
}

# Which rows a check finds. A row that is no claim, empty or a total, is only found as that: `none` has those rows.
claims_check_rows <- function(rules, id, s, none = claims_check_none(rules, s)) {
  out <- rep_len(rules[[id]]$find(s), length(s$row))
  if (id %in% c("empty_row", "total_row") || !any(out)) out else out & !none
}
claims_check_none <- function(rules, s) rules$empty_row$find(s) | rules$total_row$find(s)

# What a fix does, in words. Every problem can also be left, accepted or have its rows removed.
claims_check_fix_names <- c(
  leave = "Leave as it is", accept = "Accept: it is right", remove = "Remove the rows", clear = "Clear the value", use = "Use the common value", first = "Keep the first",
  last = "Keep the last", add_up = "Add them up into one", earliest = "Use the earliest", swap = "Swap the two dates", zero = "Set to 0", positive = "Drop the minus sign",
  work_out = "Work it out from the other two", incurred = "Set the incurred to their sum", outstanding = "Set the outstanding to the difference", close = "Set the status to closed",
  unknown = "Call it Unknown", other = "Call them Other"
)
claims_check_fix_choices <- function(rule) unique(c("leave", "accept", names(rule$fixes), "remove"))

# The rows and the amounts of a listing: the claims, and the totals of the amounts.
claims_check_totals <- function(s) {
  total <- function(field) if (is.null(s$v[[field]])) NA_real_ else sum(s$v[[field]], na.rm = TRUE)
  data.frame(rows = length(s$row), claims = length(unique(claims_check_ids(s))), paid = total("paid"), outstanding = total("outstanding"), incurred = total("incurred"))
}

# The problems of a listing, a row each, and the rows they are of (numbers of rows in the file).
claims_check_find <- function(s) {
  rules <- claims_check_rules(s)
  cost <- claims_check_cost(s)
  none <- claims_check_none(rules, s)
  found <- lapply(names(rules), function(id) which(claims_check_rows(rules, id, s, none)))
  names(found) <- names(rules)
  there <- lengths(found) > 0
  rules <- rules[there]
  found <- found[there]
  ids <- claims_check_ids(s)
  n <- length(s$row)
  issues <- data.frame(
    id = vapply(rules, `[[`, "", "id"), problem = vapply(rules, `[[`, "", "title"), severity = vapply(rules, `[[`, "", "severity"),
    rows = lengths(found), claims = vapply(found, function(i) length(unique(ids[i])), integer(1)), share = lengths(found) / max(n, 1),
    amount = vapply(found, function(i) if (is.null(cost)) NA_real_ else sum(cost[i], na.rm = TRUE), numeric(1)),
    suggested = vapply(rules, `[[`, "", "suggested"), stringsAsFactors = FALSE, row.names = NULL)
  notes <- lapply(names(rules), function(id) {
    note <- rules[[id]]$note
    if (is.null(note)) rep("", length(found[[id]])) else rep_len(note(s), n)[found[[id]]]
  })
  rows <- lapply(found, function(i) s$row[i])
  order <- order(match(issues$severity, c("error", "warning", "note")))
  list(issues = issues[order, , drop = FALSE], rows = rows, notes = stats::setNames(notes, names(rules)))
}

# What each column of the file holds: how full it is and its range.
claims_check_profile <- function(data, columns, s) {
  rows <- lapply(names(data), function(name) {
    field <- names(columns)[match(name, columns)]
    x <- if (is.na(field)) data[[name]] else s$v[[field]]
    if (is.na(field)) x[claims_check_blank(as.character(x))] <- NA
    kind <- if (is.na(field)) "" else claims_check_fields$kind[match(field, claims_check_fields$name)]
    known <- x[!is.na(x)]
    ordered <- length(known) > 0 && (inherits(known, c("Date", "POSIXt")) || is.numeric(known))
    say <- function(z) if (inherits(z, c("Date", "POSIXt"))) format(z, "%Y-%m-%d") else claims_listing_ids(z)
    common <- if (length(known) && !ordered) {
      counts <- table(claims_listing_ids(known))
      # (the commonest of different values says nothing)
      if (max(counts) > 1) names(counts)[which.max(counts)] else ""
    } else ""
    data.frame(column = name, holds = if (is.na(field)) "" else claims_check_label(field), filled = length(known) / max(length(x), 1), missing = length(x) - length(known),
               values = length(unique(known)), lowest = if (ordered) say(min(known)) else "", highest = if (ordered) say(max(known)) else "",
               total = if (kind == "amount") sum(known) else NA_real_, commonest = common, stringsAsFactors = FALSE)
  })
  do.call(rbind, rows)
}

#' Check a claims listing for errors
#'
#' @description Goes through a listing of claims, such as an extract of a claims system, and finds what would make an
#'   analysis of it wrong: values that cannot be read, claims that are there twice, dates that cannot be right together,
#'   amounts that do not add up, a class written in three ways. \code{\link{clean_claims}} then makes the fixes you choose
#'   and keeps a record of them.
#'
#' @details The checks are, for the columns given:
#'   \itemize{
#'     \item \strong{Rows}: empty rows, a row of totals, rows that repeat another in full, a claim number on several rows.
#'     \item \strong{Reading}: text that is not a date or a number; dates with the day and the month the other way round than in the rest of
#'       their column; Excel's day numbers; dates that stand for none, such as 1900-01-01.
#'     \item \strong{Dates}: after \code{as_at}; reported before the loss; closed before it was reported; a loss outside the policy's
#'       period; a policy that ends before it starts.
#'     \item \strong{Amounts}: missing; below 0; paid and outstanding that do not add up to the incurred; amounts far above the others;
#'       claims that cost nothing.
#'     \item \strong{Status}: closed claims with an outstanding amount or without a date closed; open claims with a date closed or
#'       with nothing outstanding; a status that is neither.
#'     \item \strong{Groups}: the same type, class or status written in several ways; a rare value one letter away from a common one;
#'       values with few rows; missing values.
#'   }
#'   With \code{several_rows}, a claim may have a row for each payment or valuation: its number is then expected more than once and an
#'   amount may be below 0, a row that repeats another may be a second payment, and the claims whose rows have different dates of loss, policies, types or classes are found instead.
#'
#'   An amount is far above the others when its logarithm is more than \code{unusual} standard deviations over the middle one, the
#'   standard deviation taken from the quartiles so that the large ones do not hide themselves. It is compared with those of
#'   its type of claim when there are 30 or more. A large claim is not an error: the check says where to look.
#'
#'   In a date such as 03/04/2024 nothing says whether the day or the month comes first. The dates of the column with a part above 12 tell;
#'   where there are none the day is taken to come first, and \code{either_order} of the result counts those dates.
#'
#' @param data A data frame, a row per claim or, with \code{several_rows}, per payment or valuation. Dates and amounts can be text,
#'   as in a file read without conversion.
#' @param columns The columns of \code{data} by what they hold, a named character vector or list. The names are any of
#'   \code{claim}, \code{policy}, \code{loss_date}, \code{report_date}, \code{close_date}, \code{policy_start}, \code{policy_end},
#'   \code{status}, \code{type}, \code{class}, \code{paid}, \code{outstanding} and \code{incurred}. The other columns are kept as they are.
#' @param several_rows TRUE when a claim can have several rows.
#' @param as_at The date of the extract: dates after it are errors. Today by default.
#' @param tolerance The difference up to which paid and outstanding add up to the incurred.
#' @param unusual How far above the others an amount is unusual, in standard deviations of its logarithm.
#' @param rare Values of a type or class with fewer rows than this are pointed out.
#' @param day_first Whether the day comes before the month in dates such as 03/04/2024; NA to tell it from the dates themselves.
#' @param dec The decimal mark of amounts that are text, "." or ",".
#' @return A list of class \code{netsimr_claims_check}:
#'   \item{issues}{a data frame with a row per problem found, the errors first: its \code{id}, the \code{problem} in words, its
#'     \code{severity} ("error", "warning" or "note"), the number of \code{rows} and \code{claims}, the \code{share} of the rows, the \code{amount}
#'     those rows cost, and the fix \code{suggested}, "leave" for none;}
#'   \item{rows}{for each problem, the numbers of its rows in \code{data};}
#'   \item{notes}{for each problem, a word on each of those rows, if there is one;}
#'   \item{fixes}{for each check made, found or not, the fixes \code{\link{clean_claims}} can make;}
#'   \item{fields}{for each check made, what the columns it looks at hold;}
#'   \item{profile}{a data frame with a row per column of \code{data}: how full it is, its different values and its range;}
#'   \item{totals}{the rows, claims and total amounts as read;}
#'   \item{either_order}{the number of dates by column that could be read either way.}
#'   The other elements are what \code{clean_claims()} needs.
#' @seealso \code{\link{clean_claims}}; \code{\link{claims_triangle}} makes a triangle of a listing; \code{\link{run_shiny_data_check_tool}} does this on a page.
#' @export
#' @examples
#' columns <- c(claim = "ClaimNo", policy = "PolicyNo", loss_date = "LossDate", report_date = "Reported",
#'              close_date = "Closed", policy_start = "PolicyStart", policy_end = "PolicyEnd",
#'              status = "Status", type = "Cause", paid = "Paid", outstanding = "Outstanding",
#'              incurred = "Incurred")
#' check <- check_claims(messy_claims, columns, as_at = "2025-12-31")
#' check
#' # the rows of a problem
#' messy_claims[check$rows$not_adding, ]
check_claims <- function(data, columns, several_rows = FALSE, as_at = Sys.Date(), tolerance = 1, unusual = 4.5, rare = 5, day_first = NA, dec = ".") {
  if (!is.data.frame(data) || nrow(data) == 0) stop("data must be a data frame with at least one row.", call. = FALSE)
  data <- as.data.frame(data, stringsAsFactors = FALSE)
  columns <- unlist(columns)
  columns <- columns[!is.na(columns) & nzchar(columns)]
  if (!is.character(columns) || !length(columns) || is.null(names(columns))) {
    stop("columns must name the columns of data by what they hold, such as c(claim = \"ClaimNo\", incurred = \"Incurred\").", call. = FALSE)
  }
  unknown <- setdiff(names(columns), claims_check_fields$name)
  if (length(unknown)) stop("columns has \"", unknown[1], "\", which is none of ", paste(claims_check_fields$name, collapse = ", "), ".", call. = FALSE)
  if (anyDuplicated(names(columns))) stop("columns has ", names(columns)[duplicated(names(columns))][1], " twice.", call. = FALSE)
  if (anyDuplicated(columns)) stop("The column \"", columns[duplicated(columns)][1], "\" is given for two things.", call. = FALSE)
  absent <- setdiff(columns, names(data))
  if (length(absent)) stop("data has no column \"", absent[1], "\".", call. = FALSE)
  as_at <- claims_listing_dates(if (is.character(as_at) || inherits(as_at, c("Date", "POSIXt"))) as_at else as.character(as_at), "as_at")
  if (length(as_at) != 1 || is.na(as_at)) stop("as_at must be one date.", call. = FALSE)
  if (!is_number(tolerance) || tolerance < 0) stop("tolerance must be a number of at least 0.", call. = FALSE)
  if (!is_number(unusual) || unusual <= 0) stop("unusual must be a number above 0.", call. = FALSE)
  if (!is_number(rare) || rare < 0) stop("rare must be a number of at least 0.", call. = FALSE)
  if (!identical(dec, ".") && !identical(dec, ",")) stop("dec must be \".\" or \",\".", call. = FALSE)
  if (length(day_first) != 1 || !is.logical(day_first)) stop("day_first must be TRUE, FALSE or NA.", call. = FALSE)

  settings <- list(several_rows = isTRUE(several_rows), as_at = as_at, tolerance = tolerance, unusual = unusual, rare = rare, day_first = day_first, dec = dec)
  columns <- columns[order(match(names(columns), claims_check_fields$name))]
  s <- claims_check_state(data, columns, settings)
  found <- claims_check_find(s)
  either <- vapply(intersect(claims_check_kind("date"), names(columns)), function(field) as.numeric(s$marks[[field]]$either), numeric(1))
  structure(c(found, list(
    fixes = lapply(claims_check_rules(s), claims_check_fix_choices), fields = lapply(claims_check_rules(s), `[[`, "fields"), profile = claims_check_profile(data, columns, s), totals = claims_check_totals(s),
    either_order = either[either > 0], data = data, columns = columns, settings = settings)), class = "netsimr_claims_check")
}

#' @export
print.netsimr_claims_check <- function(x, ...) {
  t <- x$totals
  cat(netsimr_count(t$rows), " rows, ", netsimr_count(t$claims), " claims\n", sep = "")
  if (nrow(x$issues)) print(x$issues[c("id", "problem", "severity", "rows", "suggested")], row.names = FALSE, right = FALSE) else cat("No problem found\n")
  if (length(x$either_order)) {
    cat("The day or the month could come first in ", paste0(netsimr_count(x$either_order), " dates of ", x$columns[names(x$either_order)], collapse = ", "), ": read as day first\n", sep = "")
  }
  invisible(x)
}
