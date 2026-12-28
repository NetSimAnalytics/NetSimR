##############
#The fixes of a claims listing, and the record of them
##############

# The amounts of a claims_check_totals() that a listing can be compared with.
claims_clean_figures <- c("claims", "paid", "outstanding", "incurred")

# The cells and rows that differ between two states of a listing: list(removed, changed), the rows no longer there and a data frame of the
# cells changed.
claims_clean_difference <- function(before, after) {
  at <- match(after$row, before$row)
  text <- function(x) if (inherits(x, "Date")) format(x, "%Y-%m-%d") else claims_listing_ids(x)
  changed <- lapply(names(before$v), function(field) {
    a <- before$v[[field]][at]
    b <- after$v[[field]]
    k <- which(is.na(a) != is.na(b) | claims_check_yes(a != b))
    # (text that is no date or number is cleared)
    k <- union(k, which(claims_check_unread(before, field)[at] & !claims_check_unread(after, field)))
    if (length(k)) data.frame(row = after$row[k], field = field, from = text(a[k]), to = text(b[k]), stringsAsFactors = FALSE)
  })
  list(removed = setdiff(before$row, after$row), changed = do.call(rbind, changed))
}

# The listing as a data frame with the columns of the file: dates as dates, amounts as numbers, and text without the spaces around it.
# Text that stands for nothing, such as "None", stays as the file has it: nothing was changed.
claims_clean_data <- function(s, data, columns) {
  out <- data[s$row, , drop = FALSE]
  for (field in names(columns)) {
    x <- s$v[[field]]
    if (is.character(x)) x <- ifelse(is.na(x), claims_listing_ids(out[[columns[[field]]]]), x)
    out[[columns[[field]]]] <- x
  }
  rownames(out) <- NULL
  out
}

# The claims and what they cost by the year of loss, of a listing as read and clean.
claims_clean_years <- function(read, clean) {
  if (is.null(read$v$loss_date)) return(NULL)
  of <- function(s) {
    year <- format(s$v$loss_date, "%Y")
    # (a date that stands for none is no year)
    year[is.na(year) | claims_check_strange(s$v$loss_date)] <- "No date"
    cost <- or_default(claims_check_cost(s), rep(NA_real_, length(year)))
    cost[setdiff(seq_along(cost), claims_check_latest(s))] <- 0
    first <- !duplicated(claims_check_ids(s))
    list(claims = tapply(first, year, sum), cost = tapply(ifelse(is.na(cost), 0, cost), year, sum))
  }
  a <- of(read)
  b <- of(clean)
  years <- sort(union(names(a$claims), names(b$claims)))
  value <- function(x) {
    x <- unname(x[years])
    ifelse(is.na(x), 0, x)
  }
  out <- data.frame(year = years, claims_read = value(a$claims), claims_clean = value(b$claims), cost_read = value(a$cost), cost_clean = value(b$cost), stringsAsFactors = FALSE)
  if (is.null(claims_check_cost(read))) out[c("cost_read", "cost_clean")] <- NA_real_
  out
}

# The totals typed in beside those of the listing.
claims_clean_reconciliation <- function(controls, totals, tolerance) {
  if (is.null(controls)) return(NULL)
  controls <- unlist(controls)
  if (!is.numeric(controls) || is.null(names(controls)) || !all(names(controls) %in% claims_clean_figures) || anyDuplicated(names(controls))) {
    stop("controls must be numbers named by any of ", paste(claims_clean_figures, collapse = ", "), ".", call. = FALSE)
  }
  controls <- controls[!is.na(controls)]
  if (!length(controls)) return(NULL)
  read <- unlist(totals[1, names(controls)])
  clean <- unlist(totals[nrow(totals), names(controls)])
  if (anyNA(clean)) stop("The listing has no column for the control total of the ", names(controls)[is.na(clean)][1], ".", call. = FALSE)
  difference <- clean - controls
  data.frame(figure = names(controls), as_read = unname(read), clean = unname(clean), control = unname(controls), difference = unname(difference),
             agrees = unname(claims_check_within(difference, ifelse(names(controls) == "claims", 0, tolerance))), stringsAsFactors = FALSE)
}

#' Fix the errors of a claims listing, with a record of every change
#'
#' @description Makes the fixes chosen for the problems \code{\link{check_claims}} found, and gives the clean listing with
#'   what was done: the rows removed, the cells changed, what each fix did to the number of claims and to the totals, and
#'   how the totals compare with those of the ledger.
#'
#' @details Every problem can have one of these:
#'   \itemize{
#'     \item "leave": nothing is done, and it stays on the list of what is open;
#'     \item "accept": nothing is done as the data is right, for a reason given in \code{reasons};
#'     \item "remove": its rows are removed;
#'     \item a fix of its own, one of \code{check$fixes[[id]]}, such as "use" to write a class the common way, "add_up" for the rows of a claim,
#'       "swap" for two dates, "zero", or "work_out" for an amount missing beside the other two.
#'   }
#'   The fixes are made in a fixed order (what cannot be read, spellings, rows there twice, dates, amounts, status, missing values), each on what the ones
#'   before it left: a row removed as a copy is not added up again. A fix is therefore sometimes of other rows than the check
#'   counted. What a fix brings about is fixed too, as long as a fix was chosen for that problem: the fixes are made again, up to five times,
#'   until there is nothing left for them to do (but those of rare or large values, which are judged once). The clean listing is then checked again: \code{remaining} has what is left, including what a fix brought about.
#'
#'   A paid or outstanding amount that is changed changes the incurred too where they added up before.
#'
#'   The clean listing has dates as dates and amounts as numbers. Text in such a column that cannot be read, and for which no fix was chosen, is empty
#'   in it: the record says so.
#'
#' @param check The result of \code{\link{check_claims}}.
#' @param fixes The fixes, a character vector named by the \code{id} of the problems; those not named are left. Or "suggested": the fixes that
#'   cannot do harm, which are to remove empty rows, totals and, with one row per claim and its number, copies, and to write a value the common way.
#' @param reasons Why, a character vector named by the \code{id} of the problems, for the record.
#' @param controls Totals to compare with, such as the ledger's: numbers named by any of \code{claims}, \code{paid}, \code{outstanding} and
#'   \code{incurred}.
#' @param control_tolerance The difference up to which an amount agrees with its control total.
#' @return A list of class \code{netsimr_clean_claims}:
#'   \item{data}{the clean listing, with the columns of the file;}
#'   \item{log}{a data frame with a row for each problem in the order of the fixes: its \code{id}, the \code{problem}, the \code{fix}, the \code{rows}
#'     it was about, the rows \code{removed} and the \code{cells} changed, what that added to the number of \code{claims} and to the totals of \code{paid},
#'     \code{outstanding} and \code{incurred}, and the \code{reason};}
#'   \item{changes}{a data frame with a row for each cell changed: the \code{row} of the file, the \code{claim}, the \code{column}, what it was \code{from} as
#'     in the file, \code{to}, and the \code{id} of the problem;}
#'   \item{removed}{the rows removed, as in the file, with their \code{row} and the \code{id} of the problem;}
#'   \item{totals}{the rows, claims and total amounts, as read and clean;}
#'   \item{years}{the claims and their cost by year of loss, as read and clean, or NULL without a date of loss;}
#'   \item{reconciliation}{the totals beside the control totals, or NULL without any;}
#'   \item{remaining}{the problems of the clean listing, as in \code{check$issues}, with the \code{fix} chosen for them.}
#' @seealso \code{\link{check_claims}}
#' @export
#' @examples
#' columns <- c(claim = "ClaimNo", loss_date = "LossDate", report_date = "Reported",
#'              status = "Status", type = "Cause", paid = "Paid", outstanding = "Outstanding",
#'              incurred = "Incurred")
#' check <- check_claims(messy_claims, columns, as_at = "2025-12-31")
#' clean <- clean_claims(check, c(copy = "remove", total_row = "remove", not_adding = "incurred"),
#'                       reasons = c(not_adding = "The system keeps the incurred by hand"))
#' clean
#' head(clean$changes)
clean_claims <- function(check, fixes = "suggested", reasons = NULL, controls = NULL, control_tolerance = 1) {
  if (!inherits(check, "netsimr_claims_check")) stop("check must be a result of check_claims().", call. = FALSE)
  if (!is_number(control_tolerance) || control_tolerance < 0) stop("control_tolerance must be a number of at least 0.", call. = FALSE)
  issues <- check$issues
  fixes <- unlist(fixes)
  if (identical(unname(fixes), "suggested") && is.null(names(fixes))) fixes <- stats::setNames(issues$suggested, issues$id)
  if (length(fixes) && (!is.character(fixes) || is.null(names(fixes)))) stop("fixes must be \"suggested\", or fixes named by the id of their problem.", call. = FALSE)
  reasons <- unlist(reasons)
  if (length(reasons) && (!is.character(reasons) || is.null(names(reasons)))) stop("reasons must be text named by the id of its problem.", call. = FALSE)

  data <- check$data
  columns <- check$columns
  s <- claims_check_state(data, columns, check$settings)
  rules <- claims_check_rules(s)
  # (a problem that a fix brings about can be given a fix too)
  unknown <- setdiff(c(names(fixes), names(reasons)), names(rules))
  if (length(unknown)) stop("There is no problem \"", unknown[1], "\" to fix with these columns.", call. = FALSE)
  for (id in names(fixes)) if (!fixes[[id]] %in% claims_check_fix_choices(rules[[id]])) {
    stop("\"", fixes[[id]], "\" is no fix of ", id, ": use ", paste0("\"", claims_check_fix_choices(rules[[id]]), "\"", collapse = ", "), ".", call. = FALSE)
  }

  read <- s
  first <- claims_check_totals(s)
  before <- first
  log <- changes <- removed <- list()
  ids <- intersect(names(rules), union(names(fixes), issues$id))
  fix_of <- function(id) if (id %in% names(fixes)) fixes[[id]] else "leave"
  # (a value judged against the others would be judged against fewer of them each time)
  # (looked for again only after a change, as it takes most of the time of a large file)
  none <- NULL
  no_claim <- function() {
    if (is.null(none)) none <<- claims_check_none(rules, s)
    none
  }
  cell <- function(changes, value) paste(changes$row, changes$field, changes[[value]], sep = "\r")
  again <- Filter(function(id) !fix_of(id) %in% c("leave", "accept") && !grepl("^(large|rare|typo)", id), ids)
  for (pass in 1:5) {
    moved <- FALSE
    for (id in if (pass == 1) ids else again) {
      fix <- fix_of(id)
      found <- claims_check_rows(rules, id, s, no_claim())
      old <- s
      make <- function(found) if (fix == "remove") claims_check_keep(old, !found) else rules[[id]]$fixes[[fix]](old, found)
      done <- list(removed = integer(0))
      if (any(found) && !fix %in% c("leave", "accept")) {
        s <- make(found)
        done <- claims_clean_difference(old, s)
        # (two fixes that undo each other would change a cell to and fro: the later one stands)
        if (pass > 1 && !is.null(done$changed)) {
          known <- do.call(rbind, changes)
          back <- done$changed$row[cell(done$changed, "to") %in% c(cell(known, "from"), cell(known, "to"))]
          if (length(back)) {
            found <- found & !old$row %in% back
            s <- if (any(found)) make(found) else old
            done <- claims_clean_difference(old, s)
          }
        }
        none <- NULL
      }
      after <- claims_check_totals(s)
      if (length(done$removed)) removed[[length(removed) + 1]] <- data.frame(row = done$removed, id = id, stringsAsFactors = FALSE)
      if (!is.null(done$changed)) changes[[length(changes) + 1]] <- cbind(done$changed, id = id, stringsAsFactors = FALSE)
      changed <- length(done$removed) > 0 || !is.null(done$changed)
      moved <- moved || changed
      if (pass > 1 && !changed) next
      entry <- data.frame(id = id, problem = rules[[id]]$title, fix = fix, rows = sum(found), removed = length(done$removed), cells = or_default(nrow(done$changed), 0L),
                              after[claims_clean_figures] - before[claims_clean_figures], reason = if (id %in% names(reasons)) reasons[[id]] else "", stringsAsFactors = FALSE)
      figures <- c("rows", "removed", "cells", claims_clean_figures)
      if (!is.null(log[[id]])) entry[figures] <- entry[figures] + log[[id]][figures]
      log[[id]] <- entry
      before <- after
    }
    if (!moved) break
  }

  # what could not be read, and no fix was chosen for, is empty in the clean listing
  unread <- lapply(names(s$marks), function(field) {
    k <- which(claims_check_unread(s, field))
    if (length(k)) data.frame(row = s$row[k], field = field, from = NA_character_, to = NA_character_, id = paste0("unread:", field), stringsAsFactors = FALSE)
  })
  changes <- do.call(rbind, c(unname(changes), unread))
  as_text <- function(x) if (inherits(x, "Date")) format(x, "%Y-%m-%d") else claims_listing_ids(x)
  if (is.null(changes)) changes <- data.frame(row = integer(0), field = character(0), from = character(0), to = character(0), id = character(0), stringsAsFactors = FALSE)
  changes$column <- unname(columns[changes$field])
  # (the first change of a cell is from what the file has)
  earlier <- !duplicated(changes[c("row", "field")])
  changes$from[earlier] <- vapply(which(earlier), function(i) as_text(data[[changes$column[i]]][changes$row[i]]), character(1))
  changes$claim <- if ("claim" %in% names(columns)) claims_listing_ids(data[[columns[["claim"]]]])[changes$row] else rep(NA_character_, nrow(changes))
  rownames(changes) <- NULL

  gone <- do.call(rbind, unname(removed))
  gone <- if (is.null(gone)) cbind(data.frame(row = integer(0), id = character(0)), data[0, , drop = FALSE]) else cbind(gone, data[gone$row, , drop = FALSE])
  rownames(gone) <- NULL
  remaining <- claims_check_find(s)$issues
  remaining$fix <- ifelse(remaining$id %in% names(fixes), fixes[remaining$id], "leave")
  rownames(remaining) <- NULL
  totals <- cbind(listing = c("As read", "Clean"), rbind(first, claims_check_totals(s)), stringsAsFactors = FALSE)
  log <- if (length(log)) do.call(rbind, unname(log)) else {
    cbind(data.frame(id = character(0), problem = character(0), fix = character(0), rows = integer(0), removed = integer(0), cells = integer(0)), first[0, claims_clean_figures],
          data.frame(reason = character(0)))
  }
  structure(list(data = claims_clean_data(s, data, columns), log = log, changes = changes[c("row", "claim", "column", "from", "to", "id")], removed = gone, totals = totals,
                 reconciliation = claims_clean_reconciliation(controls, totals, control_tolerance), remaining = remaining, years = claims_clean_years(read, s),
                 columns = columns, settings = check$settings), class = "netsimr_clean_claims")
}

#' @export
print.netsimr_clean_claims <- function(x, ...) {
  t <- x$totals
  cat(netsimr_count(t$rows[1]), " rows read, ", netsimr_count(nrow(x$removed)), " removed, ", netsimr_count(nrow(x$changes)), " cells changed\n\n", sep = "")
  shown <- t[c("listing", names(Filter(function(z) !all(is.na(z)), t[-1])))]
  print(shown, row.names = FALSE)
  if (!is.null(x$reconciliation)) {
    cat("\nControl totals\n")
    print(x$reconciliation, row.names = FALSE)
  }
  done <- x$log[x$log$fix != "leave", c("id", "fix", "rows", "removed", "cells")]
  if (nrow(done)) {
    cat("\nFixes\n")
    print(done, row.names = FALSE, right = FALSE)
  }
  open <- x$remaining[x$remaining$fix != "accept", c("id", "severity", "rows")]
  cat(if (nrow(open)) "\nStill open\n" else "\nNothing is open\n")
  if (nrow(open)) print(open, row.names = FALSE, right = FALSE)
  invisible(x)
}
