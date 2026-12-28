##############
#Triangles from a dated claims listing
##############

#' Build claims triangles from a dated claims listing
#'
#' @description Makes the triangle of cumulative claims that the reserving functions
#'   take from a listing of claim transactions: a row per payment (or movement of the
#'   incurred, or valuation of a claim), with the date its origin is counted from (the
#'   accident, underwriting or reporting date), the date of the transaction and its
#'   amount. The origins are years, half years, quarters or months, the development
#'   periods the same or shorter, and the triangle is as at a valuation date.
#'
#' @details A transaction falls in the development period that holds its date,
#'   counted from the start of its origin period: with quarterly origins and
#'   development, a claim of 10 February 2024 paid on 5 May 2024 is in origin
#'   "2024 Q1" and development period 2. Periods are calendar periods (years from 1
#'   January). The triangle holds every origin from the earliest in the listing to
#'   the one of the valuation date, origins without claims as rows of zeros, and its
#'   past is every development period that starts on or before the valuation date.
#'   Transactions after the valuation date are left out, with a warning, and a
#'   transaction dated before its origin date is counted in the first development
#'   period, with a warning. When the valuation date is not the last day of a
#'   development period, the latest diagonal holds part of a period, which a warning
#'   says.
#'
#'   With \code{values = "snapshots"}, each row is a claim's value (its incurred, say)
#'   as at its date, and the movements are the changes between a claim's successive
#'   values; this needs \code{claim}.
#'
#'   Large losses need \code{claim}. With \code{large_losses = "cap"} each claim's
#'   cumulative amount is capped at \code{large_loss} as it develops; with
#'   \code{"exclude"} the claims whose amount at the valuation date is above it are
#'   left out.
#'
#'   Dates may be Date or POSIXct values, or text as \code{\link{as_triangle}} reads
#'   origins: \code{"2024-03-31"}, \code{"31/03/2024"}, \code{"31 Mar 2024"} and
#'   the like.
#' @param data A data frame of claim transactions, a row each.
#' @param origin_date,transaction_date,value The names of the columns of the date
#'   the origin is counted from, the date of the transaction and its amount.
#' @param origin_period The length of the origin periods: \code{"year"} (the
#'   default), \code{"half"}, \code{"quarter"} or \code{"month"}.
#' @param development_period The length of the development periods, the same as
#'   \code{origin_period} (the default) or shorter.
#' @param valuation_date The date the triangle is as at: a Date or text such as
#'   \code{"2025-12-31"}. By default the latest transaction date.
#' @param values \code{"movements"} (the default) when each row is an amount paid
#'   or a change in the amount, \code{"snapshots"} when it is a claim's amount as at
#'   its date.
#' @param claim The name of the claim identifier column, needed for snapshots and
#'   large losses.
#' @param large_loss A claim amount above which claims are capped or left out, or
#'   \code{NULL} (the default) for neither.
#' @param large_losses \code{"cap"} (the default) or \code{"exclude"}.
#' @param by The name of a column to make a triangle for each of its values (a
#'   class of business, say), or \code{NULL}.
#' @param dec The decimal mark of amounts written as text.
#' @return A numeric matrix of cumulative claims, one row per origin and one column
#'   per development period, with \code{NA} for the future. Its attributes
#'   \code{valuation_date}, \code{origin_period} and \code{development_period}
#'   record how it was built. With \code{by}, a named list of such triangles, one per
#'   value of the column, each with the origins of the whole listing.
#' @seealso \code{\link{as_triangle}} for a table of origins and development periods.
#' @export
#' @examples
#' set.seed(1)
#' n <- 300
#' loss <- as.Date("2021-01-01") + sample(0:1825, n, replace = TRUE)
#' listing <- data.frame(claim = seq_len(n), loss_date = loss,
#'                       payment_date = loss + round(rexp(n, 1 / 400)),
#'                       paid = round(rlnorm(n, 8, 1.2)))
#' claims_triangle(listing, "loss_date", "payment_date", "paid", valuation_date = "2025-12-31")
#'
#' # accident quarters, developed by quarter, with each claim capped at 50,000
#' tri <- claims_triangle(listing, "loss_date", "payment_date", "paid", origin_period = "quarter",
#'                        valuation_date = "2025-12-31", claim = "claim", large_loss = 5e4)
#' chain_ladder(tri)$total
claims_triangle <- function(data, origin_date, transaction_date, value, origin_period = c("year", "half", "quarter", "month"),
                            development_period = origin_period, valuation_date = NULL, values = c("movements", "snapshots"),
                            claim = NULL, large_loss = NULL, large_losses = c("cap", "exclude"), by = NULL, dec = ".") {
  if (!is.data.frame(data)) stop("data must be a data frame.", call. = FALSE)
  origin_period <- match.arg(origin_period)
  development_period <- match.arg(development_period, c("year", "half", "quarter", "month"))
  values <- match.arg(values)
  large_losses <- match.arg(large_losses)
  months <- c(year = 12L, half = 6L, quarter = 3L, month = 1L)
  if (months[[development_period]] > months[[origin_period]]) {
    stop("The development periods must be as long as the origin periods or shorter.", call. = FALSE)
  }
  column <- function(name, what, optional = FALSE) {
    if (is.null(name) && optional) return(NULL)
    if (!is.character(name) || length(name) != 1 || !(name %in% names(data))) {
      stop(what, " must be the name of a column of data.", call. = FALSE)
    }
    name
  }
  column(origin_date, "origin_date")
  column(transaction_date, "transaction_date")
  column(value, "value")
  column(claim, "claim", optional = TRUE)
  column(by, "by", optional = TRUE)
  if (is.null(claim) && (values == "snapshots" || !is.null(large_loss))) {
    stop(if (values == "snapshots") "Snapshots" else "Large losses", " need the claim column (claim).", call. = FALSE)
  }
  if (!is.null(large_loss) && (!is.numeric(large_loss) || length(large_loss) != 1 || !is.finite(large_loss) || large_loss <= 0)) {
    stop("large_loss must be an amount above 0, or NULL.", call. = FALSE)
  }

  # the rows with both dates and an amount
  origin <- claims_listing_dates(data[[origin_date]], origin_date)
  transaction <- claims_listing_dates(data[[transaction_date]], transaction_date)
  amount <- reserving_numbers(data[[value]], "value", dec)
  keep <- !is.na(origin) & !is.na(transaction) & !is.na(amount)
  if (!any(keep)) stop("No row has both dates and an amount.", call. = FALSE)
  if (any(!keep)) {
    warning(netsimr_count(sum(!keep)), " row", if (sum(!keep) > 1) "s", " without a date or an amount ", if (sum(!keep) > 1) "are" else "is",
            " left out.", call. = FALSE)
  }
  ids <- if (!is.null(claim)) claims_listing_ids(data[[claim]]) else NULL
  if (!is.null(ids) && anyNA(ids[keep])) {
    stop("Every row needs a claim: the claim column has blanks, the first in row ", which(keep & is.na(ids))[1], ".",
         if (values == "movements" && is.null(large_loss)) " Without large losses, the triangle can be built without a claim column.", call. = FALSE)
  }
  groups <- if (!is.null(by)) as.character(data[[by]]) else NULL
  if (!is.null(groups)) groups[is.na(groups) | !nzchar(trimws(groups))] <- "(blank)"

  valuation <- if (is.null(valuation_date)) max(transaction[keep]) else claims_listing_dates(valuation_date, "valuation_date")
  if (length(valuation) != 1 || is.na(valuation)) stop("valuation_date must be one date.", call. = FALSE)
  late <- keep & transaction > valuation
  if (any(late)) {
    warning(netsimr_count(sum(late)), " transaction", if (sum(late) > 1) "s", " dated after the valuation date ", format(valuation),
            if (sum(late) > 1) " are" else " is", " left out.", call. = FALSE)
    keep <- keep & !late
  }
  if (!any(keep)) stop("No transaction is dated on or before the valuation date ", format(valuation), ".", call. = FALSE)
  unborn <- keep & origin > valuation
  if (any(unborn)) {
    warning(netsimr_count(sum(unborn)), " row", if (sum(unborn) > 1) "s", " with an origin date after the valuation date ",
            if (sum(unborn) > 1) "are" else "is", " left out.", call. = FALSE)
    keep <- keep & !unborn
    if (!any(keep)) stop("No origin date is on or before the valuation date ", format(valuation), ".", call. = FALSE)
  }
  early <- keep & transaction < origin
  if (any(early)) {
    warning(netsimr_count(sum(early)), " transaction", if (sum(early) > 1) "s are" else " is", " dated before ",
            if (sum(early) > 1) "their" else "its", " origin date (the first in row ", which(early)[1],
            "): counted in the first development period.", call. = FALSE)
  }

  # snapshots become movements, claim by claim in date order; then large losses
  rows <- which(keep)
  rows <- rows[order(if (!is.null(ids)) ids[rows] else rep(0L, length(rows)), transaction[rows], seq_along(rows))]
  if (values == "snapshots") {
    claims_listing_check_snapshots(ids[rows], transaction[rows], amount[rows], claims_period_index(origin[rows], months[[origin_period]]),
                                   groups[rows], by)
    amount[rows] <- claims_listing_movements(amount[rows], ids[rows])
  }
  excluded <- character(0)
  if (!is.null(large_loss)) {
    if (large_losses == "cap") {
      amount[rows] <- claims_listing_movements(stats::ave(amount[rows], ids[rows], FUN = function(x) pmin(cumsum(x), large_loss)),
                                               ids[rows])
    } else {
      final <- tapply(amount[rows], ids[rows], sum)
      excluded <- names(final)[final > large_loss]
      rows <- rows[!(ids[rows] %in% excluded)]
      if (!length(rows)) stop("Every claim is above the large loss of ", format(large_loss), ".", call. = FALSE)
    }
  }

  # the periods: an index in development periods from the calendar's start
  per_origin <- months[[origin_period]] %/% months[[development_period]]
  m_dev <- months[[development_period]]
  origin_index <- claims_period_index(origin[rows], months[[origin_period]])
  first_origin <- min(origin_index)
  last_origin <- claims_period_index(valuation, months[[origin_period]])
  origin_levels <- seq(first_origin, last_origin)
  # an origin's start, in development periods
  origin_start <- origin_levels * per_origin
  valuation_index <- claims_period_index(valuation, m_dev)
  dev <- pmax(claims_period_index(transaction[rows], m_dev) - origin_index * per_origin + 1L, 1L)
  n_dev <- valuation_index - origin_start[1] + 1L
  labels <- claims_period_labels(origin_levels, origin_period)

  build <- function(r) {
    incremental <- matrix(0, length(origin_levels), n_dev, dimnames = list(labels, as.character(seq_len(n_dev))))
    if (length(r)) {
      cells <- cbind(match(origin_index[r], origin_levels), dev[r])
      sums <- tapply(amount[rows][r], list(cells[, 1], cells[, 2]), sum)
      at <- which(!is.na(sums), arr.ind = TRUE)
      incremental[cbind(as.integer(rownames(sums))[at[, 1]], as.integer(colnames(sums))[at[, 2]])] <- sums[at]
    }
    cumulative <- incremental
    for (j in seq_len(n_dev)[-1]) cumulative[, j] <- cumulative[, j - 1] + incremental[, j]
    future <- outer(origin_start, seq_len(n_dev) - 1L, `+`) > valuation_index
    cumulative[future] <- NA
    structure(cumulative, valuation_date = valuation, origin_period = origin_period, development_period = development_period)
  }

  # a valuation date within a development period leaves the latest diagonal part of one
  period_end <- claims_period_end(valuation_index, m_dev)
  if (valuation != period_end) {
    warning("The valuation date ", format(valuation), " is not the last day of a development period (", format(period_end),
            "): the latest diagonal holds part of a period.", call. = FALSE)
  }
  if (length(excluded)) message(netsimr_count(length(excluded)), " claim", if (length(excluded) > 1) "s", " above ",
                                format(large_loss, big.mark = ",", scientific = FALSE), " left out.")

  if (is.null(groups)) return(build(seq_along(rows)))
  g <- groups[rows]
  levels <- sort(unique(g))
  stats::setNames(lapply(levels, function(level) build(which(g == level))), levels)
}

# A column of dates as Dates: Date values as they are, date-times as their dates, and text
# as as_triangle() reads origins (reserving_date_key(), on the distinct values: a listing
# repeats its dates). Blank text is NA; numbers are refused, as they could be Excel's serial
# numbers or years. Dates written with a time of day ("2024-03-31 10:15", as systems export them) are
# their dates.
claims_listing_dates <- function(x, what) {
  if (inherits(x, "Date")) return(x)
  if (inherits(x, "POSIXt")) return(as.Date(format(x, "%Y-%m-%d")))
  if (is.numeric(x)) stop("The column ", what, " holds numbers, not dates: give it as dates, such as 2024-03-31.", call. = FALSE)
  text <- trimws(as.character(x))
  text[!nzchar(text)] <- NA
  text <- claims_listing_day(text)
  out <- rep(as.Date(NA), length(text))
  distinct <- unique(text[!is.na(text)])
  if (!length(distinct)) return(out)
  key <- tryCatch(reserving_date_key(distinct), error = function(e) {
    stop("The dates of ", what, " could not be read: it cannot be told whether the day or the month comes first. ",
         "Write them as year-month-day, such as 2024-03-31.", call. = FALSE)
  })
  if (is.null(key)) {
    stop("The column ", what, " is not dates of one form (such as 2024-03-31, 31/03/2024 or 31 Mar 2024).", call. = FALSE)
  }
  # months (Mar-24) are their first day
  dates <- if (key$periods) as.Date(sprintf("%04d-%02d-01", as.integer(key$key %/% 12), as.integer(key$key %% 12 + 1))) else
    as.Date(key$key, origin = "1970-01-01")
  out[!is.na(text)] <- dates[match(text[!is.na(text)], distinct)]
  out
}

# Dates of text without their time of day.
claims_listing_day <- function(text) {
  sub("[ T]+[0-9]{1,2}:[0-9]{2}(:[0-9]{2}([.,][0-9]+)?)?( ?[AaPp][Mm])?( ?Z| ?[+-][0-9]{2}:?[0-9]{2})?$", "", text)
}

# Claim identifiers as text: NA for blanks, which would otherwise be one claim, and numbers in full (as.character()
# writes claim 100000 as 1e+05).
claims_listing_ids <- function(x) {
  out <- trimws(as.character(x))
  if (is.numeric(x)) {
    short <- which(grepl("e", out, fixed = TRUE))
    out[short] <- vapply(x[short], format, "", scientific = FALSE, digits = 15)
  }
  out[!nzchar(out)] <- NA
  out
}

# The number of whole periods of `m` months from year 0 to each date.
claims_period_index <- function(d, m) {
  lt <- as.POSIXlt(d)
  ((lt$year + 1900L) * 12L + lt$mon) %/% m
}

# Warnings on snapshots that a change from one value to the next cannot be read from: two values of a claim on
# one date (as with a row for each of its covers), or a claim in several origins or groups.
claims_listing_check_snapshots <- function(ids, date, amount, origin, groups, by) {
  say <- function(claims, what) {
    claims <- unique(claims)
    if (length(claims)) {
      warning(netsimr_count(length(claims)), " claim", if (length(claims) > 1) "s", " (", claims[1], if (length(claims) > 1) " the first",
              ") ", if (length(claims) > 1) "have" else "has", " ", what, call. = FALSE)
    }
  }
  day <- paste(ids, as.numeric(date), sep = "\r")
  again <- duplicated(day)
  same <- again & !duplicated(paste(day, amount, sep = "\r"))
  say(ids[same], "different values on the same date: the last one in the listing is used. Add them up first if they are parts of the claim.")
  several <- function(x) ids[!duplicated(paste(ids, x, sep = "\r")) & duplicated(ids)]
  say(several(origin), "values in more than one origin period: each change in value is counted in the origin of its own row.")
  if (!is.null(groups)) {
    say(several(groups), paste0("values in more than one group of ", by, ": if they are different claims, give a claim column that tells them apart."))
  }
}

# The changes between each claim's successive values (in the order given), the first its value.
claims_listing_movements <- function(x, ids) {
  stats::ave(x, ids, FUN = function(v) c(v[1], diff(v)))
}

# The labels of origin periods from their index (claims_triangle()): "2024", "2024 H1",
# "2024 Q1" or "Mar 2024", which as_triangle() and the tools put in time order.
claims_period_labels <- function(index, period) {
  switch(period,
         year = as.character(index),
         half = paste0(index %/% 2L, " H", index %% 2L + 1L),
         quarter = paste0(index %/% 4L, " Q", index %% 4L + 1L),
         month = paste(month.abb[index %% 12L + 1L], index %/% 12L))
}

# The last day of period `index`, counted in periods of `m` months from year 0 as claims_period_index() does.
claims_period_end <- function(index, m) {
  seq(as.Date(sprintf("%04d-%02d-01", (index * m) %/% 12L, (index * m) %% 12L + 1L)), by = paste(m, "months"), length.out = 2)[2] - 1
}
