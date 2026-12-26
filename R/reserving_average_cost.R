##############
#Reserves from claim counts and average costs, with claims inflation
##############

# The payments of a triangle brought to the money of its latest calendar period by the past claims
# inflation (a rate, or one for each step between the calendar periods, oldest first):
# list(triangle, rates).
reserving_restate <- function(C, latest, past) {
  calendar <- reserving_calendar(latest, ncol(C))
  newest <- calendar$newest
  steps <- newest - 1
  if (!is.numeric(past) || any(!is.finite(past)) || any(past <= -1) || !(length(past) %in% c(1, steps))) {
    stop("past must be one inflation rate, or one for each of the ", steps, " steps between the calendar periods, above -100%.", call. = FALSE)
  }
  rates <- rep_len(past, steps)
  # the inflation from each calendar period to the latest
  to_latest <- rev(cumprod(rev(c(1 + rates, 1))))
  increments <- cbind(C[, 1], C[, -1, drop = FALSE] - C[, -ncol(C), drop = FALSE])
  restated <- t(apply(increments * to_latest[pmin(calendar$cell, newest)], 1, cumsum))
  restated[is.na(C)] <- NA
  dimnames(restated) <- dimnames(C)
  list(triangle = restated, rates = rates)
}

# The future payments of a projection in today's money, `full` (its last column the ultimate, with the
# tail), inflated from the latest calendar period of the triangle `C` to the period of each. The tail
# is paid in the `shares` of the periods after the triangle's last (reserving_tail_shares()), but in the
# next period when they are those of a curve and the inflation would make the payments grow, unless the
# curve is always followed. list(ibnr, ibnr_today, rates, shares, notes), the shares those used, with a
# note when the payments of a curve would grow.
reserving_inflate <- function(full, C, latest, future, shares = 1) {
  curve <- attr(shares, "curve")
  shares <- as.vector(shares)
  n <- ncol(C)
  calendar <- reserving_calendar(latest, n)
  newest <- calendar$newest
  within <- full[, seq_len(n), drop = FALSE]
  increments <- cbind(within[, 1], within[, -1, drop = FALSE] - within[, -n, drop = FALSE])
  increments[!is.na(C)] <- 0
  # the tail is paid from the period after the last development period on, and no earlier than the next
  # calendar period (an origin of a rectangle can be fully developed before the latest diagonal)
  increments <- cbind(increments, outer(full[, n + 1] - within[, n], shares))
  calendar <- cbind(calendar$cell, outer(pmax(calendar$cell[, n] + 1, newest + 1), seq_along(shares) - 1, `+`))
  horizon <- max(calendar) - newest
  if (!is.numeric(future) || any(!is.finite(future)) || any(future <= -1) || length(future) < 1) {
    stop("future must be one inflation rate, or one for each future calendar period, above -100%.", call. = FALSE)
  }
  rates <- if (length(future) == 1) rep(future, horizon) else c(future, rep(future[length(future)], max(0, horizon - length(future))))
  from_latest <- c(1, cumprod(1 + rates))
  inflated <- increments * from_latest[pmax(calendar - newest, 0) + 1]
  ibnr <- unname(rowSums(inflated, na.rm = TRUE))
  out <- list(ibnr = ibnr, ibnr_today = unname(rowSums(increments, na.rm = TRUE)), rates = rates, shares = shares, notes = character())
  # whether the payments of the newest origin's tail grow at its end, where a curve falls the slowest (the
  # last payment, which has the rest of the curve, aside)
  k <- length(shares)
  paid <- shares * from_latest[calendar[nrow(C), n + seq_len(k)] - newest + 1]
  if (!is.null(curve) && k > 3 && any(full[, n + 1] != within[, n]) && paid[k - 1] > paid[k - 2]) {
    at_once <- reserving_inflate(full, C, latest, future)
    amounts <- c(at_once = netsimr_amount(sum(at_once$ibnr)), curve = netsimr_amount(sum(ibnr)))
    grow <- "The future inflation is above the rate at which the tail's payments fall, so "
    if (curve == "falling") {
      out <- at_once
      out$notes <- paste0(grow, "they would grow with time. The tail is therefore paid in the period after the triangle's last: the IBNR, ",
                          amounts[["at_once"]], ", may be too low. Paid as its curve falls it would be ", amounts[["curve"]],
                          ", which depends mostly on the number of periods the tail is extrapolated over. ",
                          "Extrapolate over fewer periods, or choose when the tail is paid.")
    } else {
      out$notes <- paste0(grow, "they grow with time, and the IBNR, ", amounts[["curve"]], ", depends mostly on the number of periods ",
                          "the tail is extrapolated over. With the tail paid in the period after the triangle's last it would be ",
                          amounts[["at_once"]], ".")
    }
    warning(out$notes, call. = FALSE)
  }
  out
}

#' Reserves from claim counts and average costs
#'
#' @description Projects the number of claims and their average cost separately, with
#'   claims inflation, in place of the total amounts of the chain ladder. It suits a
#'   portfolio whose mix or volume moves, or whose inflation has changed, and shows what
#'   the reserve assumes of each claim.
#'
#' @details The ultimate number of claims of each origin is the chain ladder's of
#'   \code{counts}. The payments are first brought to the money of the latest calendar
#'   period by \code{past} inflation, and the future ones are inflated by \code{future},
#'   as in \code{\link{inflation_adjusted_chain_ladder}}. Then, by \code{method}:
#'   \describe{
#'     \item{\code{"payments per claim"}}{The payments of each development period per
#'       ultimate claim, averaged over the origins that have it, are paid on the ultimate
#'       claims of the later origins (payments per claim incurred). What an origin has
#'       paid so far does not change what it is still expected to pay, so a year whose
#'       payments ran early or late is not projected in proportion.}
#'     \item{\code{"average cost"}}{The cumulative payments per claim to date are
#'       developed by the chain ladder, and multiplied by the ultimate number of claims.
#'       With no inflation, counts that are fully reported at once and simple averages, this
#'       is the chain ladder with simple averages.}
#'   }
#' @param counts The triangle of cumulative claim numbers, with the origins and
#'   development periods of \code{amounts}: reported claims, or settled claims (with their
#'   payments in \code{amounts}).
#' @param amounts The triangle of cumulative claims, paid ones for inflation to apply to the
#'   period of each payment.
#' @param method \code{"payments per claim"} (the default) or \code{"average cost"}.
#' @param past,future The claims inflation, as for
#'   \code{\link{inflation_adjusted_chain_ladder}}.
#' @param average How the payments per claim, or the development factors of the average
#'   cost, are averaged over the origins: \code{"volume"} (the default) or \code{"simple"}.
#' @param periods The number of latest calendar periods to average over, or \code{NULL}
#'   (the default) for all.
#' @param tail,counts_tail The tail factors of the amounts and of the numbers of claims.
#' @param tail_payments When the tail is paid, as for \code{\link{inflation_adjusted_chain_ladder}}.
#'   By default as an exponential curve through the development factors falls, as the tail is a
#'   factor.
#' @return An object of class \code{netsimr_reserve}: a list with \code{by_origin}, a data
#'   frame with each origin's latest claims, claims reported and ultimate number of claims,
#'   ultimate, IBNR, the IBNR in today's money, the cost of future inflation, and the
#'   ultimate cost per claim; \code{total}; \code{per_claim}, the payments per claim (or
#'   average cost) by origin and development period in today's money; \code{averages}, the
#'   average of each development period (or its factor); \code{counts}, the chain ladder of
#'   the counts; the inflation used; \code{tail_payments}, the shares of the tail paid in
#'   each period after the triangle's last; and \code{notes}.
#' @seealso \code{\link{chain_ladder}}, \code{\link{simulate_claim_histories}} for triangles
#'   of numbers and amounts, and \code{\link{claims_triangle}}.
#' @export
#' @examples
#' claims <- simulate_claim_histories(years = 8, claims = 300, inflation = 0.04, seed = 1)
#' average_cost_reserve(claims$counts, claims$paid, past = 0.04)
#' average_cost_reserve(claims$counts, claims$paid, "average cost", past = 0.04)$total[["ibnr"]]
#' # the reserve that turned out to be needed
#' sum(claims$by_origin$ultimate - claims$by_origin$paid)
average_cost_reserve <- function(counts, amounts, method = c("payments per claim", "average cost"), past = 0,
                                 future = if (length(past) == 1) past else 0, average = c("volume", "simple"), periods = NULL,
                                 tail = 1, counts_tail = 1, tail_payments = NULL) {
  method <- match.arg(method)
  average <- match.arg(average)
  checked <- reserving_check_triangle(amounts)
  C <- checked$triangle
  latest <- checked$latest
  m <- nrow(C)
  n <- ncol(C)
  numbers <- reserving_check_triangle(counts)
  if (!identical(dim(numbers$triangle), dim(C)) || !identical(numbers$latest, latest)) {
    stop("counts and amounts must be triangles of the same origins and development periods.", call. = FALSE)
  }
  if (!is.null(rownames(counts)) && !is.null(rownames(amounts)) && !identical(rownames(numbers$triangle), rownames(C))) {
    stop("counts and amounts must have the same origins, in the same order.", call. = FALSE)
  }
  if (any(numbers$triangle < 0, na.rm = TRUE)) stop("counts must be numbers of claims, at least 0.", call. = FALSE)
  for (value in list(tail, counts_tail)) if (!is.numeric(value) || length(value) != 1 || !is.finite(value) || value <= 0) {
    stop("tail and counts_tail must be factors above 0.", call. = FALSE)
  }
  check_periods(periods)
  known <- numbers$triangle
  N <- chain_ladder(known, average = average, periods = periods, tail = counts_tail)
  ultimate_number <- N$by_origin$ultimate
  no_claims <- ultimate_number <= 0
  if (any(no_claims & C[cbind(seq_len(m), latest)] != 0)) {
    stop("Origin ", rownames(C)[which(no_claims & C[cbind(seq_len(m), latest)] != 0)[1]], " has amounts but no claims in counts.", call. = FALSE)
  }
  now <- reserving_restate(C, latest, past)
  restated <- now$triangle
  labels <- if (is.null(colnames(C))) as.character(seq_len(n)) else colnames(C)

  if (method == "payments per claim") {
    increments <- cbind(restated[, 1], restated[, -1, drop = FALSE] - restated[, -n, drop = FALSE])
    per_claim <- increments / ifelse(no_claims, NA, ultimate_number)
    dimnames(per_claim) <- dimnames(C)
    calendar <- reserving_calendar(latest, n)
    averages <- vapply(seq_len(n), function(j) {
      use <- !is.na(per_claim[, j])
      # (the latest periods, or the latest the column has when it ends before them)
      if (!is.null(periods)) use <- use & calendar$cell[, j] > min(calendar$newest, max(calendar$cell[use, j], -Inf)) - periods
      if (!any(use)) return(NA_real_)
      if (average == "volume") sum(increments[use, j]) / sum(ultimate_number[use]) else mean(per_claim[use, j])
    }, numeric(1))
    if (anyNA(averages)) stop("Development period ", labels[which(is.na(averages))[1]], " has no origin with claims to average.", call. = FALSE)
    names(averages) <- labels
    full <- restated
    for (j in seq_len(n)[-1]) {
      open <- is.na(full[, j])
      full[open, j] <- full[open, j - 1] + averages[j] * ultimate_number[open]
    }
    full <- cbind(full, Ultimate = full[, n] * tail)
  } else {
    per_claim <- ifelse(known > 0, restated / known, 0)
    if (any(known == 0 & restated != 0, na.rm = TRUE)) {
      at <- which(known == 0 & restated != 0, arr.ind = TRUE)[1, ]
      stop("Origin ", rownames(C)[at[1]], " has amounts in development period ", labels[at[2]], " but no claims in counts.", call. = FALSE)
    }
    dimnames(per_claim) <- dimnames(C)
    cost <- chain_ladder(per_claim, average = average, periods = periods, tail = tail)
    averages <- cost$factors
    full <- cost$full_triangle * N$full_triangle
    full[, seq_len(n)][!is.na(restated)] <- restated[!is.na(restated)]
  }
  # (a tail of the average cost is that of the number of claims too)
  beyond <- if (method == "average cost") tail * counts_tail else tail
  shares <- reserving_tail_shares(if (!is.numeric(tail_payments) && beyond != 1) {
    quiet(chain_ladder(restated, average = average, periods = periods, tail = beyond))
  }, tail_payments)
  ahead <- reserving_inflate(full, C, latest, future, shares)
  paid <- unname(C[cbind(seq_len(m), latest)])
  by_origin <- data.frame(origin = rownames(C), latest = paid, claims = unname(known[cbind(seq_len(m), latest)]), ultimate_claims = ultimate_number,
                          ultimate = paid + ahead$ibnr, ibnr = ahead$ibnr, ibnr_today = ahead$ibnr_today, future_inflation = ahead$ibnr - ahead$ibnr_today,
                          cost_per_claim = ifelse(no_claims, NA_real_, (paid + ahead$ibnr) / ultimate_number), stringsAsFactors = FALSE, row.names = NULL)
  total <- colSums(by_origin[setdiff(names(by_origin), c("origin", "cost_per_claim"))])
  total <- c(total, cost_per_claim = if (total[["ultimate_claims"]] > 0) total[["ultimate"]] / total[["ultimate_claims"]] else NA_real_)
  structure(list(method = if (method == "average cost") "Average cost per claim" else "Payments per claim", by_origin = by_origin, total = total,
                 per_claim = per_claim, averages = averages, average = average, counts = N, restated = restated, full_triangle = full, past = now$rates, future = ahead$rates,
                 tail_payments = ahead$shares, notes = ahead$notes),
            class = "netsimr_reserve")
}
