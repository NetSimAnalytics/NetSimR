##############
#Reserves with large losses on their own, gross and net of reinsurance
##############

#' Large losses and the rest of a claims listing
#'
#' @description Splits a dated claims listing at a threshold: the triangle of claims each
#'   capped at the threshold, which develops steadily, the triangle of the number of
#'   claims above it, and the large claims themselves. \code{\link{gross_to_net_reserve}}
#'   makes the reserve of them, gross and net of reinsurance.
#' @param data,origin_date,transaction_date,value,claim,origin_period,development_period,valuation_date,values,dec
#'   As for \code{\link{claims_triangle}}. Incurred amounts are best: the known large
#'   claims are taken at their latest value.
#' @param threshold The amount above which a claim is large.
#' @return A list of class \code{netsimr_large_losses}: \code{capped}, the triangle with
#'   each claim capped at the threshold; \code{numbers}, the triangle of the number of
#'   claims above it; \code{claims}, a data frame of the large claims with their origin
#'   and amount; and \code{threshold}.
#' @seealso \code{\link{gross_to_net_reserve}}, \code{\link{claims_triangle}}.
#' @export
#' @examples
#' claims <- simulate_claim_histories(years = 8, claims = 200, severity_params = c(8, 1.8), seed = 2)
#' large_losses(claims$transactions, "loss_date", "transaction_date", "incurred", "claim",
#'              threshold = 1e5, valuation_date = claims$valuation_date)
large_losses <- function(data, origin_date, transaction_date, value, claim, threshold, origin_period = "year",
                         development_period = origin_period, valuation_date = NULL, values = c("movements", "snapshots"), dec = ".") {
  values <- match.arg(values)
  if (!is.numeric(threshold) || length(threshold) != 1 || !is.finite(threshold) || threshold <= 0) {
    stop("threshold must be an amount above 0.", call. = FALSE)
  }
  # (its checks and warnings are of the same rows)
  capped <- claims_triangle(data, origin_date, transaction_date, value, origin_period, development_period, valuation_date, values,
                            claim = claim, large_loss = threshold, large_losses = "cap", dec = dec)
  valuation <- attr(capped, "valuation_date")
  origin <- claims_listing_dates(data[[origin_date]], origin_date)
  transaction <- claims_listing_dates(data[[transaction_date]], transaction_date)
  amount <- reserving_numbers(data[[value]], "value", dec)
  rows <- which(!is.na(origin) & !is.na(transaction) & !is.na(amount) & transaction <= valuation & origin <= valuation)
  ids <- claims_listing_ids(data[[claim]])
  rows <- rows[order(ids[rows], transaction[rows], rows)]
  ids <- ids[rows]
  # each claim's amount after each of its rows, and whether it is then above the threshold
  value_then <- if (values == "snapshots") amount[rows] else stats::ave(amount[rows], ids, FUN = cumsum)
  above <- claims_listing_movements(as.numeric(value_then > threshold), ids)
  listing <- data.frame(origin = origin[rows], date = transaction[rows], above = above)
  numbers <- suppressWarnings(claims_triangle(listing, "origin", "date", "above", origin_period, development_period, valuation))
  last <- !duplicated(ids, fromLast = TRUE)
  large <- last & value_then > threshold
  months <- c(year = 12L, half = 6L, quarter = 3L, month = 1L)[[origin_period]]
  first <- as.POSIXlt(origin[rows][large])
  claims <- data.frame(claim = ids[large], origin = claims_period_labels(((first$year + 1900L) * 12L + first$mon) %/% months, origin_period),
                       amount = value_then[large], stringsAsFactors = FALSE)
  claims <- claims[order(match(claims$origin, rownames(capped)), -claims$amount), ]
  rownames(claims) <- NULL
  structure(list(capped = capped, numbers = numbers, claims = claims, threshold = threshold), class = "netsimr_large_losses")
}

#' @export
#' @keywords internal
print.netsimr_large_losses <- function(x, ...) {
  cat(nrow(x$claims), if (nrow(x$claims) == 1) "claim" else "claims", "above", print_amount(x$threshold), "\n\n")
  shown <- utils::head(x$claims, 20)
  shown$amount <- print_amount(shown$amount)
  if (nrow(shown)) print(shown, row.names = FALSE)
  if (nrow(x$claims) > nrow(shown)) cat("... and", nrow(x$claims) - nrow(shown), "more\n")
  invisible(x)
}

#' Reserves gross and net of reinsurance, with large losses on their own
#'
#' @description Adds to the reserve of the capped claims the large losses above the
#'   threshold: the known ones at their latest amounts, and those still to emerge from
#'   their expected number and a Pareto tail. The excess of loss layers are then applied
#'   to each large claim, for the reserve ceded and net.
#'
#' @details The number of large claims still to emerge is found as the Cape Cod method
#'   finds claims: \eqn{\lambda} is the known number of large claims over the
#'   \code{exposure} of the origins times the share of large claims known at their age
#'   (from the development of \code{split$numbers}), and each origin expects
#'   \eqn{\lambda E_i (1 - p_i)} more. Each is taken to cost the threshold (already in the
#'   capped ultimate) plus the mean excess of a Pareto distribution from the threshold with
#'   parameter \code{alpha}, up to \code{severity_cap}; its ceded cost is the mean of the
#'   layers' share of it.
#'
#'   The layers are per claim: aggregate deductibles, reinstatement limits and losses of
#'   several claims in one event are not considered, nor is the reinsurer's credit risk.
#' @param split The \code{\link{large_losses}} of the claims listing.
#' @param capped_ultimate The ultimate of each origin's capped claims: one amount for each,
#'   a result of the reserving functions such as \code{\link{bornhuetter_ferguson}} on
#'   \code{split$capped}, or \code{NULL} (the default) for its chain ladder.
#' @param retention,limit The retention and limit of each excess of loss layer: one number,
#'   or one for each layer. \code{NULL} (the default) for none. A retention may not be
#'   below the threshold, as claims are not split below it.
#' @param share The share of each layer that is ceded.
#' @param alpha The Pareto parameter of claims above the threshold, or \code{NULL} (the
#'   default) to fit it to the known large claims.
#' @param severity_cap The largest amount one claim can cost, or \code{Inf}. Needed when
#'   \code{alpha} is 1 or less, as the mean is then infinite.
#' @param exposure The exposure of each origin to large claims, such as its premium, or
#'   \code{NULL} (the default) for the capped ultimate.
#' @return An object of class \code{netsimr_reserve}: a list with \code{by_origin}, a data
#'   frame with each origin's latest claims, ultimate and IBNR gross, ceded and net, and
#'   the parts of the gross ultimate; \code{total}; \code{large}, the number of large
#'   claims known and still expected and the share known by origin; \code{claims}, the large
#'   claims with the amount ceded; \code{alpha}, and the mean cost and mean ceded cost above
#'   the threshold of a future large claim.
#' @seealso \code{\link{large_losses}}, \code{\link{risk_adjustment}}.
#' @export
#' @examples
#' claims <- simulate_claim_histories(years = 8, claims = 200, severity_params = c(8, 1.8), seed = 2)
#' split <- large_losses(claims$transactions, "loss_date", "transaction_date", "incurred", "claim",
#'                       threshold = 1e5, valuation_date = claims$valuation_date)
#' net <- gross_to_net_reserve(split, retention = 250000, limit = 750000, severity_cap = 5e6)
#' net$total[c("ibnr", "ceded_ibnr", "net_ibnr")]
gross_to_net_reserve <- function(split, capped_ultimate = NULL, retention = NULL, limit = Inf, share = 1, alpha = NULL, severity_cap = Inf,
                                 exposure = NULL) {
  if (!inherits(split, "netsimr_large_losses")) stop("split must be a large_losses() result.", call. = FALSE)
  threshold <- split$threshold
  checked <- reserving_check_triangle(split$capped)
  m <- nrow(checked$triangle)
  origins <- rownames(split$capped)
  capped_latest <- unname(checked$triangle[cbind(seq_len(m), checked$latest)])
  if (is.null(capped_ultimate)) capped_ultimate <- chain_ladder(split$capped)
  if (is.list(capped_ultimate)) capped_ultimate <- capped_ultimate$by_origin$ultimate
  capped_ultimate <- reserving_per_origin(capped_ultimate, m, "capped_ultimate", positive = FALSE, single = FALSE)
  exposure <- if (is.null(exposure)) pmax(capped_ultimate, 0) else reserving_per_origin(exposure, m, "exposure")
  if (!is.numeric(severity_cap) || length(severity_cap) != 1 || is.na(severity_cap) || severity_cap <= threshold) {
    stop("severity_cap must be an amount above the threshold, or Inf.", call. = FALSE)
  }
  layers <- gross_to_net_layers(retention, limit, share, threshold)
  ceded_of <- function(x) {
    out <- numeric(length(x))
    for (k in seq_len(nrow(layers))) out <- out + layers$share[k] * pmin(pmax(x - layers$retention[k], 0), layers$limit[k])
    out
  }

  # the large claims known, and the share of an origin's that is known at each age
  claims <- split$claims
  claims$ceded <- ceded_of(claims$amount)
  by <- function(x) vapply(origins, function(o) sum(x[claims$origin == o]), numeric(1), USE.NAMES = FALSE)
  known <- by(rep(1, nrow(claims)))
  excess <- by(claims$amount - threshold)
  ceded <- by(claims$ceded)
  numbers <- reserving_check_triangle(split$numbers)
  developed <- large_numbers_developed(numbers$triangle, numbers$latest)[numbers$latest]
  weighted <- sum(exposure * developed)
  notes <- character(0)
  rate <- if (weighted > 0) sum(known) / weighted else 0
  expected <- rate * exposure * (1 - developed)

  # the cost of one more, above the threshold
  if (is.null(alpha)) {
    alpha <- if (nrow(claims) > 0) nrow(claims) / sum(log(claims$amount / threshold)) else NA_real_
    if (nrow(claims) > 0 && nrow(claims) < 10) {
      notes <- c(notes, paste0("The Pareto parameter is fitted to only ", nrow(claims), " large claim", if (nrow(claims) > 1) "s", "."))
    }
  } else if (!is.numeric(alpha) || length(alpha) != 1 || !is.finite(alpha) || alpha <= 0) {
    stop("alpha must be a number above 0, or NULL to fit it.", call. = FALSE)
  }
  mean_excess <- mean_ceded <- 0
  # (the known large claims are all there will be when none is expected: the mean is then only shown)
  if (any(expected > 0) || (is.finite(alpha) && (alpha > 1 || is.finite(severity_cap)))) {
    # the mean of a claim's part between a and b, of a Pareto from the threshold (threshold / x is at most 1:
    # threshold^alpha alone would overflow with a large alpha, as from claims just above the threshold)
    part <- function(x) x * (threshold / x)^alpha / (alpha - 1)
    between <- function(a, b) {
      b <- min(b, severity_cap)
      if (b <= a) return(0)
      if (is.infinite(b)) return(if (alpha > 1) part(a) else Inf)
      if (abs(alpha - 1) < 1e-9) threshold * log(b / a) else part(a) - part(b)
    }
    mean_excess <- between(threshold, Inf)
    if (!is.finite(mean_excess)) {
      stop("With a Pareto parameter of ", format(signif(alpha, 3)), " the mean of a large claim is infinite: give severity_cap, the most one claim can cost.",
           call. = FALSE)
    }
    mean_ceded <- sum(vapply(seq_len(nrow(layers)), function(k) layers$share[k] * between(layers$retention[k], layers$retention[k] + layers$limit[k]), numeric(1)))
  } else if (nrow(claims) == 0) {
    notes <- c(notes, "No claim is above the threshold, so no large losses are expected: give a lower threshold, or add them by judgement.")
  }
  future <- expected * mean_excess
  ceded_future <- expected * mean_ceded
  latest <- capped_latest + excess
  ultimate <- capped_ultimate + excess + future
  by_origin <- data.frame(origin = origins, latest = latest, ultimate = ultimate, ibnr = ultimate - latest, capped_ultimate = capped_ultimate,
                          large_known = excess, large_future = future, ceded_latest = ceded, ceded_ultimate = ceded + ceded_future,
                          ceded_ibnr = ceded_future, net_latest = latest - ceded, net_ultimate = ultimate - ceded - ceded_future,
                          net_ibnr = ultimate - latest - ceded_future, stringsAsFactors = FALSE, row.names = NULL)
  structure(list(method = "Capped claims and large losses, gross and net", by_origin = by_origin, total = colSums(by_origin[-1]),
                 large = data.frame(origin = origins, known = known, share_known = developed, expected = expected, stringsAsFactors = FALSE),
                 claims = claims, layers = layers, threshold = threshold, alpha = alpha, severity_cap = severity_cap, rate = rate, mean_excess = mean_excess,
                 mean_ceded = mean_ceded, notes = notes),
            class = "netsimr_reserve")
}

# The layers as a data frame, checked: a row each
gross_to_net_layers <- function(retention, limit, share, threshold) {
  if (is.null(retention) || length(retention) == 0) return(data.frame(retention = numeric(0), limit = numeric(0), share = numeric(0)))
  n <- length(retention)
  each <- function(x, name) {
    if (!is.numeric(x) || !(length(x) %in% c(1, n)) || anyNA(x)) stop(name, " must be one number, or one for each layer.", call. = FALSE)
    rep_len(x, n)
  }
  out <- data.frame(retention = each(retention, "retention"), limit = each(limit, "limit"), share = each(share, "share"))
  if (any(!is.finite(out$retention)) || any(out$retention < threshold)) {
    stop("Each retention must be at least the threshold of ", format(threshold, big.mark = ",", scientific = FALSE),
         ": claims below it are not split by claim.", call. = FALSE)
  }
  if (any(out$limit <= 0)) stop("Each limit must be above 0.", call. = FALSE)
  if (any(out$share < 0 | out$share > 1)) stop("Each share must be from 0 to 1.", call. = FALSE)
  o <- order(out$retention)
  sorted <- out[o, ]
  if (n > 1 && any(sorted$retention[-1] < (sorted$retention + sorted$limit)[-n])) stop("The layers overlap: each must start at or above the top of the one below.", call. = FALSE)
  out
}

# The share of an origin's large claims that are known at each age, from the triangle of their
# numbers: 1 over the product of the later factors, all origins together. An age at which none was
# known, before one at which some were, has a share of 0.
large_numbers_developed <- function(numbers, latest) {
  n <- ncol(numbers)
  share <- rep(1, n)
  for (j in rev(seq_len(n - 1))) {
    use <- latest > j
    from <- sum(numbers[use, j])
    to <- sum(numbers[use, j + 1])
    factor <- if (to <= 0) 1 else if (from <= 0) Inf else to / from
    share[j] <- share[j + 1] / factor
  }
  pmin(share, 1)
}
