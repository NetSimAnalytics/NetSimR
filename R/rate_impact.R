# The impact of new rates on a portfolio: each policy's premium now against the proposed, with
# caps on the changes, and who gets what change.

# The scale k at which the premiums current * k * ratio, each held between the lowest and
# highest multiples of its current premium, add up to target: the total rises with k, so its
# scale is found by bisection, then exactly from the policies the caps do not hold.
rate_impact_scale <- function(current, ratio, lowest, highest, target) {
  held <- function(k) current * pmin(pmax(k * ratio, lowest), highest)
  low <- 0
  high <- 1
  while (sum(held(high)) < target && high < 1e12) high <- 2 * high
  for (i in seq_len(200)) {
    middle <- (low + high) / 2
    if (sum(held(middle)) < target) low <- middle else high <- middle
    if (high - low <= 1e-15 * high) break
  }
  free <- high * ratio > lowest & high * ratio < highest
  if (any(free)) (target - sum(held(high)[!free])) / sum((current * ratio)[free]) else high
}

# A segment's levels: text as it is, a number with more than `bands` values in bands of about as
# many policies each, and "Missing" last for the policies without one.
rate_impact_levels <- function(x, bands) {
  if (is.numeric(x) && length(unique(x[is.finite(x)])) > bands) {
    x[!is.finite(x)] <- NA
    breaks <- glm_band_breaks(x, bands)
    out <- cut(x, breaks, include.lowest = TRUE, labels = glm_band_labels(breaks, whole = all(x == round(x), na.rm = TRUE)))
  } else if (is.numeric(x)) {
    values <- sort(unique(x))
    out <- factor(x, levels = values, labels = glm_value_labels(values))
  } else {
    out <- factor(x)
  }
  out <- droplevels(out)
  if (anyNA(out)) {
    names <- levels(out)
    out <- factor(ifelse(is.na(out), "Missing", as.character(out)), levels = unique(c(setdiff(names, "Missing"), "Missing")))
  }
  out
}

# The sum of v at each level of the factor `by`, 0 at a level without values.
rate_impact_sums <- function(v, by) {
  out <- tapply(v, by, sum)
  as.numeric(ifelse(is.na(out), 0, out))
}

# Whether each change is an increase, or a decrease, by more than the threshold: a change at the
# threshold itself, as the cap may be, is not.
rate_impact_above <- function(change, threshold) change > threshold + 1e-9
rate_impact_below <- function(change, threshold) change < -threshold - 1e-9

# The changes by the levels of one segment, from the `policies` of a rate_impact() and the
# segment's value for each of them.
rate_impact_segment <- function(policies, x, name, threshold = 0.1, bands = 10) {
  ok <- !is.na(policies$change)
  p <- policies[ok, , drop = FALSE]
  level <- rate_impact_levels(x[ok], bands)
  out <- data.frame(segment = name, level = levels(level), policies = as.integer(table(level)), current = rate_impact_sums(p$current, level),
                    proposed = rate_impact_sums(p$proposed, level), stringsAsFactors = FALSE)
  out$change <- out$proposed / out$current - 1
  out$median <- as.numeric(tapply(p$change, level, stats::median))
  out$share_above <- as.numeric(tapply(rate_impact_above(p$change, threshold), level, mean))
  out$share_below <- as.numeric(tapply(rate_impact_below(p$change, threshold), level, mean))
  out
}

# The labels of the bands of changes between breaks: "Below -30%", "-30% to -20%", "Above +30%".
rate_impact_band_labels <- function(breaks) {
  text <- function(x) paste0(ifelse(x > 0, "+", ""), format(round(100 * x, 6), trim = TRUE, drop0trailing = TRUE, scientific = FALSE), "%")
  shown <- vapply(breaks, text, character(1))
  n <- length(breaks)
  c(paste("Below", shown[1]), if (n > 1) paste(shown[-n], "to", shown[-1]), paste("Above", shown[n]))
}

#' The impact of new rates on a portfolio
#'
#' @description Compares the premium each policy pays now with the one proposed, such as the
#'   predictions of a pricing model: the change of each policy, how the changes are spread,
#'   the change of the total premium, and who gets what change by segment (a dislocation
#'   analysis). The changes can be capped, and the premium the caps give up made up by the
#'   other policies.
#' @param current The premium of each policy now.
#' @param proposed The proposed premium of each policy, for the same exposure and term. With
#'   \code{overall} it can be anything proportional to it, such as a predicted claims cost.
#' @param segments The columns to show the changes by, a data frame with a row per policy (or
#'   one column as a vector). A number with more than \code{bands} values is put in bands.
#' @param overall The change wanted in the total premium, 0.05 for 5\% more and 0 for the same
#'   total: the proposed premiums are scaled to it. \code{NULL}, the default, takes them as
#'   they are.
#' @param cap,floor The largest increase and the largest decrease of a policy: \code{cap =
#'   0.2} and \code{floor = -0.1} keep every change between -10\% and 20\%. \code{NULL}, the
#'   default, for none.
#' @param rebalance Whether the policies that the cap and the floor do not hold make up for
#'   them, so that the total premium is the one before capping.
#' @param threshold The size of change to count the policies above, 0.1 for 10\%.
#' @param breaks The bands of the distribution of the changes.
#' @param bands The number of bands of a numeric segment.
#' @return An object of class \code{netsimr_rate_impact}, a list with
#'   \item{policies}{a data frame with a row per policy: \code{current}, \code{uncapped} (the
#'     proposed premium, scaled to \code{overall}), \code{proposed} (after the cap and floor),
#'     \code{change} and \code{held}, \code{"cap"} or \code{"floor"} for a policy at one.}
#'   \item{total}{a data frame of one row: the number of policies, their current, uncapped and
#'     proposed premium, the change of the total before and after capping, the lowest, 5\%,
#'     median, 95\% and highest change of a policy, and the shares of policies that go up, go
#'     down, change by more than \code{threshold} up and down, and are held by the cap and floor.}
#'   \item{distribution}{the policies, their share and their premiums in each band of changes.}
#'   \item{by_segment}{for each level of each segment, the policies, their premiums, the change
#'     of their total, their median change, and the shares above the threshold.}
#'   \item{scale}{what the proposed premiums were multiplied by.}
#'   \item{left_out}{the number of policies without a positive current premium or a proposed
#'     one, which have \code{NA} in \code{policies} and are in none of the figures.}
#' @details Each premium is \code{current * min(max(k * proposed / current, 1 + floor), 1 +
#'   cap)}. With \code{rebalance} the scale \code{k} is the one that gives the total wanted;
#'   it is an error when no scale does, as when every policy would need more than the cap.
#' @seealso \code{\link{indicated_rate_change}} for the overall change a portfolio needs.
#' @export
#' @examples
#' # a claims cost model against a flat tariff, for the same total premium
#' model <- glm(claim_cost ~ region + vehicle + offset(log(exposure)), quasipoisson, motor_policies)
#' current <- 400 * motor_policies$exposure
#' impact <- rate_impact(current, fitted(model), motor_policies["region"],
#'                       overall = 0, cap = 0.25, floor = -0.2, rebalance = TRUE)
#' impact
#' impact$by_segment
rate_impact <- function(current, proposed, segments = NULL, overall = NULL, cap = NULL, floor = NULL, rebalance = FALSE,
                        threshold = 0.1, breaks = c(-0.3, -0.2, -0.15, -0.1, -0.05, 0, 0.05, 0.1, 0.15, 0.2, 0.3), bands = 10) {
  if (!is.numeric(current) || length(current) == 0) stop("current must be the premium of each policy.", call. = FALSE)
  if (!is.numeric(proposed) || length(proposed) != length(current)) {
    stop("proposed must be a premium for each policy of current.", call. = FALSE)
  }
  one <- function(x, name, from, to, what) {
    if (is.null(x)) return(NULL)
    if (!is.numeric(x) || length(x) != 1 || !is.finite(x) || x < from || x > to) stop(name, " must be ", what, call. = FALSE)
    as.numeric(x)
  }
  overall <- one(overall, "overall", -1 + 1e-9, Inf, "one change above -1, 0.05 for 5% more premium, or NULL.")
  cap <- one(cap, "cap", 0, Inf, "one increase of at least 0, 0.2 for 20%, or NULL.")
  floor <- one(floor, "floor", -1, 0, "one decrease from -1 to 0, -0.1 for 10% less, or NULL.")
  threshold <- one(or_default(threshold, NA_real_), "threshold", 0, Inf, "one size of change of at least 0, 0.1 for 10%.")
  bands <- one(or_default(bands, NA_real_), "bands", 2, 100, "a number of bands from 2 to 100.")
  if (!isTRUE(rebalance) && !isFALSE(rebalance)) stop("rebalance must be TRUE or FALSE.", call. = FALSE)
  if (!is.numeric(breaks) || length(breaks) == 0 || !all(is.finite(breaks)) || is.unsorted(breaks, strictly = TRUE)) {
    stop("breaks must be changes in increasing order.", call. = FALSE)
  }
  if (!is.null(segments)) {
    if (!is.data.frame(segments)) segments <- data.frame(segment = segments, stringsAsFactors = FALSE)
    if (nrow(segments) != length(current)) stop("segments must have a row for each policy.", call. = FALSE)
  }

  ok <- is.finite(current) & current > 0 & is.finite(proposed) & proposed >= 0
  if (!any(ok)) stop("no policy has both a positive current premium and a proposed one.", call. = FALSE)
  now <- as.numeric(current[ok])
  ratio <- as.numeric(proposed[ok]) / now
  if (sum(now * ratio) <= 0) stop("the proposed premiums are all 0.", call. = FALSE)
  scale <- if (is.null(overall)) 1 else (1 + overall) * sum(now) / sum(now * ratio)
  uncapped <- now * scale * ratio
  lowest <- 1 + or_default(floor, -1)
  highest <- 1 + or_default(cap, Inf)
  if (rebalance && (!is.null(cap) || !is.null(floor))) {
    target <- sum(uncapped)
    # (a policy whose proposed premium is 0 stays at the floor whatever the scale)
    most <- sum(now * ifelse(ratio > 0, highest, lowest))
    least <- sum(now * lowest)
    if (target > most * (1 + 1e-12) || target < least * (1 - 1e-12)) {
      stop("the cap and floor allow the total premium to change by ", netsimr_percent(least / sum(now) - 1), " to ",
           if (is.finite(most)) netsimr_percent(most / sum(now) - 1) else "any increase", ", not by ",
           netsimr_percent(target / sum(now) - 1), ".", call. = FALSE)
    }
    scale <- rate_impact_scale(now, ratio, lowest, highest, target)
  }
  multiple <- pmin(pmax(scale * ratio, lowest), highest)
  change <- multiple - 1
  held <- ifelse(scale * ratio > highest, "cap", ifelse(scale * ratio < lowest, "floor", ""))

  fill <- function(x, empty = NA_real_) {
    out <- rep(empty, length(current))
    out[ok] <- x
    out
  }
  policies <- data.frame(current = as.numeric(current), uncapped = fill(uncapped), proposed = fill(now * multiple),
                         change = fill(change), held = fill(held, NA_character_), stringsAsFactors = FALSE)
  q <- stats::quantile(change, c(0, 0.05, 0.5, 0.95, 1), names = FALSE)
  total <- data.frame(
    policies = length(now), current = sum(now), uncapped = sum(uncapped), proposed = sum(now * multiple),
    uncapped_change = sum(uncapped) / sum(now) - 1, change = sum(now * multiple) / sum(now) - 1,
    lowest = q[1], p5 = q[2], median = q[3], p95 = q[4], highest = q[5],
    share_increase = mean(change > 1e-9), share_decrease = mean(change < -1e-9),
    share_above = mean(rate_impact_above(change, threshold)),
    share_below = mean(rate_impact_below(change, threshold)), share_capped = mean(held == "cap"), share_floored = mean(held == "floor")
  )

  # a change on the edge of two bands is in the one nearer 0
  x <- round(change, 9)
  band <- 1 + ifelse(x > 0, findInterval(x, round(breaks, 9), left.open = TRUE), findInterval(x, round(breaks, 9)))
  labels <- rate_impact_band_labels(breaks)
  in_band <- factor(band, levels = seq_along(labels))
  distribution <- data.frame(band = labels, policies = as.integer(table(in_band)), stringsAsFactors = FALSE)
  distribution$share <- distribution$policies / length(now)
  distribution$current <- rate_impact_sums(now, in_band)
  distribution$proposed <- rate_impact_sums(now * multiple, in_band)

  by_segment <- do.call(rbind, lapply(names(segments), function(name) rate_impact_segment(policies, segments[[name]], name, threshold, bands)))
  structure(list(policies = policies, total = total, distribution = distribution, by_segment = by_segment, scale = scale,
                 left_out = sum(!ok), overall = overall, cap = cap, floor = floor, rebalance = rebalance, threshold = threshold),
            class = "netsimr_rate_impact")
}

#' @rdname rate_impact
#' @param x The result of \code{rate_impact()}.
#' @param ... Not used.
#' @export
print.netsimr_rate_impact <- function(x, ...) {
  t <- x$total
  amount <- function(v) formatC(v, format = "f", digits = 0, big.mark = ",")
  cat("Rate impact on", amount(t$policies), "policies\n\n")
  cat("Premium: ", amount(t$current), " now, ", amount(t$proposed), " proposed (", netsimr_percent(t$change), ")\n", sep = "")
  if (!is.null(x$cap) || !is.null(x$floor)) cat("Before the cap and floor: ", netsimr_percent(t$uncapped_change), "\n", sep = "")
  cat("Change of a policy: median ", netsimr_percent(t$median), ", 90% of them from ", netsimr_percent(t$p5), " to ",
      netsimr_percent(t$p95), "\n", sep = "")
  cat("Up by more than ", netsimr_percent(x$threshold), ": ", netsimr_percent(t$share_above), " of policies; down by more: ",
      netsimr_percent(t$share_below), "\n\n", sep = "")
  d <- x$distribution
  print(data.frame(change = d$band, policies = amount(d$policies), share = netsimr_percent(d$share)), row.names = FALSE)
  if (x$left_out > 0) cat("\n", amount(x$left_out), " policies without a current or proposed premium are left out.\n", sep = "")
  invisible(x)
}
