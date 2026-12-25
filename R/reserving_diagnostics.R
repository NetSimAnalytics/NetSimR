# Reserving diagnostics and adjustments: Mack's (1994) tests of the chain ladder's
# assumptions, Berquist and Sherman's adjustments of paid and incurred triangles for
# changes in settlement rates and case reserve adequacy, and the case outstanding
# development method.

# The cumulative triangle of a triangle or of a chain ladder result.
reserving_triangle_of <- function(x) {
  if (inherits(x, "netsimr_chain_ladder")) x$triangle else reserving_check_triangle(x)$triangle
}

# A confidence level, above 0 and below 1.
reserving_check_level <- function(level, name) {
  if (!is.numeric(level) || length(level) != 1 || !is.finite(level) || level <= 0 || level >= 1) {
    stop(name, " must be a number above 0 and below 1, such as 0.95.", call. = FALSE)
  }
  level
}

#' Mack's tests of the chain ladder's assumptions
#'
#' @description Tests a triangle for calendar period effects and for correlation
#'   between neighbouring development factors, the two tests of Mack (1994) that
#'   a reviewer runs before relying on the chain ladder.
#'
#' @details \strong{Calendar periods.} In each column of link ratios, those below
#'   the column's median are \emph{small} and those above it \emph{large} (one equal
#'   to the median is neither). A calendar period that pushes claims up or down
#'   (inflation, a change in case reserving or settlement) makes one diagonal's link
#'   ratios mostly large or mostly small. For each diagonal with \eqn{n} small or
#'   large ratios, \eqn{Z} is the smaller of the two counts; with no calendar
#'   effect it has mean \eqn{E[Z] = n/2 - \binom{n-1}{m} n / 2^n} and variance
#'   \eqn{n(n-1)/4 - \binom{n-1}{m} n(n-1)/2^n + E[Z] - E[Z]^2}, with
#'   \eqn{m = \lfloor (n-1)/2 \rfloor}. The sum of \eqn{Z} over the diagonals is
#'   taken as normal: below the range, some diagonals are mostly large or mostly
#'   small, a sign of calendar period effects.
#'
#'   \strong{Correlation of the factors.} The chain ladder assumes that the
#'   development factors of an origin are uncorrelated. For each pair of
#'   neighbouring columns of link ratios, \eqn{T_k} is Spearman's rank correlation
#'   of the origins with both, and \eqn{T} their average weighted by the number of
#'   pairs less one. With no correlation, \eqn{T} has mean 0 and variance
#'   \eqn{1 / \sum (n_k - 1)}; outside the range, the factors are correlated. Mack
#'   uses a 50\% range, as the test is meant to detect correlation in the triangle as
#'   a whole and not to reject the chain ladder lightly.
#'
#'   All link ratios are used, whatever the chain ladder leaves out. These are the
#'   tests of the ChainLadder package's \code{cyEffTest()} and \code{dfCorTest()},
#'   whose results the function reproduces for a full triangle; it also takes
#'   triangles with fewer development periods than origins.
#' @param triangle A triangle of cumulative claims, as for
#'   \code{\link{chain_ladder}}, or the result of \code{chain_ladder()}.
#' @param calendar_level The confidence level of the calendar period test's range
#'   (0.95, the default).
#' @param correlation_level The confidence level of the correlation test's range
#'   (0.5, the default, as Mack recommends).
#' @return An object of class \code{netsimr_mack_tests}: a list with
#'   \item{calendar}{a list with \code{table} (each diagonal's small and large
#'     link ratios, \code{z}, \code{n}, mean and variance), the statistic \code{z},
#'     its mean \code{expected}, \code{variance}, \code{range}, \code{level} and
#'     \code{passed} (\code{TRUE} when \code{z} is within the range);}
#'   \item{correlation}{a list with \code{table} (each pair of development factors'
#'     rank correlation, pairs and weight), the statistic \code{t}, its
#'     \code{variance}, \code{range}, \code{level} and \code{passed}.}
#' @references Mack, T. (1994). Measuring the variability of chain ladder reserve
#'   estimates. Casualty Actuarial Society Forum, Spring 1994, 101-182 (Appendix H).
#' @seealso \code{\link{chain_ladder}}.
#' @export
#' @examples
#' mack_tests(raa_triangle)
#' mack_tests(raa_triangle)$calendar$table
mack_tests <- function(triangle, calendar_level = 0.95, correlation_level = 0.5) {
  C <- reserving_triangle_of(triangle)
  reserving_check_level(calendar_level, "calendar_level")
  reserving_check_level(correlation_level, "correlation_level")
  ratios <- reserving_link_ratios(C)
  if (ncol(ratios) < 3) {
    stop("Mack's tests need at least three columns of link ratios (four development periods).", call. = FALSE)
  }

  # calendar periods: small and large link ratios along each diagonal
  side <- matrix(NA_character_, nrow(ratios), ncol(ratios))
  for (j in seq_len(ncol(ratios))) {
    r <- ratios[, j]
    middle <- stats::median(r, na.rm = TRUE)
    side[, j] <- ifelse(is.na(r), NA, ifelse(r < middle, "S", ifelse(r > middle, "L", "*")))
  }
  diagonal <- reserving_calendar(rowSums(!is.na(C)), ncol(C))$cell[, -1, drop = FALSE]
  diagonals <- sort(unique(diagonal[!is.na(ratios)]))
  diagonals <- diagonals[diagonals > min(diagonals)]
  calendar <- do.call(rbind, lapply(diagonals, function(d) {
    s <- side[diagonal == d]
    small <- sum(s == "S", na.rm = TRUE)
    large <- sum(s == "L", na.rm = TRUE)
    n <- small + large
    m <- floor((n - 1) / 2)
    mean <- if (n == 0) 0 else n / 2 - choose(n - 1, m) * n / 2^n
    variance <- if (n == 0) 0 else n * (n - 1) / 4 - choose(n - 1, m) * n * (n - 1) / 2^n + mean - mean^2
    data.frame(diagonal = d, small = small, large = large, z = min(small, large), n = n, mean = mean, variance = variance)
  }))
  z <- sum(calendar$z)
  expected <- sum(calendar$mean)
  variance <- sum(calendar$variance)
  q <- stats::qnorm((1 + calendar_level) / 2)
  calendar_range <- expected + c(-1, 1) * q * sqrt(variance)

  # correlation of neighbouring development factors
  pairs <- do.call(rbind, lapply(seq_len(ncol(ratios) - 1), function(k) {
    both <- !is.na(ratios[, k]) & !is.na(ratios[, k + 1])
    n <- sum(both)
    t <- if (n >= 2) {
      a <- rank(ratios[both, k])
      b <- rank(ratios[both, k + 1])
      if (stats::sd(a) > 0 && stats::sd(b) > 0) stats::cor(a, b) else 0
    } else NA_real_
    data.frame(factors = paste(colnames(ratios)[k], colnames(ratios)[k + 1], sep = " & "), pairs = n,
               t = t, weight = max(n - 1, 0), stringsAsFactors = FALSE)
  }))
  used <- pairs$weight > 0
  if (!any(used)) stop("No two neighbouring development factors have link ratios of two origins in common.", call. = FALSE)
  t <- sum(pairs$t[used] * pairs$weight[used]) / sum(pairs$weight[used])
  t_variance <- 1 / sum(pairs$weight[used])
  t_range <- c(-1, 1) * stats::qnorm((1 + correlation_level) / 2) * sqrt(t_variance)

  structure(list(
    calendar = list(table = calendar, z = z, expected = expected, variance = variance, range = calendar_range,
                    level = calendar_level, passed = z >= calendar_range[1] && z <= calendar_range[2]),
    correlation = list(table = pairs, t = t, variance = t_variance, range = t_range, level = correlation_level,
                       passed = t >= t_range[1] && t <= t_range[2])
  ), class = "netsimr_mack_tests")
}

#' @rdname mack_tests
#' @param x The result of \code{mack_tests()}.
#' @param ... Not used.
#' @export
print.netsimr_mack_tests <- function(x, ...) {
  number <- function(v, digits) formatC(v, format = "f", digits = digits)
  cal <- x$calendar
  cor <- x$correlation
  cat("Mack's tests of the chain ladder's assumptions\n\n")
  cat("Calendar period effects: Z = ", number(cal$z, 0), ", expected ", number(cal$expected, 2), ", ",
      100 * cal$level, "% range ", number(cal$range[1], 2), " to ", number(cal$range[2], 2), ": ",
      if (cal$passed) "no calendar effect found" else "calendar effects found (Z below the range)", ".\n", sep = "")
  cat("Correlation of the development factors: T = ", number(cor$t, 4), ", ", 100 * cor$level, "% range ",
      number(cor$range[1], 4), " to ", number(cor$range[2], 4), ": ",
      if (cor$passed) "no correlation found" else "the factors are correlated", ".\n", sep = "")
  invisible(x)
}

# The latest origin with a value in each development period (the row of the latest
# diagonal in that column).
reserving_latest_rows <- function(latest, n) {
  vapply(seq_len(n), function(j) max(which(latest >= j)), integer(1))
}

#' Berquist-Sherman adjustments of paid and incurred triangles
#'
#' @description Restates past paid and incurred claims as they would have been at
#'   today's settlement rates and today's case reserve adequacy, so that the chain
#'   ladder is not misled by a change in either.
#'
#' @details \strong{Case reserves.} The average case reserve per open claim,
#'   \eqn{(I - P) / (R - S)}, of each development period on the latest diagonal is
#'   taken back to the earlier origins with the annual severity \code{trend}: the
#'   average of origin \eqn{i} at development period \eqn{j} is that of the latest
#'   origin at \eqn{j}, \eqn{k} origins later, divided by \eqn{(1 + trend)^k}. The
#'   adjusted incurred claims are the paid claims plus the adjusted average times the
#'   open claims. Where the latest diagonal has no open claims in a development
#'   period, that period's incurred claims are kept.
#'
#'   \strong{Settlement rates.} The ultimate number of reported claims of each origin
#'   is projected with the volume-weighted chain ladder of the reported counts (or
#'   given). The share of them settled by each development period on the latest
#'   diagonal (the disposal rate) gives each earlier origin's adjusted number of
#'   settled claims, and its adjusted paid claims are read off its own paid claims
#'   against its settled claims, by linear interpolation between its development
#'   periods (from zero claims settled and paid), extended along the last segment
#'   beyond its latest.
#'
#'   The two adjustments are made separately, from the data as given, as Friedland
#'   describes. The latest diagonal is unchanged by either. The adjusted triangles
#'   then go to \code{\link{chain_ladder}} or the other methods. In a triangle with more
#'   origins than development periods, the oldest origins reached the last period before
#'   the latest diagonal, so their last values are restated like the rest of the past:
#'   take their claims from the triangles as given (a note names these origins).
#' @param paid,incurred Triangles of cumulative paid and incurred claims, as for
#'   \code{\link{chain_ladder}}, with values in the same cells.
#' @param reported,settled Triangles of the cumulative number of claims reported
#'   and settled (closed), in the same cells. The open claims are reported less
#'   settled.
#' @param trend The annual trend in the average case reserve, for the case reserve
#'   adjustment (0.05 for 5\% a year), with one origin period a year.
#' @param ultimate_reported The ultimate number of reported claims of each origin,
#'   or \code{NULL} (the default) to project it with the chain ladder.
#' @return An object of class \code{netsimr_berquist_sherman}: a list with the
#'   adjusted triangles \code{paid} and \code{incurred}, \code{settled} (the
#'   adjusted settled claims), \code{average_case} (the adjusted average case
#'   reserves), \code{disposal_rate} (of each development period, from the latest
#'   diagonal), \code{ultimate_reported} and \code{notes}.
#' @references Berquist, J. R. and Sherman, R. E. (1977). Loss reserve adequacy
#'   testing: a comprehensive, systematic approach. Proceedings of the Casualty
#'   Actuarial Society 64, 123-184.
#'
#'   Friedland, J. (2010). Estimating Unpaid Claims Using Basic Techniques. Casualty
#'   Actuarial Society, chapter 13.
#' @seealso \code{\link{chain_ladder}}, \code{\link{case_outstanding}}.
#' @export
#' @examples
#' # a small example: settlement sped up and case reserves strengthened lately
#' paid <- rbind(c(1000, 2500, 3500, 4000), c(1200, 3200, 4500, NA),
#'               c(1600, 4000, NA, NA), c(1900, NA, NA, NA))
#' incurred <- rbind(c(2800, 3800, 4200, 4300), c(3300, 4600, 5100, NA),
#'                   c(4200, 5600, NA, NA), c(4800, NA, NA, NA))
#' reported <- rbind(c(60, 80, 84, 85), c(62, 82, 86, NA), c(64, 84, NA, NA), c(66, NA, NA, NA))
#' settled <- rbind(c(20, 50, 70, 80), c(24, 56, 76, NA), c(30, 62, NA, NA), c(34, NA, NA, NA))
#' bs <- berquist_sherman(paid, incurred, reported, settled, trend = 0.05)
#' bs$incurred
#' chain_ladder(bs$paid)$total
berquist_sherman <- function(paid, incurred, reported, settled, trend = 0, ultimate_reported = NULL) {
  checks <- list(paid = reserving_check_triangle(paid), incurred = reserving_check_triangle(incurred),
                 reported = reserving_check_triangle(reported), settled = reserving_check_triangle(settled))
  latest <- checks$paid$latest
  for (name in names(checks)[-1]) {
    if (!identical(dim(checks[[name]]$triangle), dim(checks$paid$triangle)) || !identical(checks[[name]]$latest, latest)) {
      stop("The ", name, " triangle must have values in the same cells as the paid triangle.", call. = FALSE)
    }
  }
  P <- checks$paid$triangle
  I <- checks$incurred$triangle
  R <- checks$reported$triangle
  S <- checks$settled$triangle
  if (!is.numeric(trend) || length(trend) != 1 || !is.finite(trend) || trend <= -1) {
    stop("trend must be a number above -1, such as 0.05 for 5% a year.", call. = FALSE)
  }
  if (any(S > R, na.rm = TRUE)) stop("More claims are settled than reported in some cells.", call. = FALSE)
  if (any(R < 0, na.rm = TRUE) || any(S < 0, na.rm = TRUE)) stop("The claim counts must not be negative.", call. = FALSE)
  m <- nrow(P)
  n <- ncol(P)
  notes <- character()
  last_row <- reserving_latest_rows(latest, n)

  # case reserves: the latest diagonal's average case reserve, trended back
  open <- R - S
  average <- (I - P) / open
  average[!is.finite(average)] <- NA
  adjusted_average <- matrix(NA_real_, m, n, dimnames = dimnames(P))
  adjusted_incurred <- I
  kept <- character()
  for (j in seq_len(n)) {
    d <- last_row[j]
    rows <- which(latest >= j)
    if (open[d, j] <= 0) {
      kept <- c(kept, colnames(P)[j])
      next
    }
    adjusted_average[rows, j] <- average[d, j] / (1 + trend)^(d - rows)
    adjusted_incurred[rows, j] <- P[rows, j] + adjusted_average[rows, j] * open[rows, j]
  }
  if (length(kept)) {
    notes <- c(notes, paste0("No claims are open on the latest diagonal at development period", if (length(kept) > 1) "s", " ",
                             paste(kept, collapse = ", "), ", so the incurred claims there are kept."))
  }

  # settlement rates: the latest diagonal's disposal rates
  if (is.null(ultimate_reported)) {
    if (any(R <= 0, na.rm = TRUE)) stop("The reported counts must be above 0 to project their ultimates.", call. = FALSE)
    ultimate_reported <- chain_ladder(R)$by_origin$ultimate
  } else {
    ultimate_reported <- reserving_per_origin(ultimate_reported, m, "ultimate_reported", single = FALSE)
  }
  disposal <- vapply(seq_len(n), function(j) S[last_row[j], j] / ultimate_reported[last_row[j]], numeric(1))
  names(disposal) <- colnames(P)
  adjusted_settled <- S
  adjusted_paid <- P
  extended <- character()
  for (i in seq_len(m)) {
    k <- seq_len(latest[i])
    counts <- c(0, S[i, k])
    amounts <- c(0, P[i, k])
    target <- disposal[k] * ultimate_reported[i]
    adjusted_settled[i, k] <- target
    keep <- !duplicated(counts, fromLast = TRUE)
    counts <- counts[keep]
    amounts <- amounts[keep]
    if (length(counts) < 2) next
    order <- order(counts)
    counts <- counts[order]
    amounts <- amounts[order]
    value <- stats::approx(counts, amounts, xout = target, rule = 2)$y
    beyond <- target > max(counts)
    if (any(beyond)) {
      last <- length(counts)
      slope <- (amounts[last] - amounts[last - 1]) / (counts[last] - counts[last - 1])
      value[beyond] <- amounts[last] + slope * (target[beyond] - counts[last])
      extended <- c(extended, rownames(P)[i])
    }
    adjusted_paid[i, k] <- value
  }
  if (length(extended)) {
    notes <- c(notes, paste0("The adjusted settled claims of origin", if (length(extended) > 1) "s", " ", paste(extended, collapse = ", "),
                             " go beyond their latest, so their paid claims are extended along the last segment."))
  }
  # (origins complete before the latest diagonal: their last values are of the past, and restated)
  complete <- rownames(P)[last_row[latest] != seq_len(m)]
  if (length(complete)) {
    notes <- c(notes, paste0("The last values of origin", if (length(complete) > 1) "s", " ", paste(complete, collapse = ", "),
                             " are before the latest diagonal and are restated too: take their claims from the triangles as given."))
  }
  structure(list(paid = adjusted_paid, incurred = adjusted_incurred, settled = adjusted_settled,
                 average_case = adjusted_average, disposal_rate = disposal,
                 ultimate_reported = stats::setNames(ultimate_reported, rownames(P)), trend = trend, notes = notes),
            class = "netsimr_berquist_sherman")
}

#' @rdname berquist_sherman
#' @param x The result of \code{berquist_sherman()}.
#' @param ... Not used.
#' @export
print.netsimr_berquist_sherman <- function(x, ...) {
  show <- function(title, t) {
    cat(title, "\n")
    shown <- formatC(t, format = "f", digits = 0, big.mark = ",")
    shown[is.na(t)] <- ""
    dim(shown) <- dim(t)
    dimnames(shown) <- dimnames(t)
    print(shown, quote = FALSE, right = TRUE)
    cat("\n")
  }
  cat("Berquist-Sherman adjustments\n\n")
  show("Paid claims at the latest settlement rates", x$paid)
  show(paste0("Incurred claims at the latest case reserve adequacy (trend ", format(100 * x$trend), "% a year)"), x$incurred)
  if (length(x$notes)) cat(paste(x$notes, collapse = "\n"), "\n")
  invisible(x)
}

#' Case outstanding development
#'
#' @description Projects each origin's payments and case reserves from its case
#'   reserves alone: the method for claims that are all reported, such as the later
#'   periods of a report-year triangle or claims-made business.
#'
#' @details The case reserve is incurred less paid. Two ratios are estimated for
#'   each development period \eqn{j} from the origins with a value at \eqn{j + 1}:
#'   the payments in \eqn{j + 1} to the case reserves at \eqn{j}, and the case
#'   reserves at \eqn{j + 1} to those at \eqn{j}, as volume-weighted ratios (sums
#'   over the origins) or simple averages. From each origin's latest case reserve,
#'   the ratios project its payments and case reserves period by period; the case
#'   reserve left at the last development period is taken to be paid as it stands.
#'   The ultimate is the latest paid claims plus the projected payments and that
#'   last case reserve, and the IBNR is the ultimate less the latest incurred
#'   claims: what the case reserves will develop by.
#' @param paid,incurred Triangles of cumulative paid and incurred claims, as for
#'   \code{\link{chain_ladder}}, with values in the same cells.
#' @param average \code{"volume"} (the default) for volume-weighted ratios, or
#'   \code{"simple"} for simple averages of the origins' ratios.
#' @param periods The number of latest calendar periods (diagonals) whose ratios are
#'   used, or \code{NULL} (the default) for all of them.
#' @return An object of class \code{netsimr_reserve}: a list with \code{by_origin}, a
#'   data frame with each origin's latest paid, case reserve and incurred claims, its
#'   projected payments, ultimate and IBNR (on incurred) and unpaid claims (the
#'   ultimate less paid); \code{total}; \code{paid_to_case} and
#'   \code{case_to_case}, the ratios; and \code{full_paid} and \code{full_case}, the
#'   projected triangles.
#' @references Friedland, J. (2010). Estimating Unpaid Claims Using Basic Techniques.
#'   Casualty Actuarial Society, chapter 12.
#' @seealso \code{\link{munich_chain_ladder}}, \code{\link{berquist_sherman}}.
#' @export
#' @examples
#' case_outstanding(quarg_mack_paid, quarg_mack_incurred)
case_outstanding <- function(paid, incurred, average = c("volume", "simple"), periods = NULL) {
  average <- match.arg(average)
  P <- reserving_check_triangle(paid)
  I <- reserving_check_triangle(incurred)
  if (!identical(dim(P$triangle), dim(I$triangle)) || !identical(P$latest, I$latest)) {
    stop("The paid and incurred triangles must have values in the same cells.", call. = FALSE)
  }
  latest <- P$latest
  P <- P$triangle
  I <- I$triangle
  m <- nrow(P)
  n <- ncol(P)
  check_periods(periods)
  case <- I - P
  payments <- P[, -1, drop = FALSE] - P[, -n, drop = FALSE]
  before <- case[, -n, drop = FALSE]
  after <- case[, -1, drop = FALSE]
  usable <- !is.na(after) & before > 0
  if (!is.null(periods)) usable <- usable & reserving_recent_ratios(before, latest, periods)
  usable[is.na(usable)] <- FALSE
  ratio <- function(numerator) {
    vapply(seq_len(n - 1), function(j) {
      rows <- usable[, j]
      if (!any(rows)) return(NA_real_)
      if (average == "volume") sum(numerator[rows, j]) / sum(before[rows, j]) else mean(numerator[rows, j] / before[rows, j])
    }, numeric(1))
  }
  paid_to_case <- ratio(payments)
  case_to_case <- ratio(after)
  names(paid_to_case) <- names(case_to_case) <- paste(colnames(P)[-n], colnames(P)[-1], sep = "-")
  missing <- which(is.na(paid_to_case) & vapply(seq_len(n - 1), function(j) any(latest <= j), logical(1)))
  if (length(missing)) {
    stop("The ratios of development period ", names(paid_to_case)[missing[1]], " cannot be estimated: no origin has a case ",
         "reserve above 0 there and a value at the next period", if (!is.null(periods)) " in the calendar periods used", ".",
         call. = FALSE)
  }
  full_paid <- P
  full_case <- case
  for (i in seq_len(m)) {
    if (latest[i] < n) {
      for (j in latest[i]:(n - 1)) {
        full_paid[i, j + 1] <- full_paid[i, j] + paid_to_case[j] * full_case[i, j]
        full_case[i, j + 1] <- case_to_case[j] * full_case[i, j]
      }
    }
  }
  at <- cbind(seq_len(m), latest)
  ultimate <- full_paid[, n] + full_case[, n]
  by_origin <- data.frame(
    origin = rownames(P), latest_paid = P[at], latest_case = case[at], latest_incurred = I[at],
    future_payments = full_paid[, n] - P[at], ultimate = ultimate, ibnr = ultimate - I[at], unpaid = ultimate - P[at],
    stringsAsFactors = FALSE, row.names = NULL
  )
  total <- vapply(by_origin[-1], sum, numeric(1))
  structure(list(method = "Case outstanding development", by_origin = by_origin, total = total,
                 paid_to_case = paid_to_case, case_to_case = case_to_case, full_paid = full_paid, full_case = full_case,
                 average = average),
            class = "netsimr_reserve")
}
