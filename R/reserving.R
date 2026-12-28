# Claims reserving: chain ladder with Mack's standard errors, Bornhuetter-Ferguson,
# Benktander, Cape Cod and England and Verrall's bootstrap of the over-dispersed
# Poisson chain ladder. A triangle is a numeric matrix of cumulative claims, one row
# per origin period and one column per development period, with NA for the future.

# The cumulative triangle as a numeric matrix with origin and development names, and
# the latest development period of each origin. Each origin's values must start at
# the first development period and have no gaps; the last development period must
# have a value.
reserving_check_triangle <- function(triangle) {
  if (is.data.frame(triangle)) triangle <- as.matrix(triangle)
  if (!is.matrix(triangle) || !(is.numeric(triangle) || is.logical(triangle))) {
    stop("triangle must be a numeric matrix of cumulative claims, one row per origin period and one column per ",
         "development period.", call. = FALSE)
  }
  storage.mode(triangle) <- "double"
  if (nrow(triangle) < 1 || ncol(triangle) < 2) {
    stop("triangle needs at least one origin period and two development periods.", call. = FALSE)
  }
  if (is.null(rownames(triangle))) rownames(triangle) <- seq_len(nrow(triangle))
  if (is.null(colnames(triangle))) colnames(triangle) <- seq_len(ncol(triangle))
  # a column without a name (as cbind() of unnamed vectors gives) is named by its position, so
  # that the development factors read "1-2" rather than "-1"
  unnamed <- is.na(colnames(triangle)) | !nzchar(colnames(triangle))
  colnames(triangle)[unnamed] <- seq_len(ncol(triangle))[unnamed]
  unnamed <- is.na(rownames(triangle)) | !nzchar(rownames(triangle))
  rownames(triangle)[unnamed] <- seq_len(nrow(triangle))[unnamed]
  dimnames(triangle) <- list(origin = rownames(triangle), development = colnames(triangle))
  observed <- !is.na(triangle)
  latest <- rowSums(observed)
  gaps <- vapply(seq_len(nrow(triangle)), function(i) !all(observed[i, ] == (seq_len(ncol(triangle)) <= latest[i])), logical(1))
  if (any(latest == 0)) {
    stop("Origin ", rownames(triangle)[which(latest == 0)[1]], " has no values.", call. = FALSE)
  }
  if (any(gaps)) {
    stop("Origin ", rownames(triangle)[which(gaps)[1]], " has a gap: each origin's values must run from the first ",
         "development period to its latest, with none missing in between.", call. = FALSE)
  }
  if (any(!is.finite(triangle[observed]))) stop("triangle has values that are not finite numbers.", call. = FALSE)
  if (max(latest) < ncol(triangle)) {
    stop("The last development period has no values: leave it out of the triangle.", call. = FALSE)
  }
  list(triangle = triangle, latest = unname(latest))
}

# The link ratios C[i, j + 1] / C[i, j] of a cumulative triangle, NA where either is
# missing or the claims at j are not positive.
reserving_link_ratios <- function(triangle) {
  n <- ncol(triangle)
  from <- triangle[, -n, drop = FALSE]
  to <- triangle[, -1, drop = FALSE]
  ratios <- to / from
  ratios[!(is.finite(ratios) & from > 0)] <- NA
  dimnames(ratios) <- list(origin = rownames(triangle),
                           development = paste(colnames(triangle)[-n], colnames(triangle)[-1], sep = "-"))
  ratios
}

# The note on the origins whose claims are 0 or less at a period and above 0 at the next: they have no link
# ratio, so an average leaves them out. With the volume-weighted average, the factor with their claims in the
# sums is given for the first such period. NULL without any.
reserving_zero_note <- function(C, used, exclude, recent, average) {
  n <- ncol(C)
  from <- C[, -n, drop = FALSE]
  to <- C[, -1, drop = FALSE]
  zero <- !is.na(from) & !is.na(to) & from <= 0 & to > 0
  if (!is.null(exclude)) zero <- zero & !(exclude %in% TRUE)
  if (!is.null(recent)) zero <- zero & recent
  at <- which(colSums(zero) > 0)
  if (!length(at)) return(NULL)
  j <- at[1]
  counted <- used[, j] | zero[, j]
  sums <- c(sum(to[counted, j]), sum(from[counted, j]), sum(to[used[, j], j]), sum(from[used[, j], j]))
  origins <- rownames(C)[zero[, j]]
  paste0("The factor ", colnames(used)[j], " leaves out ", paste(utils::head(origins, 3), collapse = ", "),
         if (length(origins) > 3) paste(" and", length(origins) - 3, "more"), ", with no claims above 0 at its start and so no link ratio",
         if (average == "volume" && sums[2] > 0 && sums[4] > 0) paste0(": with their claims in the sums it would be ", format(round(sums[1] / sums[2], 3), nsmall = 3),
                                                      " and not ", format(round(sums[3] / sums[4], 3), nsmall = 3)),
         ".", if (length(at) > 1) paste0(" ", length(at) - 1, if (length(at) > 2) " later factors leave" else " later factor leaves", " origins out too."))
}

# The deviation of ratios from their average, 0 where it is only rounding: amounts that were added up
# in another order differ in their last digits, and a spread estimated from that is no spread.
reserving_deviation <- function(ratios, average) {
  deviation <- ratios - average
  deviation[which(abs(deviation) <= 1e-10 * abs(average))] <- 0
  deviation
}

# The number of development periods from one origin to the next, from the last development period
# of each origin that has a value (`latest`) and the number of them (`n`): 1 for years developed by
# year, 4 for years developed by quarter. It is the one that leaves the fewest cells of the past
# without a value, and 1 unless another leaves fewer by one for each origin after the first, so that
# an origin or two whose last periods have no claims do not change it.
reserving_origin_step <- function(latest, n) {
  m <- length(latest)
  if (m < 2) return(1)
  empty <- vapply(1:12, function(step) {
    start <- step * (seq_len(m) - 1)
    sum(pmin(n, max(start + latest) - start) - latest)
  }, numeric(1))
  best <- which.min(empty)
  if (empty[1] - empty[best] >= m - 1) best else 1
}

# The length of a triangle's development periods in years, 1/12, 1/4 or 1/2, when the labels of its
# origins plainly say how long these are ("2024-01", "Jan 2024" or "Jan-24", "2024 Q1", "2024 H1", each origin
# following the one before) and its diagonals how many development periods that is; otherwise NULL.
# The shape alone cannot say it: months by month have the staircase of years by year.
reserving_label_period <- function(triangle) {
  labels <- trimws(rownames(triangle))
  latest <- rowSums(!is.na(triangle))
  n <- ncol(triangle)
  # the first month of each origin, from the year and the part of it in the labels
  read <- function(pattern, year, part, months) {
    found <- regmatches(labels, regexec(pattern, labels, ignore.case = TRUE))
    if (!all(lengths(found) > 0)) return(NULL)
    piece <- function(k) vapply(found, function(x) x[k + 1], character(1))
    number <- piece(part)
    number <- if (all(grepl("^[0-9]+$", number))) as.integer(number) else match(tolower(number), tolower(month.abb))
    12 * as.integer(piece(year)) + months * (number - 1)
  }
  # (the year in full, or its last two digits, as a spreadsheet shows a month)
  month_names <- paste0("^(", paste(month.abb, collapse = "|"), ")[a-z]*[ -]([0-9]{4}|[0-9]{2})$")
  start <- NULL
  if (length(labels) > 1) {
    start <- read("^([0-9]{4})[-/](0[1-9]|1[0-2])(-[0-9]{2})?$", 1, 2, 1)
    if (is.null(start)) start <- read(month_names, 2, 1, 1)
    if (is.null(start)) start <- read("^([0-9]{4})[ -]?Q([1-4])$", 1, 2, 3)
    if (is.null(start)) start <- read("^Q([1-4])[ -]?([0-9]{4})$", 2, 1, 3)
    if (is.null(start)) start <- read("^([0-9]{4})[ -]?H([12])$", 1, 2, 6)
  }
  # (accident years written "2010-11", "2011-12" are 13 months apart, so they are not months)
  apart <- unique(diff(start))
  if (length(apart) != 1) return(NULL)
  calendar <- reserving_calendar(latest, n)
  open <- latest < n
  if (!any(open) || mean(calendar$reached[open] == calendar$newest) <= 0.5) return(NULL)
  months <- apart / calendar$step
  if (months %in% c(1, 3, 6)) months / 12
}

# The paid and the incurred triangle of the same claims, checked, with the latest period of each origin.
reserving_check_pair <- function(paid, incurred) {
  P <- reserving_check_triangle(paid)
  I <- reserving_check_triangle(incurred)
  if (!identical(dim(P$triangle), dim(I$triangle)) || !identical(P$latest, I$latest)) {
    stop("The paid and incurred triangles must have values in the same cells.", call. = FALSE)
  }
  list(paid = P$triangle, incurred = I$triangle, latest = P$latest)
}

# The calendar periods of a triangle, in development periods from the start of its first origin:
# `cell`, that of each cell; `reached`, that of each origin's latest value; and `newest`, the latest.
# Everything that follows a triangle's diagonals takes them from here.
reserving_calendar <- function(latest, n, step = reserving_origin_step(latest, n)) {
  start <- step * (seq_along(latest) - 1)
  reached <- start + latest
  list(step = step, cell = outer(start, seq_len(n), `+`), reached = reached, newest = max(reached))
}

# The development periods (columns of the link ratios) whose ratios end on one of the
# latest `periods` calendar diagonals.
reserving_recent_ratios <- function(ratios, latest, periods) {
  calendar <- reserving_calendar(latest, ncol(ratios) + 1)
  calendar$cell[, -1, drop = FALSE] > calendar$newest - periods
}

# The number of calendar periods the link ratios of a triangle end on.
reserving_ratio_diagonals <- function(ratios, latest, step = reserving_origin_step(latest, ncol(ratios) + 1)) {
  cell <- reserving_calendar(latest, ncol(ratios) + 1, step)$cell[, -1, drop = FALSE]
  length(unique(cell[!is.na(ratios)]))
}

# Development factors entered in place of the averages, as a vector with a value for each
# factor (NA where the average stands), from a vector of all of them or a named one of some.
reserving_entered_factors <- function(factors, labels) {
  out <- stats::setNames(rep(NA_real_, length(labels)), labels)
  if (is.null(factors)) return(out)
  if (!is.numeric(factors) && !all(is.na(factors))) stop("factors must be numbers.", call. = FALSE)
  if (is.null(names(factors))) {
    if (length(factors) != length(labels)) {
      stop("factors must have a value for each of the ", length(labels), " development factors (NA to keep the average), or ",
           "be named by the factors it sets, such as c(\"", labels[1], "\" = 1.5).", call. = FALSE)
    }
    out[] <- as.numeric(factors)
  } else {
    unknown <- setdiff(names(factors), labels)
    if (length(unknown)) {
      stop("factors names \"", unknown[1], "\", which is not a development factor of the triangle: they are ",
           paste(labels, collapse = ", "), ".", call. = FALSE)
    }
    if (anyDuplicated(names(factors))) stop("factors names a development factor more than once.", call. = FALSE)
    out[names(factors)] <- as.numeric(factors)
  }
  bad <- which(!is.na(out) & !(is.finite(out) & out > 0))
  if (length(bad)) stop("The factor entered for ", labels[bad[1]], " must be a number above 0.", call. = FALSE)
  out
}

# The reasons recorded for the entered factors and the tail, by factor.
reserving_factor_reasons <- function(reasons, entered) {
  labels <- c(names(entered), "tail")
  out <- stats::setNames(rep("", length(labels)), labels)
  if (is.null(reasons)) return(out)
  if (!is.character(reasons) || is.null(names(reasons)) || anyDuplicated(names(reasons))) {
    stop("reasons must be text named by the factors it is for, such as c(\"", labels[1], "\" = \"...\"), or by \"tail\".",
         call. = FALSE)
  }
  other <- setdiff(names(reasons), c(names(entered)[!is.na(entered)], "tail"))
  if (length(other)) {
    stop("reasons has one for \"", other[1], "\", which is not a factor entered in factors, or \"tail\".", call. = FALSE)
  }
  out[names(reasons)] <- ifelse(is.na(reasons), "", trimws(reasons))
  out
}

# The tail factor of a curve fitted to the development factors of periods from
# `from` onwards that are above 1: an exponential decay of log(f - 1) with the
# period, an inverse power (log(f - 1) linear in the log of the period), or Bondy's
# generalised curve f_j = f^(B^j) (log(log(f)) linear in the period, B = exp(slope)),
# extrapolated over the next `periods` periods (100 by default). When the last two
# factors multiply to 1.0001 or less the development has stopped (or reversed), and
# the tail is 1 (`stopped` is TRUE). MackChainLadder() has the same rule, but its
# tailfactor() applies it to the two factors before the last.
reserving_tail_curve <- function(factors, curve = c("exponential", "inverse power", "bondy"), from = 1, periods = 100) {
  curve <- match.arg(curve)
  if (!is.numeric(periods) || length(periods) != 1 || !is.finite(periods) || periods < 1 || periods != round(periods)) {
    stop("tail_periods must be a whole number of periods, at least 1.", call. = FALSE)
  }
  n <- length(factors)
  j <- seq_len(n)
  last <- utils::tail(factors[is.finite(factors)], 2)
  if (length(last) == 2 && prod(last) <= 1.0001) {
    # the curve is still fitted where it can be, for the chart
    fit <- tryCatch(reserving_tail_curve(factors[-n], curve, from, periods), error = function(e) NULL)
    return(list(tail = 1, curve = curve, from = from, periods = periods, stopped = TRUE,
                intercept = fit$intercept, slope = fit$slope, used = if (is.null(fit)) integer(0) else fit$used,
                fitted = if (is.null(fit)) function(period) rep(1, length(period)) else fit$fitted))
  }
  use <- j >= from & is.finite(factors) & factors > 1
  if (sum(use) < 2) {
    stop("A tail curve needs at least two development factors above 1 from the period it is fitted from.", call. = FALSE)
  }
  x <- if (curve == "inverse power") log(j[use]) else j[use]
  y <- if (curve == "bondy") log(log(factors[use])) else log(factors[use] - 1)
  fit <- stats::lm.fit(cbind(1, x), y)
  a <- unname(fit$coefficients[1])
  b <- unname(fit$coefficients[2])
  if (!is.finite(b) || b >= 0) {
    stop("The development factors do not fall towards 1, so no tail curve can be fitted to them: enter a tail ",
         "factor instead.", call. = FALSE)
  }
  later <- (n + 1):(n + periods)
  # the curve's factor of each period
  curve_at <- function(period) {
    switch(curve, exponential = 1 + exp(a + b * period), `inverse power` = 1 + exp(a) * period^b,
           bondy = exp(exp(a + b * period)))
  }
  tail <- if (curve == "bondy") exp(sum(exp(a + b * later))) else prod(curve_at(later))
  if (!is.finite(tail) || tail > 2) {
    stop("The fitted tail factor is over 2, which would more than double the claims: fit the curve from a later ",
         "period, or enter a tail factor.", call. = FALSE)
  }
  list(tail = tail, curve = curve, from = from, periods = periods, stopped = FALSE, intercept = a, slope = b, used = which(use),
       fitted = curve_at)
}

#' Chain ladder reserves with Mack's standard errors
#'
#' @description Projects a triangle of cumulative claims to ultimate with the chain
#'   ladder, and estimates the standard error of each origin's reserve and of the
#'   total with Mack's distribution-free model, including the tail.
#'
#' @details The development factor from period \eqn{j} to \eqn{j + 1} is the weighted
#'   average of the link ratios \eqn{F_{ij} = C_{i,j+1} / C_{ij}} that are used,
#'   with weights \eqn{C_{ij}^\alpha}: \eqn{\alpha = 1} for the volume-weighted
#'   average (the usual chain ladder), 0 for the simple average and 2 for the
#'   regression through the origin. Link ratios can be left out with
#'   \code{exclude}, or by using only the latest \code{periods} calendar periods.
#'   Link ratios from claims that are zero or negative are always left out. An origin with no
#'   claims at period \eqn{j} and some at \eqn{j + 1} then counts in neither sum, so with many of
#'   them, as in the first periods of quarterly triangles, the factor is lower than the sum of all
#'   the claims at \eqn{j + 1} over the sum of those at \eqn{j}, as some other software has it:
#'   \code{notes} gives both.
#'
#'   A factor can also be entered by judgement, in \code{factors}, in place of its
#'   average: the projection, the tail curve and the methods that build on the chain
#'   ladder then use it. Its \eqn{\sigma} and standard error remain those of the link
#'   ratios around their average, as the data say nothing of the uncertainty of a
#'   judgement.
#'
#'   The standard errors follow Mack (1993, 1999): the variance parameter of each
#'   period is \eqn{\sigma_j^2 = \sum w_{ij} C_{ij}^\alpha (F_{ij} - f_j)^2 / (n_j - 1)},
#'   and the reserve's mean squared error is the sum of the process and the
#'   parameter error, found recursively; the total adds the correlation of the
#'   origins through the shared factors. Where a period has a single link ratio, its
#'   \eqn{\sigma} is extrapolated: by a log-linear regression on the others
#'   (\code{"log-linear"}, the default, falling back to Mack's rule when that
#'   regression is not significant at 5\%), or by Mack's rule
#'   \eqn{\sigma_{n-1}^2 = \min(\sigma_{n-2}^4 / \sigma_{n-3}^2, \sigma_{n-3}^2, \sigma_{n-2}^2)}
#'   (\code{"Mack"}). With a tail factor, the tail's standard error and
#'   \eqn{\sigma} are extrapolated by log-linear regressions to where a curve
#'   through the factors reaches the tail factor. These choices are those of the
#'   ChainLadder package's \code{MackChainLadder()}, whose results the function
#'   reproduces with an entered tail or none. A fitted tail curve differs in two
#'   respects. It is extrapolated from the period after the triangle's last, where
#'   \code{MackChainLadder()} extrapolates from the period after the last factor
#'   above 1. And the tail is 1, as the development has stopped, when the last two
#'   factors multiply to 1.0001 or less, where \code{MackChainLadder()} tests the
#'   two factors before the last, so that it can still add a tail.
#'
#' @param triangle A numeric matrix of cumulative claims: one row per origin period,
#'   oldest first, and one column per development period, with \code{NA} for the
#'   future. A data frame is converted with \code{as.matrix()}; see
#'   \code{\link{as_triangle}} to build one from a table of claims.
#' @param average \code{"volume"} (the default) for volume-weighted development
#'   factors, \code{"simple"} for simple averages of the link ratios, or
#'   \code{"regression"} for least squares through the origin.
#' @param periods The number of latest calendar periods (diagonals) whose link
#'   ratios are used, or \code{NULL} (the default) for all of them.
#' @param exclude Link ratios to leave out: a logical matrix with a row per origin
#'   and a column per development factor (\code{TRUE} to leave out), or
#'   \code{NULL} (the default) for none.
#' @param tail The tail factor from the last development period to ultimate: a
#'   positive number (1, the default, for none), or \code{"exponential"},
#'   \code{"inverse power"} or \code{"bondy"} for a curve fitted to the
#'   development factors above 1 and extrapolated over \code{tail_periods}
#'   periods. The exponential curve fits \eqn{\log(f_j - 1)} linearly in the
#'   period \eqn{j}, the inverse power curve in \eqn{\log j}, and Bondy's
#'   generalised curve \eqn{f_j = f^{B^j}} fits \eqn{\log(\log f_j)} linearly in
#'   \eqn{j}: its tail beyond the last factor \eqn{f_n} is close to
#'   \eqn{f_n^{B / (1 - B)}}, which is \eqn{f_n} itself, Bondy's original tail,
#'   when \eqn{B = 1/2}.
#' @param tail_from The first development factor the tail curve is fitted to.
#' @param tail_periods The number of periods beyond the triangle over which a tail
#'   curve is extrapolated (100, the default). An inverse power curve falls slowly,
#'   so its tail grows with this; an exponential one has nearly all of its tail in
#'   the first few periods.
#' @param sigma How \eqn{\sigma} is found for a period with a single link ratio:
#'   \code{"log-linear"} or \code{"Mack"}.
#' @param factors Development factors entered by judgement in place of the averages: a
#'   vector named by the factors it sets, such as \code{c("2-3" = 1.6)}, or one value
#'   for each factor with \code{NA} where the average stands. \code{NULL} (the default)
#'   for none.
#' @param reasons The reasons for the entered factors, kept in the result's
#'   \code{selections}: text named by factor, such as
#'   \code{c("2-3" = "Excludes the 2019 flood")}, with \code{"tail"} for the tail's.
#' @return An object of class \code{netsimr_chain_ladder}, a list with:
#'   \item{by_origin}{a data frame with, for each origin, the latest claims, the
#'     share developed (latest over ultimate), the ultimate, the IBNR (ultimate less
#'     latest: for a paid triangle, the IBNR and case reserves), its Mack standard
#'     error and coefficient of variation, and the process and parameter parts of the
#'     standard error;}
#'   \item{total}{the same for all origins together;}
#'   \item{factors, cdf, tail}{the development factors, the cumulative development
#'     factor from each period to ultimate (with the tail) and the tail factor;}
#'   \item{sigma, factor_se}{Mack's \eqn{\sigma} and the standard error of each
#'     factor, the tail's last;}
#'   \item{selections}{a data frame with, for each development factor and the tail, the
#'     average of its link ratios, the factor selected, whether it was entered, and the
#'     reason given;}
#'   \item{link_ratios, used}{the link ratios and which of them the factors use;}
#'   \item{triangle, full_triangle}{the triangle and the triangle completed with the
#'     projections, with an ultimate column;}
#'   \item{notes}{messages on the choices made, such as an extrapolated \eqn{\sigma}.}
#' @references Mack, T. (1993). Distribution-free calculation of the standard error
#'   of chain ladder reserve estimates. ASTIN Bulletin 23(2), 213-225.
#'
#'   Mack, T. (1999). The standard error of chain ladder reserve estimates:
#'   recursive calculation and inclusion of a tail factor. ASTIN Bulletin 29(2),
#'   361-366.
#' @seealso \code{\link{bornhuetter_ferguson}}, \code{\link{cape_cod}} and
#'   \code{\link{bootstrap_chain_ladder}}; \code{\link{run_shiny_reserving_tool}}, an
#'   application for all of them.
#' @export
#' @examples
#' cl <- chain_ladder(raa_triangle)
#' cl
#' cl$factors
#'
#' # a factor entered by judgement, with its reason
#' chain_ladder(raa_triangle, factors = c("1-2" = 2.5),
#'              reasons = c("1-2" = "1982's ratio of 40 distorts the average"))$selections
#'
#' # simple averages of the latest five years, with a fitted tail
#' chain_ladder(raa_triangle, average = "simple", periods = 5, tail = "exponential")$total
chain_ladder <- function(triangle, average = c("volume", "simple", "regression"), periods = NULL, exclude = NULL,
                         tail = 1, tail_from = 1, sigma = c("log-linear", "Mack"), tail_periods = 100,
                         factors = NULL, reasons = NULL) {
  average <- match.arg(average)
  sigma_method <- match.arg(sigma)
  checked <- reserving_check_triangle(triangle)
  C <- checked$triangle
  latest <- checked$latest
  m <- nrow(C)
  n <- ncol(C)
  alpha <- c(volume = 1, simple = 0, regression = 2)[[average]]
  notes <- character()

  ratios <- reserving_link_ratios(C)
  entered <- reserving_entered_factors(factors, colnames(ratios))
  reasons <- reserving_factor_reasons(reasons, entered)
  available <- !is.na(ratios)
  used <- available
  if (!is.null(periods)) {
    check_periods(periods)
    # the calendar periods run along the diagonals, which needs the origins oldest first: each
    # origin has at most as many periods as the one before it
    if (any(diff(latest) > 0)) {
      stop("periods counts calendar periods along the diagonals, so the origins must run oldest first, each with no more ",
           "development periods than the one before it: origin ", rownames(C)[which(diff(latest) > 0)[1] + 1],
           " has more than ", rownames(C)[which(diff(latest) > 0)[1]], ". Sort the rows (as_triangle() does).", call. = FALSE)
    }
    used <- used & reserving_recent_ratios(ratios, latest, periods)
  }
  if (!is.null(exclude)) {
    if (!is.matrix(exclude) || !is.logical(exclude) || !identical(dim(exclude), dim(ratios))) {
      stop("exclude must be a logical matrix with a row for each origin and a column for each development factor (",
           m, " by ", n - 1, ").", call. = FALSE)
    }
    used <- used & !(exclude %in% TRUE)
  }
  dimnames(used) <- dimnames(ratios)
  notes <- c(notes, reserving_zero_note(C, used, exclude, if (!is.null(periods)) reserving_recent_ratios(ratios, latest, periods), average))
  count <- colSums(used)
  if (any(count == 0)) {
    j <- which(count == 0)[1]
    name <- colnames(ratios)[j]
    if (!any(available[, j])) {
      # no link ratio exists: every origin's claims at the start of the period are zero (or
      # negative), as in the first periods of an excess of loss triangle
      stop("The development factor ", name, " cannot be estimated: no origin has claims above 0 at development period ",
           colnames(C)[j], " and a value at ", colnames(C)[j + 1], ", so there is no link ratio. ", if (j == 1) "Start the triangle at a later development period, or combine the first periods." else
             "Leave out the development periods from there, or start the triangle later.", call. = FALSE)
    }
    if (!is.null(periods) && !any((available & reserving_recent_ratios(ratios, latest, periods))[, j])) {
      stop("The development factor ", name, " has no link ratios in the latest ", periods, " calendar periods: use more periods.",
           call. = FALSE)
    }
    stop("The development factor ", name, " has no link ratios to use: include at least one.", call. = FALSE)
  }

  weight <- ifelse(used, C[, -n, drop = FALSE]^alpha, 0)
  F0 <- ifelse(used, ratios, 0)
  factors <- colSums(weight * F0) / colSums(weight)
  names(factors) <- colnames(ratios)
  deviation <- ifelse(used, reserving_deviation(ratios, rep(factors, each = m))^2, 0)
  sigma <- ifelse(count > 1, sqrt(colSums(weight * deviation) / pmax(count - 1, 1)), NA_real_)

  # sigma for the periods with one link ratio
  missing <- which(is.na(sigma))
  if (length(missing) > 0) {
    method <- sigma_method
    if (method == "log-linear") {
      known <- which(is.finite(sigma) & sigma > 0)
      p_value <- NA_real_
      if (length(known) >= 2) {
        fit <- stats::lm(log(sigma[known]) ~ known)
        p_value <- tryCatch(summary(fit)$coefficients[2, 4], error = function(e) NA_real_)
      }
      if (is.finite(p_value) && p_value <= 0.05) {
        sigma[missing] <- exp(stats::predict(fit, newdata = data.frame(known = missing)))
        notes <- c(notes, paste0("Sigma of ", paste(names(factors)[missing], collapse = ", "),
                                 " (a single link ratio) extrapolated log-linearly."))
      } else {
        method <- "Mack"
        notes <- c(notes, "The log-linear fit of sigma is not significant at 5%, so Mack's rule extrapolates sigma.")
      }
    }
    if (method == "Mack") {
      # (a first period with a single link ratio has no sigma before it, nor has one that follows only such periods)
      unset <- rep(FALSE, length(sigma))
      for (j in missing) {
        unset[j] <- j == 1 || unset[j - 1]
        sigma[j] <- if (unset[j]) 0 else if (j >= 3 && !unset[j - 2]) {
          ratio <- sigma[j - 1]^4 / sigma[j - 2]^2
          candidates <- c(sigma[j - 2]^2, sigma[j - 1]^2, if (is.finite(ratio)) ratio)
          sqrt(min(candidates))
        } else {
          sigma[j - 1]
        }
      }
      by_rule <- setdiff(missing, which(unset))
      if (length(by_rule)) notes <- c(notes, paste0("Sigma of ", paste(names(factors)[by_rule], collapse = ", "), " (a single link ratio) set by Mack's rule."))
      if (any(unset)) {
        notes <- c(notes, paste0("Sigma of ", paste(names(factors)[unset], collapse = ", "), " (a single link ratio) has none before it to be set from ",
                                 "and is taken as 0: the standard errors leave its uncertainty out."))
      }
    }
  }
  factor_se <- sigma / sqrt(colSums(weight))

  # the factors entered in place of their averages: sigma and the standard errors stay those
  # of the link ratios around their averages
  averages <- factors
  by_hand <- !is.na(entered)
  factors[by_hand] <- entered[by_hand]
  if (any(by_hand)) {
    notes <- c(notes, paste0(if (sum(by_hand) > 1) "Factors " else "Factor ", paste(names(factors)[by_hand], collapse = ", "),
                             " entered in place of the average", if (sum(by_hand) > 1) "s", "; the standard errors are those of the ",
                             "link ratios around their averages."))
  }

  # the tail
  tail_curve <- NULL
  if (is.character(tail)) {
    if (length(tail) != 1 || !(tail %in% c("exponential", "inverse power", "bondy"))) {
      stop("tail must be a positive number, \"exponential\", \"inverse power\" or \"bondy\".", call. = FALSE)
    }
    if (!is.numeric(tail_from) || length(tail_from) != 1 || !is.finite(tail_from) || tail_from != round(tail_from) ||
        tail_from < 1 || tail_from > length(factors)) {
      stop("tail_from must be a whole number from 1 to ", length(factors), ", the development factor the tail curve is ",
           "fitted from.", call. = FALSE)
    }
    tail_curve <- reserving_tail_curve(factors, tail, tail_from, tail_periods)
    tail_factor <- tail_curve$tail
    if (tail_curve$stopped) {
      notes <- c(notes, "The last development factors multiply to 1.0001 or less: the development has stopped, so the curve's tail factor is 1.")
    }
  } else {
    if (!is.numeric(tail) || length(tail) != 1 || !is.finite(tail) || tail <= 0) {
      stop("tail must be a positive number, \"exponential\", \"inverse power\" or \"bondy\".", call. = FALSE)
    }
    tail_factor <- tail
  }
  tail_se <- 0
  tail_sigma <- 0
  if (tail_factor != 1) {
    j <- seq_along(factors)
    above <- is.finite(factors) & factors > 1
    estimated <- FALSE
    if (sum(above) >= 2 && tail_factor > 1) {
      curve <- stats::lm.fit(cbind(1, j[above]), log(factors[above] - 1))$coefficients
      if (is.finite(curve[2]) && curve[2] < 0) {
        position <- (log(tail_factor - 1) - curve[1]) / curve[2]
        extrapolate <- function(values) {
          ok <- is.finite(values) & values > 0
          if (sum(ok) < 2) return(0)
          fit <- stats::lm.fit(cbind(1, j[ok]), log(values[ok]))$coefficients
          unname(exp(fit[1] + fit[2] * position))
        }
        tail_se <- extrapolate(factor_se)
        tail_sigma <- extrapolate(sigma)
        estimated <- TRUE
      }
    }
    if (!estimated) notes <- c(notes, "The tail factor's standard error could not be extrapolated and is taken as 0.")
  }

  # projection, and Mack's recursion of the process and parameter variances
  f <- unname(factors)
  fse <- unname(factor_se)
  sig <- unname(sigma)
  full <- C
  process <- numeric(m)
  parameter <- numeric(m)
  for (i in seq_len(m)) {
    if (latest[i] < n) {
      for (k in latest[i]:(n - 1)) {
        process[i] <- process[i] * f[k]^2 + sig[k]^2 * full[i, k]^(2 - alpha)
        parameter[i] <- parameter[i] * f[k]^2 + full[i, k]^2 * fse[k]^2
        full[i, k + 1] <- full[i, k] * f[k]
      }
    }
  }
  ultimate <- unname(full[, n]) * tail_factor
  if (tail_factor != 1) {
    process <- process * tail_factor^2 + tail_sigma^2 * full[, n]^(2 - alpha)
    parameter <- parameter * tail_factor^2 + full[, n]^2 * tail_se^2
  }
  total_parameter <- 0
  for (k in seq_len(n - 1)) {
    projected <- sum(full[latest <= k, k])
    total_parameter <- total_parameter * f[k]^2 + projected^2 * fse[k]^2
  }
  if (tail_factor != 1) total_parameter <- total_parameter * tail_factor^2 + sum(full[, n])^2 * tail_se^2

  latest_claims <- C[cbind(seq_len(m), latest)]
  ibnr <- ultimate - latest_claims
  # Mack's process variance sigma^2 * C^(2 - alpha) is negative where the projected claims are,
  # so those origins (and the total) have no standard error
  negative <- which(process < 0)
  if (length(negative)) {
    notes <- c(notes, paste0("Origin", if (length(negative) > 1) "s", " ", paste(rownames(C)[negative], collapse = ", "),
                             if (length(negative) > 1) " have" else " has", " negative cumulative claims, so Mack's process ",
                             "variance is negative and the standard error is not defined (NA)."))
  }
  root <- function(v) ifelse(v >= 0, sqrt(pmax(v, 0)), NA_real_)
  se <- root(process + parameter)
  by_origin <- data.frame(
    origin = rownames(C), latest = latest_claims, developed = latest_claims / ultimate, ultimate = ultimate,
    ibnr = ibnr, se = se, cv = ifelse(ibnr != 0, se / ibnr, NA_real_),
    process_se = root(process), parameter_se = sqrt(parameter),
    stringsAsFactors = FALSE, row.names = NULL
  )
  total_se <- if (length(negative)) NA_real_ else sqrt(sum(process) + total_parameter)
  total <- c(latest = sum(latest_claims), developed = sum(latest_claims) / sum(ultimate), ultimate = sum(ultimate),
             ibnr = sum(ibnr), se = total_se, cv = if (sum(ibnr) != 0) total_se / sum(ibnr) else NA_real_,
             process_se = if (length(negative)) NA_real_ else sqrt(sum(process)), parameter_se = sqrt(total_parameter))
  cdf <- rev(cumprod(rev(c(factors, tail_factor))))
  names(cdf) <- c(colnames(C))
  full <- cbind(full, Ultimate = ultimate)
  names(dimnames(full)) <- c("origin", "development")

  structure(list(
    method = "Chain ladder", by_origin = by_origin, total = total,
    factors = factors, cdf = cdf, tail = tail_factor, tail_curve = tail_curve,
    sigma = c(sigma, tail = tail_sigma), factor_se = c(factor_se, tail = tail_se),
    selections = data.frame(factor = c(names(factors), "tail"), average = c(unname(averages), NA_real_),
                            selected = c(unname(factors), tail_factor), entered = c(unname(by_hand), is.numeric(tail) && tail != 1),
                            reason = unname(reasons), stringsAsFactors = FALSE),
    link_ratios = ratios, used = used, triangle = C, full_triangle = full, latest_period = latest,
    average = average, alpha = alpha, notes = notes
  ), class = c("netsimr_chain_ladder", "netsimr_reserve"))
}

# The chain ladder of a triangle, or the one given.
reserving_development <- function(triangle, ...) {
  if (!inherits(triangle, "netsimr_chain_ladder")) return(chain_ladder(triangle, ...))
  if (...length() > 0) {
    given <- names(list(...))
    stop("triangle is already a chain ladder, so ", if (is.null(given) || !all(nzchar(given))) "the development settings" else
      paste(given, collapse = ", "), " would not be used: give ", if (...length() > 1) "them" else "it",
      " to chain_ladder(), or pass the triangle itself.", call. = FALSE)
  }
  triangle
}

# Premiums or loss ratios checked against the number of origins.
reserving_per_origin <- function(x, m, name, positive = TRUE, single = TRUE) {
  if (!is.numeric(x) || !(length(x) == m || (single && length(x) == 1)) || any(!is.finite(x)) ||
      any(if (positive) x <= 0 else x < 0)) {
    stop(name, " must be ", if (positive) "positive" else "non-negative", " numbers, one for each origin",
         if (single) " (or one for all)", ".", call. = FALSE)
  }
  rep_len(as.numeric(x), m)
}

#' Bornhuetter-Ferguson and Benktander reserves
#'
#' @description Reserves from an a priori expected loss ratio: the latest claims
#'   plus the share of the expected ultimate still to emerge, by the chain ladder's
#'   development pattern.
#'
#' @details With \eqn{p_i = 1 / CDF_i} the share developed of origin \eqn{i} (the
#'   inverse of its chain ladder cumulative development factor, with the tail) and
#'   \eqn{U_0 = P_i \times LR_i} the a priori ultimate, each iteration gives
#'   \eqn{U_{k} = C_i + (1 - p_i) U_{k-1}}. One iteration is the
#'   Bornhuetter-Ferguson method, two the Benktander (iterated
#'   Bornhuetter-Ferguson) method, and as the iterations increase the ultimate
#'   tends to the chain ladder's.
#' @param triangle A triangle of cumulative claims, as for
#'   \code{\link{chain_ladder}}, or the result of \code{chain_ladder()}, whose
#'   development pattern is then used.
#' @param premium The premium (or other exposure) of each origin.
#' @param loss_ratio The a priori expected loss ratio: one for all origins or one
#'   for each, as a share of the premium (0.7 for 70\%).
#' @param iterations 1 (the default) for Bornhuetter-Ferguson, 2 for Benktander.
#' @param ... Arguments passed to \code{chain_ladder()} for the development pattern,
#'   such as \code{average} and \code{tail}, when \code{triangle} is a triangle.
#' @return An object of class \code{netsimr_reserve}: a list with \code{by_origin},
#'   a data frame with the latest claims, premium, a priori loss ratio, share
#'   developed, a priori ultimate, ultimate, IBNR and ultimate loss ratio of each
#'   origin, \code{total}, the same for all origins together, and
#'   \code{chain_ladder}, the development pattern.
#' @references Bornhuetter, R. L. and Ferguson, R. E. (1972). The actuary and IBNR.
#'   Proceedings of the Casualty Actuarial Society 59, 181-195.
#'
#'   Mack, T. (2000). Credible claims reserves: the Benktander method. ASTIN
#'   Bulletin 30(2), 333-347.
#' @seealso \code{\link{cape_cod}}, which estimates the loss ratio from the
#'   triangle, and \code{\link{chain_ladder}}.
#' @export
#' @examples
#' premium <- c(50000, 52000, 54000, 56000, 58000, 60000, 62000, 64000, 66000, 68000)
#' bornhuetter_ferguson(raa_triangle, premium, loss_ratio = 0.35)
#'
#' # Benktander, with the chain ladder of simple averages
#' cl <- chain_ladder(raa_triangle, average = "simple")
#' bornhuetter_ferguson(cl, premium, loss_ratio = 0.35, iterations = 2)$total
bornhuetter_ferguson <- function(triangle, premium, loss_ratio, iterations = 1, ...) {
  cl <- reserving_development(triangle, ...)
  m <- nrow(cl$triangle)
  premium <- reserving_per_origin(premium, m, "premium", single = FALSE)
  loss_ratio <- reserving_per_origin(loss_ratio, m, "loss_ratio", positive = FALSE)
  check_whole(iterations, "iterations")
  latest <- cl$by_origin$latest
  developed <- 1 / cl$cdf[cl$latest_period]
  prior <- premium * loss_ratio
  ultimate <- prior
  for (k in seq_len(iterations)) ultimate <- latest + (1 - developed) * ultimate
  method <- if (iterations == 1) "Bornhuetter-Ferguson" else if (iterations == 2) "Benktander" else
    paste0("Iterated Bornhuetter-Ferguson (", iterations, " iterations)")
  reserving_expected_result(method, cl, premium, loss_ratio, developed, prior, ultimate)
}

#' Cape Cod reserves
#'
#' @description Bornhuetter-Ferguson reserves whose expected loss ratio is
#'   estimated from the triangle: the latest claims over the premium already
#'   earned by development (the used-up premium).
#'
#' @details The expected loss ratio is
#'   \eqn{LR = \sum_i C_i / \sum_i P_i p_i}, with \eqn{p_i = 1 / CDF_i} the share
#'   developed of origin \eqn{i}, and each origin's ultimate is
#'   \eqn{C_i + (1 - p_i) P_i LR}. With \code{decay} below 1 (the generalised Cape
#'   Cod of Gluck), each origin has its own loss ratio, in which origin \eqn{k}
#'   weighs \eqn{decay^{|i - k|}}, so that nearby origins count most; with decay 0
#'   the method is the chain ladder.
#' @inheritParams bornhuetter_ferguson
#' @param decay The weight of an origin one period away in an origin's loss ratio,
#'   from 0 to 1 (the default, the classical Cape Cod with one loss ratio).
#' @return An object of class \code{netsimr_reserve}, as for
#'   \code{\link{bornhuetter_ferguson}}, whose loss ratios are the estimated ones.
#' @references Stanard, J. N. (1985). A simulation test of prediction errors of loss
#'   reserve estimation techniques. Proceedings of the Casualty Actuarial Society
#'   72, 124-148.
#'
#'   Gluck, S. M. (1997). Balancing development and trend in loss reserve analysis.
#'   Proceedings of the Casualty Actuarial Society 84, 482-532.
#' @export
#' @examples
#' premium <- c(50000, 52000, 54000, 56000, 58000, 60000, 62000, 64000, 66000, 68000)
#' cape_cod(raa_triangle, premium)
#' cape_cod(raa_triangle, premium, decay = 0.75)$by_origin$loss_ratio
cape_cod <- function(triangle, premium, decay = 1, ...) {
  cl <- reserving_development(triangle, ...)
  m <- nrow(cl$triangle)
  premium <- reserving_per_origin(premium, m, "premium", single = FALSE)
  if (!is.numeric(decay) || length(decay) != 1 || !is.finite(decay) || decay < 0 || decay > 1) {
    stop("decay must be a number from 0 to 1.", call. = FALSE)
  }
  latest <- cl$by_origin$latest
  developed <- 1 / cl$cdf[cl$latest_period]
  used_premium <- premium * developed
  distance <- abs(outer(seq_len(m), seq_len(m), "-"))
  weights <- decay^distance
  loss_ratio <- as.vector((weights %*% latest) / (weights %*% used_premium))
  if (any(!is.finite(loss_ratio))) {
    stop("The used-up premium is zero, so the Cape Cod loss ratio cannot be estimated.", call. = FALSE)
  }
  prior <- premium * loss_ratio
  ultimate <- latest + (1 - developed) * prior
  method <- if (decay == 1) "Cape Cod" else paste0("Generalised Cape Cod (decay ", format(decay), ")")
  result <- reserving_expected_result(method, cl, premium, loss_ratio, developed, prior, ultimate)
  result$total[["loss_ratio"]] <- if (decay == 1) loss_ratio[1] else sum(prior) / sum(premium)
  result
}

# The result of an expected loss ratio method.
reserving_expected_result <- function(method, cl, premium, loss_ratio, developed, prior, ultimate) {
  latest <- cl$by_origin$latest
  by_origin <- data.frame(
    origin = cl$by_origin$origin, latest = latest, premium = premium, loss_ratio = loss_ratio,
    developed = unname(developed), prior_ultimate = prior, ultimate = ultimate, ibnr = ultimate - latest,
    ultimate_loss_ratio = ultimate / premium, stringsAsFactors = FALSE, row.names = NULL
  )
  total <- c(latest = sum(latest), premium = sum(premium), loss_ratio = sum(prior) / sum(premium),
             prior_ultimate = sum(prior), ultimate = sum(ultimate), ibnr = sum(ultimate - latest),
             ultimate_loss_ratio = sum(ultimate) / sum(premium))
  structure(list(method = method, by_origin = by_origin, total = total, chain_ladder = cl),
            class = "netsimr_reserve")
}

#' Bootstrap of the chain ladder reserves
#'
#' @description Simulates the distribution of the reserves with England and
#'   Verrall's bootstrap of the over-dispersed Poisson chain ladder: resampling
#'   its residuals for the estimation error, then simulating each future
#'   payment for the process error.
#'
#' @details The volume-weighted chain ladder factors of the whole triangle give
#'   fitted incremental claims \eqn{m_{ij}}, working back from the latest
#'   diagonal. The Pearson residuals \eqn{(X_{ij} - m_{ij}) / \sqrt{|m_{ij}|}}
#'   give the scale parameter \eqn{\phi}, their sum of squares over \eqn{N - p}
#'   (\eqn{N} incremental values and \eqn{p} parameters, one per origin and one
#'   per development period less one), and, scaled by \eqn{\sqrt{N / (N - p)}},
#'   the residuals that are resampled; the residuals that are zero by
#'   construction (an origin with one value, a development period with one
#'   origin) are left out of the sampling. Each simulation builds a pseudo
#'   triangle \eqn{m_{ij} + r^*_{ij} \sqrt{|m_{ij}|}}, refits the chain ladder to
#'   it and projects its latest diagonal, then draws each future increment from a
#'   gamma or over-dispersed Poisson distribution with that mean and variance
#'   \eqn{\phi} times it. A tail factor scales each simulated ultimate.
#'
#'   The model is that of the volume-weighted factors of every link ratio. When other
#'   factors were selected (another average, link ratios left out, factors entered by
#'   judgement), give them in \code{factors}: each simulation's refitted factors are
#'   multiplied by the selected factors over the volume-weighted ones, so that the
#'   simulated reserves are centred on the selected chain ladder, with the variation of
#'   the triangle.
#' @param triangle A triangle of cumulative claims, as for \code{\link{chain_ladder}}.
#' @param n The number of simulations.
#' @param process The distribution of the future increments: \code{"gamma"} (the
#'   default) or \code{"odp"}, the over-dispersed Poisson.
#' @param tail A tail factor applied to each simulated ultimate (1, the default,
#'   for none).
#' @param probs The probabilities of the percentiles reported.
#' @param seed A whole number for a reproducible run, or \code{NULL} (the default)
#'   to use the current random number stream. The stream of the R session is
#'   restored after a run with a seed.
#' @param factors The selected development factors to centre the simulations on, such
#'   as \code{chain_ladder(...)$factors}, or \code{NULL} (the default) for the
#'   volume-weighted ones: one for each development period, or named by those it sets.
#' @return An object of class \code{netsimr_bootstrap}, a list with:
#'   \item{by_origin}{a data frame with each origin's latest claims, mean ultimate,
#'     mean IBNR, its standard deviation and coefficient of variation, and the
#'     percentiles of the IBNR;}
#'   \item{total}{the same for the total;}
#'   \item{reserves}{the simulated IBNR, a matrix with a row per simulation and a
#'     column per origin;}
#'   \item{total_reserves}{the simulated total IBNR;}
#'   \item{residuals, fitted, scale, factors}{the scaled Pearson residuals, the
#'     fitted incremental claims, \eqn{\phi} and the volume-weighted factors;}
#'   \item{selected_factors}{the factors the simulations are centred on.}
#' @references England, P. D. and Verrall, R. J. (1999). Analytic and bootstrap
#'   estimates of prediction errors in claims reserving. Insurance: Mathematics
#'   and Economics 25(3), 281-293.
#'
#'   England, P. D. and Verrall, R. J. (2002). Stochastic claims reserving in
#'   general insurance. British Actuarial Journal 8(3), 443-518.
#' @export
#' @examples
#' boot <- bootstrap_chain_ladder(raa_triangle, n = 1000, seed = 1)
#' boot$total
#' hist(boot$total_reserves, main = "Total IBNR", xlab = NULL)
bootstrap_chain_ladder <- function(triangle, n = 1000, process = c("gamma", "odp"), tail = 1,
                                   probs = c(0.75, 0.9, 0.95, 0.99, 0.995), seed = NULL, factors = NULL) {
  process <- match.arg(process)
  selected <- factors
  if (!is.numeric(n) || length(n) != 1 || !is.finite(n) || n < 2 || n != round(n)) {
    stop("n must be a whole number of at least 2.", call. = FALSE)
  }
  if (!is.numeric(tail) || length(tail) != 1 || !is.finite(tail) || tail <= 0) {
    stop("tail must be a positive number.", call. = FALSE)
  }
  if (!is.numeric(probs) || length(probs) == 0 || any(!is.finite(probs)) || any(probs < 0 | probs > 1)) {
    stop("probs must be probabilities from 0 to 1.", call. = FALSE)
  }
  if (!is.null(seed)) {
    check_seed(seed)
    netsimr_local_seed(seed)
  }
  checked <- reserving_check_triangle(triangle)
  C <- checked$triangle
  latest <- checked$latest
  m <- nrow(C)
  d <- ncol(C)
  observed <- !is.na(C)

  # volume-weighted factors of the whole triangle
  volume_factors <- function(cum) {
    vapply(seq_len(d - 1), function(j) {
      rows <- latest >= j + 1
      sum(cum[rows, j + 1]) / sum(cum[rows, j])
    }, numeric(1))
  }
  factors <- volume_factors(C)
  if (any(!is.finite(factors)) || any(factors <= 0)) {
    stop("The claims of a development period add up to zero or less, so the chain ladder cannot be bootstrapped.",
         call. = FALSE)
  }
  # the selected factors over those of the model (exactly 1 where they are the same)
  selected <- reserving_entered_factors(selected, colnames(reserving_link_ratios(C)))
  selected <- ifelse(is.na(selected) | abs(selected / factors - 1) < 1e-12, factors, selected)
  adjust <- selected / factors
  # fitted cumulative claims, back from the latest diagonal, and the increments
  backward <- rev(cumprod(rev(factors)))
  to_ultimate <- c(backward, 1)
  fitted_cum <- C
  latest_claims <- C[cbind(seq_len(m), latest)]
  for (i in seq_len(m)) {
    fitted_cum[i, seq_len(latest[i])] <- latest_claims[i] * to_ultimate[latest[i]] / to_ultimate[seq_len(latest[i])]
  }
  increments <- function(cum) cbind(cum[, 1], cum[, -1, drop = FALSE] - cum[, -d, drop = FALSE])
  X <- increments(C)
  fitted <- increments(fitted_cum)
  N <- sum(observed)
  p <- m + d - 1
  if (N - p < 1) stop("The triangle has too few values to bootstrap: it needs more than one per parameter.", call. = FALSE)
  root <- sqrt(abs(fitted))
  residuals <- ifelse(observed & root > 0, (X - fitted) / root, NA_real_)
  residuals[observed & root == 0] <- 0
  scale <- sum(residuals^2, na.rm = TRUE) / (N - p)
  adjusted <- residuals * sqrt(N / (N - p))
  structural <- abs(X - fitted) <= 1e-9 * max(abs(C[observed]), 1)
  pool <- adjusted[observed & !structural]
  if (length(pool) == 0 || scale <= 0) {
    stop("The chain ladder fits the triangle exactly, so there is no variation to bootstrap.", call. = FALSE)
  }
  dimnames(adjusted) <- dimnames(fitted) <- dimnames(C)

  cells <- which(observed)
  future <- which(!observed)
  root_cells <- root[cells]
  fitted_cells <- fitted[cells]
  reserves <- matrix(0, n, m, dimnames = list(NULL, rownames(C)))
  chunk <- max(1, floor(4e6 / (m * d)))
  start <- 1
  while (start <= n) {
    s <- min(chunk, n - start + 1)
    # pseudo increments: origins x development x simulations
    pseudo <- array(0, c(m, d, s))
    draws <- matrix(pool[sample.int(length(pool), length(cells) * s, replace = TRUE)], length(cells), s)
    offsets <- rep((seq_len(s) - 1) * m * d, each = length(cells))
    pseudo[cells + offsets] <- fitted_cells + draws * root_cells
    for (j in seq_len(d)[-1]) pseudo[, j, ] <- pseudo[, j - 1, ] + pseudo[, j, ]
    projected <- pseudo
    for (j in seq_len(d - 1)) {
      rows <- latest >= j + 1
      f <- colSums(pseudo[rows, j + 1, , drop = FALSE]) / colSums(pseudo[rows, j, , drop = FALSE])
      f[!is.finite(f)] <- factors[j]
      f <- f * adjust[j]
      grow <- latest <= j
      if (any(grow)) {
        projected[grow, j + 1, ] <- projected[grow, j, , drop = FALSE] * rep(f, each = sum(grow))
      }
    }
    expected <- projected
    expected[, -1, ] <- projected[, -1, , drop = FALSE] - projected[, -d, , drop = FALSE]
    mean_future <- expected[future + rep((seq_len(s) - 1) * m * d, each = length(future))]
    shape <- abs(mean_future) / scale
    simulated <- if (process == "gamma") {
      sign(mean_future) * stats::rgamma(length(mean_future), shape = shape, scale = scale)
    } else {
      sign(mean_future) * scale * stats::rpois(length(mean_future), shape)
    }
    simulated[shape == 0] <- 0
    future_array <- array(0, c(m, d, s))
    future_array[future + rep((seq_len(s) - 1) * m * d, each = length(future))] <- simulated
    reserves[start:(start + s - 1), ] <- t(apply(future_array, c(1, 3), sum))
    start <- start + s
  }
  if (tail != 1) reserves <- (rep(latest_claims, each = n) + reserves) * tail - rep(latest_claims, each = n)
  totals <- rowSums(reserves)

  summarise <- function(x, latest_value) {
    c(latest = latest_value, ultimate = latest_value + mean(x), ibnr = mean(x), se = stats::sd(x),
      cv = if (mean(x) != 0) stats::sd(x) / mean(x) else NA_real_,
      stats::setNames(stats::quantile(x, probs, names = FALSE), paste0("p", formatC(100 * probs, format = "fg"))))
  }
  by_origin <- do.call(rbind, lapply(seq_len(m), function(i) summarise(reserves[, i], latest_claims[i])))
  by_origin <- data.frame(origin = rownames(C), by_origin, stringsAsFactors = FALSE, row.names = NULL, check.names = FALSE)
  structure(list(
    method = paste0("Bootstrap chain ladder (", if (process == "gamma") "gamma" else "over-dispersed Poisson", " process, ",
                    format(n, big.mark = ",", scientific = FALSE), " simulations)"),
    by_origin = by_origin, total = summarise(totals, sum(latest_claims)),
    reserves = reserves, total_reserves = totals, residuals = adjusted, fitted = fitted, scale = scale,
    factors = stats::setNames(factors, colnames(reserving_link_ratios(C))),
    selected_factors = stats::setNames(selected, colnames(reserving_link_ratios(C))), tail = tail, process = process,
    probs = probs, triangle = C
  ), class = c("netsimr_bootstrap", "netsimr_reserve"))
}

#' Print a reserving result
#'
#' @param x The result of \code{\link{chain_ladder}}, \code{\link{bornhuetter_ferguson}},
#'   \code{\link{cape_cod}}, \code{\link{bootstrap_chain_ladder}}, \code{\link{merz_wuthrich}},
#'   \code{\link{munich_chain_ladder}}, \code{\link{actual_vs_expected}}, \code{\link{clark_growth}}
#'   or \code{\link{inflation_adjusted_chain_ladder}}.
#' @param ... Not used.
#' @return \code{x}, invisibly.
#' @export
#' @keywords internal
print.netsimr_reserve <- function(x, ...) {
  cat(x$method, "\n\n")
  table <- x$by_origin
  total <- lapply(names(table), function(name) {
    if (name == "origin") "Total" else if (name %in% names(x$total)) x$total[[name]] else NA_real_
  })
  names(total) <- names(table)
  table <- rbind(table, as.data.frame(total, stringsAsFactors = FALSE, check.names = FALSE))
  ratios <- names(table) %in% c("developed", "cv", "loss_ratio", "ultimate_loss_ratio", "latest_ratio", "ultimate_ratio",
                                "actual_to_expected", "z")
  shown <- table
  for (j in which(names(table) != "origin")) {
    shown[[j]] <- if (ratios[j]) formatC(table[[j]], format = "f", digits = 3) else
      formatC(table[[j]], format = "f", digits = 0, big.mark = ",")
    shown[[j]][!is.finite(table[[j]])] <- ""
  }
  print(shown, row.names = FALSE, right = TRUE)
  invisible(x)
}

#' Build a claims triangle from a table
#'
#' @description Makes the triangle of cumulative claims that the reserving functions
#'   take, from a table with a row per origin and development period (such as
#'   payments by accident year and development year), or from a table with a row
#'   per origin and a column per development period.
#'
#' @details The origins are put in time order: numbers in number order; dates in
#'   date order, whether Date values or text with the year first
#'   (\code{"2024-03-31"}), last (\code{"31/03/2024"} or \code{"03/31/2024"}, the
#'   order of day and month told by a part above 12; an error when that cannot be
#'   told and matters) or with a month name (\code{"31 Mar 2024"},
#'   \code{"31-Mar-24"}); labels with a year and a quarter, half year or month
#'   (such as \code{"Q1 2024"}, \code{"2024-3"}, \code{"Mar 2024"} or
#'   \code{"Mar-24"}) in period order; a factor in the order of its levels; and
#'   other text in natural order (\code{"AY9"} before \code{"AY10"}). To give the
#'   order yourself, make the origin a factor.
#'
#'   In the long form, the origin and development periods are taken to be
#'   consecutive: the development periods can be numbered (1, 2, ...) or ages (12,
#'   24, ... months). When evenly spaced numbers skip a few (origins 2019 and 2021,
#'   or ages 12, 24 and 48), the missing ones are added: with incremental values
#'   they have no claims, with a warning, and with cumulative values they are an
#'   error. Period labels that skip a period are an error, as are values or
#'   development periods that are text but not numbers (text such as
#'   \code{"1,234"} is read as a number; blank cells are left out). Incremental
#'   values of the same origin and development period are added up, so claim
#'   transactions can be given as they are; a cell of the past with no value is
#'   then zero. The past is every cell on or before the latest calendar diagonal in
#'   the data. Cumulative values must have one value per cell of the past.
#'
#'   In the wide form, the values of each origin run from the first development
#'   period, with \code{NA} (or empty) for the future. Each origin needs one row.
#'   With incremental values, as in the long form, the past is every cell on or
#'   before the latest calendar diagonal, and an empty cell of the past is a period
#'   with no claims (an empty cell at the end of a row is not the future).
#' @param data A data frame: in the long form with origin, development and value
#'   columns; in the wide form with a row per origin and a column per development
#'   period (and the origin in the column named by \code{origin}, or in the row
#'   names).
#' @param origin,development,value The names of the origin, development period and
#'   value columns of the long form. For the wide form, give \code{development =
#'   NULL} and \code{value = NULL}, and \code{origin} the name of the origin column
#'   or \code{NULL} for the row names.
#' @param cumulative \code{TRUE} (the default) if the values are cumulative,
#'   \code{FALSE} if they are incremental.
#' @return A numeric matrix of cumulative claims, one row per origin and one column
#'   per development period, with \code{NA} for the future.
#' @seealso \code{\link{claims_triangle}} for a listing of claim transactions with
#'   their dates.
#' @export
#' @examples
#' head(simulated_motor_claims)
#' as_triangle(simulated_motor_claims, "accident_year", "development_year", "paid", cumulative = FALSE)
as_triangle <- function(data, origin = "origin", development = "development", value = "value", cumulative = TRUE) {
  if (!is.data.frame(data) && !is.matrix(data)) stop("data must be a data frame.", call. = FALSE)
  if (!is.logical(cumulative) || length(cumulative) != 1 || is.na(cumulative)) {
    stop("cumulative must be TRUE or FALSE.", call. = FALSE)
  }
  data <- as.data.frame(data, stringsAsFactors = FALSE)
  long <- !is.null(development) || !is.null(value)
  if (long) {
    columns <- c(origin = origin, development = development, value = value)
    if (length(columns) != 3) stop("Give the origin, development and value columns.", call. = FALSE)
    missing_columns <- setdiff(columns, names(data))
    if (length(missing_columns) > 0) stop("data has no column ", missing_columns[1], ".", call. = FALSE)
    return(reserving_long_triangle(data[[origin]], data[[development]], data[[value]], cumulative))
  }
  if (is.null(origin)) {
    labels <- rownames(data)
    values <- data
  } else {
    if (!(origin %in% names(data))) stop("data has no column ", origin, ".", call. = FALSE)
    labels <- data[[origin]]
    values <- data[setdiff(names(data), origin)]
  }
  numbers <- vapply(values, function(column) is.numeric(column) || all(is.na(column)), logical(1))
  if (!all(numbers)) stop("The development period column ", names(values)[!numbers][1], " is not numeric.", call. = FALSE)
  reserving_wide_triangle(as.matrix(values), labels, names(values), cumulative)
}

# The triangle of a table with a row per origin and development period. The
# development periods and values can be numbers or text such as "1,234" (`dec` is
# the decimal mark). A row with a blank origin, development period or value is
# left out, but text with digits that is not a number is an error. The origins are
# put in time order (reserving_origin_levels()), and an origin or development
# period missing from evenly spaced numbers is added: with incremental values it
# has no claims (with a warning), with cumulative values it is an error.
reserving_long_triangle <- function(origin, development, value, cumulative, dec = ".") {
  if (inherits(development, c("Date", "POSIXt"))) {
    stop("The development periods must be numbers (1, 2, ... or ages such as 12, 24, ...), not dates: for a listing of ",
         "claims with their dates, use claims_triangle().", call. = FALSE)
  }
  development <- reserving_numbers(development, "development period", dec)
  value <- reserving_numbers(value, "value", dec)
  blank_origin <- is.na(origin) | !nzchar(trimws(as.character(origin)))
  keep <- !blank_origin & !is.na(development) & !is.na(value)
  if (!any(keep)) stop("The table has no rows with an origin, a numeric development period and a numeric value.", call. = FALSE)
  if (any(!is.finite(value[keep]))) stop("The values must be finite numbers.", call. = FALSE)
  origin <- origin[keep]
  development <- development[keep]
  value <- value[keep]
  origins <- reserving_origin_levels(origin)
  ages <- reserving_fill_numbers(sort(unique(development)))
  i <- match(as.character(origin), origins)
  j <- match(development, ages)
  m <- length(origins)
  d <- length(ages)
  if (d < 2) stop("The table needs at least two development periods.", call. = FALSE)
  no_origin <- origins[!(seq_len(m) %in% i)]
  no_age <- ages[!(seq_len(d) %in% j)]
  last <- vapply(seq_len(m), function(k) max(0, j[i == k]), numeric(1))
  calendar <- reserving_calendar(last, d)
  past <- calendar$cell <= calendar$newest
  cell <- (j - 1) * m + i
  triangle <- matrix(NA_real_, m, d, dimnames = list(origin = origins, development = format(ages, trim = TRUE)))
  if (cumulative) {
    if (length(no_origin) > 0) {
      stop("Origin ", no_origin[1], " has no rows: cumulative values need a value in every cell of the past ",
           "(give incremental values if it has no claims).", call. = FALSE)
    }
    duplicated_cells <- duplicated(cell)
    if (any(duplicated_cells)) {
      k <- which(duplicated_cells)[1]
      stop("Origin ", origin[k], " has more than one value at development period ", format(development[k]),
           ": cumulative values need one per cell (give incremental values to add them up).", call. = FALSE)
    }
    triangle[cell] <- value
    gaps <- which(past & is.na(triangle), arr.ind = TRUE)
    if (nrow(gaps) > 0) {
      stop("Origin ", origins[gaps[1, 1]], " has no value at development period ", format(ages[gaps[1, 2]]),
           ", which is in the past.", call. = FALSE)
    }
  } else {
    if (length(no_origin) > 0) {
      warning("Origin ", paste(no_origin, collapse = ", "), " has no rows, so it is taken to have no claims.", call. = FALSE)
    }
    if (length(no_age) > 0) {
      warning("Development period ", paste(format(no_age, trim = TRUE), collapse = ", "),
              " has no rows, so its increments are taken to be zero.", call. = FALSE)
    }
    sums <- tapply(value, cell, sum)
    increments <- matrix(0, m, d)
    increments[as.integer(names(sums))] <- sums
    increments[!past] <- NA
    triangle[] <- t(apply(increments, 1, cumsum))
  }
  reserving_trim_triangle(triangle)
}

# The triangle of a table with a row per origin and a column per development
# period. The rows are put in time order (reserving_origin_levels()).
reserving_wide_triangle <- function(values, labels, ages, cumulative) {
  storage.mode(values) <- "double"
  d <- ncol(values)
  if (d < 2) stop("The table needs at least two development period columns.", call. = FALSE)
  observed <- !is.na(values)
  latest <- apply(observed, 1, function(x) if (any(x)) max(which(x)) else 0L)
  rows <- latest > 0
  values <- values[rows, , drop = FALSE]
  latest <- latest[rows]
  labels <- labels[rows]
  if (nrow(values) == 0) stop("The table has no values.", call. = FALSE)
  text <- as.character(labels)
  repeated <- duplicated(text)
  if (any(repeated)) stop("Origin ", text[repeated][1], " has more than one row.", call. = FALSE)
  origins <- reserving_origin_levels(if (is.factor(labels)) droplevels(labels) else labels)
  missing_origins <- setdiff(origins, text)
  if (length(missing_origins) > 0) {
    stop("Origin ", missing_origins[1], " has no row: give a row for every origin, with zeros if it has no claims.",
         call. = FALSE)
  }
  in_order <- order(match(text, origins))
  values <- values[in_order, , drop = FALSE]
  latest <- latest[in_order]
  labels <- text[in_order]
  if (!cumulative) {
    # an empty incremental cell at the end of a row is a period without claims, not the
    # future: the past runs to the latest calendar diagonal, as in the long form
    calendar <- reserving_calendar(latest, d)
    latest <- as.vector(rowSums(calendar$cell <= calendar$newest))
  }
  past <- col(values) <= latest
  if (cumulative) {
    gaps <- which(past & is.na(values), arr.ind = TRUE)
    if (nrow(gaps) > 0) {
      stop("Origin ", labels[gaps[1, 1]], " has no value at development period ", ages[gaps[1, 2]],
           ", before its latest value.", call. = FALSE)
    }
  } else {
    values[past & is.na(values)] <- 0
    values[past] <- t(apply(ifelse(past, values, 0), 1, cumsum))[past]
  }
  values[!past] <- NA
  dimnames(values) <- list(origin = labels, development = ages)
  reserving_trim_triangle(values)
}

# A column of development periods or values as numbers. Text such as "1,234" is
# read as netsimr_as_numeric() reads it; text with digits that is still not a
# number is an error, so that a row is never dropped without a word. Blank cells
# and text without digits (such as "-" or "n/a") are NA.
reserving_numbers <- function(x, what, dec = ".") {
  if (is.factor(x)) x <- as.character(x)
  numbers <- netsimr_as_numeric(x, dec)
  if (!is.numeric(x) && !is.logical(x)) {
    text <- trimws(as.character(x))
    bad <- which(is.na(numbers) & !is.na(text) & grepl("[0-9]", text))
    if (length(bad) > 0) {
      stop("The ", what, " \"", text[bad[1]], "\" (row ", bad[1], ") is not a number.", call. = FALSE)
    }
  }
  numbers
}

# Sorted, evenly spaced numbers with the few that are missing added (2019, 2021
# gains 2020; 12, 24, 48 gains 36). Numbers that are not evenly spaced, or that
# would need many added (such as 202401 ... 202512, months as year and month),
# are returned as they are.
reserving_fill_numbers <- function(x) {
  n <- length(x)
  if (n < 2) return(x)
  steps <- diff(x)
  step <- min(steps)
  k <- steps / step
  if (!(step > 0) || any(abs(k - round(k)) > 1e-8)) return(x)
  missing <- sum(round(k)) - (n - 1)
  if (missing == 0 || missing > max(1, floor(n / 4))) return(x)
  full <- x[1] + step * (0:(n - 1 + missing))
  full[round((x - x[1]) / step) + 1] <- x
  full
}

# The origins in time order, as text: a factor's levels (all of them, in their
# order); dates in date order, as Date values or as text (reserving_date_key());
# numbers in number order, with any missing from evenly spaced numbers added
# (reserving_fill_numbers()); labels with a year and a quarter, half year or month
# ("Q1 2024", "2024-03", "Mar 2024", "Mar-24") in period order, which must have no
# gaps; other text in natural order ("AY9" before "AY10").
reserving_origin_levels <- function(x) {
  if (is.factor(x)) return(levels(x))
  if (inherits(x, c("Date", "POSIXt"))) return(as.character(sort(unique(x))))
  labels <- unique(as.character(x))
  numbers <- suppressWarnings(as.numeric(labels))
  if (!anyNA(numbers)) {
    o <- order(numbers)
    full <- reserving_fill_numbers(numbers[o])
    out <- vapply(full, function(v) format(v, trim = TRUE, scientific = FALSE, digits = 15), character(1))
    out[match(numbers[o], full)] <- labels[o]
    return(out)
  }
  key <- reserving_period_key(labels)
  dates <- if (is.null(key)) reserving_date_key(labels)
  if (!is.null(dates) && !dates$periods) return(labels[order(dates$key)])
  if (!is.null(dates)) key <- dates$key
  if (!is.null(key)) {
    o <- order(key)
    skip <- which(diff(key[o]) > 1)
    if (length(skip) > 0) {
      stop("The origins skip a period after ", labels[o][skip[1]], ": give every origin period a row ",
           "(with a zero amount if it has no claims).", call. = FALSE)
    }
    return(labels[o])
  }
  labels[order(reserving_natural_key(labels), method = "radix")]
}

# The position in time of period labels with one four-digit year and the same kind
# of part beside it: a quarter (Q1, 1Q), a half year (H1), a month (a name such as
# Jan or January, or a number from 1 to 12) or nothing. NULL when the labels are
# not all of one such kind.
reserving_period_key <- function(labels) {
  year_pattern <- "(?<![0-9])(1[89]|2[01])[0-9]{2}(?![0-9])"
  years <- regmatches(labels, gregexpr(year_pattern, labels, perl = TRUE))
  if (any(lengths(years) != 1)) return(NULL)
  year <- as.numeric(unlist(years))
  rest <- tolower(sub(year_pattern, " ", labels, perl = TRUE))
  rest <- gsub("^[[:space:][:punct:]]+|[[:space:][:punct:]]+$", "", rest)
  n <- length(rest)
  kind <- rep(NA_character_, n)
  part <- rep(NA_real_, n)
  digits <- function(r) as.numeric(gsub("[^0-9]", "", r))
  whole_year <- rest == ""
  kind[whole_year] <- "year"
  part[whole_year] <- 1
  quarter <- grepl("^(q[1-4]|[1-4]q)$", rest)
  kind[quarter] <- "quarter"
  part[quarter] <- digits(rest[quarter])
  half <- grepl("^(h[12]|[12]h)$", rest)
  kind[half] <- "half"
  part[half] <- digits(rest[half])
  month_number <- grepl("^m?[0-9]{1,2}$", rest)
  month_number[month_number] <- digits(rest[month_number]) %in% 1:12
  kind[month_number] <- "month"
  part[month_number] <- digits(rest[month_number])
  name <- match(substr(rest, 1, 3), tolower(month.abb))
  month_name <- !is.na(name) & nchar(rest) >= 3 & startsWith(tolower(month.name[name]), rest)
  month_name[is.na(month_name)] <- FALSE
  kind[month_name] <- "month"
  part[month_name] <- name[month_name]
  if (anyNA(kind) || length(unique(kind)) != 1) return(NULL)
  per_year <- c(year = 1, half = 2, quarter = 4, month = 12)[[kind[1]]]
  key <- year * per_year + part - 1
  if (anyDuplicated(key)) return(NULL)
  key
}

# The position in time of text dates: list(key, periods), with `periods` TRUE when the
# labels are months (a month name and a two-digit year, such as "Mar-24", whose gaps
# are checked as other period labels') and FALSE for days. A date is written with its
# year first ("2024-03-31", "2024/3/31"), with its year last and its day and month
# first in either order ("31/03/2024", "03/31/2024", "31.3.24"), or with a month name
# ("31 Mar 2024", "31-Mar-24", "March 31, 2024"). A two-digit year is 2000 to 2068 or
# 1969 to 1999, as as.Date() reads it. Whether a numeric date has its day or its month
# first is told by a part above 12; when no part is, either reading must put the
# labels in the same order, or it is an error. NULL when the labels are not all dates
# of one such form.
reserving_date_key <- function(labels) {
  x <- tolower(trimws(as.character(labels)))
  if (length(x) == 0 || anyNA(x)) return(NULL)
  full_year <- function(y, digits) y + ifelse(rep_len(digits <= 2, length(y)), ifelse(y < 69, 2000, 1900), 0)
  month_of <- function(name) {
    k <- match(substr(name, 1, 3), tolower(month.abb))
    ok <- !is.na(k) & nchar(name) >= 3 & startsWith(tolower(month.name[ifelse(is.na(k), 1, k)]), name)
    ifelse(ok, k, NA_integer_)
  }
  day_key <- function(y, m, d) {
    text <- sprintf("%04d-%02d-%02d", as.integer(y), as.integer(m), as.integer(d))
    dates <- as.Date(text, format = "%Y-%m-%d")
    if (anyNA(dates) || !identical(format(dates), text) || anyDuplicated(dates)) return(NULL)
    list(key = as.numeric(dates), periods = FALSE)
  }
  parts <- function(pattern) {
    m <- regmatches(x, regexec(pattern, x, perl = TRUE))
    if (any(lengths(m) != 4)) return(NULL)
    t(vapply(m, function(v) v[2:4], character(3)))
  }
  # numbers only
  p <- parts("^([0-9]{1,4})[-/. ]([0-9]{1,2})[-/. ]([0-9]{1,4})$")
  if (!is.null(p)) {
    n <- matrix(as.numeric(p), ncol = 3)
    w <- matrix(nchar(p), ncol = 3)
    if (all(w[, 1] == 4)) return(day_key(n[, 1], n[, 2], n[, 3]))
    if (!all(w[, 3] == 4 | (w[, 3] <= 2 & w[, 1] <= 2))) return(NULL)
    y <- full_year(n[, 3], w[, 3])
    day_first <- day_key(y, n[, 2], n[, 1])
    month_first <- day_key(y, n[, 1], n[, 2])
    if (is.null(day_first) || is.null(month_first)) return(if (is.null(day_first)) month_first else day_first)
    if (identical(order(day_first$key), order(month_first$key))) return(day_first)
    stop("The origins look like dates, but it cannot be told whether the day or the month comes first: ",
         "write them as year-month-day, such as 2024-03-31.", call. = FALSE)
  }
  # a day, a month name and a year; a month name, a day and a year
  p <- parts("^([0-9]{1,2})[-/. ]+([a-z]{3,9})\\.?[-/., ]+([0-9]{2}|[0-9]{4})$")
  if (!is.null(p)) return(day_key(full_year(as.numeric(p[, 3]), nchar(p[, 3])), month_of(p[, 2]), as.numeric(p[, 1])))
  p <- parts("^([a-z]{3,9})\\.?[-/. ]+([0-9]{1,2})(?:st|nd|rd|th)?,?[-/. ]+([0-9]{4})$")
  if (!is.null(p)) return(day_key(as.numeric(p[, 3]), month_of(p[, 1]), as.numeric(p[, 2])))
  # a month name and a two-digit year (a four-digit one is reserving_period_key()'s)
  m <- regmatches(x, regexec("^([a-z]{3,9})\\.?[-/. ]+'?([0-9]{2})$", x, perl = TRUE))
  if (all(lengths(m) == 3)) {
    month <- month_of(vapply(m, `[`, "", 2))
    year <- full_year(as.numeric(vapply(m, `[`, "", 3)), 2)
    key <- year * 12 + month - 1
    if (anyNA(key) || anyDuplicated(key)) return(NULL)
    return(list(key = key, periods = TRUE))
  }
  NULL
}

# Text with each run of digits padded, so that sorting it puts "AY9" before "AY10". It is marked as
# UTF-8: the radix order refuses accents in text of no marked encoding, as a file has it.
reserving_natural_key <- function(x) {
  x <- tolower(x)
  runs <- gregexpr("[0-9]+", x)
  regmatches(x, runs) <- lapply(regmatches(x, runs), function(d) paste0(strrep("0", pmax(0, 20 - nchar(d))), d))
  enc2utf8(x)
}

# Drops development periods after the last one with a value.
reserving_trim_triangle <- function(triangle) {
  last <- max(which(colSums(!is.na(triangle)) > 0))
  triangle[, seq_len(last), drop = FALSE]
}

