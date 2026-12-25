##############
#The confidence level of a risk adjustment over one year and until ultimate
##############

#' The confidence level of a risk adjustment over one year and until ultimate
#'
#' @description A risk adjustment has two confidence levels, by the time over which the
#'   claims may move: until they are all paid, the level IFRS 17 is usually read on, and
#'   over the next year, the view of Solvency II capital. The same amount covers more of a
#'   year's movement than of the whole run-off's, so a level without its horizon says
#'   little; this gives both side by side.
#'
#' @details The ultimate level comes from the simulated reserves of \code{boot}, as in
#'   \code{\link{risk_adjustment}}, and from a distribution with Mack's standard error; the
#'   one-year level from a distribution with the standard error of the one-year claims
#'   development result of Merz and Wuthrich. The distributions have the mean of the chain
#'   ladder's reserve; compare the two levels that use the same distribution, as the
#'   bootstrap has another standard error. Discounting scales the reserve and its errors
#'   by the ratio of the discounted to the undiscounted reserve.
#'
#'   The one-year error is over the triangle's next development period. When that is shorter
#'   than a year, the row is named after the period, and its confidence level is higher than
#'   a one-year one: use a yearly triangle for that. The length of a period is the
#'   \code{period} of \code{discounted}. Without \code{discounted} it is read from the names of
#'   the origins when these plainly are months, quarters or half-years (\code{"2024-01"},
#'   \code{"Jan 2024"}, \code{"2024 Q1"}, \code{"2024 H1"}), and years developed by quarter are known
#'   by their shape; otherwise a period is taken to be a year.
#' @param risk_adjustment The risk adjustment: a \code{\link{risk_adjustment}} result, or
#'   its amount.
#' @param one_year The \code{\link{merz_wuthrich}} result of the triangle, or the triangle.
#' @param boot The \code{\link{bootstrap_chain_ladder}} of the reserves, or \code{NULL}.
#' @param discounted The \code{\link{discount_reserves}} of the reserves when the risk
#'   adjustment is of discounted reserves, or \code{NULL}.
#' @param distribution The distribution of the reserve around its mean: \code{"lognormal"}
#'   (the default) or \code{"normal"}.
#' @param levels The confidence levels to give the risk adjustment of, on each horizon.
#' @return A list of class \code{netsimr_risk_horizons}: \code{risk_adjustment};
#'   \code{horizons}, a data frame with a row for each horizon and basis: its standard
#'   error, coefficient of variation and the confidence level of the risk adjustment; and
#'   \code{levels}, the risk adjustment that each of \code{levels} needs, a column for each
#'   row of \code{horizons}.
#' @seealso \code{\link{risk_adjustment}}, \code{\link{merz_wuthrich}}.
#' @export
#' @examples
#' boot <- bootstrap_chain_ladder(taylor_ashe_triangle, n = 1000, seed = 1)
#' ra <- risk_adjustment("percentile", boot = boot, level = 0.75)
#' risk_adjustment_horizons(ra, taylor_ashe_triangle, boot = boot)
risk_adjustment_horizons <- function(risk_adjustment, one_year, boot = NULL, discounted = NULL, distribution = c("lognormal", "normal"),
                                     levels = c(0.6, 0.75, 0.9, 0.995)) {
  distribution <- match.arg(distribution)
  amount <- if (is.list(risk_adjustment)) risk_adjustment$risk_adjustment else risk_adjustment
  if (!is.numeric(amount) || length(amount) != 1 || !is.finite(amount)) {
    stop("risk_adjustment must be a risk_adjustment() result, or its amount.", call. = FALSE)
  }
  if (!is.list(one_year)) one_year <- merz_wuthrich(one_year)
  if (is.null(one_year$total) || !all(c("ibnr", "one_year_se", "mack_se") %in% names(one_year$total))) {
    stop("one_year must be a merz_wuthrich() result, or a triangle.", call. = FALSE)
  }
  if (!is.null(boot) && !inherits(boot, "netsimr_bootstrap")) stop("boot must be a bootstrap_chain_ladder() result.", call. = FALSE)
  if (!is.null(discounted) && !inherits(discounted, "netsimr_discounted")) stop("discounted must be a discount_reserves() result.", call. = FALSE)
  if (!is.numeric(levels) || !length(levels) || any(!is.finite(levels)) || any(levels <= 0 | levels >= 1)) {
    stop("levels must be probabilities between 0 and 1.", call. = FALSE)
  }
  if (anyNA(one_year$total[c("ibnr", "one_year_se", "mack_se")])) {
    stop("The confidence levels need standard errors, which the chain ladder does not have for this triangle: ",
         "see the origins without one in merz_wuthrich().", call. = FALSE)
  }
  scale <- if (!is.null(discounted) && discounted$total[["reserve"]] != 0) discounted$total[["discounted"]] / discounted$total[["reserve"]] else 1
  mean <- one_year$total[["ibnr"]] * scale
  if (distribution == "lognormal" && mean <= 0) {
    stop("The lognormal distribution needs a reserve above 0: use distribution = \"normal\".", call. = FALSE)
  }
  one <- function(horizon, se) {
    se <- se * scale
    sdlog <- sqrt(log1p((se / mean)^2))
    probability <- if (se <= 0) as.numeric(amount >= 0) else if (distribution == "normal") stats::pnorm(amount / se) else
      if (mean + amount <= 0) 0 else stats::pnorm((log((mean + amount) / mean) + sdlog^2 / 2) / sdlog)
    needed <- if (distribution == "normal") se * stats::qnorm(levels) else mean * (exp(sdlog * stats::qnorm(levels) - sdlog^2 / 2) - 1)
    list(row = data.frame(horizon = horizon, basis = distribution, se = se, cv = if (mean != 0) se / mean else NA_real_, confidence_level = probability,
                          stringsAsFactors = FALSE), needed = needed)
  }
  parts <- list(one_year = one(next_period_name(one_year, discounted), one_year$total[["one_year_se"]]), ultimate = one("Until ultimate", one_year$total[["mack_se"]]))
  if (!is.null(boot)) {
    totals <- boot$total_reserves * scale
    parts$bootstrap <- list(row = data.frame(horizon = "Until ultimate", basis = "bootstrap", se = stats::sd(totals), cv = stats::sd(totals) / base::mean(totals),
                                             confidence_level = base::mean(totals <= base::mean(totals) + amount), stringsAsFactors = FALSE),
                            needed = stats::quantile(totals, levels, names = FALSE) - base::mean(totals))
  }
  horizons <- do.call(rbind, lapply(parts, `[[`, "row"))
  rownames(horizons) <- NULL
  structure(list(risk_adjustment = amount, reserve = mean, horizons = horizons, levels = data.frame(level = levels, lapply(parts, `[[`, "needed")),
                 distribution = distribution), class = "netsimr_risk_horizons")
}

# What the next development period of a merz_wuthrich() result is: a year, unless the discounting's
# period, the names of the origins or origins of several development periods say that it is shorter
next_period_name <- function(one_year, discounted = NULL) {
  period <- if (!is.null(discounted)) discounted$period else {
    triangle <- one_year$chain_ladder$triangle
    or_default(if (!is.null(triangle)) reserving_label_period(triangle), 1)
  }
  if (period < 1) {
    return(switch(as.character(round(12 * period)), `6` = "Next half-year", `3` = "Next quarter", `1` = "Next month", "Next development period"))
  }
  triangle <- one_year$chain_ladder$triangle
  step <- if (is.null(triangle)) 1 else reserving_origin_step(rowSums(!is.na(triangle)), ncol(triangle))
  if (step > 1) "Next development period" else "One year"
}

# The name of a figure of that period: "One-year standard error", "Next quarter's standard error"
next_period_label <- function(name, figure) paste0(if (name == "One year") "One-year" else paste0(name, "'s"), " ", figure)

#' @export
#' @keywords internal
print.netsimr_risk_horizons <- function(x, ...) {
  cat("A risk adjustment of", print_amount(x$risk_adjustment), "on a reserve of", print_amount(x$reserve), "\n\n")
  h <- x$horizons
  print(data.frame(Horizon = h$horizon, Basis = h$basis, `Standard error` = print_amount(h$se), `Confidence level` = paste0(format(round(100 * h$confidence_level, 1), nsmall = 1), "%"),
                   check.names = FALSE), row.names = FALSE)
  invisible(x)
}
