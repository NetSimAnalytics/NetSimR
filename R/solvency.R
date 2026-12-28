##############
#Discounted reserves, the risk adjustment and the Solvency II standard formula
##############

#' Discounted reserves from the chain ladder's payment pattern
#'
#' @description The future payments of a paid triangle, as the chain ladder projects
#'   them, by calendar period, discounted with a yield curve: the best estimate of the
#'   liability for incurred claims under IFRS 17, or of the claims provision under
#'   Solvency II (before expenses).
#'
#' @details Each origin's projected payments of each future development period fall
#'   in a future calendar period, the first being the one after the triangle's latest
#'   diagonal. A payment of calendar period \eqn{t} is taken to be made \code{timing}
#'   of the way through it, at \eqn{(t - 1 + \code{timing}) \times \code{period}} years,
#'   and discounted with the spot rate of that term, \eqn{(1 + r)^{-\textrm{term}}}. The
#'   claims of a tail factor beyond the triangle are paid over the periods after its last
#'   development period as the tail's curve falls, or as \code{tail_periods} says: see
#'   \code{\link{inflation_adjusted_chain_ladder}}.
#'
#'   By default each origin's reserve is the chain ladder's IBNR. Other reserves, such
#'   as the ultimates selected by Bornhuetter-Ferguson or Cape Cod less the latest
#'   claims, can be given in \code{reserves}: each is paid in the same proportions as
#'   the chain ladder pays that origin. An origin with no claims yet, whose chain ladder
#'   reserve is 0, pays its reserve in the proportions the development factors give an
#'   origin of its age; one that is fully developed pays it in the next period.
#'
#'   The spot rates of the yield curve are given for terms of 1, 2, 3, ... years; a
#'   term between two is interpolated linearly, one before the first takes the first
#'   rate and one beyond the last the last rate. One rate gives a flat curve.
#' @param x A triangle of cumulative paid claims, or its \code{\link{chain_ladder}}.
#' @param yield_curve The annual spot rates, as shares (0.03 for 3\%), for terms of 1,
#'   2, 3, ... years, or one rate for all terms.
#' @param period The length of a development period in years: 1 (the default) for an
#'   annual triangle, 0.25 for a quarterly one.
#' @param timing When the payments of a period are made, as a share of the period: 0.5
#'   (the default) for the middle, 0 for its start, 1 for its end.
#' @param tail_periods When the claims of a tail factor are paid: \code{NULL} (the default)
#'   for as its curve falls, a number of periods to pay them evenly over, or the share paid
#'   in each period. (To extrapolate a tail curve over another number of periods than
#'   \code{chain_ladder()}'s default, give \code{x} as a \code{chain_ladder()} result.)
#' @param reserves Each origin's reserve, in the order of the triangle's origins, or
#'   \code{NULL} (the default) for the chain ladder's IBNR.
#' @param ... Arguments of \code{\link{chain_ladder}} when \code{x} is a triangle,
#'   such as \code{tail}; they must be named.
#' @return An object of class \code{netsimr_discounted}, a list with:
#'   \item{by_origin}{a data frame with each origin's reserve (its IBNR: the
#'     undiscounted future payments), the reserve discounted, the discount and the
#'     mean term of its payments in years;}
#'   \item{cash_flows}{a data frame with a row per future calendar period: its payments,
#'     their term, the spot rate, the discount factor and their present value;}
#'   \item{total}{the reserve, the discounted reserve, the discount and the mean term.}
#' @seealso \code{\link{risk_adjustment}}, \code{\link{sii_premium_reserve_risk}} and
#'   \code{\link{chain_ladder}}; \code{\link{run_shiny_reserving_tool}}, an application
#'   for them.
#' @export
#' @examples
#' paid <- as_triangle(simulated_motor_claims, "accident_year", "development_year", "paid",
#'                     cumulative = FALSE)
#' # a rising yield curve: 3% at one year to 3.8% at five years and beyond
#' be <- discount_reserves(paid, yield_curve = c(0.030, 0.032, 0.034, 0.036, 0.038))
#' be$total
#' head(be$cash_flows)
# (the arguments after ... are matched only by their full names, so that chain_ladder()'s
# tail is not taken for tail_periods)
discount_reserves <- function(x, yield_curve = 0, ..., period = 1, timing = 0.5, tail_periods = NULL, reserves = NULL) {
  cl <- reserving_development(x, ...)
  if (!is.numeric(yield_curve) || length(yield_curve) == 0 || any(!is.finite(yield_curve)) || any(yield_curve <= -1)) {
    stop("yield_curve must be one or more spot rates above -1, as shares (0.03 for 3%).", call. = FALSE)
  }
  if (!is.numeric(period) || length(period) != 1 || !is.finite(period) || period <= 0) {
    stop("period must be the length of a development period in years, above 0.", call. = FALSE)
  }
  if (!is.numeric(timing) || length(timing) != 1 || !is.finite(timing) || timing < 0 || timing > 1) {
    stop("timing must be a share of a period, from 0 to 1.", call. = FALSE)
  }
  shares <- as.vector(reserving_tail_shares(cl, tail_periods, "tail_periods"))
  tail_periods <- length(shares)
  full <- cl$full_triangle
  n <- ncol(cl$triangle)
  m <- nrow(full)
  latest <- cl$latest_period
  # each origin's future payments by future calendar period: its development periods after
  # the latest, then the tail in the shares of the periods after. A payment of a period that has gone (of an
  # origin whose latest values are missing) is made in the next one, with those due then
  horizon <- n + tail_periods
  calendar <- reserving_calendar(latest, n)
  due <- pmax(outer(calendar$cell[, 1] - 1, seq_len(horizon), `+`) - calendar$newest, 1)
  pay <- function(i, k, amounts) as.vector(tapply(amounts, factor(due[i, k], seq_len(horizon)), sum, default = 0))
  payments <- matrix(0, m, horizon)
  for (i in seq_len(m)) {
    later <- if (latest[i] < n) (latest[i] + 1):n
    payments[i, ] <- pay(i, c(later, n + seq_len(tail_periods)),
                         c(full[i, later] - full[i, later - 1], (full[i, n + 1] - full[i, n]) * shares))
  }
  if (!is.null(reserves)) {
    if (!is.numeric(reserves) || length(reserves) != m || any(!is.finite(reserves))) {
      stop("reserves must be ", m, " finite numbers, one per origin.", call. = FALSE)
    }
    cancelling <- character(0)
    for (i in seq_len(m)) {
      own <- sum(payments[i, ])
      # (payments and recoveries that all but cancel say little of when a reserve is paid, and scaled to it would be many
      # times too large in both directions: the payments alone say it)
      if (own != 0 && reserves[i] != 0 && abs(own) < 0.1 * sum(abs(payments[i, ]))) {
        payments[i, ] <- pmax(payments[i, ], 0)
        own <- sum(payments[i, ])
        cancelling <- c(cancelling, rownames(cl$triangle)[i])
      }
      if (own == 0) {
        # no claims yet, so no payments projected: those of an origin of this age with claims of 1
        claims <- cl$cdf[latest[i]] / cl$cdf[latest[i]:n]
        payments[i, ] <- pay(i, (latest[i] + 1):horizon, c(diff(claims), (cl$cdf[latest[i]] - claims[length(claims)]) * shares))
        own <- sum(payments[i, ])
      }
      if (own != 0) {
        payments[i, ] <- payments[i, ] * reserves[i] / own
      } else {
        payments[i, ] <- c(reserves[i], rep(0, horizon - 1))
      }
    }
  }
  if (!is.null(reserves) && length(cancelling)) {
    warning("The payments and the recoveries that the chain ladder projects for ", paste(cancelling, collapse = ", "),
            " almost cancel: the reserve is taken to be paid as the payments alone are.", call. = FALSE)
  }
  used <- which(colSums(abs(payments)) > 0)
  last <- if (length(used)) max(used) else 1
  payments <- payments[, seq_len(last), drop = FALSE]
  term <- (seq_len(last) - 1 + timing) * period
  rate <- solvency_spot_rate(yield_curve, term)
  factor <- (1 + rate)^(-term)
  present <- sweep(payments, 2, factor, `*`)
  reserve <- rowSums(payments)
  discounted <- rowSums(present)
  mean_term <- ifelse(reserve != 0, as.vector(payments %*% term) / reserve, NA_real_)
  by_origin <- data.frame(origin = rownames(cl$triangle), reserve = reserve, discounted = discounted,
                          discount = reserve - discounted, mean_term = mean_term, stringsAsFactors = FALSE, row.names = NULL)
  cash_flows <- data.frame(period = seq_len(last), payments = colSums(payments), term = term, spot_rate = rate,
                           discount_factor = factor, present_value = colSums(present))
  total_reserve <- sum(reserve)
  structure(list(
    by_origin = by_origin, cash_flows = cash_flows,
    total = c(reserve = total_reserve, discounted = sum(discounted), discount = total_reserve - sum(discounted),
              mean_term = if (total_reserve != 0) sum(cash_flows$payments * term) / total_reserve else NA_real_),
    yield_curve = yield_curve, period = period, timing = timing, chain_ladder = cl, tail_payments = shares
  ), class = "netsimr_discounted")
}

# The spot rate of each term (in years) from the rates of terms 1, 2, 3, ... years, linear
# between them and flat before the first and beyond the last.
solvency_spot_rate <- function(curve, term) {
  if (length(curve) == 1) return(rep(curve, length(term)))
  stats::approx(seq_along(curve), curve, xout = pmax(term, 1), rule = 2)$y
}

#' @export
print.netsimr_discounted <- function(x, ...) {
  t <- x$total
  cat("Reserve ", format(round(t[["reserve"]]), big.mark = ",", scientific = FALSE), ", discounted ", format(round(t[["discounted"]]), big.mark = ",", scientific = FALSE),
      " (a discount of ", format(round(t[["discount"]]), big.mark = ","), ", mean term ", formatC(t[["mean_term"]], format = "f", digits = 2),
      " years)\n", sep = "")
  invisible(x)
}

#' Risk adjustment for non-financial risk
#'
#' @description The compensation for bearing the uncertainty of the claims, the risk
#'   adjustment of IFRS 17 or the risk margin of Solvency II, by one of two methods: a
#'   percentile of the distribution of the reserves, or the cost of the capital held
#'   until the claims are paid.
#'
#' @details The percentile method takes the bootstrap's total reserves: the risk
#'   adjustment is their \code{level} quantile less their mean, and the confidence
#'   level is \code{level}.
#'
#'   The cost of capital method projects the capital \code{capital} held now over the
#'   run-off of the reserves, in proportion to the reserve still to be paid at the start
#'   of each year, and charges \code{coc_rate} of it for each year, discounted to
#'   now, as the Solvency II risk margin is found. The capital does not go below 0, as it
#'   would where payments still to come are negative (recoveries):
#'   \deqn{RA = CoC \sum_{t \ge 0} \max(\lambda^t, f) \, SCR(t) \, (1 + r_{t+1})^{-(t+1)}}
#'   where \eqn{SCR(t)} is the capital at the start of year \eqn{t + 1}, held for the whole
#'   year also where the triangle's periods are shorter, and the taper
#'   \eqn{\lambda} with its floor \eqn{f} reduces the capital of later years. The
#'   \code{regime} sets the rate, taper and floor (\code{\link{cost_of_capital_regimes}}):
#'   Solvency II's 6\% without a taper until 29 January 2027, and 4.75\% with a taper of
#'   0.96 a year down to 50\% from 30 January 2027; Solvency UK's 4\%, with a taper of 0.9
#'   down to 25\% for long-term (life) business only. \code{coc_rate}, \code{taper} and
#'   \code{taper_floor} override the regime's values. With the bootstrap given too, the
#'   confidence level that IFRS 17 asks to disclose is the share of the simulated
#'   reserves at or below the mean plus the risk adjustment, all discounted.
#'
#'   The discounting of the reserves applies to the risk adjustment too: with a
#'   discounted best estimate (\code{\link{discount_reserves}}), the percentile risk
#'   adjustment is scaled by the ratio of the discounted to the undiscounted reserve.
#' @param method \code{"percentile"} or \code{"cost of capital"}.
#' @param boot The \code{\link{bootstrap_chain_ladder}} of the reserves: needed for the
#'   percentile method, and for the confidence level of the cost of capital method.
#' @param level The confidence level of the percentile method, such as 0.75: at least the
#'   confidence level of the mean reserve, where the risk adjustment is 0.
#' @param discounted The \code{\link{discount_reserves}} of the reserves: its payments
#'   give the run-off of the cost of capital method, its yield curve the discounting,
#'   and its ratio of discounted to undiscounted reserve scales the percentile method.
#'   Needed for the cost of capital method.
#' @param capital The capital held now for the reserves, such as their Solvency II
#'   reserve risk (\code{\link{sii_premium_reserve_risk}}) or the bootstrap's 99.5\%
#'   quantile less its mean. Needed for the cost of capital method.
#' @param coc_rate The cost of capital rate a year, or \code{NULL} (the default) for the
#'   regime's.
#' @param regime The regime of the cost of capital method, one of
#'   \code{cost_of_capital_regimes$regime}: \code{"solvency_ii"} (the default, 6\%, the
#'   rules until 29 January 2027), \code{"solvency_ii_2027"}, \code{"solvency_uk"}
#'   (general business) or \code{"solvency_uk_life"}.
#' @param taper,taper_floor The taper \eqn{\lambda} of the capital of each later year and
#'   its floor, or \code{NULL} (the default) for the regime's. A taper of 1 is none.
#' @return A list with the \code{method}, the \code{risk_adjustment}, the
#'   \code{confidence_level} (NA without the bootstrap for the cost of capital method),
#'   and for the cost of capital method the regime, rate, taper and floor, and
#'   \code{run_off}, the projected capital, its taper and its discounted cost by year (by
#'   development period where those are longer than a year), and \code{years}, whether by year.
#' @seealso \code{\link{discount_reserves}}, \code{\link{bootstrap_chain_ladder}}.
#' @export
#' @examples
#' paid <- as_triangle(simulated_motor_claims, "accident_year", "development_year", "paid",
#'                     cumulative = FALSE)
#' boot <- bootstrap_chain_ladder(paid, n = 2000, seed = 1)
#' be <- discount_reserves(paid, yield_curve = 0.03)
#' risk_adjustment("percentile", boot = boot, level = 0.75, discounted = be)$risk_adjustment
#' # the cost of 6% a year of the capital at 99.5%, over the run-off
#' capital <- boot$total[["p99.5"]] - boot$total[["ibnr"]]
#' ra <- risk_adjustment("cost of capital", boot = boot, discounted = be, capital = capital)
#' c(ra$risk_adjustment, ra$confidence_level)
#' # the Solvency II rules from 30 January 2027, and Solvency UK's
#' sapply(c("solvency_ii", "solvency_ii_2027", "solvency_uk"), function(r) {
#'   risk_adjustment("cost of capital", discounted = be, capital = capital,
#'                   regime = r)$risk_adjustment
#' })
risk_adjustment <- function(method = c("percentile", "cost of capital"), boot = NULL, level = 0.75, discounted = NULL,
                            capital = NULL, coc_rate = NULL, regime = "solvency_ii", taper = NULL, taper_floor = NULL) {
  method <- match.arg(method)
  if (!is.null(boot) && !inherits(boot, "netsimr_bootstrap") && (!is.list(boot) || is.null(boot$total_reserves))) {
    stop("boot must be a bootstrap_chain_ladder() result.", call. = FALSE)
  }
  if (!is.null(discounted) && !inherits(discounted, "netsimr_discounted")) {
    stop("discounted must be a discount_reserves() result.", call. = FALSE)
  }
  scale <- if (!is.null(discounted) && discounted$total[["reserve"]] != 0) {
    discounted$total[["discounted"]] / discounted$total[["reserve"]]
  } else 1
  if (method == "percentile") {
    if (is.null(boot)) stop("The percentile method needs the bootstrap of the reserves (boot).", call. = FALSE)
    check_probability(level, "level")
    totals <- boot$total_reserves
    ra <- (stats::quantile(totals, level, names = FALSE) - mean(totals)) * scale
    # a risk adjustment is not negative: below the confidence level of the mean the quantile
    # is under the mean
    if (ra < 0) {
      at_mean <- mean(totals <= mean(totals))
      stop("level ", format(100 * level), "% is below the confidence level of the mean reserve (", format(round(100 * at_mean, 1)),
           "%), so the risk adjustment would be negative: use a higher level.", call. = FALSE)
    }
    return(list(method = "Percentile", risk_adjustment = ra, confidence_level = level, scale = scale))
  }
  if (is.null(discounted)) stop("The cost of capital method needs the discounted reserves (discounted).", call. = FALSE)
  if (!is.numeric(capital) || length(capital) != 1 || !is.finite(capital) || capital < 0) {
    stop("capital must be the capital held now for the reserves, at least 0.", call. = FALSE)
  }
  if (!is.character(regime) || length(regime) != 1 || !(regime %in% cost_of_capital_regimes$regime)) {
    stop("regime must be one of ", paste0('"', cost_of_capital_regimes$regime, '"', collapse = ", "), ".", call. = FALSE)
  }
  preset <- cost_of_capital_regimes[cost_of_capital_regimes$regime == regime, ]
  if (is.null(coc_rate)) coc_rate <- preset$coc_rate
  if (is.null(taper)) taper <- preset$taper
  if (is.null(taper_floor)) taper_floor <- preset$taper_floor
  if (!is.numeric(coc_rate) || length(coc_rate) != 1 || !is.finite(coc_rate) || coc_rate < 0) {
    stop("coc_rate must be a rate of at least 0.", call. = FALSE)
  }
  if (!is.numeric(taper) || length(taper) != 1 || !is.finite(taper) || taper <= 0 || taper > 1) {
    stop("taper must be above 0 and at most 1 (1 for none).", call. = FALSE)
  }
  if (!is.numeric(taper_floor) || length(taper_floor) != 1 || !is.finite(taper_floor) || taper_floor < 0 || taper_floor > 1) {
    stop("taper_floor must be from 0 to 1.", call. = FALSE)
  }
  cf <- discounted$cash_flows
  total <- sum(cf$payments)
  # the reserve still to be paid at the start of each period, as a share of the reserve now (below 0
  # when the later payments are recoveries: no capital is held for those)
  # by year where the periods are shorter, as the rules have it: the capital at the start of a year is held through it
  step <- max(discounted$period, 1)
  years <- seq_len(ceiling(nrow(cf) * discounted$period / step - 1e-9)) * step
  paid <- vapply(years - step, function(t) sum(cf$payments[(cf$period - 1) * discounted$period < t - 1e-9]), numeric(1))
  outstanding <- if (total != 0) pmax((total - paid) / total, 0) else rep(0, length(years))
  factor <- (1 + solvency_spot_rate(discounted$yield_curve, years))^(-years)
  projected <- capital * outstanding
  # the taper of the capital of year t + 1, from t = 0 for the first year
  tapered <- pmax(taper^(years - step), taper_floor)
  cost <- coc_rate * projected * tapered * step * factor
  ra <- sum(cost)
  confidence <- if (!is.null(boot)) mean(boot$total_reserves * scale <= mean(boot$total_reserves) * scale + ra) else NA_real_
  list(method = "Cost of capital", risk_adjustment = ra, confidence_level = confidence, coc_rate = coc_rate,
       regime = regime, taper = taper, taper_floor = taper_floor,
       capital = capital, years = step == 1, run_off = data.frame(period = seq_along(years), capital = projected, taper = tapered,
                                               discount_factor = factor, cost = cost))
}

#' The Solvency II standard formula's non-life segments
#'
#' @description The twelve segments of the Solvency II standard formula for non-life
#'   premium and reserve risk, with the standard deviations of their premium (gross)
#'   and reserve risk, as Annex II of Commission Delegated Regulation (EU) 2015/35 sets
#'   them after its amendment by Delegated Regulation (EU) 2019/981; and the correlations
#'   between the segments, Annex IV.
#' @format \code{sii_nonlife_segments}: a data frame with 12 rows and 4 columns: the
#'   segment's number, its name, and the standard deviations of premium risk and of
#'   reserve risk, as shares. \code{sii_nonlife_correlation}: the 12 by 12 matrix of
#'   correlations between the segments.
#' @source Commission Delegated Regulation (EU) 2015/35, Annexes II and IV, as amended by
#'   Commission Delegated Regulation (EU) 2019/981.
#' @seealso \code{\link{sii_premium_reserve_risk}}.
#' @name sii_nonlife_segments
#' @export
sii_nonlife_segments <- data.frame(
  segment = 1:12,
  name = c("Motor vehicle liability", "Other motor", "Marine, aviation and transport", "Fire and other damage to property",
           "General liability", "Credit and suretyship", "Legal expenses", "Assistance", "Miscellaneous financial loss",
           "Non-proportional casualty reinsurance", "Non-proportional marine, aviation and transport reinsurance",
           "Non-proportional property reinsurance"),
  premium_sd = c(0.10, 0.08, 0.15, 0.08, 0.14, 0.19, 0.083, 0.064, 0.13, 0.17, 0.17, 0.17),
  reserve_sd = c(0.09, 0.08, 0.11, 0.10, 0.11, 0.172, 0.055, 0.22, 0.20, 0.20, 0.20, 0.20),
  stringsAsFactors = FALSE
)

#' @rdname sii_nonlife_segments
#' @export
sii_nonlife_correlation <- matrix(c(
  1, 0.5, 0.5, 0.25, 0.5, 0.25, 0.5, 0.25, 0.5, 0.25, 0.25, 0.25,
  0.5, 1, 0.25, 0.25, 0.25, 0.25, 0.5, 0.5, 0.5, 0.25, 0.25, 0.25,
  0.5, 0.25, 1, 0.25, 0.25, 0.25, 0.25, 0.5, 0.5, 0.25, 0.5, 0.25,
  0.25, 0.25, 0.25, 1, 0.25, 0.25, 0.25, 0.5, 0.5, 0.25, 0.5, 0.5,
  0.5, 0.25, 0.25, 0.25, 1, 0.5, 0.5, 0.25, 0.5, 0.5, 0.25, 0.25,
  0.25, 0.25, 0.25, 0.25, 0.5, 1, 0.5, 0.25, 0.5, 0.5, 0.25, 0.25,
  0.5, 0.5, 0.25, 0.25, 0.5, 0.5, 1, 0.25, 0.5, 0.5, 0.25, 0.25,
  0.25, 0.5, 0.5, 0.5, 0.25, 0.25, 0.25, 1, 0.5, 0.25, 0.25, 0.5,
  0.5, 0.5, 0.5, 0.5, 0.5, 0.5, 0.5, 0.5, 1, 0.25, 0.5, 0.25,
  0.25, 0.25, 0.25, 0.25, 0.5, 0.5, 0.5, 0.25, 0.25, 1, 0.25, 0.25,
  0.25, 0.25, 0.5, 0.5, 0.25, 0.25, 0.25, 0.25, 0.5, 0.25, 1, 0.25,
  0.25, 0.25, 0.25, 0.5, 0.25, 0.25, 0.25, 0.5, 0.25, 0.25, 0.25, 1
), 12, 12, byrow = TRUE, dimnames = list(1:12, 1:12))

#' Cost of capital regimes
#'
#' @description The cost of capital rate, and the taper of the capital of later years,
#'   of the Solvency II and Solvency UK risk margins: the presets of
#'   \code{\link{risk_adjustment}}'s cost of capital method.
#' @format A data frame with 4 rows and 6 columns: \code{regime}, its name in
#'   \code{risk_adjustment()}; \code{label}; \code{coc_rate}, the cost of capital rate a
#'   year; \code{taper}, the factor \eqn{\lambda} by which each later year's capital is
#'   reduced (1 for none); \code{taper_floor}, the floor of \eqn{\lambda^t} (0 for none); and
#'   \code{from}, the date the rules apply from.
#' @details The risk margin is
#'   \eqn{CoC \sum_{t \ge 0} \max(\lambda^t, f) \, SCR(t) / (1 + r_{t+1})^{t+1}}.
#'   \itemize{
#'     \item Solvency II until 29 January 2027: 6\%, no taper (Delegated Regulation (EU)
#'       2015/35, Articles 37 and 39).
#'     \item Solvency II from 30 January 2027: 4.75\%, \eqn{\max(0.96^t, 50\%)} (Directive
#'       (EU) 2025/2, and Commission Delegated Regulation (EU) 2026/269 amending
#'       Articles 37 and 39).
#'     \item Solvency UK from 31 December 2023: 4\%; a taper of 0.9 with a floor of 25\% for
#'       long-term insurance obligations, none (1) for general insurance (the Insurance
#'       and Reinsurance Undertakings (Prudential Requirements) (Risk Margin) Regulations
#'       2023, SI 2023/1347).
#'   }
#' @source The texts above.
#' @seealso \code{\link{risk_adjustment}}.
#' @examples
#' cost_of_capital_regimes
#' # the taper of each year's capital from 2027
#' pmax(0.96^(0:20), 0.5)
#' @export
cost_of_capital_regimes <- data.frame(
  regime = c("solvency_ii", "solvency_ii_2027", "solvency_uk", "solvency_uk_life"),
  label = c("Solvency II until 29 January 2027", "Solvency II from 30 January 2027", "Solvency UK, general business",
            "Solvency UK, long-term business"),
  coc_rate = c(0.06, 0.0475, 0.04, 0.04),
  taper = c(1, 0.96, 1, 0.9),
  taper_floor = c(0, 0.5, 0, 0.25),
  from = as.Date(c("2016-01-01", "2027-01-30", "2023-12-31", "2023-12-31")),
  stringsAsFactors = FALSE
)

#' Solvency II standard formula: non-life premium and reserve risk
#'
#' @description The capital requirement for non-life premium and reserve risk of the
#'   Solvency II standard formula (Articles 115 to 117 of Commission Delegated
#'   Regulation (EU) 2015/35), from the volume measures of each segment.
#'
#' @details The standard deviation of a segment combines those of its premium and
#'   reserve risk with a correlation of 50\%:
#'   \deqn{\sigma_s = \frac{\sqrt{(\sigma_{p,s} V_{p,s})^2 + \sigma_{p,s} \sigma_{r,s}
#'   V_{p,s} V_{r,s} + (\sigma_{r,s} V_{r,s})^2}}{V_{p,s} + V_{r,s}},}
#'   and its volume is \eqn{V_s = (V_{p,s} + V_{r,s}) (0.75 + 0.25 DIV_s)}, with
#'   \eqn{DIV_s} its geographical diversification (1 for business in a single region).
#'   The segments are joined with the correlations \eqn{CorrS} of Annex IV:
#'   \eqn{\sigma = \sqrt{\sum_{s,t} CorrS_{s,t} \sigma_s V_s \sigma_t V_t} / V}, with
#'   \eqn{V = \sum_s V_s}, and the capital requirement is \eqn{3 \sigma V}.
#'
#'   The premium volume of a segment is, under Article 116, the larger of the earned
#'   premium of the next year and of the last year, plus the expected premiums of
#'   existing and future contracts beyond the next year; the reserve volume is its best
#'   estimate of the claims provision, net of reinsurance. They are given here; the
#'   function does not derive them. The adjustment for non-proportional reinsurance (80\%
#'   of the premium standard deviation of segments 1, 4 and 5, Article 117(3)) is applied
#'   to the segments asked for, where the undertaking's reinsurance qualifies.
#' @param volumes A data frame with a row per segment the undertaking writes: its
#'   \code{segment} (the number, 1 to 12, of \code{\link{sii_nonlife_segments}}), its
#'   \code{premium} and \code{reserve} volume measures, and optionally its geographical
#'   \code{diversification} (1 when not given): from 1/18 to 1, and 1 for segments 6,
#'   10, 11 and 12 and for a segment with undertaking-specific standard deviations
#'   (Annex III).
#' @param np_adjustment The segments whose premium standard deviation takes the 80\%
#'   adjustment for non-proportional reinsurance: \code{NULL} (the default) for none, or
#'   some of 1, 4 and 5.
#' @param premium_sd,reserve_sd Undertaking-specific standard deviations replacing the
#'   standard ones, named by segment number (such as \code{c("4" = 0.06)}), or
#'   \code{NULL}.
#' @return A list with \code{by_segment}, a data frame with each segment's volumes, its
#'   standard deviations, its volume measure, its capital on its own (\eqn{3
#'   \sigma_s V_s}), its geographical diversification and whether the premium standard
#'   deviation has the non-proportional adjustment; \code{total}, the volume measure, the standard deviation, the
#'   capital requirement, the sum of the segments' capital and the diversification
#'   between them; and \code{reserve_risk} and \code{premium_risk}, the capital of each
#'   risk alone (the same formula with the other volume set to zero).
#' @references Commission Delegated Regulation (EU) 2015/35, Articles 115 to 117 and
#'   Annexes II and IV, as amended by Commission Delegated Regulation (EU) 2019/981.
#' @seealso \code{\link{sii_nonlife_segments}}, \code{\link{risk_adjustment}}.
#' @export
#' @examples
#' volumes <- data.frame(segment = c(1, 2, 4), premium = c(40e6, 25e6, 30e6),
#'                       reserve = c(60e6, 10e6, 20e6))
#' sii <- sii_premium_reserve_risk(volumes)
#' sii$total
#' sii$by_segment[, c("name", "sd", "volume", "capital")]
sii_premium_reserve_risk <- function(volumes, np_adjustment = NULL, premium_sd = NULL, reserve_sd = NULL) {
  if (!is.data.frame(volumes) || !all(c("segment", "premium", "reserve") %in% names(volumes))) {
    stop("volumes must be a data frame with the columns segment, premium and reserve.", call. = FALSE)
  }
  seg <- volumes$segment
  if (!is.numeric(seg) || any(!seg %in% 1:12) || anyDuplicated(seg)) {
    stop("Each segment must be a number from 1 to 12, given once.", call. = FALSE)
  }
  vp <- volumes$premium
  vr <- volumes$reserve
  if (!is.numeric(vp) || !is.numeric(vr) || any(!is.finite(c(vp, vr))) || any(c(vp, vr) < 0)) {
    stop("The premium and reserve volumes must be amounts of at least 0.", call. = FALSE)
  }
  div <- or_default(volumes[["diversification"]], rep(1, length(seg)))
  # (a Herfindahl index over the 18 regions of Annex III, so at least 1/18)
  if (!is.numeric(div) || any(!is.finite(div)) || any(div < 1 / 18 - 1e-12 | div > 1)) {
    stop("The geographical diversification must be from 1/18 (0.0556) to 1.", call. = FALSE)
  }
  if (any(div < 1 & seg %in% c(6, 10, 11, 12))) {
    stop("Segments 6, 10, 11 and 12 have no geographical diversification (Annex III): set it to 1 for segment ",
         paste(seg[div < 1 & seg %in% c(6, 10, 11, 12)], collapse = ", "), ".", call. = FALSE)
  }
  if (!is.null(np_adjustment) && !all(np_adjustment %in% c(1, 4, 5))) {
    stop("The adjustment for non-proportional reinsurance applies to segments 1, 4 and 5 only.", call. = FALSE)
  }
  standard <- sii_nonlife_segments[match(seg, sii_nonlife_segments$segment), ]
  sd_of <- function(given, column) {
    out <- standard[[column]]
    if (!is.null(given)) {
      if (!is.numeric(given) || any(!is.finite(given)) || any(given <= 0)) {
        stop("Undertaking-specific standard deviations must be numbers above 0.", call. = FALSE)
      }
      at <- match(names(given), as.character(seg))
      if (is.null(names(given)) || anyNA(at) || anyDuplicated(at)) {
        stop("Undertaking-specific standard deviations must be named by a segment in volumes, once each, ",
             "such as c(\"4\" = 0.06).", call. = FALSE)
      }
      out[at] <- given
    }
    out
  }
  specific <- seg[as.character(seg) %in% c(names(premium_sd), names(reserve_sd))]
  if (any(div[seg %in% specific] < 1)) {
    stop("A segment with undertaking-specific standard deviations has no geographical diversification (Annex III): ",
         "set it to 1 for segment ", paste(seg[seg %in% specific & div < 1], collapse = ", "), ".", call. = FALSE)
  }
  sp <- sd_of(premium_sd, "premium_sd") * ifelse(seg %in% np_adjustment, 0.8, 1)
  sr <- sd_of(reserve_sd, "reserve_sd")
  # the capital of the given volumes, and the details by segment
  compute <- function(vp, vr) {
    gross <- vp + vr
    sd <- ifelse(gross > 0, sqrt((sp * vp)^2 + sp * sr * vp * vr + (sr * vr)^2) / gross, 0)
    v <- gross * (0.75 + 0.25 * div)
    corr <- sii_nonlife_correlation[seg, seg, drop = FALSE]
    sv <- sd * v
    total_v <- sum(v)
    combined <- sqrt(as.numeric(t(sv) %*% corr %*% sv))
    list(sd = sd, v = v, sigma = if (total_v > 0) combined / total_v else 0, volume = total_v, capital = 3 * combined)
  }
  both <- compute(vp, vr)
  by_segment <- data.frame(segment = seg, name = standard$name, premium = vp, reserve = vr, premium_sd = sp, reserve_sd = sr,
                           sd = both$sd, volume = both$v, capital = 3 * both$sd * both$v,
                           geographical_diversification = div, np_adjustment = seg %in% np_adjustment, stringsAsFactors = FALSE,
                           row.names = NULL)
  standalone <- sum(by_segment$capital)
  list(
    by_segment = by_segment,
    total = c(volume = both$volume, sd = both$sigma, capital = both$capital, standalone = standalone,
              diversification = max(standalone - both$capital, 0)),
    premium_risk = compute(vp, 0 * vr)$capital,
    reserve_risk = compute(0 * vp, vr)$capital
  )
}
