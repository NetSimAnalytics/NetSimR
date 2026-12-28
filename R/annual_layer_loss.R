##############
#A layer's annual terms on a Pareto or an exposure rate
##############

#' The annual terms of a layer on its Pareto or exposure rating
#'
#' @description The Pareto and the exposure rates are the expected loss of a layer before its annual
#'   aggregate deductible and the limit of its reinstatements. This works out the distribution of the
#'   layer's losses in a year from such a rating, and the rate after those terms.
#' @param rating The result of \code{\link{pareto_rating}}, \code{\link{property_exposure_rating}} or
#'   \code{\link{casualty_exposure_rating}}.
#' @param aggregate_deductible,aggregate_limit The annual aggregate deductible and limit of the layer's
#'   losses, as in \code{\link{burning_cost}}: the aggregate limit is often the limit times one plus the
#'   number of reinstatements.
#' @param rating_premium The subject premium of the year rated, which sets how many losses to expect. By
#'   default that of the Pareto rating, or the premium of the risk profile.
#' @return An object of class \code{netsimr_annual_layer}, a list with the \code{rate} and the
#'   \code{expected_loss} after the annual terms; \code{rate_before} and \code{expected_loss_before};
#'   \code{expected_count}, the losses that reach the layer in a year; \code{p_zero}, the probability of a
#'   year without a loss to pay; \code{reinstated}, the expected reinstated cover as a share of the limit,
#'   for the \code{used} of \code{\link{technical_premium}}; \code{distribution}, a data frame of the
#'   year's loss before the annual terms and its probabilities; and the terms.
#' @details The losses are taken to come one by one at a constant rate (a Poisson number a year). The
#'   Pareto rating gives their number and sizes as they are. An exposure rating gives them too: the
#'   expected loss of a band with sum insured \eqn{M} and exposure curve \eqn{G} comes from losses that
#'   pass an amount \eqn{y} at the rate of \eqn{E \, G'(y / M) / M} a year, for \eqn{E} the band's expected
#'   loss, and those of a policy limit \eqn{P} at \eqn{E \, S(y) / LEV(P)}, for \eqn{S} the probability
#'   that a claim is above \eqn{y}. The distribution of the year's total follows by the fast Fourier
#'   transform, as in \code{\link{aggregate_distribution}}.
#'
#'   Losses that come together, such as those of one event or in bad years, make the total vary more
#'   than this, so that more of it is above an annual limit.
#' @family reinsurance pricing functions
#' @seealso \code{\link{burning_cost}}, which applies the annual terms to each past year.
#' @export
#' @examples
#' rating <- property_exposure_rating(xl_property_profile, deductible = 1e6, limit = 4e6,
#'                                    curve = "Y3", loss_ratio = 0.55)
#' # one reinstatement, and an annual aggregate deductible of 2m
#' annual_layer_loss(rating, aggregate_deductible = 2e6, aggregate_limit = 8e6)
annual_layer_loss <- function(rating, aggregate_deductible = 0, aggregate_limit = Inf, rating_premium = NULL) {
  if (!inherits(rating, c("netsimr_pareto_rating", "netsimr_exposure_rating"))) {
    stop("rating must be the result of pareto_rating(), property_exposure_rating() or casualty_exposure_rating().", call. = FALSE)
  }
  pricing_check_number(aggregate_deductible, "aggregate_deductible", min = 0)
  pricing_check_number(aggregate_limit, "aggregate_limit", min = 0, strict_min = TRUE, allow_inf = TRUE)
  pareto <- inherits(rating, "netsimr_pareto_rating")
  if (is.null(rating_premium)) rating_premium <- if (pareto) rating$rating_premium else rating$subject_premium
  if (!is.finite(rating_premium)) stop("Give rating_premium, the subject premium of the year rated.", call. = FALSE)
  pricing_check_number(rating_premium, "rating_premium", min = 0, strict_min = TRUE)
  before <- rating$rate * rating_premium
  if (!is.finite(before)) stop("The layer's expected loss is not finite: give it a limit.", call. = FALSE)
  losses <- if (pareto) annual_pareto_losses(rating, rating_premium) else annual_exposure_losses(rating, rating_premium)
  count <- losses$above(0)
  if (!is.finite(count)) stop("The curve has no number of losses at a deductible of 0: give the layer one.", call. = FALSE)
  terms <- function(x) pmin(pmax(x - aggregate_deductible, 0), aggregate_limit)
  if (before <= 0 || count <= 0) {
    year <- data.frame(amount = 0, probability = 1)
  } else if (count > aggregate_most_claims) {
    # (of so many losses the total is a Normal, on points across it)
    second <- aggregate_partial_mean(function(y) 2 * y * losses$above(y), if (is.finite(losses$top)) losses$top else aggregate_far(losses$above, 1e-6), 20000)
    x <- pmax(before + sqrt(second) * seq(-8, 8, length.out = 4001), 0)
    p <- stats::dnorm(seq(-8, 8, length.out = 4001))
    year <- data.frame(amount = x, probability = p / sum(p))
  } else {
    year <- aggregate_total("Poisson", count, function(y) losses$above(y) / count, limit = losses$top)$distribution
  }
  # (the grid's own mean is a little off the rating's: its amounts are scaled to it)
  mean_of <- function(x) sum(x * year$probability)
  if (before > 0) year$amount <- year$amount * before / mean_of(year$amount)
  after <- mean_of(terms(year$amount))
  finite <- is.finite(rating$limit)
  reinstated <- if (!finite) 0 else if (is.finite(aggregate_limit)) mean_of(pmin(terms(year$amount), max(aggregate_limit - rating$limit, 0))) / rating$limit else after / rating$limit
  structure(list(rate = after / rating_premium, expected_loss = after, rate_before = rating$rate, expected_loss_before = before,
                 expected_count = count, p_zero = sum(year$probability[year$amount <= aggregate_deductible]), reinstated = reinstated,
                 distribution = year, deductible = rating$deductible, limit = rating$limit, aggregate_deductible = aggregate_deductible,
                 aggregate_limit = aggregate_limit, rating_premium = rating_premium), class = "netsimr_annual_layer")
}

# How many losses a year pass each amount into the layer, `above`, and the most one pays, `top`
annual_pareto_losses <- function(rating, premium) {
  count <- rating$frequency * premium
  n <- if (isTRUE(rating$estimated)) rating$n
  list(top = rating$limit, above = function(y) count * pareto_share_above(rating$deductible + y, rating$threshold, rating$alpha, n))
}

annual_exposure_losses <- function(rating, premium) {
  bands <- rating$bands
  loss <- bands$expected_loss * premium / rating$subject_premium
  property <- identical(rating$type, "property")
  size <- if (property) bands$sum_insured else bands$policy_limit
  top <- min(rating$limit, max(size) - rating$deductible)
  if (top <= 0) return(list(top = 1, above = function(y) 0 * y))
  # (bands of the same size are one)
  by_size <- rowsum(loss, size, reorder = TRUE)
  loss <- as.numeric(by_size)
  size <- sort(unique(size))
  if (!property) {
    sev <- pricing_lev(rating$severity$id, unname(rating$severity$params), rating$severity$tails$threshold, rating$severity$tails$alpha)
    # the rate of claims of the policies whose limit is above each amount
    rate <- rev(cumsum(rev(loss / sev$fn(size))))
    slope <- if (is.null(sev$survival)) function(x) riebesell_slope(x, sev$params[[1]]) else sev$survival
    return(list(top = top, above = function(y) {
      x <- rating$deductible + y
      slope(x) * c(rate, 0)[findInterval(x, size) + 1]
    }))
  }
  above <- function(y) {
    out <- numeric(length(y))
    for (i in seq_along(size)) {
      x <- (rating$deductible + y) / size[i]
      inside <- x < 1
      out[inside] <- out[inside] + loss[i] / size[i] * mbbefd_slope(x[inside], rating$curve$b, rating$curve$g)
    }
    out
  }
  # (a profile of many policies is added up once, on points across the layer, as the grid asks for many)
  if (length(size) > 30) above <- stats::approxfun(top * seq(0, 1, length.out = 5001), above(top * seq(0, 1, length.out = 5001)), rule = 2)
  list(top = top, above = above)
}

# The slope of the MBBEFD exposure curve: the probability that a loss is above x of the sum insured, over
# the mean loss as a share of it
mbbefd_slope <- function(x, b, g) {
  if (g == 1 || b == 0) return(rep(1, length(x)))
  if (abs(b - 1) < 1e-10) return((g - 1) / ((1 + (g - 1) * x) * log(g)))
  if (abs(b * g - 1) < 1e-10) return(-log(b) * b^x / (1 - b))
  top <- (1 - g * b) * b^x
  top * log(b) / (((g - 1) * b + top) * log(g * b))
}

#' @export
print.netsimr_annual_layer <- function(x, ...) {
  cat("Annual terms of ", format(x$limit, big.mark = ",", scientific = FALSE), " xs ", format(x$deductible, big.mark = ",", scientific = FALSE), "\n", sep = "")
  cat("  Aggregate deductible: ", format(x$aggregate_deductible, big.mark = ",", scientific = FALSE), "\n", sep = "")
  cat("  Aggregate limit:      ", if (is.finite(x$aggregate_limit)) format(x$aggregate_limit, big.mark = ",", scientific = FALSE) else "none", "\n", sep = "")
  cat("  Losses to the layer:  ", formatC(x$expected_count, format = "f", digits = 2), " a year\n", sep = "")
  cat("  Expected layer loss:  ", print_amount(x$expected_loss), " (", print_amount(x$expected_loss_before), " before the annual terms)\n", sep = "")
  cat("  Rate:                 ", formatC(100 * x$rate, format = "f", digits = 3), "% of subject premium\n", sep = "")
  invisible(x)
}
