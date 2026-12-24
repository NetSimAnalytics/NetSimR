##############
#The distribution of a period's total claims without simulation
##############

#' The distribution of the total claims of a year, without simulation
#'
#' @description Works out the distribution of a year's total claims, or of what a layer of
#'   reinsurance pays in a year, from the claim count and claim size distributions, by the
#'   fast Fourier transform. The percentiles do not move with a seed, so a rare layer's
#'   1 in 200 year is a figure rather than a draw, and a simulation can be checked against it.
#'
#' @details Each claim's size, after the each-and-every-loss layer, is put on a grid of
#'   \code{points} equal steps so that its mean is kept exactly (the claims between two
#'   points are shared between them). The transform of the total is the probability
#'   generating function of the claim count at the transform of the claim size.
#'
#'   With a \code{limit}, a claim costs at most that, and the grid is as long as the most
#'   that so many claims can reach. Without one it has to stop somewhere: at \code{upper}, or
#'   at an amount that one claim of the year passes with a probability of about one in a
#'   million, and larger claims are counted at the end of the grid. The result says how far
#'   its mean is from the exact mean (\code{check}), which can be infinite for a heavy tail;
#'   more \code{points}, or a smaller
#'   \code{upper}, make the steps finer. More than 50,000 claims a year in the layer are
#'   refused, as the steps would be too coarse for them.
#' @param frequency,frequency_params,severity,severity_params,pareto_thresholds,pareto_alphas,severity_cap
#'   The claim count and claim size, as for \code{\link{simulate_claims}}. The Normal
#'   distribution, whose claims can be negative, is not offered.
#' @param deductible,limit The each-and-every-loss layer: each claim pays
#'   \eqn{\min(\max(x - deductible, 0), limit)}. By default the whole claim.
#' @param reinstatements The number of reinstatements of the layer, so that it pays at most
#'   \code{(reinstatements + 1) * limit} in a year, or \code{Inf} (the default).
#' @param aggregate_deductible The annual aggregate deductible, taken from the year's total
#'   before the reinstatement limit.
#' @param points The number of points of the grid, rounded up to a power of 2.
#' @param upper The largest total on the grid, or \code{NULL} (the default) to choose it.
#' @return An object of class \code{netsimr_aggregate}: a list with \code{distribution}, a
#'   data frame of the amounts and the probability of each; \code{mean}, \code{sd} and
#'   \code{p_zero}, the probability of a year without a loss; \code{check}, the mean on the
#'   grid before the annual terms, the exact mean and the step; and the settings. Its
#'   \code{\link[=quantile.netsimr_aggregate]{quantile}} method gives percentiles.
#' @seealso \code{\link{aggregate_tvar}} for the tail value at risk,
#'   \code{\link{simulate_claims}} for the simulation.
#' @export
#' @examples
#' layer <- aggregate_distribution("Poisson", 3, "LogNormal", c(8, 1.5), deductible = 20000,
#'                                 limit = 50000, reinstatements = 2)
#' layer
#' quantile(layer, c(0.9, 0.99, 0.995))
#' aggregate_tvar(layer, 0.99)
aggregate_distribution <- function(frequency, frequency_params, severity, severity_params, pareto_thresholds = NULL, pareto_alphas = NULL,
                                   severity_cap = NULL, deductible = 0, limit = Inf, reinstatements = Inf, aggregate_deductible = 0, points = 2^16,
                                   upper = NULL) {
  frequency_id <- claims_distribution_id(frequency, freq_dist_options, "frequency")
  count <- freq_dist_options[[frequency_id]]
  fp <- claims_distribution_params(frequency_params, count, "frequency_params")
  problem <- distribution_param_problems(count, fp)
  if (length(problem)) stop("frequency_params: ", paste(problem, collapse = "; "), ".", call. = FALSE)
  survival <- aggregate_survival(severity, severity_params, pareto_thresholds, pareto_alphas, severity_cap)
  amount <- function(x, name, infinite = FALSE, strict = FALSE) {
    if (!is.numeric(x) || length(x) != 1 || is.na(x) || (!infinite && is.infinite(x)) || x < 0 || (strict && x == 0)) {
      stop(name, " must be one number ", if (strict) "above 0" else "of at least 0", if (infinite) ", or Inf", ".", call. = FALSE)
    }
    x
  }
  amount(deductible, "deductible")
  amount(limit, "limit", TRUE, TRUE)
  amount(aggregate_deductible, "aggregate_deductible")
  check_reinstatements(reinstatements)
  if (is.finite(reinstatements) && is.infinite(limit)) stop("reinstatements need a limit.", call. = FALSE)
  if (!is.numeric(points) || length(points) != 1 || !is.finite(points) || points < 256 || points > 2^22) stop("points must be from 256 to 4,194,304.", call. = FALSE)
  if (!is.null(upper)) amount(upper, "upper", strict = TRUE)
  points <- 2^ceiling(log2(points))

  # the largest claim and the largest total on the grid
  excess <- function(y) survival(deductible + y)
  top <- min(limit, if (is.null(severity_cap)) Inf else max(severity_cap - deductible, 0))
  moments <- count@moments_func(fp)
  # (the claims that reach the layer: the counts and the moments below are of those)
  reach <- excess(0)
  if (moments[[1]] * reach > aggregate_most_claims) {
    stop("About ", netsimr_count(signif(moments[[1]] * reach, 2)), " claims a year reach the layer, more than the ",
         netsimr_count(aggregate_most_claims), " that this calculation is accurate for: use a higher deductible, or simulate_claims().", call. = FALSE)
  }
  busy <- aggregate_count_quantile(frequency_id, fp, reach)
  if (is.null(upper)) {
    # a claim that is passed about once in a million years, and room for the rest of a busy year:
    # its mean and eight standard deviations, with the moments of a claim that reaches the layer
    far <- if (is.finite(top)) top else aggregate_far(excess, 1e-6 / max(moments[[1]], 1e-3))
    first <- aggregate_partial_mean(excess, far, 2000)
    second <- aggregate_partial_mean(function(y) 2 * y * excess(y), far, 2000)
    if (reach > 0) upper <- far + busy * first / reach + 8 * sqrt(busy * second / reach) else upper <- far
    if (is.finite(top)) upper <- max(min(upper, top * busy), top)
  }
  if (top <= 0) upper <- 1
  # (a claim's top and the points of a limit fall on the grid when they can)
  step <- upper / (points - 1)
  if (is.finite(top) && top > 0) step <- top / max(floor(top / step), 1)
  size <- aggregate_grid(excess, step, points, top)

  # the total: the count's generating function of the size's transform. The transform wraps what is
  # past the end round to the start, so the amounts are damped on the way there and back
  damp <- 10 / points
  k <- seq_len(points) - 1
  z <- stats::fft(size$probability * exp(-damp * k))
  total <- Re(stats::fft(aggregate_pgf(frequency_id, fp, z), inverse = TRUE)) / points * exp(damp * k)
  total <- pmax(total, 0)
  total <- total / sum(total)
  x <- k * step
  exact <- moments[[1]] * (size$mean + if (is.finite(top)) 0 else aggregate_mean_above(excess, (points - 1) * step))
  check <- c(mean = sum(x * total), exact = exact, step = step)

  # a year without a loss, from the count itself: the grid counts part of the smallest claims at 0
  p_zero <- if (aggregate_deductible == 0) aggregate_pgf(frequency_id, fp, 1 - excess(0) * (top > 0))

  # the annual terms
  if (aggregate_deductible > 0 || is.finite(reinstatements)) {
    x <- pmin(pmax(x - aggregate_deductible, 0), if (is.finite(reinstatements)) (reinstatements + 1) * limit else Inf)
    together <- rowsum(total, x)
    x <- as.numeric(rownames(together))
    total <- as.numeric(together)
  }
  mean <- sum(x * total)
  structure(list(distribution = data.frame(amount = x, probability = total), mean = mean, sd = sqrt(max(sum((x - mean)^2 * total), 0)), p_zero = if (is.null(p_zero)) sum(total[x <= 0]) else p_zero,
                 check = check, frequency = count@distr_label, frequency_params = fp, severity = sev_dist_options[[claims_distribution_id(severity, sev_dist_options, "severity")]]@distr_label,
                 severity_params = severity_params, deductible = deductible, limit = limit, reinstatements = reinstatements, aggregate_deductible = aggregate_deductible),
            class = "netsimr_aggregate")
}

# The probability that a claim is above an amount, with its Pareto tail and cap
aggregate_survival <- function(severity, severity_params, thresholds, alphas, cap) {
  id <- claims_distribution_id(severity, sev_dist_options, "severity")
  if (id == "Normal") stop("The Normal claim size can be negative: use another distribution, or simulate_claims().", call. = FALSE)
  object <- sev_dist_options[[id]]
  params <- claims_distribution_params(severity_params, object, "severity_params")
  problem <- distribution_param_problems(object, params)
  if (length(problem)) stop("severity_params: ", paste(problem, collapse = "; "), ".", call. = FALSE)
  model <- severity_model(object, params)
  if (length(thresholds) != length(alphas)) stop("pareto_alphas and pareto_thresholds must have the same length: one alpha per threshold.", call. = FALSE)
  if (length(thresholds)) {
    if (!is.numeric(thresholds) || !is.numeric(alphas) || any(!is.finite(c(thresholds, alphas))) || any(c(thresholds, alphas) <= 0) || is.unsorted(thresholds, strictly = TRUE)) {
      stop("pareto_thresholds must be increasing amounts above 0, and pareto_alphas numbers above 0.", call. = FALSE)
    }
    model <- pareto_splice(model, thresholds, alphas)
  }
  if (!is.null(cap) && (!is.numeric(cap) || length(cap) != 1 || !is.finite(cap) || cap <= 0)) stop("severity_cap must be an amount above 0, or NULL.", call. = FALSE)
  function(x) {
    s <- model$survival(x)
    if (!is.null(cap)) s[x >= cap] <- 0
    s
  }
}

# The generating function of each claim count, at complex z
aggregate_pgf <- function(id, p, z) {
  negative_binomial <- function(r, beta) exp(-r * log(1 - beta * (z - 1)))
  switch(id,
         Poisson = exp(p[1] * (z - 1)),
         Negative_Binomial = negative_binomial(p[1], p[2]),
         Binomial = (1 + p[2] * (z - 1))^p[1],
         Zero_Inflated_Poisson = p[2] + (1 - p[2]) * exp(p[1] * (z - 1)),
         Zero_Inflated_Negative_Binomial = p[3] + (1 - p[3]) * negative_binomial(p[1], p[2]),
         Fixed_number_of_Counts = z^p[1],
         stop("The claim count has no generating function here.", call. = FALSE))
}

# The most claims a year for which the grid's steps are fine enough: the rounding of each claim to
# them adds to the total's standard deviation, by about 1% at this many
aggregate_most_claims <- 50000

# A number of claims (each reaching the layer with probability `reach`) that a year almost never passes
aggregate_count_quantile <- function(id, p, reach) {
  at <- 1 - 1e-12
  n <- switch(id,
              Poisson = , Zero_Inflated_Poisson = stats::qpois(at, p[1] * reach),
              Negative_Binomial = , Zero_Inflated_Negative_Binomial = stats::qnbinom(at, size = p[1], mu = p[1] * p[2] * reach),
              Binomial = stats::qbinom(at, p[1], p[2] * reach),
              Fixed_number_of_Counts = stats::qbinom(at, p[1], reach))
  max(n, 1)
}

# The amount that a claim passes with a small probability
aggregate_far <- function(survival, probability) {
  high <- 1
  while (survival(high) > probability && high < 1e15) high <- high * 2
  low <- 0
  for (i in seq_len(60)) {
    middle <- (low + high) / 2
    if (survival(middle) > probability) low <- middle else high <- middle
  }
  high
}

# The mean of a claim up to an amount: the area under its survival function, on cells that widen
aggregate_partial_mean <- function(survival, to, cells) {
  edges <- to * (seq(0, 1, length.out = cells + 1))^3
  middle <- (edges[-1] + edges[-length(edges)]) / 2
  s <- survival(edges)
  sum(diff(edges) * (s[-length(s)] + 4 * survival(middle) + s[-1]) / 6)
}

# The mean of a claim above an amount, on steps in proportion to it; Inf when it does not settle
aggregate_mean_above <- function(survival, from) {
  u <- log(from) + seq(0, 60, by = 0.02)
  f <- survival(exp(u)) * exp(u)
  f[!is.finite(f)] <- 0
  if (f[length(f)] > 1e-6 * f[1] && f[1] > 0) return(Inf)
  sum((f[-1] + f[-length(f)]) / 2) * 0.02
}

# The claim size on a grid of steps, with its mean kept: the claims between two points are shared
# between them. What is past the end of the grid is counted at its last point.
aggregate_grid <- function(survival, step, points, top) {
  last <- if (is.finite(top)) min(round(top / step), points - 1) else points - 1
  probability <- numeric(points)
  if (top <= 0) {
    probability[1] <- 1
    return(list(probability = probability, mean = 0))
  }
  edges <- (0:last) * step
  s <- survival(edges)
  if (is.finite(top)) s[last + 1] <- survival(edges[last + 1])
  # the mean of the claim within each cell, by Simpson's rule on its quarters
  within <- function(from, to) step * (survival(edges[-(last + 1)] + from * step) + 4 * survival(edges[-(last + 1)] + (from + to) / 2 * step) + survival(edges[-(last + 1)] + to * step)) * (to - from) / 6
  area <- within(0, 0.5) + within(0.5, 1)
  # (the first cells, where a size can start abruptly, from the function itself in finer steps)
  fine <- seq_len(min(last, 64))
  area[fine] <- vapply(fine, function(i) {
    u <- edges[i] + step * (seq_len(200) - 0.5) / 200
    mean(survival(u)) * step
  }, numeric(1))
  share <- area / step
  # P(size on point j) is the drop of the mean excess per step from the cell before to the cell after
  probability[1] <- 1 - share[1]
  if (last > 1) probability[2:last] <- share[-last] - share[-1]
  probability[last + 1] <- share[last]
  list(probability = pmax(probability, 0), mean = sum(area))
}

#' Percentiles of the total claims of a year
#'
#' @param x An \code{\link{aggregate_distribution}} result.
#' @param probs The probabilities of the percentiles.
#' @param ... Not used.
#' @return The smallest amount whose probability of not being passed is at least each of
#'   \code{probs}.
#' @export
#' @importFrom stats quantile
quantile.netsimr_aggregate <- function(x, probs = c(0.5, 0.75, 0.9, 0.95, 0.99, 0.995), ...) {
  if (!is.numeric(probs) || any(is.na(probs)) || any(probs < 0 | probs > 1)) stop("probs must be probabilities from 0 to 1.", call. = FALSE)
  d <- x$distribution
  cumulative <- cumsum(d$probability)
  at <- pmin(findInterval(probs - 1e-12, cumulative, left.open = TRUE) + 1, nrow(d))
  stats::setNames(d$amount[at], paste0(format(100 * probs, trim = TRUE, digits = 7), "%"))
}

#' The tail value at risk of the total claims of a year
#'
#' @param x An \code{\link{aggregate_distribution}} result.
#' @param level The level, such as 0.995: the mean of the worst 0.5\% of years.
#' @return The mean of the worst \code{1 - level} of the distribution, for each of
#'   \code{level}.
#' @seealso \code{\link{aggregate_distribution}}.
#' @export
#' @examples
#' year <- aggregate_distribution("Poisson", 20, "Gamma", c(2, 5000))
#' aggregate_tvar(year, c(0.99, 0.995))
aggregate_tvar <- function(x, level = 0.995) {
  if (!inherits(x, "netsimr_aggregate")) stop("x must be an aggregate_distribution() result.", call. = FALSE)
  if (!is.numeric(level) || any(!is.finite(level)) || any(level < 0 | level >= 1)) stop("level must be from 0 to below 1.", call. = FALSE)
  d <- x$distribution
  cumulative <- cumsum(d$probability)
  vapply(level, function(p) {
    # the part of each amount's probability that is in the worst 1 - p
    in_tail <- pmin(d$probability, pmax(cumulative - p, 0))
    sum(d$amount * in_tail) / sum(in_tail)
  }, numeric(1))
}

#' @export
#' @keywords internal
print.netsimr_aggregate <- function(x, ...) {
  cat("Total claims of a year:", x$frequency, "claims of", x$severity, "size")
  if (x$deductible > 0 || is.finite(x$limit)) cat(", in the layer", if (is.finite(x$limit)) print_amount(x$limit) else "unlimited", "xs", print_amount(x$deductible))
  cat("\n\n")
  q <- stats::quantile(x)
  print(data.frame(Measure = c("Mean", "Standard deviation", "Years without a loss", names(q)),
                   Value = c(print_amount(x$mean), print_amount(x$sd), paste0(format(round(100 * x$p_zero, 2)), "%"), print_amount(q))), row.names = FALSE, right = FALSE)
  invisible(x)
}
