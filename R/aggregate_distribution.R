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
#'   \code{upper}, make the steps finer. Where a heavy tail makes such a grid too long for
#'   steps as fine as the smaller claims need, it has up to \eqn{2^{19}} points (unless
#'   \code{points} is given), and then ends at an amount passed with a probability of up to
#'   about one in ten thousand a year. More than 50,000 claims a year in the layer are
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
#' @param points The number of points of the grid, rounded up to a power of 2. By default
#'   \eqn{2^{16}}, and more where a heavy tail needs them.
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
  # (a fixed claim size is a cap on itself, which puts its multiples on the grid)
  if (claims_distribution_id(severity, sev_dist_options, "severity") == "Fixed_Severity" && all(pareto_thresholds >= severity_params[[1]])) {
    severity_cap <- min(severity_cap, severity_params[[1]])
  }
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
  total <- aggregate_total(frequency_id, fp, survival, severity_cap, deductible, limit, reinstatements, aggregate_deductible, points, upper, if (missing(points)) 2^19 else 0)
  structure(c(total, list(frequency = count@distr_label, frequency_params = fp, severity = sev_dist_options[[claims_distribution_id(severity, sev_dist_options, "severity")]]@distr_label,
                          severity_params = severity_params, deductible = deductible, limit = limit, reinstatements = reinstatements, aggregate_deductible = aggregate_deductible)),
            class = "netsimr_aggregate")
}

# The distribution of a year's total for a claim count (its id and parameters) and a claim size given by the
# probability that a claim is above an amount: what aggregate_distribution() and annual_layer_loss() share.
# The grid grows to `most_points` where a heavy tail needs it. A list of the distribution, its mean, standard
# deviation and probability of a year without a loss, and the check of the grid's mean.
aggregate_total <- function(frequency_id, fp, survival, severity_cap = NULL, deductible = 0, limit = Inf, reinstatements = Inf, aggregate_deductible = 0,
                            points = 2^16, upper = NULL, most_points = 2^19) {
  count <- freq_dist_options[[frequency_id]]
  points <- 2^ceiling(log2(points))

  # the largest claim and the largest total on the grid
  # (at a cap the chance just below it, not the 0 above it, which is no part of the largest claim)
  below_cap <- if (is.null(severity_cap)) Inf else severity_cap * (1 - 1e-12)
  excess <- function(y) survival(pmin(deductible + y, below_cap))
  top <- min(limit, if (is.null(severity_cap)) Inf else max(severity_cap - deductible, 0))
  moments <- count@moments_func(fp)
  # (the claims that reach the layer: the counts and the moments below are of those)
  reach <- if (top > 0) excess(0) else 0
  if (moments[[1]] * reach > aggregate_most_claims) {
    stop("About ", netsimr_count(signif(moments[[1]] * reach, 2)), " claims a year reach the layer, more than the ",
         netsimr_count(aggregate_most_claims), " that this calculation is accurate for: use a higher deductible, or simulate_claims().", call. = FALSE)
  }
  busy <- aggregate_count_quantile(frequency_id, fp, reach)
  if (is.null(upper) && top > 0) {
    # the limit, or a claim that is passed about once in a million years, and room for the rest of a busy
    # year: its mean and eight standard deviations, with the moments of a claim that reaches the layer
    long <- function(chance) {
      far <- if (chance > 0) min(top, aggregate_far(excess, chance / max(moments[[1]], 1e-3))) else top
      first <- aggregate_partial_mean(excess, far, 2000)
      second <- aggregate_partial_mean(function(y) 2 * y * excess(y), far, 2000)
      if (reach > 0) far <- far + busy * first / reach + 8 * sqrt(busy * second / reach)
      min(far, top * busy)
    }
    # steps of a fiftieth of the year's usual claims (or of its larger ones, where most are next to
    # nothing). With a heavy tail or a very high limit that takes more points, or a shorter grid
    usual <- if (reach > 0) max(min(top, aggregate_far(excess, reach / 2)) / 50, min(top, aggregate_far(excess, reach / 10)) / 500) else top
    fine <- usual * max(1, moments[[1]] * reach)
    # (above 10,000 claims a year the rounding of each to the steps would show in the total's standard deviation)
    fewest <- max(points, min(most_points, points * 2^ceiling(log2(max(1, moments[[1]] * reach / 1e4)))))
    for (chance in c(if (is.finite(top)) 0, 1e-6, 1e-5, 1e-4)) {
      upper <- long(chance)
      points <- max(fewest, min(most_points, 2^ceiling(log2(max(upper / fine, 1)))))
      if (upper / points <= fine) break
    }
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
  end <- (points - 1) * step
  above <- if (is.infinite(top)) aggregate_mean_above(excess, end) else if (top > end) aggregate_partial_mean(function(y) excess(end + y), top - end, 2000) else 0
  exact <- moments[[1]] * (size$mean + above)
  check <- c(mean = sum(x * total), exact = exact, step = step)

  # a year without a loss, from the count itself: the grid counts part of the smallest claims at 0
  p_zero <- if (aggregate_deductible == 0) aggregate_pgf(frequency_id, fp, 1 - reach)

  # the annual terms
  if (aggregate_deductible > 0 || is.finite(reinstatements)) {
    most <- if (is.finite(reinstatements)) (reinstatements + 1) * limit else Inf
    x <- pmin(pmax(x - aggregate_deductible, 0), most)
    # (a deductible of whole limits is a point of the grid, which the rounding of k * step can
    # leave a hair above it: a year of exactly the deductible is a year without a loss)
    x[x < 1e-6 * step] <- 0
    if (is.finite(most)) x[most - x < 1e-6 * step] <- most
    group <- cumsum(c(TRUE, diff(x) > 0))
    total <- as.numeric(rowsum(total, group, reorder = FALSE))
    x <- x[!duplicated(group)]
  }
  mean <- sum(x * total)
  list(distribution = data.frame(amount = x, probability = total), mean = mean, sd = sqrt(max(sum((x - mean)^2 * total), 0)), p_zero = if (is.null(p_zero)) sum(total[x <= 0]) else p_zero,
       check = check)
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
# them adds to the total's standard deviation, by about half a percent at this many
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

# The mean of a claim above an amount, on steps in proportion to it. A power tail that is not over at
# the last step, such as a Pareto's of index 1.1, goes on at the slope it has there; Inf when that is flat
aggregate_mean_above <- function(survival, from) {
  u <- log(from) + seq(0, 60, by = 0.02)
  f <- survival(exp(u)) * exp(u)
  f[!is.finite(f)] <- 0
  n <- length(f)
  slope <- if (f[n] > 0) log(f[n - 50] / f[n]) else Inf
  if (slope < 1e-6) return(Inf)
  sum((f[-1] + f[-n]) / 2) * 0.02 + f[n] / slope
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
  stats::setNames(d$amount[at], if (length(probs)) paste0(format(100 * probs, trim = TRUE, digits = 7), "%"))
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
  # (a claim size with a heavy tail and no limit)
  if (x$check[["mean"]] < 0.99 * x$check[["exact"]]) {
    cat("\nThe claims past the end of the grid are counted at its last point, so the mean and the standard deviation are too low: the exact mean",
        if (x$aggregate_deductible > 0 || is.finite(x$reinstatements)) "before the annual terms", "is", if (is.finite(x$check[["exact"]])) print_amount(x$check[["exact"]]) else "infinite", "\n")
  }
  invisible(x)
}
