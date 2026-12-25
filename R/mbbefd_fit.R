# Fitting MBBEFD exposure curves to destruction rates: the losses as shares of their
# sums insured, with total losses, reporting thresholds (truncation) and policy limits
# (censoring).

# The pieces of the MBBEFD distribution of destruction rates with parameters b and g: the
# log density below 1, the log survival function and the log probability of a total loss.
# With b = 1, F(x) = 1 - 1 / (1 + (g - 1) x); otherwise
# F(x) = 1 - (1 - b) / ((g - 1) b^(1 - x) + 1 - g b), and P(X = 1) = 1 / g.
mbbefd_log_density <- function(x, b, g) {
  if (abs(b - 1) < 1e-7) return(log(g - 1) - 2 * log1p((g - 1) * x))
  d <- (g - 1) * b^(1 - x) + 1 - g * b
  log(abs(1 - b)) + log(g - 1) + log(abs(log(b))) + (1 - x) * log(b) - 2 * log(abs(d))
}

mbbefd_log_survival <- function(x, b, g) {
  if (abs(b - 1) < 1e-7) return(-log1p((g - 1) * x))
  d <- (g - 1) * b^(1 - x) + 1 - g * b
  log(abs(1 - b)) - log(abs(d))
}

#' Simulate destruction rates
#'
#' @description Draws destruction rates (losses as shares of their sums insured) from
#'   the MBBEFD distribution of an exposure curve, by its inverse distribution
#'   function: a total loss (1) with probability \eqn{1/g}.
#' @param n The number of rates.
#' @param curve The exposure curve, as for \code{\link{property_exposure_rating}}: a
#'   Swiss Re curve by name or by its parameter c, or \code{c(b = , g = )}.
#' @return A vector of \code{n} destruction rates, above 0 and at most 1.
#' @seealso \code{\link{fit_mbbefd}}, \code{\link{mbbefd_curve}}.
#' @family reinsurance pricing functions
#' @export
#' @examples
#' x <- simulate_destruction_rates(1000, "Y3")
#' mean(x == 1)  # about 1 / g = 0.033
simulate_destruction_rates <- function(n, curve = "Y3") {
  if (!is.numeric(n) || length(n) != 1 || !is.finite(n) || n < 0 || n != round(n)) stop("n must be a whole number of at least 0.", call. = FALSE)
  cv <- pricing_curve(curve)
  mbbefd_random(n, cv$b, cv$g)
}

# Random destruction rates of an MBBEFD distribution, by its inverse distribution function.
mbbefd_random <- function(n, b, g) {
  u <- stats::runif(n)
  x <- rep(1, n)
  partial <- u < 1 - 1 / g
  up <- u[partial]
  x[partial] <- if (abs(b - 1) < 1e-7) up / ((1 - up) * (g - 1)) else
    1 - log(((1 - b) / (1 - up) - 1 + g * b) / (g - 1)) / log(b)
  pmin(pmax(x, 0), 1)
}

# The log likelihood of destruction rates x: below 1 by the density, 1 (a total loss) by its
# probability, censored rates by the survival function, each truncated at its threshold.
mbbefd_loglik <- function(b, g, x, total, censored, truncation) {
  if (!is.finite(b) || !is.finite(g) || b <= 0 || g <= 1) return(-Inf)
  partial <- !total & !censored
  ll <- sum(mbbefd_log_density(x[partial], b, g)) + sum(total & !censored) * -log(g)
  if (any(censored)) ll <- ll + sum(mbbefd_log_survival(x[censored], b, g))
  truncated <- truncation > 0
  if (any(truncated)) ll <- ll - sum(mbbefd_log_survival(truncation[truncated], b, g))
  if (is.finite(ll)) ll else -Inf
}

# The maximum likelihood b and g, from the best of the Swiss Re curves as a start (or the
# start given), on log b and log(g - 1).
mbbefd_mle <- function(x, total, censored, truncation, start = NULL, hessian = FALSE) {
  objective <- function(theta) -mbbefd_loglik(exp(theta[1]), 1 + exp(theta[2]), x, total, censored, truncation)
  if (is.null(start)) {
    grid <- swiss_re_parameters(seq(0.25, 8, by = 0.25))
    values <- vapply(seq_len(nrow(grid)), function(k) objective(c(log(grid$b[k]), log(grid$g[k] - 1))), numeric(1))
    best <- which.min(values)
    start <- c(log(grid$b[best]), log(grid$g[best] - 1))
  }
  fit <- suppressWarnings(stats::optim(start, function(t) min(objective(t), 1e300), method = "BFGS", hessian = hessian,
                                       control = list(maxit = 500, reltol = 1e-12)))
  fit$b <- exp(fit$par[1])
  fit$g <- 1 + exp(fit$par[2])
  fit
}

#' Fit an MBBEFD exposure curve to losses
#'
#' @description Fits the MBBEFD distribution of Bernegger to destruction rates (each
#'   loss as a share of its risk's sum insured or maximum possible loss) by maximum
#'   likelihood, with a point mass at 1 for total losses, and gives the exposure
#'   curve that \code{\link{property_exposure_rating}} rates layers with.
#'
#' @details The destruction rates \eqn{x} have the distribution function
#'   \eqn{F(x) = 1 - (1 - b) / ((g - 1) b^{1 - x} + 1 - gb)} below 1, and a total loss
#'   (\eqn{x = 1}) has probability \eqn{1/g}. Its exposure curve, the share of the
#'   expected loss below a deductible of \eqn{d} times the sum insured, is
#'   \code{\link{mbbefd_curve}}\code{(d, b, g)}.
#'
#'   A loss only reported above a threshold (a deductible, or a reporting limit) is
#'   \emph{truncated}: give the threshold as a share of the sum insured in
#'   \code{truncation}, and the likelihood is that of the losses above it. A loss paid
#'   at a policy limit below the sum insured is \emph{censored}: the damage was at
#'   least that much. Give its rate at the limit and \code{censored = TRUE}.
#'
#'   The fit starts from the best of the Swiss Re curves and maximises the likelihood
#'   over \eqn{\log b} and \eqn{\log(g - 1)}; the standard errors come from the
#'   Hessian. The Swiss Re curve of the best \eqn{c} is fitted too, for comparison. A
#'   bootstrap (resampling the losses) gives the spread of the fitted curve: with a
#'   few hundred losses it is wide, which matters for the layers rated with it.
#'
#'   The empirical exposure curve, the losses limited to \eqn{d} over their total,
#'   is the curve of the data without a model; with truncated or censored losses it
#'   is biased, and only a guide.
#' @param x The destruction rates: losses over their sums insured, above 0. Rates
#'   above 1 are taken as total losses (1), with a warning.
#' @param truncation The reporting threshold of each loss as a share of its sum
#'   insured (0, the default, for none): one for all losses or one each.
#' @param censored Whether each loss is censored at its rate (paid at a policy limit
#'   below the sum insured): one for all losses or one each.
#' @param boot The number of bootstrap samples for the band of the curve (0, the
#'   default, for none).
#' @param seed A seed for the bootstrap, or \code{NULL}.
#' @return An object of class \code{netsimr_mbbefd_fit}: a list with \code{b},
#'   \code{g}, their standard errors \code{se}, \code{total_loss_probability},
#'   \code{loglik}, \code{aic}, \code{n} and \code{total_losses}; \code{swiss_re}, the
#'   Swiss Re curve of the best \eqn{c} (\code{c}, \code{b}, \code{g}, \code{loglik},
#'   \code{aic}); \code{curve}, the fitted exposure curve as a function of the
#'   deductible's share; \code{empirical}, the empirical exposure curve;
#'   \code{boot}, the bootstrap fits' b and g; and \code{band(d, level)}, the
#'   bootstrap band of the curve at \code{d} (\code{level} 0.9 by default).
#' @references Bernegger, S. (1997). The Swiss Re exposure curves and the MBBEFD
#'   distribution class. ASTIN Bulletin 27(1), 99-111.
#'
#'   Dutang, C., Gesmann, M. and Spedicato, G. (2023). Exposure rating, destruction
#'   rate models and the mbbefd package. R package vignette.
#' @seealso \code{\link{mbbefd_curve}}, \code{\link{property_exposure_rating}}.
#' @family reinsurance pricing functions
#' @export
#' @examples
#' # destruction rates of 400 losses from the Swiss Re Y3 curve
#' set.seed(1)
#' x <- simulate_destruction_rates(400, "Y3")
#' fit <- fit_mbbefd(x, boot = 100, seed = 1)
#' fit
#' fit$curve(c(0.1, 0.5))
#' fit$band(c(0.1, 0.5))
#'
#' # rate a layer with the fitted curve
#' property_exposure_rating(xl_property_profile, deductible = 2e6, limit = 8e6,
#'                          curve = c(b = fit$b, g = fit$g), loss_ratio = 0.55)$rate
fit_mbbefd <- function(x, truncation = 0, censored = FALSE, boot = 0, seed = NULL) {
  if (!is.numeric(x) || length(x) == 0 || anyNA(x) || any(!is.finite(x))) {
    stop("x must be destruction rates: numbers, without missing values.", call. = FALSE)
  }
  if (any(x <= 0)) stop("The destruction rates must be above 0.", call. = FALSE)
  n <- length(x)
  if (!is.numeric(truncation) || !(length(truncation) %in% c(1, n)) || anyNA(truncation) || any(truncation < 0) || any(truncation >= 1)) {
    stop("truncation must be shares of the sum insured from 0 to below 1: one for all losses, or one each.", call. = FALSE)
  }
  if (!is.logical(censored) || !(length(censored) %in% c(1, n)) || anyNA(censored)) {
    stop("censored must be TRUE or FALSE: one for all losses, or one each.", call. = FALSE)
  }
  if (!is.numeric(boot) || length(boot) != 1 || !is.finite(boot) || boot < 0 || boot != round(boot)) {
    stop("boot must be a whole number of at least 0.", call. = FALSE)
  }
  if (any(x > 1)) {
    warning(sum(x > 1), " destruction rate", if (sum(x > 1) > 1) "s are" else " is", " above 1: taken as total losses.", call. = FALSE)
    x <- pmin(x, 1)
  }
  truncation <- rep_len(truncation, n)
  censored <- rep_len(censored, n)
  if (any(x <= truncation)) stop("Each destruction rate must be above its truncation point.", call. = FALSE)
  total <- x >= 1 - 1e-9
  # a loss censored at the sum insured is a total loss
  censored <- censored & !total
  if (sum(!total & !censored) < 2) stop("At least two partial losses (below the sum insured) are needed to fit the curve.", call. = FALSE)

  fit <- tryCatch(mbbefd_mle(x, total, censored, truncation, hessian = TRUE), error = function(e) NULL)
  # (losses that are all a tiny share push b to 0 and g beyond the largest number, where the search
  # stops short of the best curve or with an error)
  if (is.null(fit) || !(fit$g < 1e300)) {
    stop("The losses are too small a share of their sums insured for an MBBEFD curve (half of them are ",
         format(100 * stats::median(x), digits = 2), "% or less): check that the losses and the sums insured are in the same units.",
         call. = FALSE)
  }
  b <- fit$b
  g <- fit$g
  loglik <- -fit$value
  se <- c(b = NA_real_, g = NA_real_)
  covariance <- tryCatch(solve(fit$hessian), error = function(e) NULL)
  if (!is.null(covariance) && all(is.finite(diag(covariance))) && all(diag(covariance) >= 0)) {
    se <- c(b = b * sqrt(covariance[1, 1]), g = (g - 1) * sqrt(covariance[2, 2]))
  }
  # the Swiss Re curve of the best c
  swiss <- stats::optimize(function(c) {
    p <- swiss_re_parameters(c)
    -mbbefd_loglik(p$b, p$g, x, total, censored, truncation)
  }, c(0, 12))
  sp <- swiss_re_parameters(swiss$minimum)
  # the bootstrap
  boot_fits <- NULL
  if (boot > 0) {
    if (!is.null(seed)) {
      check_seed(seed)
      netsimr_local_seed(seed, kind = NULL)
    }
    boot_fits <- t(vapply(seq_len(boot), function(k) {
      i <- sample.int(n, n, replace = TRUE)
      if (sum(!total[i] & !censored[i]) < 2) return(c(b = NA_real_, g = NA_real_))
      f <- tryCatch(mbbefd_mle(x[i], total[i], censored[i], truncation[i], start = fit$par), error = function(e) NULL)
      if (is.null(f)) c(b = NA_real_, g = NA_real_) else c(b = f$b, g = f$g)
    }, numeric(2)))
    boot_fits <- boot_fits[stats::complete.cases(boot_fits), , drop = FALSE]
  }
  band <- function(d, level = 0.9) {
    if (is.null(boot_fits) || nrow(boot_fits) == 0) stop("The fit has no bootstrap: fit with boot above 0.", call. = FALSE)
    curves <- vapply(seq_len(nrow(boot_fits)), function(k) mbbefd_curve(d, boot_fits[k, "b"], boot_fits[k, "g"]), numeric(length(d)))
    curves <- matrix(curves, nrow = length(d))
    alpha <- (1 - level) / 2
    data.frame(d = d, low = apply(curves, 1, stats::quantile, alpha, names = FALSE),
               high = apply(curves, 1, stats::quantile, 1 - alpha, names = FALSE))
  }
  empirical <- function(d) vapply(d, function(v) sum(pmin(x, v)) / sum(x), numeric(1))
  structure(list(
    b = b, g = g, se = se, total_loss_probability = 1 / g, loglik = loglik, aic = 4 - 2 * loglik, n = n,
    total_losses = sum(total), censored = sum(censored), truncated = sum(truncation > 0),
    swiss_re = list(c = swiss$minimum, b = sp$b, g = sp$g, loglik = -swiss$objective, aic = 2 + 2 * swiss$objective),
    curve = function(d) mbbefd_curve(d, b, g), empirical = empirical, boot = boot_fits, band = band,
    converged = fit$convergence == 0, x = x
  ), class = "netsimr_mbbefd_fit")
}

#' @rdname fit_mbbefd
#' @param ... Not used.
#' @export
print.netsimr_mbbefd_fit <- function(x, ...) {
  number <- function(v, digits = 4) format(signif(v, digits))
  cat("MBBEFD exposure curve fitted to ", x$n, " losses (", x$total_losses, " total, ", x$censored, " censored, ",
      x$truncated, " truncated)\n\n", sep = "")
  cat("b =", number(x$b), if (is.finite(x$se[["b"]])) paste0("(se ", number(x$se[["b"]], 3), ")"),
      "  g =", number(x$g), if (is.finite(x$se[["g"]])) paste0("(se ", number(x$se[["g"]], 3), ")"), "\n")
  cat("Probability of a total loss:", number(x$total_loss_probability, 3), "  log likelihood:", number(x$loglik, 6),
      "  AIC:", number(x$aic, 6), "\n")
  cat("Best Swiss Re curve: c = ", number(x$swiss_re$c, 3), " (b = ", number(x$swiss_re$b), ", g = ", number(x$swiss_re$g),
      "), AIC ", number(x$swiss_re$aic, 6), "\n", sep = "")
  d <- c(0.05, 0.1, 0.2, 0.5)
  cat("\nExposure curve at ", paste(d, collapse = ", "), ": ", paste(formatC(x$curve(d), format = "f", digits = 3), collapse = ", "), "\n", sep = "")
  if (!is.null(x$boot) && nrow(x$boot)) {
    band <- x$band(d)
    cat("90% bootstrap band:", paste0(formatC(band$low, format = "f", digits = 3), "-", formatC(band$high, format = "f", digits = 3),
                                      collapse = ", "), "\n")
  }
  invisible(x)
}
