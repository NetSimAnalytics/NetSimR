##############
#Limited expected values and increased limits factors
##############

# The limited expected values E[min(X, x)] of the distributions whose capped mean has no function of its
# own in the package, each the integral of the survival function from 0 to x.
weibull_capped_mean <- function(x, shape, scale) {
  z <- (pmax(x, 0) / scale)^shape
  scale * exp(lgamma(1 + 1 / shape)) * stats::pgamma(z, 1 + 1 / shape) + ifelse(is.infinite(x), 0, pmax(x, 0) * exp(-z))
}
# (with u the share of claims below x of the log-logistic, the claims below x bring scale alpha
# B(1 + 1/gamma, alpha - 1/gamma) times the lower tail at u of that Beta distribution; it needs a finite
# mean, and without one the survival function is integrated)
burr_capped_mean <- function(x, alpha, gamma, scale) {
  a <- 1 + 1 / gamma
  b <- alpha - 1 / gamma
  survival <- function(v) exp(burr_log_survival(v, alpha, gamma, scale))
  vapply(x, function(cap) {
    if (is.na(cap)) return(NA_real_)
    if (cap <= 0) return(0)
    if (is.infinite(cap)) return(burr_moments(alpha, gamma, scale)[1])
    z <- gamma * (log(cap) - log(scale))
    if (b > 1e-3) return(scale * alpha * exp(lbeta(a, b) + stats::pbeta(stats::plogis(z), a, b, log.p = TRUE)) + cap * survival(cap))
    # (over the logarithm of the claim, on which the survival function is smooth)
    parts <- c(-40, seq(min(-10, log(cap / scale)), log(cap / scale), length.out = 12))
    scale * sum(vapply(seq_len(length(parts) - 1), function(i) {
      if (parts[i + 1] <= parts[i]) return(0)
      stats::integrate(function(t) exp(t) * survival(scale * exp(t)), parts[i], parts[i + 1], rel.tol = 1e-10)$value
    }, numeric(1)))
  }, numeric(1))
}
# (with L = log(1 + shape z) / shape, z the claim over the location in units of the scale, it is
# scale (1 - exp(-(1 - shape) L)) / (1 - shape), and scale L for a shape of 1)
gpd_capped_mean <- function(x, location, scale, shape) {
  z <- pmax(x - location, 0) / scale
  if (shape < 0) z <- pmin(z, -1 / shape)
  l <- if (abs(shape) < 1e-9) z else log1p(shape * z) / shape
  excess <- if (abs(1 - shape) < 1e-9) l else -expm1(-(1 - shape) * l) / (1 - shape)
  pmin(pmax(x, 0), location) + scale * excess
}

#' Limited expected values and increased limits factors
#'
#' @description \code{limited_expected_value()} is the mean claim cost up to a limit,
#'   \eqn{E[\min(X, x)]}, of a claim size distribution. \code{increased_limits_factors()} turns it
#'   into the factors that price a policy limit against a basic limit, as the claims cost of the same
#'   policy at a higher (or lower) limit.
#' @param x The limits at which to find it, 0 or above; \code{Inf} gives the mean.
#' @param severity The claim size distribution, as in \code{\link{simulate_claims}}: "LogNormal"
#'   (meanlog, sdlog), "Gamma" (shape, scale), "Exponential" (rate), "Pareto" (alpha, x_m), "Weibull"
#'   (shape, scale), "Burr" (alpha, gamma, scale) or "Generalised Pareto" (location, scale, shape).
#'   For \code{increased_limits_factors()} also "Riebesell", with the share by which the claims cost
#'   rises when the limit doubles (0.2 for 20\%).
#' @param severity_params Its parameters, in that order or named.
#' @param pareto_thresholds,pareto_alphas Pareto tails above increasing thresholds, as in
#'   \code{\link{casualty_exposure_rating}}. \code{NULL} (the default) for none.
#' @param limits The policy limits to find the factors of, above 0.
#' @param basic_limit The limit whose factor is 1.
#' @param claim_expense The expense of a claim paid on top of the limit, whatever the claim's size,
#'   such as the average cost of its defence.
#' @return \code{limited_expected_value()} returns a number per limit. \code{increased_limits_factors()}
#'   returns a data frame with a row per limit, in increasing order: the \code{limit}, its
#'   \code{limited_expected_value}, the \code{share_above}, the share of the claims over it, the
#'   \code{factor}, and the \code{layer_factor}, the part of the factor for the layer from the limit
#'   before (from 0 for the first).
#' @details The factor of a limit \eqn{L} is \eqn{(E[\min(X, L)] + e) / (E[\min(X, B)] + e)}, with
#'   \eqn{B} the basic limit and \eqn{e} the claim expense. The number of claims is taken to be the
#'   same at every limit, so it cancels. The factors rise by less and less for each unit of limit, as
#'   those of any claim size distribution do. The Riebesell factors are
#'   \eqn{(1 + z)^{\log_2(L / B)}} for a rise of \eqn{z} each time the limit doubles; they have no
#'   distribution, so no limited expected value and no share above.
#' @references Miccolis, R. S. (1977) On the theory of increased limits and excess of loss pricing.
#'   Proceedings of the Casualty Actuarial Society, 64.
#'
#'   Riegel, U. (2008) Generalizations of common ILF models. Blaetter der DGVFM, 29, 45--71.
#' @seealso \code{\link{casualty_exposure_rating}}, which prices layers with the same curves.
#' @export
#' @examples
#' limited_expected_value(c(1e5, 1e6, Inf), "LogNormal", c(10, 2))
#'
#' increased_limits_factors(c(1e6, 2e6, 5e6), basic_limit = 1e6, "LogNormal", c(10, 2))
#'
#' # with a Pareto tail, and 10,000 of expenses a claim on top of the limit
#' increased_limits_factors(c(5e5, 1e6, 2e6, 5e6), 1e6, "LogNormal", c(10, 2),
#'                          pareto_thresholds = 5e5, pareto_alphas = 1.5, claim_expense = 1e4)
limited_expected_value <- function(x, severity, severity_params, pareto_thresholds = NULL, pareto_alphas = NULL) {
  if (!is.numeric(x) || any(x < 0, na.rm = TRUE)) stop("The limits must be numbers of 0 or above.", call. = FALSE)
  if (is_riebesell(severity)) stop("The Riebesell factors have no claim size distribution, so no limited expected value.", call. = FALSE)
  pricing_lev(severity, severity_params, pareto_thresholds, pareto_alphas)$fn(x)
}

#' @rdname limited_expected_value
#' @export
increased_limits_factors <- function(limits, basic_limit, severity, severity_params, pareto_thresholds = NULL, pareto_alphas = NULL,
                                     claim_expense = 0) {
  if (!is.numeric(limits) || length(limits) == 0 || anyNA(limits) || any(limits <= 0)) stop("The limits must be numbers above 0.", call. = FALSE)
  if (!is.numeric(basic_limit) || length(basic_limit) != 1 || !is.finite(basic_limit) || basic_limit <= 0) {
    stop("basic_limit must be one number above 0.", call. = FALSE)
  }
  if (!is.numeric(claim_expense) || length(claim_expense) != 1 || !is.finite(claim_expense) || claim_expense < 0) {
    stop("claim_expense must be one number, 0 or above.", call. = FALSE)
  }
  sev <- pricing_lev(severity, severity_params, pareto_thresholds, pareto_alphas)
  riebesell <- identical(sev$id, "Riebesell")
  if (riebesell && claim_expense > 0) stop("The Riebesell factors take no claim_expense: they are of the whole cost of a claim.", call. = FALSE)
  limits <- sort(unique(limits))
  basic <- sev$fn(basic_limit)
  value <- sev$fn(limits)
  if (any(!is.finite(value))) stop("The mean claim is infinite: give finite limits.", call. = FALSE)
  factor <- (value + claim_expense) / (basic + claim_expense)
  data.frame(limit = limits, limited_expected_value = if (riebesell) NA_real_ else value,
             share_above = if (riebesell) NA_real_ else sev$survival(limits), factor = factor, layer_factor = diff(c(0, factor)))
}

is_riebesell <- function(severity) is.character(severity) && length(severity) == 1 && identical(tolower(severity), "riebesell")

# The slope of the Riebesell curve
riebesell_slope <- function(x, z) log2(1 + z) * x^(log2(1 + z) - 1)

# The Riebesell factors in the place of the limited expected value of a claim: only their ratios count
riebesell_curve <- function(params, pareto_thresholds, pareto_alphas) {
  z <- suppressWarnings(as.numeric(unlist(params)))
  if (length(z) != 1 || !is.finite(z) || z <= 0 || z >= 1) {
    stop("severity_params: the Riebesell curve needs the share by which the cost rises when the limit doubles, above 0 and below 1.", call. = FALSE)
  }
  if (!is.null(pareto_thresholds) || !is.null(pareto_alphas)) stop("The Riebesell curve takes no Pareto tails.", call. = FALSE)
  list(id = "Riebesell", label = "Riebesell curve", params = c(`rise when the limit doubles` = z), fn = function(x) x^log2(1 + z), survival = NULL, tails = NULL)
}
