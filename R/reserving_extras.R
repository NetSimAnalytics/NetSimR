# More reserving methods: the actual against the expected development of the latest
# calendar period, Clark's growth curve methods, and the chain ladder of a triangle
# restated for claims inflation.

#' Actual against expected development
#'
#' @description Checks the chain ladder against the claims of the latest calendar
#'   period: the chain ladder of the triangle without its latest diagonal predicts how
#'   much each origin develops in that period, which is compared with what was
#'   reported.
#'
#' @details The triangle without its latest calendar diagonal gives development
#'   factors \eqn{f_k} and Mack's \eqn{\sigma_k} and
#'   factor standard errors. An origin with \eqn{C} claims at its previous age
#'   \eqn{k} was expected to develop by \eqn{C (f_k - 1)}, with a standard error
#'   \eqn{\sqrt{C^{2 - \alpha} \sigma_k^2 + C^2 se(f_k)^2}} (process and parameter
#'   error, \eqn{\alpha} as in \code{\link{chain_ladder}}). The standardised
#'   difference (actual less expected, over its standard error) shows which origins
#'   moved more than the method allows for: beyond about 2 in either direction is
#'   worth a look. The total's standard error adds that the origins at the same age
#'   share a factor. An origin that has a single value, whose latest value is not on
#'   the latest diagonal (an old origin already fully developed, in a triangle with
#'   more origins than development periods), or whose previous age has no development
#'   factor in the earlier triangle, has no expected development and is left out of
#'   the total.
#' @param triangle A triangle of cumulative claims, as for \code{\link{chain_ladder}}.
#' @param ... Arguments passed to \code{chain_ladder()} for the earlier triangle,
#'   such as \code{average} or \code{periods}. An \code{exclude} matrix is given for
#'   the link ratios of \code{triangle}, as for \code{chain_ladder(triangle)}: the
#'   ratios of the earlier triangle are taken from it. \code{factors} entered by
#'   judgement are used for the development periods the earlier triangle has; those
#'   chosen with the latest diagonal in view are not a test of it.
#' @return An object of class \code{netsimr_reserve}: a list with \code{by_origin}, a
#'   data frame with each origin's claims at its previous age, the expected and the
#'   actual development, their difference, the ratio of actual to expected, the
#'   standard error of the expected development and the standardised difference;
#'   \code{total}, the same for all origins; and \code{chain_ladder}, the chain ladder
#'   of the earlier triangle.
#' @seealso \code{\link{chain_ladder}}; \code{\link{merz_wuthrich}} for the
#'   uncertainty of the next period's development.
#' @export
#' @examples
#' ave <- actual_vs_expected(raa_triangle)
#' ave
#' ave$by_origin[, c("origin", "expected", "actual", "z")]
actual_vs_expected <- function(triangle, ...) {
  checked <- reserving_check_triangle(triangle)
  C <- checked$triangle
  latest <- checked$latest
  m <- nrow(C)
  # the cells of the latest calendar diagonal, which in a triangle with more origins than
  # development periods are not every origin's latest value
  calendar <- reserving_calendar(latest, ncol(C))
  moved <- calendar$reached == calendar$newest
  previous <- C
  previous[cbind(which(moved), latest[moved])] <- NA
  has_previous <- moved & latest >= 2
  if (sum(has_previous) < 2) stop("The triangle needs at least two origins with two or more values.", call. = FALSE)
  rows <- rowSums(!is.na(previous)) > 0
  earlier <- reserving_trim_triangle(previous[rows, , drop = FALSE])
  arguments <- list(...)
  if (!is.null(arguments[["exclude"]])) {
    exclude <- arguments[["exclude"]]
    if (!is.matrix(exclude) || !identical(dim(exclude), c(m, ncol(C) - 1L))) {
      stop("exclude must be a logical matrix with a row per origin and a column per development factor.", call. = FALSE)
    }
    arguments[["exclude"]] <- exclude[rows, seq_len(ncol(earlier) - 1), drop = FALSE]
  }
  arguments <- reserving_carry_factors(arguments, C, earlier)
  cl <- do.call(chain_ladder, c(list(earlier), arguments))
  age <- latest - 1
  value_at <- function(i) if (has_previous[i]) C[i, age[i]] else NA_real_
  from <- vapply(seq_len(m), value_at, numeric(1))
  k <- ifelse(has_previous & age <= length(cl$factors), age, NA_integer_)
  factor <- unname(cl$factors[k])
  sigma <- unname(cl$sigma[k])
  factor_se <- unname(cl$factor_se[k])
  expected <- from * (factor - 1)
  actual <- ifelse(has_previous, C[cbind(seq_len(m), latest)] - from, NA_real_)
  process <- abs(from)^(2 - cl$alpha) * sigma^2
  parameter <- from^2 * factor_se^2
  se <- sqrt(process + parameter)
  difference <- actual - expected
  by_origin <- data.frame(
    origin = rownames(C), previous = from, expected = expected, actual = actual, difference = difference,
    actual_to_expected = ifelse(is.finite(expected) & expected != 0, actual / expected, NA_real_),
    se = se, z = ifelse(is.finite(se) & se > 0, difference / se, NA_real_),
    stringsAsFactors = FALSE, row.names = NULL
  )
  counted <- is.finite(expected)
  # the origins at the same age share the factor, so its parameter error adds up across them
  total_parameter <- sum(vapply(split(which(counted), k[counted]), function(rows) {
    sum(from[rows])^2 * factor_se[rows[1]]^2
  }, numeric(1)))
  total_se <- sqrt(sum(process[counted]) + total_parameter)
  total_expected <- sum(expected[counted])
  total_actual <- sum(actual[counted])
  total <- c(previous = sum(from[counted]), expected = total_expected, actual = total_actual,
             difference = total_actual - total_expected,
             actual_to_expected = if (total_expected != 0) total_actual / total_expected else NA_real_,
             se = total_se, z = if (total_se > 0) (total_actual - total_expected) / total_se else NA_real_)
  structure(list(method = "Actual vs expected development of the latest calendar period", by_origin = by_origin,
                 total = total, chain_ladder = cl), class = "netsimr_reserve")
}

#' Clark's growth curve reserves
#'
#' @description Reserves from a growth curve fitted to the incremental claims by
#'   maximum likelihood, after Clark (2003): the LDF method, with an ultimate for
#'   each origin, or the Cape Cod method, with one expected loss ratio on the
#'   premiums. Its standard errors have a process part and a parameter part.
#'
#' @details The share of an origin's ultimate developed by age \eqn{x} is a growth
#'   curve: the log-logistic \eqn{G(x) = x^\omega / (x^\omega + \theta^\omega)} or
#'   the Weibull \eqn{G(x) = 1 - e^{-(x / \theta)^\omega}}. The age is measured from
#'   the average date of the claims in an origin period, \code{offset} of a period
#'   after its start (a half for claims spread evenly over it), so the increment of
#'   development period \eqn{t} is expected to be
#'   \eqn{\mu_{it} = U_i (G(t - o) - G(t - 1 - o))}, with \eqn{G = 0} at ages up to 0.
#'   \eqn{U_i} is the ultimate of each origin (LDF method) or its premium times one
#'   expected loss ratio (Cape Cod method). The increments are taken to be
#'   over-dispersed Poisson: the parameters maximise
#'   \eqn{\sum c_{it} \log \mu_{it} - \mu_{it}}, so that each \eqn{U_i} (or the loss
#'   ratio) has a closed form given \eqn{\omega} and \eqn{\theta}, which are found
#'   numerically. The scale \eqn{\sigma^2} is the sum of the squared Pearson
#'   residuals over the degrees of freedom (the cells less the parameters).
#'
#'   When the origins are longer than the development periods, such as years developed by
#'   quarter, only part of an origin's claims have happened in its first periods. As in
#'   Clark's paper, \eqn{G} is then multiplied by the share of the origin that has passed,
#'   and the age is measured from the average date of that part: for claims spread evenly
#'   over a year of four quarters, \eqn{(t / 4) G(t / 2)} up to the fourth quarter and
#'   \eqn{G(t - 2)} after it.
#'
#'   The claims of an underwriting year happen over two years, as its policies are written
#'   over the year and each lasts a year. With \code{origins = "underwriting"}, Clark's
#'   formulas for policy years are used: with \eqn{u} the time in years, the share of the
#'   exposure that has passed is \eqn{u^2 / 2} in the first year and
#'   \eqn{1 - (2 - u)^2 / 2} in the second, and the ages are measured from the average
#'   date of the claims of that part, one year after the start once all has passed. The
#'   ultimate, and so the reserve, is then of all the policies of the origin, with the claims
#'   that are still to happen on them, and so is the premium.
#'
#'   The reserve of an origin is \eqn{U_i (G(T - o) - G(a_i - o))}, from its latest
#'   age \eqn{a_i} to the truncation age \eqn{T} (infinite by default; the growth
#'   curves can have long tails, so a finite truncation is often used with the LDF
#'   method). Its process variance is \eqn{\sigma^2} times the reserve; its parameter
#'   variance comes from the covariance of the parameters, \eqn{\sigma^2} times the
#'   inverse of minus the second derivatives of the log-likelihood, by the delta
#'   method. The results agree with the ChainLadder package's \code{ClarkLDF()} and
#'   \code{ClarkCapeCod()}.
#' @param triangle A triangle of cumulative claims, as for \code{\link{chain_ladder}}.
#' @param curve \code{"loglogistic"} (the default) or \code{"weibull"}.
#' @param premium The premium of each origin: needed by the Cape Cod method, and
#'   used for the loss ratios when given to the LDF method.
#' @param method \code{"ldf"} (the default) or \code{"cape cod"}.
#' @param truncation The age, in development periods, at which the curve is cut
#'   off and the claims are taken to be fully developed: at least the triangle's
#'   number of development periods, or \code{Inf} (the default) for none.
#' @param offset The average date of the claims in an origin period, as a share of
#'   the origin period from its start: 0.5 (the default) for claims spread evenly over it,
#'   0 to measure ages from the start. Not used for underwriting years.
#' @param origins What the origins are: \code{"accident"} (the default) for periods in which
#'   the claims happen, or \code{"underwriting"} for periods in which the policies are written,
#'   evenly over the period and each as long as it: yearly policies by underwriting year.
#' @return An object of class \code{netsimr_reserve}: a list with \code{by_origin},
#'   a data frame with each origin's latest claims, share developed, ultimate, IBNR,
#'   standard error, coefficient of variation and its process and parameter parts
#'   (and premium and ultimate loss ratio when there are premiums); \code{total};
#'   \code{parameters}, the curve's \eqn{\omega} and \eqn{\theta} (and the loss
#'   ratio of the Cape Cod method), \eqn{\sigma^2} and the degrees of freedom;
#'   \code{growth}, the fitted curve as a function of the age; \code{fitted} and
#'   \code{residuals}, the fitted increments and the Pearson residuals
#'   \eqn{(c - \mu) / \sqrt{\sigma^2 \mu}}, as triangles; and \code{covariance}.
#' @references Clark, D. R. (2003). LDF curve-fitting and stochastic reserving: a
#'   maximum likelihood approach. Casualty Actuarial Society Forum, Fall 2003,
#'   41-92.
#' @seealso \code{\link{chain_ladder}} and \code{\link{cape_cod}}.
#' @export
#' @examples
#' clark <- clark_growth(raa_triangle)
#' clark
#' clark$parameters
#'
#' # the Cape Cod method with a Weibull curve
#' premium <- c(50000, 52000, 54000, 56000, 58000, 60000, 62000, 64000, 66000, 68000)
#' clark_growth(raa_triangle, curve = "weibull", premium = premium, method = "cape cod")$total
#'
#' # the same figures read as underwriting years, whose claims happen over two years
#' clark_growth(raa_triangle, curve = "weibull", premium = premium, method = "cape cod",
#'              origins = "underwriting")$total
clark_growth <- function(triangle, curve = c("loglogistic", "weibull"), premium = NULL, method = c("ldf", "cape cod"),
                         truncation = Inf, offset = 0.5, origins = c("accident", "underwriting")) {
  origins <- match.arg(origins)
  if (origins == "underwriting" && !missing(offset)) {
    stop("offset is for accident periods: leave it out with origins = \"underwriting\".", call. = FALSE)
  }
  clark_growth_fit(triangle, match.arg(curve), premium, match.arg(method), truncation, offset, origins)
}

# The exposure of an origin at the end of development period `period` (Clark's Appendix B), with
# `step` development periods in an origin period: `share`, the part of the origin's claims that have
# happened by then, and `age`, the time since their average date, in development periods.
clark_exposure <- function(period, step, offset, origins) {
  if (origins == "underwriting") {
    u <- pmax(period, 0) / step
    to_come <- pmax(2 - u, 0)
    share <- ifelse(u <= 1, u^2 / 2, 1 - to_come^2 / 2)
    age <- ifelse(u <= 1, u / 3, (u - 1 + to_come^3 / 6) / share)
    return(list(share = share, age = age * step))
  }
  # the claims of accident periods are spread evenly over `spread` periods from the start
  spread <- step * min(1, 2 * offset)
  if (spread == 0) return(list(share = as.numeric(period > 0), age = pmax(period, 0)))
  list(share = pmin(pmax(period, 0) / spread, 1),
       age = pmax(ifelse(period >= spread, period - offset * step, period * (1 - offset * step / spread)), 0))
}

# The fit of clark_growth(). `step` is the number of development periods in an origin period, found
# from the triangle when it is NULL.
clark_growth_fit <- function(triangle, curve, premium, method, truncation, offset, origins = "accident", step = NULL) {
  checked <- reserving_check_triangle(triangle)
  C <- checked$triangle
  latest <- checked$latest
  m <- nrow(C)
  n <- ncol(C)
  if (!is.null(premium)) premium <- reserving_per_origin(premium, m, "premium", single = FALSE)
  if (method == "cape cod" && is.null(premium)) stop("The Cape Cod method needs the premium of each origin.", call. = FALSE)
  # (the oldest origin's latest age is n - offset; a truncation before n would take back
  # some of its claims, a negative reserve)
  if (!is.numeric(truncation) || length(truncation) != 1 || is.na(truncation) || truncation < n) {
    stop("truncation must be at least the triangle's last development period (", n, "), or Inf.", call. = FALSE)
  }
  if (!is.numeric(offset) || length(offset) != 1 || !is.finite(offset) || offset < 0 || offset >= 1) {
    stop("offset must be a share of a period, from 0 up to 1.", call. = FALSE)
  }
  if (is.null(step)) step <- reserving_origin_step(latest, n)
  # an origin with no claims yet has an ultimate of 0 by the LDF method; its cells would have a
  # mean of 0, which the likelihood cannot take, so the curve is fitted to the other origins
  if (method == "ldf") {
    zero <- which(apply(C, 1, function(r) all(r[!is.na(r)] == 0)))
    if (length(zero) == m) stop("Every origin's claims are 0: there is nothing to fit the growth curve to.", call. = FALSE)
    if (length(zero)) return(clark_add_zero_origins(
      clark_growth_fit(C[-zero, , drop = FALSE], curve, if (!is.null(premium)) premium[-zero], method, truncation, offset, origins, step),
      C, zero, latest, premium))
  }
  increments <- cbind(C[, 1], C[, -1, drop = FALSE] - C[, -n, drop = FALSE])
  dimnames(increments) <- dimnames(C)
  cells <- which(!is.na(increments), arr.ind = TRUE)
  origin_of <- cells[, 1]
  period_of <- cells[, 2]
  value <- increments[cells]
  growth <- function(period, omega, theta) {
    exposure <- clark_exposure(period, step, offset, origins)
    age <- exposure$age
    exposure$share * switch(curve,
      loglogistic = ifelse(age > 0, 1 / (1 + (theta / age)^omega), 0),
      weibull = -expm1(-(age / theta)^omega))
  }
  growth_to <- function(omega, theta) if (is.finite(truncation)) growth(truncation, omega, theta) else 1
  # the scale of the origins (their ultimates, or the premiums times the loss ratio) given the curve
  paid <- C[cbind(seq_len(m), latest)]
  scale_given <- function(omega, theta) {
    developed <- growth(latest, omega, theta)
    if (method == "ldf") {
      list(scale = paid / developed, elr = NA_real_)
    } else {
      elr <- sum(paid) / sum(premium * developed)
      list(scale = premium * elr, elr = elr)
    }
  }
  expected <- function(omega, theta, scale) {
    scale[origin_of] * (growth(period_of, omega, theta) - growth(period_of - 1, omega, theta))
  }
  negative_loglik <- function(p) {
    omega <- exp(p[1])
    theta <- exp(p[2])
    s <- scale_given(omega, theta)
    mu <- expected(omega, theta, s$scale)
    if (any(!is.finite(mu)) || any(mu <= 0)) return(1e300)
    -sum(value * log(mu) - mu)
  }
  # start from the age at which the chain ladder's development reaches a half
  start_theta <- max(1, n / 3)
  best <- NULL
  for (start in list(c(log(1.5), log(start_theta)), c(log(1), log(n / 2)), c(log(3), log(n / 4)))) {
    fit <- tryCatch(stats::optim(start, negative_loglik, method = "Nelder-Mead",
                                 control = list(maxit = 5000, reltol = 1e-14)), error = function(e) NULL)
    if (!is.null(fit)) {
      polished <- tryCatch(stats::optim(fit$par, negative_loglik, method = "BFGS", control = list(reltol = 1e-14)),
                           error = function(e) fit)
      if (polished$value <= fit$value) fit <- polished
      if (is.null(best) || fit$value < best$value) best <- fit
    }
  }
  if (is.null(best) || best$value >= 1e300) stop("The growth curve could not be fitted to the triangle.", call. = FALSE)
  omega <- exp(best$par[1])
  theta <- exp(best$par[2])
  s <- scale_given(omega, theta)
  mu <- expected(omega, theta, s$scale)
  parameters_count <- if (method == "ldf") m + 2 else 3
  df <- length(value) - parameters_count
  if (df <= 0) stop("The triangle has too few cells for the ", parameters_count, " parameters of the method.", call. = FALSE)
  misfit <- (value - mu)^2 / mu
  sigma2 <- sum(misfit) / df
  # a cell where the curve expects next to nothing, and the claims still move, makes the scale as large as one likes
  off_curve <- which.max(misfit)
  off_curve <- misfit[off_curve] > sum(misfit) / 2 && abs(value[off_curve]) > 100 * mu[off_curve]

  # the parameters, the reserve and its gradient: the scales (the ultimates, or the loss
  # ratio), then omega and theta
  full_parameters <- c(if (method == "ldf") s$scale else s$elr, omega, theta)
  unpack <- function(b) {
    k <- length(b)
    list(scale = if (method == "ldf") b[seq_len(m)] else premium * b[1], omega = b[k - 1], theta = b[k])
  }
  reserve_of <- function(b) {
    u <- unpack(b)
    u$scale * (growth_to(u$omega, u$theta) - growth(latest, u$omega, u$theta))
  }
  mean_of <- function(b) {
    u <- unpack(b)
    expected(u$omega, u$theta, u$scale)
  }
  jacobian <- function(f, b) {
    base <- f(b)
    vapply(seq_along(b), function(j) {
      h <- 1e-6 * max(abs(b[j]), 1e-8)
      up <- b
      down <- b
      up[j] <- b[j] + h
      down[j] <- b[j] - h
      (f(up) - f(down)) / (2 * h)
    }, numeric(length(base)))
  }
  # the derivatives of the curve with respect to omega and theta, a column each
  growth_derivatives <- function(period, omega, theta) {
    exposure <- clark_exposure(period, step, offset, origins)
    age <- exposure$age
    out <- matrix(0, length(age), 2)
    pos <- age > 0
    if (curve == "loglogistic") {
      r <- (theta / age[pos])^omega
      g <- r / (1 + r)^2
      out[pos, 1] <- -g * log(theta / age[pos])
      out[pos, 2] <- -g * omega / theta
    } else {
      z <- (age[pos] / theta)^omega
      g <- exp(-z) * z
      out[pos, 1] <- g * log(age[pos] / theta)
      out[pos, 2] <- -g * omega / theta
    }
    out * exposure$share
  }
  # the derivatives of each cell's mean with respect to the parameters
  mean_derivatives <- function(b) {
    u <- unpack(b)
    share <- growth(period_of, u$omega, u$theta) - growth(period_of - 1, u$omega, u$theta)
    d_share <- growth_derivatives(period_of, u$omega, u$theta) -
      growth_derivatives(period_of - 1, u$omega, u$theta)
    by_scale <- if (method == "ldf") {
      outer(origin_of, seq_len(m), "==") * share
    } else {
      cbind(premium[origin_of] * share)
    }
    cbind(by_scale, u$scale[origin_of] * d_share)
  }
  # the covariance of the parameters: sigma^2 times the inverse of minus the second
  # derivatives of the log-likelihood (Clark's observed information), from its gradient
  loglik_gradient <- function(b) colSums((value / mean_of(b) - 1) * mean_derivatives(b))
  hessian <- jacobian(loglik_gradient, full_parameters)
  hessian <- (hessian + t(hessian)) / 2
  # the ultimates (or the loss ratio) and the curve's parameters differ by many orders of
  # magnitude, which makes the information look singular to solve(): it is inverted
  # scaled to a unit diagonal, D (D I D)^-1 D with D = diag(I)^-1/2, which is the same
  # inverse
  information <- -hessian
  unit <- 1 / sqrt(abs(diag(information)))
  if (any(!is.finite(unit))) unit <- rep(1, length(unit))
  covariance <- tryCatch(sigma2 * unit * t(unit * solve(unit * t(unit * information))), error = function(e) {
    matrix(NA_real_, length(full_parameters), length(full_parameters))
  })
  reserve <- reserve_of(full_parameters)
  # (a row per origin, also when there is one)
  d_reserve <- matrix(jacobian(reserve_of, full_parameters), nrow = length(reserve))
  process <- sigma2 * pmax(reserve, 0)
  parameter <- rowSums((d_reserve %*% covariance) * d_reserve)
  total_parameter <- sum(colSums(d_reserve) %*% covariance * colSums(d_reserve))
  ultimate <- paid + reserve
  # (a covariance that is not one, of a fit at its edge, gives no standard error)
  root <- function(x) sqrt(ifelse(x < 0, NA_real_, x))
  se <- root(process + parameter)
  developed <- growth(latest, omega, theta) / growth_to(omega, theta)
  by_origin <- data.frame(
    origin = rownames(C), latest = paid, developed = developed, ultimate = ultimate, ibnr = reserve,
    se = se, cv = ifelse(reserve != 0, se / reserve, NA_real_), process_se = root(process), parameter_se = root(parameter),
    stringsAsFactors = FALSE, row.names = NULL
  )
  total_se <- root(sum(process) + total_parameter)
  total <- c(latest = sum(paid), developed = sum(paid) / sum(ultimate), ultimate = sum(ultimate), ibnr = sum(reserve),
             se = total_se, cv = if (sum(reserve) != 0) total_se / sum(reserve) else NA_real_,
             process_se = root(sum(process)), parameter_se = root(total_parameter))
  if (!is.null(premium)) {
    by_origin$premium <- premium
    by_origin$ultimate_loss_ratio <- ultimate / premium
    total[["premium"]] <- sum(premium)
    total[["ultimate_loss_ratio"]] <- sum(ultimate) / sum(premium)
  }
  fitted <- residuals <- increments
  fitted[] <- NA_real_
  residuals[] <- NA_real_
  fitted[cells] <- mu
  residuals[cells] <- (value - mu) / sqrt(sigma2 * mu)
  names(full_parameters) <- c(if (method == "ldf") paste0("ultimate_", rownames(C)) else "loss_ratio", "omega", "theta")
  dimnames(covariance) <- list(names(full_parameters), names(full_parameters))
  # a fit at the edge of the curve's range is not a usable development pattern (as ChainLadder's
  # ClarkLDF warns that the solution is constrained at the boundary): a curve that is a step,
  # or flat, or that develops only far beyond the triangle
  notes <- character()
  if (omega < 0.1 || omega > 20 || theta < 0.01 * n || theta > 100 * n) {
    notes <- paste0("The fitted curve is at the edge of its range (omega ", netsimr_fmt(omega, 3), ", theta ", netsimr_fmt(theta, 3),
                    "), so its ultimates are not reliable: check that the triangle is cumulative and that the offset and the kind of origins suit it.")
  } else if (off_curve) {
    notes <- paste0("The standard errors cannot be used: the claims still move, or fall, in development periods where the fitted curve ",
                    "expects almost none, and Clark's scale divides by what it expects. Try the other curve, or the chain ladder's standard error.")
  }
  if (length(notes)) warning(notes, call. = FALSE)
  structure(list(
    method = paste0("Clark ", if (method == "ldf") "LDF" else "Cape Cod", " method, ",
                    if (curve == "loglogistic") "log-logistic" else "Weibull", " curve",
                    if (origins == "underwriting") ", underwriting periods"),
    by_origin = by_origin, total = total,
    parameters = c(omega = omega, theta = theta, if (method == "cape cod") c(loss_ratio = s$elr), sigma2 = sigma2, df = df),
    # the share developed is 1 from the truncation age on, where the claims count as fully developed
    growth = function(age) pmin(growth(age, omega, theta) / growth_to(omega, theta), 1),
    notes = notes,
    fitted = fitted, residuals = residuals, covariance = covariance, triangle = C,
    curve = curve, truncation = truncation,
    offset = if (origins == "accident") offset, origins = origins
  ), class = "netsimr_reserve")
}

# A Clark LDF fit of the origins with claims, with the origins without claims (rows zero of
# the triangle C) put back with an ultimate of 0 and no error.
clark_add_zero_origins <- function(fit, C, zero, latest, premium) {
  m <- nrow(C)
  keep <- setdiff(seq_len(m), zero)
  b <- fit$by_origin
  out <- b[rep(1, m), , drop = FALSE]
  out[keep, ] <- b
  out$origin[zero] <- rownames(C)[zero]
  out$latest[zero] <- 0
  out$developed[zero] <- fit$growth(latest[zero])
  out[zero, c("ultimate", "ibnr", "se", "process_se", "parameter_se")] <- 0
  out$cv[zero] <- NA_real_
  if (!is.null(premium)) {
    out$premium[zero] <- premium[zero]
    out$ultimate_loss_ratio[zero] <- 0
    fit$total[["premium"]] <- sum(premium)
    fit$total[["ultimate_loss_ratio"]] <- fit$total[["ultimate"]] / sum(premium)
  }
  rownames(out) <- NULL
  fit$by_origin <- out
  grow <- function(x) {
    full <- matrix(NA_real_, m, ncol(x), dimnames = dimnames(C))
    full[keep, ] <- x
    full
  }
  fit$fitted <- grow(fit$fitted)
  fit$residuals <- grow(fit$residuals)
  fit$triangle <- C
  fit$notes <- c(fit$notes, paste0("Origin", if (length(zero) > 1) "s", " ", paste(rownames(C)[zero], collapse = ", "),
                                  if (length(zero) > 1) " have" else " has", " no claims yet: an ultimate of 0, and the curve is fitted to the others."))
  fit
}

#' Chain ladder for claims inflation
#'
#' @description The chain ladder of a triangle restated in today's money: past
#'   payments are brought to the level of the latest calendar period by past claims
#'   inflation, developed, and the future payments are then inflated by the expected
#'   future inflation, so that the reserve reflects inflation that differs from the
#'   past's.
#'
#' @details The chain ladder of nominal claims projects the average inflation of the
#'   past into the future. Here each incremental payment of calendar period \eqn{c}
#'   is multiplied by the inflation from \eqn{c} to the latest calendar period, the
#'   chain ladder of the restated cumulative triangle projects the future increments
#'   in today's money, and each is multiplied by the future inflation from the latest
#'   calendar period to its own. With no inflation the result is the chain ladder's.
#'
#'   A tail is paid over the periods after the triangle's last as its curve falls: in
#'   each, the share of the tail that the curve's factor of that period develops. For a
#'   tail factor given as a number, the exponential curve through the development factors
#'   has the shares. \code{tail_payments} sets others.
#'
#'   The payments of an inverse power curve fall more and more slowly, so future inflation
#'   can make them grow with time. The reserve would then depend mostly on
#'   \code{tail_periods}, the periods \code{chain_ladder()} extrapolates the curve over. By
#'   default such a tail is all paid in the period after the triangle's last, which may be
#'   too low a reserve, and a warning says so and gives the reserve with the curve followed.
#'   \code{tail_payments = "curve"} follows it all the same.
#' @param triangle A triangle of cumulative claims, as for \code{\link{chain_ladder}};
#'   paid claims, as incurred claims include case reserves that are not inflated by
#'   period.
#' @param past The past claims inflation: one rate per calendar period (0.05 for 5\%
#'   a period), or a rate for each step between consecutive calendar periods, oldest
#'   first (one fewer than the number of calendar periods).
#' @param future The future claims inflation per calendar period: one rate, or a rate
#'   for each future calendar period, nearest first. By default the same single rate as
#'   \code{past} when that is one rate, otherwise 0.
#' @param ... Arguments passed to \code{chain_ladder()} for the restated triangle,
#'   such as \code{average} or \code{tail}.
#' @param tail_payments When the tail is paid: \code{NULL} (the default) for as its curve
#'   falls, a number of periods to pay it evenly over (1 for all of it in the period after
#'   the triangle's last), the share paid in each period, or \code{"curve"} for as its
#'   curve falls even when inflation makes the payments grow.
#' @return An object of class \code{netsimr_reserve}: a list with \code{by_origin}, a
#'   data frame with each origin's latest claims, ultimate and IBNR, the IBNR in
#'   today's money (before future inflation) and the cost of future inflation;
#'   \code{total}; \code{chain_ladder}, the chain ladder of the restated triangle;
#'   \code{restated}, the triangle in today's money; \code{tail_payments}, the shares of the
#'   tail paid in each period after the triangle's last; and \code{notes}.
#' @seealso \code{\link{chain_ladder}}.
#' @export
#' @examples
#' # 5% a year in the past, 8% expected in the future
#' inflation_adjusted_chain_ladder(raa_triangle, past = 0.05, future = 0.08)
#'
#' # the same inflation for both is close to the plain chain ladder
#' inflation_adjusted_chain_ladder(raa_triangle, past = 0.05)$total[["ibnr"]]
#' chain_ladder(raa_triangle)$total[["ibnr"]]
inflation_adjusted_chain_ladder <- function(triangle, past = 0, future = if (length(past) == 1) past else 0, ..., tail_payments = NULL) {
  checked <- reserving_check_triangle(triangle)
  C <- checked$triangle
  latest <- checked$latest
  m <- nrow(C)
  now <- reserving_restate(C, latest, past)
  restated <- now$triangle
  cl <- chain_ladder(restated, ...)
  shares <- reserving_tail_shares(cl, tail_payments)
  ahead <- reserving_inflate(cl$full_triangle, C, latest, future, shares)
  ibnr <- ahead$ibnr
  ibnr_today <- ahead$ibnr_today
  paid <- C[cbind(seq_len(m), latest)]
  by_origin <- data.frame(
    origin = rownames(C), latest = paid, ultimate = paid + ibnr, ibnr = ibnr, ibnr_today = ibnr_today,
    future_inflation = ibnr - ibnr_today, stringsAsFactors = FALSE, row.names = NULL
  )
  total <- c(latest = sum(paid), ultimate = sum(paid) + sum(ibnr), ibnr = sum(ibnr), ibnr_today = sum(ibnr_today),
             future_inflation = sum(ibnr) - sum(ibnr_today))
  structure(list(method = "Chain ladder for claims inflation", by_origin = by_origin, total = total,
                 chain_ladder = cl, restated = restated, past = now$rates, future = ahead$rates,
                 tail_payments = ahead$shares, notes = ahead$notes),
            class = "netsimr_reserve")
}
