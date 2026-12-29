# Several lines of business with dependence between them: each line's annual losses are
# simulated on their own, then reordered so that their ranks follow a copula.

#' Simulate a portfolio of dependent lines
#'
#' @description Simulates the annual losses of several lines of business, each with its
#'   own frequency and severity, and joins them with a Gaussian, t, Gumbel or survival
#'   Clayton copula, for the capital of the portfolio: its value at risk and tail value at risk, the
#'   diversification between the lines, and each line's share of the capital.
#'
#' @details Each line is simulated on its own, by \code{\link{simulate_claims}} (or
#'   given as a vector of simulated losses). The lines are then joined by
#'   reordering: \code{n} draws from the copula give, for each line, the rank its
#'   losses take in each simulation, and the line's simulated losses are put in that
#'   order. Each line keeps exactly the distribution it was simulated with, and the
#'   ranks of the lines follow the copula: with the Gaussian copula, normal draws
#'   with the given correlation matrix; with the t copula, the same divided by a
#'   shared \eqn{\sqrt{W / \nu}}, \eqn{W} chi-squared with \eqn{\nu} degrees of
#'   freedom, which makes large losses in several lines at once more likely (tail
#'   dependence). The Gumbel copula and the Clayton copula turned round (survival) are
#'   dependent in the upper tail, where the large losses are, and less so among the good
#'   years; they have one strength for every pair of lines, that with the Kendall's tau
#'   \eqn{(2 / \pi) \arcsin r} of the correlation \eqn{r}, which is at least 0. The result's
#'   \code{dependence} shows how often the worst years of each pair fall together
#'   (\code{\link{copula_tail_dependence}}, \code{\link{compare_copulas}}).
#'
#'   This is the reordering used in capital models (the method of
#'   Iman and Conover with the copula's ranks).
#'
#'   Losses that were simulated together, such as the lines of one economic scenario
#'   or capital model, already have a dependence, which the reordering replaces. With
#'   \code{copula = "as given"} no line is reordered: each simulation is the same row of
#'   every vector. A line that is simulated here is then independent of the others.
#'
#'   The value at risk at level \eqn{p} is the \eqn{p} quantile, and the tail value
#'   at risk the mean of the worst \eqn{1 - p} of the simulations (the expected
#'   shortfall: for 0.995, the worst 0.5\%), which for a line that is zero in most
#'   years is not its mean. The diversification benefit is the sum of the lines' VaR
#'   less the total's VaR. Each line's capital is its mean loss in the simulations
#'   with the worst totals (co-TVaR, the Euler allocation of the TVaR), so the lines'
#'   capitals add up to the total's TVaR.
#' @param lines A named list with one element per line: a list of arguments of
#'   \code{\link{simulate_claims}} (without \code{n_sims} and \code{seed}), whose
#'   \code{total_claims} are the line's losses, or a numeric vector of \code{n}
#'   simulated losses. A line may not be called \code{"total"} (in any case), the
#'   name of the portfolio's total.
#' @param correlation The correlation between the lines' copula draws: a matrix with a
#'   row and a column per line, symmetric and positive definite with ones on the
#'   diagonal, or one number for every pair of lines. A matrix with row and column
#'   names is matched to the lines by name. Not used with \code{copula = "as given"}.
#' @param copula \code{"gaussian"} (the default), \code{"t"}, \code{"gumbel"},
#'   \code{"survival clayton"}, or \code{"as given"} to keep the order the losses have.
#' @param df The degrees of freedom of the t copula: the lower, the stronger the
#'   dependence in the tail.
#' @param n The number of simulations.
#' @param level The level of the value at risk and the tail value at risk, such as
#'   0.995 (the default) for 1 in 200 years.
#' @param seed A whole number for a reproducible run, or \code{NULL} (the default) to
#'   use the current random number stream. The stream of the R session is restored
#'   after a run with a seed.
#' @return An object of class \code{netsimr_portfolio}, a list with \code{losses}, a
#'   data frame with a column per line and the \code{total}, one row per simulation;
#'   \code{summary}, a data frame with the mean, standard deviation, VaR and TVaR of
#'   each line and of the total, each line's capital (co-TVaR) and its share;
#'   \code{diversification}, the benefit in amount and as a share of the lines' VaR (NA when
#'   that is not above 0);
#'   \code{dependence}, a data frame with a row for each pair of lines: the correlation,
#'   Kendall's tau, the copula's tail dependence and the share of one line's worst 5\% and 1\%
#'   of years that are the other's too;
#'   and the copula settings. With \code{copula = "as given"} the correlation is measured: that of
#'   the Gaussian copula with the lines' rank correlation (Spearman's); Kendall's tau and the
#'   tail dependence are NA.
#' @references Iman, R. L. and Conover, W. J. (1982). A distribution-free approach to
#'   inducing rank correlation among input variables. Communications in Statistics -
#'   Simulation and Computation 11(3), 311-334.
#' @seealso \code{\link{simulate_claims}}; \code{\link{allocate_capital}} for other ways to share the capital.
#' @export
#' @examples
#' lines <- list(
#'   motor = list(frequency = "Poisson", frequency_params = 50,
#'                severity = "LogNormal", severity_params = c(8, 1)),
#'   property = list(frequency = "Poisson", frequency_params = 5,
#'                   severity = "Pareto", severity_params = c(1.8, 20000))
#' )
#' portfolio <- simulate_portfolio(lines, correlation = 0.3, n = 20000, seed = 1)
#' portfolio
#'
#' # stronger dependence in the tail with a t copula
#' tail <- simulate_portfolio(lines, correlation = 0.3, copula = "t", df = 3, n = 20000, seed = 1)
#' tail$diversification
simulate_portfolio <- function(lines, correlation = 0, copula = c("gaussian", "t", "gumbel", "survival clayton", "as given"), df = 4, n = 10000, level = 0.995,
                               seed = NULL) {
  copula <- match.arg(copula)
  given <- copula == "as given"
  if (given && !identical(as.numeric(correlation), 0)) stop("correlation is not used with copula = \"as given\": the lines keep the dependence their losses have.", call. = FALSE)
  if (!is.list(lines) || length(lines) < 2 || is.null(names(lines)) || any(!nzchar(names(lines))) ||
      anyDuplicated(names(lines))) {
    stop("lines must be a list of at least two lines, each with its own name.", call. = FALSE)
  }
  if (any(tolower(names(lines)) == "total")) {
    stop("A line cannot be called '", names(lines)[tolower(names(lines)) == "total"][1],
         "': the portfolio's total has that name.", call. = FALSE)
  }
  if (!is.numeric(n) || length(n) != 1 || !is.finite(n) || n < 2 || n != round(n)) {
    stop("n must be a whole number of at least 2.", call. = FALSE)
  }
  check_probability(level, "level")
  if (copula == "t" && (!is.numeric(df) || length(df) != 1 || !is.finite(df) || df <= 0)) {
    stop("df must be a positive number.", call. = FALSE)
  }
  k <- length(lines)
  R <- portfolio_correlation(correlation, names(lines))
  archimedean <- copula %in% c("gumbel", "survival clayton")
  if (archimedean && (R[1, 2] < 0 || diff(range(R[upper.tri(R)])) > 1e-12)) {
    stop(structure(class = c("netsimr_copula_strength", "error", "condition"), list(
      message = "The Gumbel and Clayton copulas have one strength for every pair of lines: give one correlation, of at least 0.", call = NULL)))
  }

  if (!is.null(seed)) {
    check_seed(seed)
    netsimr_local_seed(seed)
  }

  # each line's losses, on their own (a line's own seed comes from this stream)
  losses <- lapply(names(lines), function(name) {
    line <- lines[[name]]
    if (is.numeric(line)) {
      if (length(line) != n || any(!is.finite(line))) {
        stop("The losses of line '", name, "' must be ", n, " finite numbers, one per simulation.", call. = FALSE)
      }
      return(as.numeric(line))
    }
    if (!is.list(line)) stop("Line '", name, "' must be a list of simulate_claims() arguments or a numeric vector.", call. = FALSE)
    if (any(c("n_sims", "seed") %in% names(line))) {
      stop("Line '", name, "' must not set n_sims or seed: simulate_portfolio() sets them.", call. = FALSE)
    }
    simulated <- tryCatch(
      do.call(simulate_claims, c(list(n_sims = n, seed = sample.int(.Machine$integer.max, 1L)), line)),
      error = function(e) stop("Line '", name, "' could not be simulated: ", conditionMessage(e), call. = FALSE)
    )
    simulated$total_claims
  })
  names(losses) <- names(lines)

  # the copula's draws, and each line's losses in the order of their ranks
  if (given) {
    joined <- losses
  } else if (archimedean) {
    z <- copula_archimedean(copula, n, k, copula_theta(copula, 2 / pi * asin(R[1, 2])))
  } else {
    z <- matrix(stats::rnorm(n * k), n, k) %*% chol(R)
    if (copula == "t") z <- z / sqrt(stats::rchisq(n, df) / df)
  }
  if (!given) joined <- lapply(seq_len(k), function(j) sort(losses[[j]])[rank(z[, j], ties.method = "first")])
  joined <- as.data.frame(stats::setNames(joined, names(lines)), check.names = FALSE)
  if (given) R <- portfolio_rank_correlation(joined)
  joined$total <- rowSums(joined)

  # risk measures and the allocation of the TVaR
  # (the TVaR is the mean of the worst share 1 - level of the simulations, so an atom at
  # the VaR, such as the zero of a line with losses in a few years, is not taken whole)
  var_of <- function(x) stats::quantile(x, level, names = FALSE, type = 7)
  worst <- max(1L, as.integer(ceiling(n * (1 - level) - 1e-9)))
  tvar_of <- function(x) mean(sort(x, decreasing = TRUE)[seq_len(worst)])
  tail <- order(joined$total, decreasing = TRUE)[seq_len(worst)]
  columns <- c(names(lines), "total")
  summary <- data.frame(
    line = columns,
    mean = vapply(columns, function(cn) mean(joined[[cn]]), numeric(1)),
    sd = vapply(columns, function(cn) stats::sd(joined[[cn]]), numeric(1)),
    var = vapply(columns, function(cn) var_of(joined[[cn]]), numeric(1)),
    tvar = vapply(columns, function(cn) tvar_of(joined[[cn]]), numeric(1)),
    capital = vapply(columns, function(cn) mean(joined[[cn]][tail]), numeric(1)),
    stringsAsFactors = FALSE, row.names = NULL
  )
  summary$capital_share <- summary$capital / summary$capital[k + 1]
  stand_alone <- sum(summary$var[seq_len(k)])
  benefit <- stand_alone - summary$var[k + 1]
  structure(list(
    losses = joined, summary = summary,
    diversification = c(stand_alone_var = stand_alone, total_var = summary$var[k + 1], benefit = benefit,
                        # (a share of nothing, or of a profit, says nothing)
                        benefit_share = if (stand_alone > 0) benefit / stand_alone else NA_real_),
    dependence = portfolio_dependence(joined[names(lines)], R, copula, if (copula == "t") df),
    correlation = R, copula = copula, df = if (copula == "t") df, level = level, n = n,
    # the number of simulated years the TVaR and its allocation are the mean of
    tail_years = worst
  ), class = "netsimr_portfolio")
}

# The correlations of lines as their losses are: of the Gaussian copula with the same rank correlation
# (Spearman's), to compare with one chosen. A line that is the same every year has none.
portfolio_rank_correlation <- function(losses) {
  same <- vapply(losses, function(x) min(x) == max(x), logical(1))
  R <- diag(length(losses))
  dimnames(R) <- list(names(losses), names(losses))
  if (sum(!same) > 1) R[!same, !same] <- 2 * sin(pi / 6 * stats::cor(vapply(losses[!same], rank, numeric(length(losses[[1]])))))
  diag(R) <- 1
  R
}

# The correlation matrix of the copula, from one number for every pair or a matrix.
portfolio_correlation <- function(correlation, names) {
  k <- length(names)
  if (is.numeric(correlation) && length(correlation) == 1 && is.null(dim(correlation))) {
    if (!is.finite(correlation) || correlation <= -1 / (k - 1) || correlation >= 1) {
      stop("A single correlation for ", k, " lines must be above ", format(-1 / (k - 1), digits = 3),
           " and below 1.", call. = FALSE)
    }
    R <- matrix(correlation, k, k)
    diag(R) <- 1
  } else {
    R <- correlation
    if (!is.matrix(R) || !is.numeric(R) || !identical(dim(R), c(k, k)) || any(!is.finite(R))) {
      stop("correlation must be one number or a ", k, " by ", k, " matrix.", call. = FALSE)
    }
    # a matrix with names is put in the order of the lines
    given <- dimnames(R)
    if (!is.null(given[[1]]) || !is.null(given[[2]])) {
      if (is.null(given[[1]]) || is.null(given[[2]]) || !identical(given[[1]], given[[2]]) ||
          !setequal(given[[1]], names) || anyDuplicated(given[[1]])) {
        stop("The row and column names of correlation must both be the names of the lines: ",
             paste(names, collapse = ", "), ".", call. = FALSE)
      }
      R <- R[names, names, drop = FALSE]
    }
    if (!isTRUE(all.equal(R, t(R), check.attributes = FALSE)) || any(abs(diag(R) - 1) > 1e-12) || any(abs(R) > 1)) {
      stop("correlation must be symmetric, with ones on the diagonal and values from -1 to 1.", call. = FALSE)
    }
  }
  if (inherits(tryCatch(chol(R), error = function(e) e), "error")) {
    stop("correlation must be positive definite: the correlations are not consistent with one another.", call. = FALSE)
  }
  dimnames(R) <- list(names, names)
  R
}

#' Print a simulated portfolio
#'
#' @param x The result of \code{\link{simulate_portfolio}}.
#' @param ... Not used.
#' @return \code{x}, invisibly.
#' @export
#' @keywords internal
print.netsimr_portfolio <- function(x, ...) {
  cat("Portfolio of ", length(x$summary$line) - 1, " lines, ", format(x$n, big.mark = ",", scientific = FALSE), " simulations, ",
      switch(x$copula, t = paste0("t copula (", format(x$df), " degrees of freedom)"), gumbel = "Gumbel copula",
             `survival clayton` = "survival Clayton copula", `as given` = "in the order given", "Gaussian copula"), "\n\n", sep = "")
  s <- x$summary
  shown <- data.frame(line = s$line, mean = print_amount(s$mean), sd = print_amount(s$sd), print_amount(s$var), print_amount(s$tvar),
                      capital = print_amount(s$capital), share = formatC(s$capital_share, format = "f", digits = 3),
                      check.names = FALSE, stringsAsFactors = FALSE)
  names(shown)[4:5] <- paste0(c("VaR ", "TVaR "), format(100 * x$level), "%")
  print(shown, row.names = FALSE, right = TRUE)
  d <- x$diversification
  cat("\nDiversification benefit: ", print_amount(d[["benefit"]]), " (", if (is.finite(d[["benefit_share"]])) paste(netsimr_percent(d[["benefit_share"]]), "of "),
      "the lines' VaR of ", print_amount(d[["stand_alone_var"]]), ")\n", sep = "")
  invisible(x)
}
