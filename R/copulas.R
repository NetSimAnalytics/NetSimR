##############
#Copulas with tail dependence for a portfolio of lines
##############

# The strength of an Archimedean copula with the Kendall's tau of a Gaussian copula of correlation r
copula_theta <- function(copula, tau) if (copula == "gumbel") 1 / (1 - tau) else 2 * tau / (1 - tau)

# n draws of k uniforms joined by a Gumbel copula, or by a Clayton copula turned round so that it is the
# large values that come together (Marshall and Olkin: a strength shared by the lines of each draw)
copula_archimedean <- function(copula, n, k, theta) {
  if (theta <= if (copula == "gumbel") 1 else 0) return(matrix(stats::runif(n * k), n, k))
  e <- matrix(stats::rexp(n * k), n, k)
  if (copula == "gumbel") {
    # a positive stable strength of index 1 / theta (Kanter's method)
    a <- 1 / theta
    angle <- stats::runif(n) * pi
    v <- sin(a * angle) / sin(angle)^(1 / a) * (sin((1 - a) * angle) / stats::rexp(n))^((1 - a) / a)
    return(exp(-(e / v)^a))
  }
  v <- stats::rgamma(n, 1 / theta)
  # (a strength of 0, from the rounding of a very small one, is a draw at the end of every line)
  u <- 1 - (1 + e / v)^(-1 / theta)
  u[v <= 0, ] <- 1
  u
}

#' Tail dependence of a copula
#'
#' @description How likely one line is to have its worst years when another does: the
#'   coefficient of upper tail dependence, the limit of the probability that one line is
#'   beyond its \eqn{q} quantile given that the other is beyond its own, as \eqn{q} goes to
#'   1. It is 0 for the Gaussian copula, however strong the correlation (below 1), so
#'   extreme years come one line at a time, and above 0 for the t, Gumbel and survival
#'   Clayton copulas.
#' @param copula \code{"gaussian"}, \code{"t"}, \code{"gumbel"} or \code{"survival clayton"}.
#' @param correlation The correlation of the pair, as \code{\link{simulate_portfolio}} takes it:
#'   the Gumbel and Clayton copulas have the Kendall's tau it gives,
#'   \eqn{\tau = (2 / \pi) \arcsin r}.
#' @param df The degrees of freedom of the t copula.
#' @return A data frame with a row for each correlation: the correlation, Kendall's tau, the
#'   copula's strength \code{theta} (NA for the Gaussian and t copulas) and the tail
#'   dependence.
#' @references McNeil, A. J., Frey, R. and Embrechts, P. (2015). Quantitative Risk Management,
#'   chapter 7. Princeton University Press.
#' @seealso \code{\link{simulate_portfolio}}, \code{\link{compare_copulas}}.
#' @export
#' @examples
#' copula_tail_dependence("gaussian", 0.5)
#' copula_tail_dependence("t", 0.5, df = 4)
#' copula_tail_dependence("gumbel", c(0.25, 0.5, 0.75))
copula_tail_dependence <- function(copula = c("gaussian", "t", "gumbel", "survival clayton"), correlation, df = 4) {
  copula <- match.arg(copula)
  if (!is.numeric(correlation) || any(!is.finite(correlation)) || any(abs(correlation) >= 1)) {
    stop("correlation must be above -1 and below 1.", call. = FALSE)
  }
  if (copula == "t" && (!is.numeric(df) || length(df) != 1 || !is.finite(df) || df <= 0)) stop("df must be a positive number.", call. = FALSE)
  archimedean <- copula %in% c("gumbel", "survival clayton")
  if (archimedean && any(correlation < 0)) stop("The Gumbel and Clayton copulas need a correlation of at least 0.", call. = FALSE)
  r <- as.numeric(correlation)
  tau <- 2 / pi * asin(r)
  theta <- if (archimedean) copula_theta(copula, tau) else rep(NA_real_, length(r))
  dependence <- switch(copula,
                       gaussian = rep(0, length(r)),
                       t = 2 * stats::pt(-sqrt((df + 1) * (1 - r) / (1 + r)), df + 1),
                       gumbel = 2 - 2^(1 / theta),
                       `survival clayton` = ifelse(theta > 0, 2^(-1 / theta), 0))
  data.frame(correlation = r, tau = tau, theta = theta, tail_dependence = dependence)
}

# For each pair of lines, the share of one's worst years that are the other's too, at each level, in a
# portfolio's simulations, beside the copula's limit
portfolio_dependence <- function(joined, R, copula, df, levels = c(0.95, 0.99)) {
  k <- ncol(R)
  n <- nrow(joined)
  pairs <- which(upper.tri(R), arr.ind = TRUE)
  limits <- if (copula == "as given") data.frame(correlation = R[pairs], tau = NA_real_, tail_dependence = NA_real_) else
    copula_tail_dependence(copula, R[pairs], if (is.null(df)) 4 else df)
  out <- data.frame(line = colnames(R)[pairs[, 1]], with = colnames(R)[pairs[, 2]], limits[c("correlation", "tau", "tail_dependence")], stringsAsFactors = FALSE)
  for (level in levels) {
    worst <- max(1, floor(n * (1 - level) + 1e-9))
    # how much of each year is among the line's worst: all of it, or an even part for the years tied at the
    # edge, such as those without a claim of a line that has few (in the order of the rows, the same years
    # without claims would be the worst of every line)
    among <- lapply(joined, function(x) {
      edge <- sort(x, partial = n - worst + 1)[n - worst + 1]
      (x > edge) + (x == edge) * (worst - sum(x > edge)) / sum(x == edge)
    })
    out[[paste0("shared_", 100 * level)]] <- vapply(seq_len(nrow(pairs)), function(i) sum(among[[pairs[i, 1]]] * among[[pairs[i, 2]]]) / worst, numeric(1))
  }
  out
}

#' The capital of a portfolio under different copulas
#'
#' @description Joins the same simulated lines with each copula in turn, at the same
#'   strength, to show how much of the capital, and of each line's share of it, rests on the
#'   choice of copula.
#' @param lines,correlation,df,n,level,seed As for \code{\link{simulate_portfolio}}. The
#'   Gumbel and Clayton copulas take one correlation for every pair of lines, at least 0;
#'   without it they are left out, with a note.
#' @param copulas The copulas to compare.
#' @return A list of class \code{netsimr_copula_comparison}: \code{summary}, a data frame with
#'   a row for each copula: the tail dependence of a pair (the mean over the pairs), the
#'   total's VaR and TVaR and the diversification benefit as a share; \code{allocation},
#'   each line's share of the TVaR, a column for each copula; and \code{notes}.
#' @seealso \code{\link{simulate_portfolio}}, \code{\link{copula_tail_dependence}}.
#' @export
#' @examples
#' lines <- list(
#'   motor = list(frequency = "Poisson", frequency_params = 50,
#'                severity = "LogNormal", severity_params = c(8, 1)),
#'   property = list(frequency = "Poisson", frequency_params = 5,
#'                   severity = "Pareto", severity_params = c(1.8, 20000))
#' )
#' compare_copulas(lines, correlation = 0.5, n = 10000, seed = 1)
compare_copulas <- function(lines, correlation = 0.25, copulas = c("gaussian", "t", "gumbel", "survival clayton"), df = 4, n = 10000, level = 0.995,
                            seed = NULL) {
  copulas <- match.arg(copulas, several.ok = TRUE)
  copula_comparison(simulate_portfolio(lines, correlation, "gaussian", df, n, level, seed), correlation, copulas, df, seed)
}

# The comparison from a portfolio already simulated, which is the row of its own copula: its lines joined
# again by each of the others
copula_comparison <- function(known, correlation, copulas = c("gaussian", "t", "gumbel", "survival clayton"), df = 4, seed = NULL) {
  marginals <- as.list(known$losses[names(known$losses) != "total"])
  n <- known$n
  level <- known$level
  notes <- character(0)
  runs <- list()
  for (copula in copulas) {
    if (identical(copula, known$copula)) {
      runs[[copula]] <- known
      next
    }
    run <- tryCatch(simulate_portfolio(marginals, correlation, copula, df, n, level, seed), netsimr_copula_strength = function(e) e)
    if (inherits(run, "error")) notes <- c(notes, conditionMessage(run)) else runs[[copula]] <- run
  }
  if (!length(runs)) stop(notes[1], call. = FALSE)
  one <- function(copula) {
    p <- runs[[copula]]
    total <- p$summary[p$summary$line == "total", ]
    data.frame(copula = copula, tail_dependence = mean(p$dependence$tail_dependence), var = total$var, tvar = total$tvar,
               diversification = p$diversification[["benefit_share"]], stringsAsFactors = FALSE)
  }
  allocation <- data.frame(line = names(marginals), stringsAsFactors = FALSE)
  for (copula in names(runs)) allocation[[copula]] <- runs[[copula]]$summary$capital_share[seq_along(marginals)]
  structure(list(summary = do.call(rbind, lapply(names(runs), one)), allocation = allocation, level = level, n = n, notes = unique(notes)),
            class = "netsimr_copula_comparison")
}

#' @export
#' @keywords internal
print.netsimr_copula_comparison <- function(x, ...) {
  s <- x$summary
  cat("The same lines joined by each copula, at", paste0(format(100 * x$level), "%:"), "\n\n")
  print(data.frame(Copula = s$copula, `Tail dependence` = sprintf("%.3f", s$tail_dependence), VaR = print_amount(s$var), TVaR = print_amount(s$tvar),
                   Diversification = netsimr_percent(s$diversification), check.names = FALSE), row.names = FALSE)
  for (note in x$notes) cat("\n", note, "\n", sep = "")
  invisible(x)
}
