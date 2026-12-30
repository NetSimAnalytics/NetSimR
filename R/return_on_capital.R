##############
#The return each line of a portfolio earns on the capital it needs
##############

#' Return on capital by line of business
#'
#' @description Sets what each line of a simulated portfolio is expected to earn, its premium less its
#'   expenses and expected losses, against its share of the portfolio's capital, and gives the premium
#'   each line needs for a target return.
#' @param portfolio The result of \code{\link{simulate_portfolio}}, or a data frame of simulated losses
#'   with a column per line and a row per year.
#' @param premium The premium of each line, for the same year and the same share of the business as its
#'   losses (net of the cost of reinsurance, where the losses are net of it): a number per line, in the
#'   order of the lines or named by them. \code{NA} for a line whose premium is not known, and NULL (the
#'   default) for all of them: the premium needed is given all the same.
#' @param expenses The expenses and commission of each line as a share of its premium, such as 0.3: one
#'   for all the lines, or one per line, as \code{premium}. 0 by default.
#' @param target The return on capital aimed at, 0.1 by default.
#' @param measure \code{"tvar"} (the default) or \code{"var"}.
#' @param methods How the capital is shared, as in \code{\link{allocate_capital}}. The returns are given
#'   by each method, and the figures of \code{by_line} are of the first.
#' @param level The level of the measure, such as 0.995; by default that of the portfolio.
#' @return An object of class \code{netsimr_return_on_capital}, a list with \code{by_line}, a data frame
#'   with a row per line and the \code{total}: \code{premium}, \code{expenses} (an amount),
#'   \code{expected_loss}, \code{expected_result}, \code{capital}, \code{return_on_capital},
#'   \code{return_low} and \code{return_high}, its 95\% range from the number of simulations, which
#'   leaves a doubt in the capital and in the expected loss (for Euler's method with the TVaR, NA for the
#'   others), and \code{premium_for_target};
#'   \code{returns}, the return of each line by each method; and the \code{target}, the
#'   \code{measure}, the \code{level} and the \code{methods}.
#' @details The capital is the measure of the losses less their mean: the expected loss is paid from the
#'   premium, and the capital is for what is beyond it. (\code{\link{allocate_capital}} shares the whole
#'   measure, the expected loss included.) The expected result is before tax and the income of
#'   investments, and the capital is for the losses simulated only: not for reserves, assets or other
#'   risks.
#'
#'   With Euler's method, a line whose return is above the total's raises the portfolio's return when it
#'   grows by a little, and one below it lowers it (Tasche, 2008). The other methods do not have this
#'   property in general.
#'
#'   The premium for the target is \eqn{(m + rK) / (1 - e)}, with the line's expected loss \eqn{m},
#'   capital \eqn{K} and share of expenses \eqn{e}, and the target \eqn{r}. A line that is expected to
#'   offset the others' bad years can have no capital, or less than none: it has no return, and its
#'   premium for the target is below its expected cost.
#' @references Tasche, D. (2008) Capital allocation to business units and sub-portfolios: the Euler
#'   principle. In Resti, A. (ed.) Pillar II in the New Basel Accord. Risk Books.
#' @seealso \code{\link{simulate_portfolio}}, \code{\link{allocate_capital}}.
#' @export
#' @examples
#' lines <- list(
#'   motor = list(frequency = "Poisson", frequency_params = 50,
#'                severity = "LogNormal", severity_params = c(8, 1)),
#'   property = list(frequency = "Poisson", frequency_params = 5,
#'                   severity = "Pareto", severity_params = c(1.8, 20000))
#' )
#' portfolio <- simulate_portfolio(lines, correlation = 0.3, n = 20000, seed = 1)
#' return_on_capital(portfolio, premium = c(motor = 420000, property = 480000),
#'                   expenses = c(motor = 0.25, property = 0.3), target = 0.1)
return_on_capital <- function(portfolio, premium = NULL, expenses = 0, target = 0.1, measure = c("tvar", "var"),
                              methods = c("euler", "covariance", "proportional", "marginal", "shapley"), level = NULL) {
  measure <- match.arg(measure)
  methods <- match.arg(methods, several.ok = TRUE)
  own_years <- NULL
  if (inherits(portfolio, "netsimr_portfolio")) {
    if (is.null(level)) level <- portfolio$level
    # (a catastrophe table of fewer years than the simulations, which repeat it)
    own_years <- portfolio$table_years
    losses <- portfolio$losses[names(portfolio$losses) != "total"]
  } else losses <- portfolio
  if (!is.data.frame(losses) || ncol(losses) < 2 || nrow(losses) < 2 || !all(vapply(losses, is.numeric, logical(1)))) {
    stop("portfolio must be the result of simulate_portfolio(), or a data frame of losses with a column per line.", call. = FALSE)
  }
  names <- names(losses)
  premium <- roc_by_line(if (is.null(premium)) NA_real_ else premium, names, "premium", missing = TRUE)
  if (any(premium < 0, na.rm = TRUE)) stop("premium must be at least 0.", call. = FALSE)
  expenses <- roc_by_line(expenses, names, "expenses")
  if (any(expenses < 0 | expenses >= 1)) stop("expenses must be shares of the premium, from 0 to below 1: 0.3 for 30%.", call. = FALSE)
  if (!is.numeric(target) || length(target) != 1 || !is.finite(target) || target < 0) stop("target must be a return of at least 0: 0.1 for 10%.", call. = FALSE)

  roc_results(roc_shared(losses, measure, methods, level, own_years), premium, expenses, target)
}

# The capital of return_on_capital(), which takes the time, without the premiums, expenses and target: the lines'
# expected losses (`means`), and the capital beyond them by each method (`capital`, a row per line and the total) with
# the simulation error of Euler's and of the means (`error`, NULL where it is not known).
roc_shared <- function(losses, measure, methods, level, own_years = NULL) {
  names <- names(losses)
  means <- colMeans(losses)
  # what is shared is the capital beyond the expected losses: a line's losses less their mean
  beyond <- as.data.frame(mapply(`-`, losses, means, SIMPLIFY = FALSE), check.names = FALSE, col.names = names)
  names(beyond) <- names
  shared <- allocate_capital(beyond, measure, methods, level)
  list(means = means, capital = shared$amounts[methods], error = if ("euler" %in% methods && measure == "tvar") roc_capital_error(beyond, shared$level, own_years),
       measure = measure, level = shared$level, methods = methods, n = nrow(losses))
}

# The returns on the capital of roc_shared(), with a premium and a share of expenses for each line. The figures by line
# are of the method named, the first of its methods by default.
roc_results <- function(shared, premium, expenses, target, method = shared$methods[1]) {
  means <- shared$means
  methods <- c(method, setdiff(shared$methods, method))
  result <- premium * (1 - expenses) - means
  returned <- function(result, capital) ifelse(is.finite(capital) & capital > 0, result / capital, NA_real_)
  with_total <- function(x) c(unname(x), sum(x))

  capital <- shared$capital[[method]]
  result <- with_total(result)
  ends <- roc_range(result, capital, if (method == "euler") shared$error)
  by_line <- data.frame(line = c(names(means), "total"), premium = with_total(premium), expenses = with_total(premium * expenses), expected_loss = with_total(means),
                        expected_result = result, capital = capital, return_on_capital = returned(result, capital),
                        return_low = ends$low, return_high = ends$high,
                        premium_for_target = with_total((means + target * capital[seq_along(means)]) / (1 - expenses)), stringsAsFactors = FALSE)
  returns <- data.frame(line = by_line$line, lapply(shared$capital[methods], function(k) returned(result, k)), stringsAsFactors = FALSE)
  structure(list(by_line = by_line, returns = returns, target = target, measure = shared$measure, level = shared$level, methods = methods, n = shared$n),
            class = "netsimr_return_on_capital")
}

# A number for each line: one for all of them, or one per line in their order or by their names.
roc_by_line <- function(x, lines, what, missing = FALSE) {
  if (is.list(x)) x <- unlist(x)
  if (is.logical(x) && all(is.na(x))) x <- as.numeric(x)
  if (!is.numeric(x) || any(is.infinite(x)) || (!missing && anyNA(x))) stop(what, " must be numbers.", call. = FALSE)
  if (is.null(names(x))) {
    if (length(x) == 1) x <- rep(x, length(lines))
    if (length(x) != length(lines)) stop(what, " must have a number per line: there are ", length(lines), " lines and ", length(x), " numbers.", call. = FALSE)
    return(stats::setNames(x, lines))
  }
  unknown <- setdiff(names(x), lines)
  if (length(unknown) || anyDuplicated(names(x))) {
    stop(what, if (length(unknown)) paste0(" is given for '", unknown[1], "', which is not a line of the portfolio.") else " is given twice for a line.", call. = FALSE)
  }
  absent <- setdiff(lines, names(x))
  if (length(absent) && !missing) stop(what, " is not given for the line '", absent[1], "'.", call. = FALSE)
  stats::setNames(x[lines], lines)
}

# The 95% range of a return, the ratio of a result and a capital that both come from the simulation, by Fieller's theorem:
# the returns r at which result - r * capital is within 1.96 standard errors of 0. With a capital that could be as good as
# 0 the range has no end on one side, or on either.
roc_range <- function(result, capital, error) {
  none <- rep(NA_real_, length(capital))
  if (is.null(error)) return(list(low = none, high = none))
  a <- capital^2 - 1.96^2 * error$capital
  b <- result * capital - 1.96^2 * error$both
  inside <- b^2 - a * (result^2 - 1.96^2 * error$mean)
  root <- sqrt(pmax(inside, 0))
  one <- (b - root) / a
  other <- (b + root) / a
  low <- pmin(one, other)
  high <- pmax(one, other)
  open <- (a <= 0) %in% TRUE
  above <- open & (inside > 0 & result / capital >= high) %in% TRUE
  below <- open & (inside > 0 & result / capital <= low) %in% TRUE
  ends <- list(low = ifelse(!open, low, ifelse(above, high, -Inf)), high = ifelse(!open, high, ifelse(below, low, Inf)))
  known <- is.finite(result) & (capital > 0) %in% TRUE & is.finite(a)
  lapply(ends, function(x) ifelse(known, x, NA_real_))
}

# The simulation error of each line, and of the total: the variance of its capital (its co-TVaR less its mean), that of its
# mean, and the covariance of the capital with the result, which falls as the mean rises. The co-TVaR's is that of the mean of
# the worst years, and of where they start (a line whose losses at the VaR are far from their mean beyond it moves with that place).
roc_capital_error <- function(losses, level, own_years = NULL) {
  m <- cbind(as.matrix(losses), rowSums(losses))
  n <- nrow(m)
  worst <- max(1L, as.integer(ceiling(n * (1 - level) - 1e-9)))
  n_own <- min(n, own_years)
  years <- min(worst, n_own * (1 - level))
  if (worst < 3 || years <= 1) return(NULL)
  by_size <- order(m[, ncol(m)], decreasing = TRUE)
  tail <- m[by_size[seq_len(worst)], , drop = FALSE]
  half <- max(5, worst %/% 4)
  edge <- colMeans(m[by_size[seq(max(1, worst - half), min(n, worst + half))], , drop = FALSE])
  tvar <- (apply(tail, 2, stats::var) + level * (colMeans(tail) - edge)^2) / years
  means <- colMeans(m)
  mean <- colMeans(sweep(m, 2, means)^2) / n_own
  shared <- colMeans(sweep(tail, 2, edge) * sweep(tail, 2, means)) / n_own
  data.frame(capital = tvar - 2 * shared + mean, mean = mean, both = mean - shared, row.names = NULL)
}

#' @export
#' @keywords internal
print.netsimr_return_on_capital <- function(x, ...) {
  b <- x$by_line
  cat("Return on capital by line: ", if (x$measure == "tvar") "TVaR " else "VaR ", format(100 * x$level), "% less the expected loss, shared by ",
      roc_method_words[[x$methods[1]]], "\n\n", sep = "")
  shown <- data.frame(line = b$line, print_amount(b$premium), print_amount(b$expected_result), print_amount(b$capital), netsimr_percent(b$return_on_capital),
                      print_amount(b$premium_for_target), stringsAsFactors = FALSE)
  names(shown) <- c("Line", "Premium", "Expected result", "Capital", "Return", paste0("Premium for ", format(100 * x$target), "%"))
  print(shown, row.names = FALSE, right = TRUE)
  invisible(x)
}

# The methods of sharing in a sentence
roc_method_words <- c(euler = "Euler's method", covariance = "the covariance method", proportional = "the lines' own capital", marginal = "the last-in method",
                      shapley = "Shapley's method")
