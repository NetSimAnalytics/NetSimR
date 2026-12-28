##############
#The capital of a portfolio shared between its lines, by several methods
##############

# The methods of allocate_capital() and their names on the page
capital_allocation_methods <- c(euler = "Euler", covariance = "Covariance", proportional = "In proportion", marginal = "Last in", shapley = "Shapley")

#' Share a portfolio's capital between its lines
#'
#' @description Allocates the tail value at risk, or the value at risk, of a simulated portfolio to its
#'   lines by five methods, to see how far each line's share rests on the method chosen. Each method's
#'   amounts add up to the capital of the total.
#' @param portfolio The result of \code{\link{simulate_portfolio}}, or a data frame of simulated losses
#'   with a column per line and a row per year.
#' @param measure \code{"tvar"} (the default) or \code{"var"}.
#' @param methods Which methods, of \code{"euler"}, \code{"covariance"}, \code{"proportional"},
#'   \code{"marginal"} and \code{"shapley"}; all by default.
#' @param level The level of the measure, such as 0.995; by default that of the portfolio.
#' @return An object of class \code{netsimr_allocation}, a list with \code{amounts}, a data frame with a
#'   row per line and the \code{total}: its capital on its own (\code{stand_alone}) and a column per
#'   method; \code{shares}, the same as shares of the total; the \code{measure}, the \code{level}, the
#'   \code{capital} and \code{marginal_sum}, what the last-in capitals add up to before they are
#'   scaled.
#' @details
#'   \describe{
#'     \item{Euler}{A line's mean loss in the years that set the capital: the worst years for the TVaR
#'       (co-TVaR, the allocation of \code{\link{simulate_portfolio}}), and the years around the VaR
#'       for the VaR, scaled to add up to it. It is the rate at which the capital grows with the line,
#'       so it says whether a line earns its cost of capital at the margin.}
#'     \item{Covariance}{The line's mean, and of the capital above the mean the share of its covariance
#'       with the total in the total's variance. It is stable, but looks at all years and not at the
#'       bad ones.}
#'     \item{In proportion}{The capital each line would need on its own, scaled down alike, so every
#'       line has the same diversification.}
#'     \item{Last in}{What the capital falls by when the line is taken out of the portfolio, scaled to
#'       add up to the total.}
#'     \item{Shapley}{What the line adds to the capital, on average over every order in which the lines
#'       could join. It takes the capital of every combination of the lines, so at most 12 lines.}
#'   }
#'   The capital includes the expected loss, as the TVaR and the VaR do.
#' @references Tasche, D. (2008) Capital allocation to business units and sub-portfolios: the Euler
#'   principle. In Resti, A. (ed.) Pillar II in the New Basel Accord. Risk Books.
#'
#'   Denault, M. (2001) Coherent allocation of risk capital. Journal of Risk 4(1), 1--34.
#' @seealso \code{\link{simulate_portfolio}}; \code{\link{return_on_capital}} for what each line earns on its share.
#' @export
#' @examples
#' lines <- list(
#'   motor = list(frequency = "Poisson", frequency_params = 50,
#'                severity = "LogNormal", severity_params = c(8, 1)),
#'   property = list(frequency = "Poisson", frequency_params = 5,
#'                   severity = "Pareto", severity_params = c(1.8, 20000))
#' )
#' portfolio <- simulate_portfolio(lines, correlation = 0.3, n = 20000, seed = 1)
#' allocate_capital(portfolio)
allocate_capital <- function(portfolio, measure = c("tvar", "var"), methods = c("euler", "covariance", "proportional", "marginal", "shapley"), level = NULL) {
  measure <- match.arg(measure)
  methods <- match.arg(methods, several.ok = TRUE)
  if (inherits(portfolio, "netsimr_portfolio")) {
    losses <- portfolio$losses[names(portfolio$losses) != "total"]
    if (is.null(level)) level <- portfolio$level
  } else {
    losses <- portfolio
    if (!is.data.frame(losses) || ncol(losses) < 2 || nrow(losses) < 2) {
      stop("portfolio must be the result of simulate_portfolio(), or a data frame of losses with a column per line.", call. = FALSE)
    }
    if (is.null(level)) level <- 0.995
  }
  check_probability(level, "level")
  if (anyDuplicated(names(losses)) || "total" %in% names(losses)) stop("each line needs a name of its own, and none can be 'total'.", call. = FALSE)
  m <- as.matrix(losses)
  if (!is.numeric(m) || any(!is.finite(m))) stop("the losses must be finite numbers.", call. = FALSE)
  k <- ncol(m)
  n <- nrow(m)
  if ("shapley" %in% methods && k > 12) stop("the Shapley method takes at most 12 lines: leave it out of methods.", call. = FALSE)
  worst <- max(1L, as.integer(ceiling(n * (1 - level) - 1e-9)))
  risk <- function(x) {
    if (measure == "var") return(stats::quantile(x, level, names = FALSE, type = 7))
    mean(sort(x, partial = n - worst + 1)[(n - worst + 1):n])
  }
  total <- rowSums(m)
  capital <- risk(total)
  # (a share of nothing, or amounts that add up to 0 or less, cannot be scaled to the capital)
  scaled <- function(x) if (is.finite(sum(x)) && sum(x) > 0) x * capital / sum(x) else rep(NA_real_, k)
  alone <- apply(m, 2, risk)
  without <- if ("marginal" %in% methods) capital - vapply(seq_len(k), function(i) risk(total - m[, i]), numeric(1))
  amounts <- lapply(stats::setNames(nm = methods), function(method) {
    switch(method,
      euler = {
        by_size <- order(total, decreasing = TRUE)
        if (measure == "tvar") colMeans(m[by_size[seq_len(worst)], , drop = FALSE]) else {
          # (the years on either side of the VaR, as one year alone would be chance)
          at <- (1 - level) * (n - 1) + 1
          half <- min(at - 1, max(25, worst / 4))
          near <- seq(max(1, floor(at - half)), min(n, ceiling(at + half)))
          scaled(colMeans(m[by_size[near], , drop = FALSE]))
        }
      },
      covariance = {
        spread <- stats::var(total)
        means <- colMeans(m)
        if (spread > 0) means + as.numeric(stats::cov(m, total)) / spread * (capital - sum(means)) else means
      },
      proportional = scaled(alone),
      marginal = scaled(without),
      shapley = allocation_shapley(m, risk)
    )
  })
  out <- data.frame(line = c(colnames(m), "total"), stand_alone = c(alone, sum(alone)), stringsAsFactors = FALSE)
  for (method in methods) out[[method]] <- c(unname(amounts[[method]]), capital)
  shares <- out
  shares[-1] <- lapply(out[-1], function(x) x / x[k + 1])
  structure(list(amounts = out, shares = shares, measure = measure, level = level, capital = capital, methods = methods, n = n,
                 marginal_sum = if (!is.null(without)) sum(without)), class = "netsimr_allocation")
}

# The Shapley value of each column of `m` under the measure `risk` of a sum of columns: over every
# combination of the others, what the column adds, weighed by how many orders of joining lead to it.
allocation_shapley <- function(m, risk) {
  k <- ncol(m)
  sets <- seq_len(2^k) - 1
  value <- numeric(2^k)
  # (each combination's sum is one line added to that of a smaller one)
  measure <- function(i, set, total) {
    if (i > k) return(invisible(NULL))
    measure(i + 1, set, total)
    set <- set + 2^(i - 1)
    total <- total + m[, i]
    value[set + 1] <<- risk(total)
    measure(i + 1, set, total)
  }
  measure(1, 0, 0)
  size <- vapply(sets, function(s) sum(bitwAnd(s, 2^(seq_len(k) - 1)) > 0), numeric(1))
  vapply(seq_len(k), function(i) {
    bit <- 2^(i - 1)
    others <- sets[bitwAnd(sets, bit) == 0]
    weight <- exp(lfactorial(size[others + 1]) + lfactorial(k - size[others + 1] - 1) - lfactorial(k))
    sum(weight * (value[others + bit + 1] - value[others + 1]))
  }, numeric(1))
}

#' @export
#' @keywords internal
print.netsimr_allocation <- function(x, ...) {
  cat("Allocation of the ", if (x$measure == "tvar") "TVaR " else "VaR ", format(100 * x$level), "% of ", print_amount(x$capital), "\n\n", sep = "")
  a <- x$amounts
  shown <- data.frame(line = a$line, lapply(a[-1], print_amount), stringsAsFactors = FALSE)
  names(shown) <- c("Line", "On its own", capital_allocation_methods[x$methods])
  print(shown, row.names = FALSE, right = TRUE)
  invisible(x)
}

# The tool's allocations of a run: without the Shapley method where its combinations of the lines would take
# long, which `left_out` says.
pfo_allocation <- function(portfolio, measure = "tvar") {
  long <- pfo_shapley_long(portfolio)
  out <- allocate_capital(portfolio, measure, setdiff(names(capital_allocation_methods), if (!is.null(long)) "shapley"))
  out$left_out <- long
  out
}

# Why the Shapley method would take long for a run, NULL where it would not
pfo_shapley_long <- function(portfolio) {
  k <- ncol(portfolio$losses) - 1
  if (k > 12 || 2^k * portfolio$n > 1.5e8) {
    paste0("The Shapley method is left out: ", k, " lines have ", format(2^k, big.mark = ",", scientific = FALSE), " combinations, too many for this number of simulations.")
  }
}

# The allocations as the page and the report show them (the arguments of netsimr_table())
pfo_allocation_table <- function(x) {
  a <- x$amounts
  s <- x$shares
  cells <- function(i) c(list(if (a$line[i] == "total") "Total" else a$line[i], netsimr_amount(a$stand_alone[i], scale = a$stand_alone)), lapply(x$methods, function(method) {
    if (!is.finite(a[[method]][i])) return(netsimr_dash)
    # (the share under the amount: beside it the last methods would not fit the page)
    tagList(netsimr_amount(a[[method]][i], scale = a$stand_alone), if (a$line[i] != "total") tagList(tags$br(), tags$small(netsimr_percent(s[[method]][i], 0))))
  }))
  last <- nrow(a)
  name <- if (x$measure == "tvar") "TVaR" else "VaR"
  spread <- vapply(seq_len(last - 1), function(i) diff(range(unlist(s[i, x$methods]), na.rm = TRUE)), numeric(1))
  widest <- which.max(spread)
  list(header = c("Line", paste0(name, "\non its own"), unname(capital_allocation_methods[x$methods])), rows = lapply(seq_len(last - 1), cells), total = cells(last),
       note = c(paste0("Each method shares the total's ", name, " of ", netsimr_amount(x$capital), ", the expected loss included. Euler: the line's mean loss in the years ",
                       if (x$measure == "tvar") "beyond the VaR (co-TVaR)" else "around the VaR", ". Covariance: its mean, and its share of the total's variance. In proportion: its ",
                       name, " on its own, scaled. Last in: what the total falls by without it, scaled (they add up to ", netsimr_amount(x$marginal_sum), " before that). ",
                       if ("shapley" %in% x$methods) "Shapley: what it adds, over every order in which the lines could join."),
                # (no method has shares of a total of 0)
                if (length(widest) && is.finite(spread[widest])) paste0("The method matters most for ", a$line[widest], ", whose share runs from ",
                                                      netsimr_percent(min(unlist(s[widest, x$methods]), na.rm = TRUE), 0), " to ",
                                                      netsimr_percent(max(unlist(s[widest, x$methods]), na.rm = TRUE), 0), "."),
                x$left_out))
}
