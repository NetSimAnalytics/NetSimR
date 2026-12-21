# The claims development table of IFRS 17: the estimates of each origin's ultimate claims at
# each earlier year-end against the latest, reconciled to the liability for incurred claims.

#' IFRS 17 claims development table
#'
#' @description The disclosure of IFRS 17 paragraph 130: how the estimates of each
#'   origin's undiscounted ultimate claims have moved from one year-end to the next,
#'   less the claims paid, reconciled to the liability for incurred claims with the
#'   effect of discounting and the risk adjustment.
#'
#' @details The estimates are found by applying the method again to the triangle as it
#'   stood at each earlier year-end, with the development settings in \code{...}, the
#'   link ratios left out and the factors entered carried back where they exist.
#'   They are a reconstruction: what today's method would have said, not what was
#'   reported at the time. IFRS 17 asks for the previous estimates, so where those are
#'   on record give them in \code{ultimates}, which replaces the reconstructed ones.
#'
#'   An earlier triangle has fewer development periods, so it says nothing of the
#'   development beyond its last. With \code{beyond = "latest"} (the default) that
#'   development is taken from the latest triangle's factors, which keeps the estimates
#'   of each year-end comparable, at the cost of some hindsight; with \code{"none"}
#'   each estimate stops at its own triangle's last period (times the tail given), so
#'   the early estimates of a small triangle are too low. A year-end whose triangle is
#'   too small for the method has no estimates (\code{NA}).
#'
#'   Each row of the triangle is an origin year and each diagonal a year-end, so the
#'   origins and the development periods must have the same length: a quarterly triangle
#'   gives a table of quarter-ends, and years developed by quarter are refused. The payments come from the triangle itself, which
#'   must then be of paid claims, or from \code{paid}, for a method applied to incurred
#'   claims. For the table net of reinsurance, give the net triangle.
#'
#'   IFRS 17 does not ask for more than ten years, nor for claims whose amount and timing
#'   are typically settled within a year. The liability of the origins before those
#'   shown is one line of the reconciliation.
#' @param triangle A triangle of cumulative claims, as for \code{\link{chain_ladder}},
#'   gross or net of reinsurance.
#' @param years The number of latest origins shown (10 by default).
#' @param method The method of the estimates, one for all origins or one for each:
#'   \code{"chain ladder"}, \code{"bornhuetter-ferguson"}, \code{"benktander"} or
#'   \code{"cape cod"}.
#' @param premium,loss_ratio The premium and the a priori loss ratio of each origin (one
#'   loss ratio for all will do), for the methods that need them.
#' @param decay The decay of the \code{\link{cape_cod}} method.
#' @param ultimates The estimates on record, or \code{NULL}: a matrix laid out as the
#'   triangle, with a row for each origin (named, or in the triangle's order) and the
#'   ultimate estimated at the end of the origin's first period, second period, and so
#'   on. \code{NA} where there is none, for the reconstructed estimate.
#' @param paid A triangle of the cumulative paid claims of the same origins, or
#'   \code{NULL} (the default) when \code{triangle} is of paid claims.
#' @param discounted The \code{\link{discount_reserves}} of the same reserves, for the
#'   effect of discounting, or \code{NULL}.
#' @param risk_adjustment The \code{\link{risk_adjustment}}, or its amount, or
#'   \code{NULL}.
#' @param beyond The development beyond the last period of an earlier triangle:
#'   \code{"latest"} or \code{"none"}, as above.
#' @param unit What a period is called in the table: \code{"year"}, \code{"quarter"}
#'   and so on.
#' @param ... Arguments of \code{\link{chain_ladder}}, such as \code{average},
#'   \code{periods}, \code{exclude}, \code{factors} and \code{tail}.
#' @return An object of class \code{netsimr_claims_development}, a list with:
#'   \item{table}{the disclosure as a data frame: a row for the estimates at the end of
#'     each origin's first period and of each period after it, then the claims paid, the
#'     undiscounted liability and its reconciliation, with a column for each origin and
#'     a total;}
#'   \item{by_origin}{each origin shown, with its first and latest estimate, the change
#'     between them (positive when the claims proved dearer), the claims paid and the
#'     liability;}
#'   \item{ultimates}{the estimates, a matrix with a row for each origin shown and a
#'     column for each number of periods after its first;}
#'   \item{reconciliation}{the undiscounted liability of the origins shown and of the
#'     earlier ones, the effect of discounting, the risk adjustment and the liability
#'     for incurred claims;}
#'   \item{notes}{messages on the year-ends without estimates.}
#' @references IFRS 17 Insurance Contracts, paragraph 130.
#' @seealso \code{\link{chain_ladder}}, \code{\link{discount_reserves}},
#'   \code{\link{risk_adjustment}}, \code{\link{actual_vs_expected}}.
#' @export
#' @examples
#' paid <- as_triangle(simulated_motor_claims, "accident_year", "development_year", "paid",
#'                     cumulative = FALSE)
#' be <- discount_reserves(paid, yield_curve = 0.03)
#' ra <- risk_adjustment("cost of capital", discounted = be, capital = 3e6)
#' cd <- claims_development(paid, years = 5, discounted = be, risk_adjustment = ra)
#' cd
#' cd$by_origin
# (chain_ladder()'s arguments are matched by their full names, as they come after ...)
claims_development <- function(triangle, years = 10, method = "chain ladder", premium = NULL, loss_ratio = NULL, ...,
                               decay = 1, ultimates = NULL, paid = NULL, discounted = NULL, risk_adjustment = NULL,
                               beyond = c("latest", "none"), unit = "year") {
  beyond <- match.arg(beyond)
  C <- reserving_check_triangle(triangle)$triangle
  m <- nrow(C)
  latest <- rowSums(!is.na(C))
  if (!is.numeric(years) || length(years) != 1 || !is.finite(years) || years < 1 || years != round(years)) {
    stop("years must be a whole number of at least 1.", call. = FALSE)
  }
  if (!is.character(unit) || length(unit) != 1 || is.na(unit) || !nzchar(unit)) stop("unit must be a word, such as \"year\".", call. = FALSE)
  methods <- c("chain ladder", "bornhuetter-ferguson", "benktander", "cape cod")
  if (!is.character(method) || !(length(method) %in% c(1, m)) || !all(method %in% methods)) {
    stop("method must be one of ", paste0("\"", methods, "\"", collapse = ", "), ": one for all origins, or one for each.", call. = FALSE)
  }
  method <- rep_len(method, m)
  needs_prior <- method %in% c("bornhuetter-ferguson", "benktander")
  if (any(needs_prior)) {
    if (!is.numeric(premium) || length(premium) != m || !all(is.finite(premium[needs_prior]) & premium[needs_prior] > 0)) {
      stop("premium must have a positive premium for each origin with an expected loss ratio method.", call. = FALSE)
    }
    if (!is.numeric(loss_ratio) || !(length(loss_ratio) %in% c(1, m))) stop("loss_ratio must be one a priori loss ratio, or one for each origin.", call. = FALSE)
    loss_ratio <- rep_len(loss_ratio, m)
    if (!all(is.finite(loss_ratio[needs_prior]) & loss_ratio[needs_prior] >= 0)) {
      stop("loss_ratio must be at least 0 for each origin with an expected loss ratio method.", call. = FALSE)
    }
  }
  if (any(method == "cape cod")) premium <- reserving_per_origin(premium, m, "premium", single = FALSE)

  if (is.null(paid)) {
    payments <- C[cbind(seq_len(m), latest)]
  } else {
    P <- reserving_check_triangle(paid)$triangle
    if (!identical(rownames(P), rownames(C)) || !identical(unname(rowSums(!is.na(P))), unname(latest))) {
      stop("paid must have the same origins as triangle, each to the same development period.", call. = FALSE)
    }
    payments <- P[cbind(seq_len(m), latest)]
  }

  # year-end v is the calendar diagonal v; origin i has its first year-end at v = i
  newest <- max(seq_len(m) + latest - 1)
  # (an origin short of the latest diagonal has origins and development periods of different
  # lengths, such as years developed by quarter, or lacks its latest value)
  short <- which(seq_len(m) + latest - 1 < newest & latest < ncol(C))
  if (length(short)) {
    stop("Origin ", rownames(C)[short[1]], " stops before the triangle's latest diagonal: the table needs origins and development ",
         "periods of the same length, such as years developed by year, each up to the latest period.", call. = FALSE)
  }
  shown <- seq.int(max(1, m - years + 1), m)
  back <- newest - shown[1]
  arguments <- list(...)
  full <- do.call(chain_ladder, c(list(C), arguments))
  # the ultimates the method gives at `h` year-ends before the latest, of the origins of then
  estimate <- function(h) {
    if (h == 0) {
      cl <- full
    } else {
      X <- reserving_cut_triangle(C, h)
      then <- reserving_carry_factors(arguments, C, X)
      if (!is.null(then[["exclude"]])) {
        exclude <- then[["exclude"]]
        dimnames(exclude) <- dimnames(full$link_ratios)
        then[["exclude"]] <- reserving_carry_exclusions(exclude, reserving_link_ratios(X))
      }
      if (beyond == "latest") then[["tail"]] <- unname(full$cdf[ncol(X)])
      cl <- suppressWarnings(do.call(chain_ladder, c(list(X), then)))
    }
    rows <- seq_len(nrow(cl$triangle))
    out <- cl$by_origin$ultimate
    claims <- cl$by_origin$latest
    developed <- unname(1 / cl$cdf[cl$latest_period])
    bf <- needs_prior[rows]
    if (any(bf)) {
      prior <- (premium * loss_ratio)[rows]
      ultimate <- claims + (1 - developed) * prior
      ultimate <- ifelse(method[rows] == "benktander", claims + (1 - developed) * ultimate, ultimate)
      out[bf] <- ultimate[bf]
    }
    cc <- method[rows] == "cape cod"
    if (any(cc)) out[cc] <- cape_cod(cl, premium[rows], decay = decay)$by_origin$ultimate[cc]
    out
  }
  estimates <- matrix(NA_real_, m, newest, dimnames = list(origin = rownames(C), after = seq_len(newest) - 1))
  notes <- character()
  without <- character()
  for (h in 0:back) {
    e <- if (h == 0) estimate(0) else tryCatch(if (newest - h >= 2) estimate(h) else NULL, error = function(e) NULL)
    if (is.null(e)) {
      without <- c(without, rownames(C)[min(newest - h, m)])
      next
    }
    rows <- seq_along(e)
    estimates[cbind(rows, newest - h - rows + 1)] <- e
  }
  if (length(without)) {
    notes <- c(notes, paste0("The triangle at the end of ", paste(rev(without), collapse = ", "), " is too small for the method, so it has no estimates."))
  }

  # the estimates on record in place of the reconstructed ones
  if (!is.null(ultimates)) {
    if (is.data.frame(ultimates)) ultimates <- as.matrix(ultimates)
    if (!is.matrix(ultimates) || !(is.numeric(ultimates) || all(is.na(ultimates)))) {
      stop("ultimates must be a numeric matrix of the estimates on record, with a row for each origin.", call. = FALSE)
    }
    if (is.null(rownames(ultimates))) {
      if (nrow(ultimates) != m) stop("ultimates must have a row for each of the ", m, " origins, or rows named by them.", call. = FALSE)
      at <- seq_len(m)
    } else {
      at <- match(rownames(ultimates), rownames(C))
      if (anyNA(at)) stop("ultimates has a row for ", rownames(ultimates)[is.na(at)][1], ", which is not an origin of the triangle.", call. = FALSE)
    }
    given <- which(!is.na(ultimates), arr.ind = TRUE)
    if (any(!is.finite(ultimates[given]))) stop("ultimates must be finite numbers, or NA.", call. = FALSE)
    late <- given[, 2] > newest - at[given[, 1]] + 1
    if (any(late)) {
      stop("ultimates has an estimate for ", rownames(C)[at[given[which(late)[1], 1]]], " after the triangle's latest diagonal.", call. = FALSE)
    }
    estimates[cbind(at[given[, 1]], given[, 2])] <- ultimates[given]
  }

  current <- estimates[cbind(seq_len(m), newest - seq_len(m) + 1)]
  liability <- current - payments
  earlier <- setdiff(seq_len(m), shown)
  undiscounted <- sum(liability)
  effect <- NULL
  if (!is.null(discounted)) {
    if (!inherits(discounted, "netsimr_discounted")) stop("discounted must be a discount_reserves() result.", call. = FALSE)
    reserve <- discounted$total[["reserve"]]
    if (abs(reserve - undiscounted) > 1e-6 * max(1, abs(undiscounted), abs(reserve))) {
      stop("discounted is of reserves of ", format(round(reserve), big.mark = ","), ", but the undiscounted liability is ",
           format(round(undiscounted), big.mark = ","), ": discount the same reserves (discount_reserves(reserves = )).", call. = FALSE)
    }
    effect <- discounted$total[["discounted"]] - reserve
  }
  ra <- if (is.list(risk_adjustment)) risk_adjustment[["risk_adjustment"]] else risk_adjustment
  if (!is.null(risk_adjustment) && (!is.numeric(ra) || length(ra) != 1 || !is.finite(ra))) {
    stop("risk_adjustment must be a risk_adjustment() result, or its amount.", call. = FALSE)
  }
  reconciliation <- c(
    if (length(earlier)) c(`Liability of the origins shown` = sum(liability[shown]),
                           `Liability of earlier origins` = sum(liability[earlier])),
    `Undiscounted liability` = undiscounted,
    if (!is.null(effect)) c(`Effect of discounting` = effect),
    if (!is.null(ra)) c(`Risk adjustment` = ra),
    if (!is.null(effect) || !is.null(ra)) c(`Liability for incurred claims` = undiscounted + sum(effect, ra))
  )

  ages <- seq_len(back + 1)
  history <- estimates[shown, ages, drop = FALSE]
  labels <- c(paste("At the end of the", unit), if (back >= 1) paste(seq_len(back), ifelse(seq_len(back) == 1, unit, paste0(unit, "s")), "later"))
  first <- apply(history, 1, function(x) if (all(is.na(x))) NA_real_ else x[!is.na(x)][1])
  # the origins' figures, then the reconciliation, which is of the total alone
  origins <- rbind(t(history), -payments[shown], liability[shown])
  rest <- reconciliation[if (length(earlier)) -1 else if (length(reconciliation) > 1) -1 else integer(0)]
  total <- c(rep(NA_real_, back + 1), -sum(payments[shown]), sum(liability[shown]))
  table <- data.frame(item = c(labels, "Claims paid", if (length(earlier)) "Undiscounted liability of the origins shown" else "Undiscounted liability"),
                      origins, Total = total,
                      check.names = FALSE, stringsAsFactors = FALSE, row.names = NULL)
  if (length(rest)) {
    blank <- matrix(NA_real_, length(rest), length(shown))
    more <- data.frame(names(rest), blank, unname(rest), stringsAsFactors = FALSE)
    names(more) <- names(table)
    table <- rbind(table, more)
  }
  names(table) <- c("item", rownames(C)[shown], "Total")
  by_origin <- data.frame(origin = rownames(C)[shown], first = unname(first), latest = current[shown], change = current[shown] - unname(first),
                          paid = payments[shown], liability = liability[shown], stringsAsFactors = FALSE, row.names = NULL)
  structure(list(table = table, by_origin = by_origin, ultimates = history, reconciliation = reconciliation, method = method,
                 beyond = beyond, unit = unit, notes = notes, chain_ladder = full),
            class = "netsimr_claims_development")
}

#' @rdname claims_development
#' @param x The result of \code{claims_development()}.
#' @export
print.netsimr_claims_development <- function(x, ...) {
  cat("Claims development: the estimates of the undiscounted ultimate claims\n\n")
  shown <- x$table
  shown[-1] <- lapply(shown[-1], function(v) ifelse(is.na(v), "", formatC(v, format = "f", digits = 0, big.mark = ",")))
  shown$item <- format(shown$item)
  names(shown)[1] <- ""
  print(shown, row.names = FALSE, right = TRUE)
  if (length(x$notes)) cat("\n", paste(x$notes, collapse = "\n"), "\n", sep = "")
  invisible(x)
}
