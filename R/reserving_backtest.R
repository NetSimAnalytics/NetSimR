# The back-test of development factor selections: each choice of averages, calendar
# periods and link ratios left out is fitted to the triangle without its latest
# diagonals, and scored on how well it predicts them.

# The triangle as at `h` calendar diagonals before its latest: the later cells removed,
# with the origins and development periods left with no values.
reserving_cut_triangle <- function(C, h) {
  calendar <- reserving_calendar(rowSums(!is.na(C)), ncol(C))
  X <- C
  X[calendar$cell > calendar$newest - h] <- NA
  rows <- rowSums(!is.na(X)) > 0
  # (nothing is left when the triangle has no more than h diagonals)
  if (!any(rows)) return(X[rows, , drop = FALSE])
  reserving_trim_triangle(X[rows, , drop = FALSE])
}

# The link ratios to leave out for "without the highest and lowest": in each column, the
# highest and the lowest of the ratios used (of the latest `periods` calendar periods),
# where it has at least three.
reserving_high_low <- function(C, periods = NULL) {
  ratios <- reserving_link_ratios(C)
  latest <- rowSums(!is.na(C))
  window <- if (is.null(periods)) !is.na(ratios) else !is.na(ratios) & reserving_recent_ratios(ratios, latest, periods)
  exclude <- matrix(FALSE, nrow(ratios), ncol(ratios), dimnames = dimnames(ratios))
  for (j in seq_len(ncol(ratios))) {
    rows <- which(window[, j])
    if (length(rows) >= 3) {
      values <- ratios[rows, j]
      exclude[rows[which.max(values)], j] <- TRUE
      exclude[rows[which.min(values)], j] <- TRUE
    }
  }
  exclude
}

# The link ratios a matrix of exclusions (of a larger triangle's ratios) leaves out of a cut
# triangle's ratios, matched by origin and development factor.
reserving_carry_exclusions <- function(exclude, ratios) {
  out <- matrix(FALSE, nrow(ratios), ncol(ratios), dimnames = dimnames(ratios))
  rows <- intersect(rownames(ratios), rownames(exclude))
  columns <- intersect(colnames(ratios), colnames(exclude))
  out[rows, columns] <- exclude[rows, columns] %in% TRUE
  out
}

# The arguments of chain_ladder() for an earlier triangle X of C: of the factors entered for
# C and their reasons, those of the development periods X has.
reserving_carry_factors <- function(arguments, C, X) {
  if (is.null(arguments[["factors"]]) && is.null(arguments[["reasons"]])) return(arguments)
  labels <- colnames(reserving_link_ratios(X))
  entered <- reserving_entered_factors(arguments[["factors"]], colnames(reserving_link_ratios(C)))
  arguments[["factors"]] <- entered[labels]
  arguments[["reasons"]] <- NULL
  arguments
}

#' Back-test development factor selections
#'
#' @description Scores choices of development factors by how well they would have
#'   predicted the triangle's latest diagonals: evidence for the selection, rather
#'   than judgement alone.
#'
#' @details For each of the latest \code{diagonals} calendar periods, the triangle
#'   is cut back to the period before it, each choice's chain ladder is fitted to
#'   the cut triangle, and the development of the next diagonal is predicted: an
#'   origin with \eqn{C} claims at age \eqn{k} is expected to develop by
#'   \eqn{C (f_k - 1)}. The predictions are compared with what was reported:
#'   \describe{
#'     \item{actual to expected}{the actual development over the expected, of all
#'       the cells together: above 1, the choice predicted too little;}
#'     \item{RMSE}{the root mean square of the cells' actual less expected
#'       development;}
#'     \item{error}{the cells' absolute differences over their expected
#'       development, a share;}
#'     \item{CDR}{the mean absolute claims development result: the change in the
#'       origins' projected claims (to the cut triangle's last development period)
#'       from refitting the choice with the next diagonal.}
#'   }
#'   The choices are every combination of \code{average}, \code{periods} and
#'   \code{high_low} (leaving out the highest and lowest link ratio of each
#'   development period that has three or more). Numbers of \code{periods} that are
#'   not fewer than the calendar periods of the smallest cut triangle are dropped,
#'   as they are all of them. A further choice, such as the one in use with link
#'   ratios left out by hand, can be given as \code{selected}. The tail is not
#'   tested: it lies beyond the triangle, so its diagonals cannot judge it.
#'
#'   The reserves of the best choices show how much the selection matters: their
#'   IBNR, from the whole triangle without a tail, is in the \code{ibnr} column.
#' @param triangle A triangle of cumulative claims, as for
#'   \code{\link{chain_ladder}}.
#' @param diagonals The number of latest calendar diagonals predicted (3 by
#'   default).
#' @param average The averages to try: any of \code{"volume"}, \code{"simple"} and
#'   \code{"regression"}.
#' @param periods The numbers of latest calendar periods to try, \code{NA} for all
#'   of them.
#' @param high_low Whether to try leaving out the highest and lowest link ratios:
#'   \code{FALSE}, \code{TRUE} or both.
#' @param selected A further choice to score, or \code{NULL}: a list with
#'   \code{average}, \code{periods} (\code{NULL} for all), \code{exclude} (a
#'   logical matrix for the link ratios of \code{triangle}, as for
#'   \code{chain_ladder()}, or \code{NULL}) and \code{factors} (factors entered by
#'   judgement, or \code{NULL}), and optionally a \code{label}. Factors entered with
#'   the latest diagonals in view have the advantage of hindsight over the others.
#' @param rank_by The score the choices are ranked by: \code{"rmse"} (the default),
#'   \code{"error"}, \code{"bias"} (the distance of actual to expected from 1) or
#'   \code{"cdr"}.
#' @param top The number of best choices whose IBNR range is given (3 by default).
#' @return An object of class \code{netsimr_backtest}: a list with \code{table}, a
#'   data frame of the choices ranked, with their settings, scores and IBNR;
#'   \code{cells}, the predicted cells of each choice; \code{ibnr_range}, the range
#'   of the IBNR of the \code{top} choices; and the settings.
#' @references Richman, R. and Balona, C. (2020). The actuary and IBNR techniques:
#'   a machine learning approach. SSRN 3697256.
#' @seealso \code{\link{chain_ladder}}, \code{\link{actual_vs_expected}}.
#' @export
#' @examples
#' bt <- backtest_development(raa_triangle)
#' bt
#' bt$ibnr_range
backtest_development <- function(triangle, diagonals = 3, average = c("volume", "simple"), periods = c(NA, 3, 5),
                                 high_low = c(FALSE, TRUE), selected = NULL, rank_by = c("rmse", "error", "bias", "cdr"),
                                 top = 3) {
  rank_by <- match.arg(rank_by)
  C <- reserving_check_triangle(triangle)$triangle
  if (!is.numeric(diagonals) || length(diagonals) != 1 || !is.finite(diagonals) || diagonals < 1 || diagonals != round(diagonals)) {
    stop("diagonals must be a whole number of at least 1.", call. = FALSE)
  }
  if (!is.character(average) || length(average) == 0 || !all(average %in% c("volume", "simple", "regression"))) {
    stop("average must be one or more of \"volume\", \"simple\" and \"regression\".", call. = FALSE)
  }
  if (!is.numeric(periods) && !all(is.na(periods)) || length(periods) == 0 ||
      any(!is.na(periods) & (periods < 1 | periods != round(periods)))) {
    stop("periods must be whole numbers of at least 1, or NA for all.", call. = FALSE)
  }
  if (!is.logical(high_low) || length(high_low) == 0 || anyNA(high_low)) stop("high_low must be TRUE, FALSE or both.", call. = FALSE)
  if (!is.numeric(top) || length(top) != 1 || !is.finite(top) || top < 1) stop("top must be a whole number of at least 1.", call. = FALSE)

  cuts <- lapply(0:diagonals, function(h) reserving_cut_triangle(C, h))
  smallest <- cuts[[diagonals + 1]]
  if (nrow(smallest) < 2 || ncol(smallest) < 2 || sum(rowSums(!is.na(smallest)) >= 2) < 2) {
    stop("Without its latest ", diagonals, " diagonal", if (diagonals > 1) "s", " the triangle has too few values to fit a ",
         "chain ladder: predict fewer diagonals.", call. = FALSE)
  }
  # (the origins are as far apart in a cut triangle as in the whole one)
  step <- reserving_origin_step(rowSums(!is.na(C)), ncol(C))
  # the calendar periods of link ratios of the smallest cut triangle
  smallest_ratios <- reserving_link_ratios(smallest)
  ratio_diagonals <- reserving_ratio_diagonals(smallest_ratios, rowSums(!is.na(smallest)), step)
  periods <- unique(periods)
  periods <- periods[is.na(periods) | periods < ratio_diagonals]
  if (!any(is.na(periods))) periods <- c(NA, periods)
  grid <- expand.grid(average = unique(average), periods = periods, high_low = unique(high_low), stringsAsFactors = FALSE)
  average_label <- c(volume = "Volume-weighted", simple = "Simple", regression = "Regression")
  choices <- lapply(seq_len(nrow(grid)), function(k) {
    g <- grid[k, ]
    list(label = paste0(average_label[[g$average]], ", ", if (is.na(g$periods)) "all periods" else paste("latest", g$periods, "periods"),
                        if (g$high_low) ", without the highest and lowest"),
         average = g$average, periods = if (is.na(g$periods)) NULL else g$periods, high_low = g$high_low, exclude = NULL)
  })
  if (!is.null(selected)) {
    if (!is.list(selected) || is.null(selected$average) || !(selected$average %in% c("volume", "simple", "regression"))) {
      stop("selected must be a list with average (\"volume\", \"simple\" or \"regression\"), periods and exclude.", call. = FALSE)
    }
    choices <- c(choices, list(list(label = or_default(selected$label, "Selected"), average = selected$average,
                                    periods = selected$periods, high_low = FALSE, exclude = selected$exclude,
                                    factors = selected$factors, selected = TRUE)))
  }

  fit <- function(X, choice) {
    exclude <- if (isTRUE(choice$high_low)) reserving_high_low(X, choice$periods) else if (!is.null(choice$exclude)) {
      reserving_carry_exclusions(choice$exclude, reserving_link_ratios(X))
    }
    entered <- reserving_carry_factors(list(factors = choice$factors), C, X)$factors
    chain_ladder(X, average = choice$average, periods = choice$periods, exclude = exclude, factors = entered)
  }
  scored <- lapply(choices, function(choice) {
    fits <- lapply(cuts, function(X) tryCatch(fit(X, choice), error = function(e) e))
    if (inherits(fits[[1]], "error") || any(vapply(fits, inherits, logical(1), "error"))) {
      failed <- Filter(function(f) inherits(f, "error"), fits)[[1]]
      return(list(cells = NULL, cdr = NA_real_, ibnr = if (inherits(fits[[1]], "error")) NA_real_ else fits[[1]]$total[["ibnr"]],
                  problem = conditionMessage(failed)))
    }
    cells <- list()
    cdr <- numeric(diagonals)
    for (h in seq_len(diagonals)) {
      X <- cuts[[h + 1]]
      f <- fits[[h + 1]]
      later <- fits[[h]]
      latest <- rowSums(!is.na(X))
      calendar <- reserving_calendar(latest, ncol(X), step)
      rows <- which(calendar$reached == calendar$newest & latest < ncol(X))
      if (length(rows)) {
        k <- latest[rows]
        from <- X[cbind(rows, k)]
        actual <- C[cbind(match(rownames(X)[rows], rownames(C)), k + 1)]
        expected <- from * (f$factors[k] - 1)
        cells[[h]] <- data.frame(holdout = h, origin = rownames(X)[rows], development = colnames(C)[k + 1],
                                 expected = unname(expected), actual = actual - from, stringsAsFactors = FALSE)
      }
      # the claims development result, to the cut triangle's last development period
      n <- ncol(X)
      before <- f$full_triangle[, n]
      after <- later$full_triangle[rownames(X), n]
      cdr[h] <- sum(before - after)
    }
    list(cells = do.call(rbind, cells), cdr = mean(abs(cdr)), ibnr = fits[[1]]$total[["ibnr"]], problem = "")
  })

  table <- do.call(rbind, lapply(seq_along(choices), function(k) {
    s <- scored[[k]]
    cells <- s$cells
    score <- if (is.null(cells) || nrow(cells) == 0) {
      c(cells = 0, actual_to_expected = NA_real_, rmse = NA_real_, error = NA_real_)
    } else {
      c(cells = nrow(cells), actual_to_expected = sum(cells$actual) / sum(cells$expected),
        rmse = sqrt(mean((cells$actual - cells$expected)^2)), error = sum(abs(cells$actual - cells$expected)) / sum(abs(cells$expected)))
    }
    data.frame(choice = choices[[k]]$label, average = choices[[k]]$average,
               periods = if (is.null(choices[[k]]$periods)) NA_integer_ else as.integer(choices[[k]]$periods),
               high_low = isTRUE(choices[[k]]$high_low), selected = isTRUE(choices[[k]]$selected),
               cells = as.integer(score[["cells"]]), actual_to_expected = score[["actual_to_expected"]], rmse = score[["rmse"]],
               error = score[["error"]], cdr = s$cdr, ibnr = s$ibnr, note = s$problem, stringsAsFactors = FALSE)
  }))
  key <- switch(rank_by, rmse = table$rmse, error = table$error, bias = abs(table$actual_to_expected - 1), cdr = table$cdr)
  order <- order(key, table$rmse, na.last = TRUE)
  table <- table[order, , drop = FALSE]
  table$rank <- ifelse(is.na(key[order]), NA_integer_, seq_len(nrow(table)))
  rownames(table) <- NULL
  best <- utils::head(table$ibnr[!is.na(table$rank) & is.finite(table$ibnr)], top)
  cells <- do.call(rbind, lapply(seq_along(choices), function(k) {
    if (is.null(scored[[k]]$cells)) return(NULL)
    data.frame(choice = choices[[k]]$label, scored[[k]]$cells, stringsAsFactors = FALSE)
  }))
  structure(list(table = table, cells = cells, ibnr_range = if (length(best)) range(best) else c(NA_real_, NA_real_),
                 diagonals = diagonals, rank_by = rank_by, top = top),
            class = "netsimr_backtest")
}

#' @rdname backtest_development
#' @param x The result of \code{backtest_development()}.
#' @param ... Not used.
#' @export
print.netsimr_backtest <- function(x, ...) {
  t <- x$table
  cat("Back-test of development factor selections on the latest", x$diagonals, "diagonals, ranked by", x$rank_by, "\n\n")
  shown <- data.frame(rank = ifelse(is.na(t$rank), "", t$rank), choice = t$choice,
                      actual_to_expected = formatC(t$actual_to_expected, format = "f", digits = 3),
                      rmse = formatC(t$rmse, format = "f", digits = 0, big.mark = ","),
                      error = formatC(t$error, format = "f", digits = 3),
                      cdr = formatC(t$cdr, format = "f", digits = 0, big.mark = ","),
                      ibnr = formatC(t$ibnr, format = "f", digits = 0, big.mark = ","), stringsAsFactors = FALSE)
  shown$choice <- format(shown$choice)
  print(shown, row.names = FALSE, right = TRUE)
  cat("\nIBNR of the best ", min(x$top, sum(!is.na(t$rank))), ": ", formatC(x$ibnr_range[1], format = "f", digits = 0, big.mark = ","),
      " to ", formatC(x$ibnr_range[2], format = "f", digits = 0, big.mark = ","), "\n", sep = "")
  invisible(x)
}
