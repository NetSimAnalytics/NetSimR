##############
#Searching for a reinsurance programme
##############

#' Search for a reinsurance programme
#'
#' @description Tries every combination of the retentions, limits, quota shares and reinstatements given for
#'   an excess of loss layer on the same simulated claims, and finds the one that is worth the most, needs the
#'   least capital or costs the least, within a capital or a budget if you give one. It also says which others
#'   are as good, as far as the simulation can tell.
#'
#' @details Each combination is a programme of \code{\link{compare_reinsurance}}: the quota share cedes its
#'   share of every claim first, and the layer then covers what is left of each. With a quota share above 0,
#'   the quota share on its own is tried too, and "No reinsurance" is always one of the programmes.
#'
#'   A layer's price decides what is best. It is
#'   \deqn{\frac{E + s \sigma}{(1 - \textrm{loading}) (1 + r)}}{(E + s sigma) / ((1 - loading) (1 + r))}
#'   with \eqn{E} and \eqn{\sigma}{sigma} the mean and the standard deviation of the layer's yearly
#'   recoveries, \eqn{s} the \code{sd_loading} and \eqn{r} the mean reinstatement premium as a share of the
#'   upfront one, and at least \code{minimum_rate} of the limit. With \code{sd_loading} and
#'   \code{minimum_rate} at 0, a layer that is hardly ever hit costs next to nothing, so the search takes the
#'   highest limit: set them to what your reinsurers ask.
#'
#'   The \code{value} of a programme is \code{coc_rate} of the capital it saves less its margin, as in
#'   \code{\link{compare_reinsurance}}. A programme is \code{efficient} when no other needs as little capital
#'   for a margin as low.
#'
#'   The capital is a percentile of simulated years, so programmes close to each other cannot be told apart.
#'   The years are split into 10 parts, and a programme is \code{close} to the best when its difference to it is
#'   within two standard errors, from the differences in each part. The best of many is also a little lucky:
#'   \code{check} has its figures on other simulated years, and those of no reinsurance.
#' @inheritParams compare_reinsurance
#' @param retentions,limits The layer's deductibles and limits to try. A limit can be \code{Inf}.
#' @param quota_shares The quota shares to try before the layer, from 0 to below 1.
#' @param commission The ceding commission of the quota share, a share of the ceded premium.
#' @param reinstatements The numbers of reinstatements to try, \code{Inf} for unlimited.
#' @param reinstatement_rate The share of the upfront premium paid for each limit reinstated.
#' @param objective What the best programme has: the highest \code{"value"}, the lowest \code{"capital"} or the
#'   lowest \code{"margin"} paid to the reinsurers.
#' @param max_capital,max_premium The most capital the programme may need, and the most it may cost in
#'   reinsurance premiums a year, less commission. \code{NULL} for no limit.
#' @param sd_loading The share of the standard deviation of a layer's yearly recoveries in its price.
#' @param minimum_rate The lowest price of a layer, as a share of its limit (the rate on line).
#' @param parallel "auto" (the default) to share the programmes between worker processes when that is expected to be
#'   at least a quarter faster, which takes a search of some seconds; TRUE to do so always, or FALSE to try them all in
#'   this session. The results are the same either way.
#' @param workers The workers of a parallel run: \code{NULL} (the default) for up to one per available core, a number
#'   of workers (both started for the call and shut down after it), or a cluster from \code{parallel::makeCluster()},
#'   which is used and left running. See \code{\link{simulate_claims}}.
#' @return An object of class \code{netsimr_programme_search}, a list with \code{programmes}, a data frame with a
#'   row per programme (its \code{quota_share}, \code{retention}, \code{limit}, \code{reinstatements} and
#'   \code{layer_premium}, the columns of \code{\link{compare_reinsurance}}'s summary, and whether it is
#'   \code{allowed} within the capital and the budget, \code{efficient} and \code{close} to the best);
#'   \code{best}, the row number of the best, or \code{NA} when none is allowed; \code{check}, the summary of
#'   the best and of no reinsurance on other simulated years; and the settings.
#' @seealso \code{\link{compare_reinsurance}}, and \code{\link{run_shiny_reinsurance_pricing_tool}}, which
#'   searches on its Programmes tab.
#' @export
#' @examples
#' found <- optimise_reinsurance("Poisson", 200, "LogNormal", c(11, 1.5), premium = 60e6,
#'                               retentions = c(0.5e6, 1e6, 2e6), limits = c(2e6, 4e6, 8e6),
#'                               reinstatements = 1, sd_loading = 0.1, n = 5000, seed = 1)
#' found
#'
#' # the lowest margin for a capital of at most 12m, with a quota share or without
#' optimise_reinsurance("Poisson", 200, "LogNormal", c(11, 1.5), premium = 60e6,
#'                      retentions = c(0.5e6, 1e6, 2e6), limits = c(2e6, 4e6, 8e6),
#'                      quota_shares = c(0, 0.2), commission = 0.25, sd_loading = 0.1,
#'                      objective = "margin", max_capital = 12e6, n = 5000, seed = 1)
optimise_reinsurance <- function(frequency, frequency_params, severity, severity_params, premium, retentions, limits, quota_shares = 0,
                                 commission = 0, reinstatements = Inf, reinstatement_rate = 1, objective = c("value", "capital", "margin"),
                                 max_capital = NULL, max_premium = NULL, sd_loading = 0, minimum_rate = 0, n = 10000, level = 0.995,
                                 loading = 0.25, coc_rate = 0.1, seed = NULL, pareto_thresholds = NULL, pareto_alphas = NULL,
                                 parallel = "auto", workers = NULL) {
  objective <- match.arg(objective)
  model <- gross_model(frequency, frequency_params, severity, severity_params, premium, n, level, loading, pareto_thresholds, pareto_alphas)
  values <- function(x, name, what, ok) {
    if (!is.numeric(x) || length(x) == 0 || anyNA(x) || !all(ok(x))) stop(name, " must be ", what, ".", call. = FALSE)
    sort(unique(x))
  }
  one <- function(x, name, what, ok) {
    if (!is.numeric(x) || length(x) != 1 || !is.finite(x) || !ok(x)) stop(name, " must be ", what, ".", call. = FALSE)
  }
  retentions <- values(retentions, "retentions", "amounts of at least 0", function(x) is.finite(x) & x >= 0)
  limits <- values(limits, "limits", "amounts above 0", function(x) x > 0)
  quota_shares <- values(quota_shares, "quota_shares", "shares from 0 to below 1", function(x) x >= 0 & x < 1)
  reinstatements <- values(reinstatements, "reinstatements", "whole numbers of at least 0 (Inf for unlimited)", function(x) x >= 0 & (is.infinite(x) | x == round(x)))
  one(commission, "commission", "a share from 0 to 1", function(x) x >= 0 && x <= 1)
  one(coc_rate, "coc_rate", "a rate of at least 0", function(x) x >= 0)
  for (x in c("reinstatement_rate", "sd_loading", "minimum_rate")) one(get(x), x, "one number of at least 0", function(x) x >= 0)
  for (x in c("max_capital", "max_premium")) if (!is.null(get(x))) one(get(x), x, "one amount, or NULL", function(x) TRUE)

  if (!identical(parallel, "auto")) claims_check_flag(parallel, "parallel")
  netsimr_check_workers(workers)

  grid <- expand.grid(reinstatements = reinstatements, limit = limits, retention = retentions, quota_share = quota_shares)[4:1]
  # (an unlimited layer has nothing to reinstate)
  grid$reinstatements[is.infinite(grid$limit)] <- Inf
  shares <- quota_shares[quota_shares > 0]
  grid <- rbind(data.frame(quota_share = c(0, shares), retention = NA_real_, limit = NA_real_, reinstatements = NA_real_), unique(grid))
  if (nrow(grid) > 2001) stop("That is ", format(nrow(grid) - 1, big.mark = ","), " programmes to try: give fewer retentions, limits, quota shares or reinstatements, for at most 2,000.", call. = FALSE)
  names <- search_names(grid)
  programmes <- lapply(seq_len(nrow(grid)), function(i) {
    g <- grid[i, ]
    c(if (g$quota_share > 0) list(quota_share = g$quota_share, commission = commission),
      if (!is.na(g$limit)) list(xl = list(deductible = g$retention, limit = g$limit, reinstatements = g$reinstatements, reinstatement_rate = reinstatement_rate)))
  })

  if (!is.null(seed)) {
    check_seed(seed)
    netsimr_local_seed(seed)
  }
  run <- function(programmes, parts = NULL, parallel = FALSE) {
    search_run(gross_claims(model, n), programmes, premium, loading, sd_loading, minimum_rate, level, coc_rate, min(retentions), parts, parallel, workers)
  }
  # the parts of the years for the standard errors, each with at least one year beyond the level
  parts <- if (n / 10 * (1 - level) >= 1 - 1e-9) rep_len(seq_len(10), n)
  tried <- run(programmes, parts, parallel)
  out <- data.frame(programme = names, grid, tried$summary, stringsAsFactors = FALSE, row.names = NULL)
  out$allowed <- (if (is.null(max_capital)) TRUE else out$capital <= max_capital) & (if (is.null(max_premium)) TRUE else out$reinsurance_premium <= max_premium)
  # no other needs as little capital for a margin as low
  by_margin <- order(out$margin, out$capital)
  out$efficient <- FALSE
  out$efficient[by_margin] <- out$capital[by_margin] < c(Inf, cummin(out$capital[by_margin])[-nrow(out)])
  # higher is better
  score <- function(x) if (objective == "value") x$value else -x[[objective]]
  best <- if (any(out$allowed)) which(out$allowed)[which.max(score(out)[out$allowed])] else NA_integer_
  out$close <- NA
  if (!is.na(best) && !is.null(parts)) {
    by_part <- vapply(tried$parts, score, numeric(nrow(out)))
    error <- apply(by_part - rep(by_part[best, ], each = nrow(out)), 1, stats::sd) / sqrt(10)
    out$close <- out$allowed & score(out)[best] - score(out) <= 2 * error
  }
  check <- if (!is.na(best)) data.frame(programme = names[unique(c(1, best))], run(programmes[unique(c(1, best))])$summary, stringsAsFactors = FALSE)
  structure(list(programmes = out, best = best, check = check, objective = objective, max_capital = max_capital, max_premium = max_premium,
                 commission = commission, reinstatement_rate = reinstatement_rate, sd_loading = sd_loading, minimum_rate = minimum_rate,
                 premium = premium, level = level, loading = loading, coc_rate = coc_rate, n = n),
            class = "netsimr_programme_search")
}

# Where the best layer of a search is the first or the last of those tried: "the highest limit" when a higher one
# may be better.
search_edges <- function(x) {
  if (is.na(x$best) || is.na(x$programmes$limit[x$best])) return(character(0))
  edge <- function(what) {
    tried <- sort(unique(x$programmes[[what]]))
    at <- match(x$programmes[[what]][x$best], tried)
    # (nothing is beyond a retention of 0 or an unlimited layer)
    if (length(tried) < 2 || tried[at] == 0 || is.infinite(tried[at])) return(NULL)
    if (at == length(tried)) paste("the highest", what) else if (at == 1) paste("the lowest", what)
  }
  c(edge("retention"), edge("limit"))
}

# The programmes of a search in words: "QS 20% and 4,000,000 xs 1,000,000, 1 reinst."
search_names <- function(grid) {
  amount <- function(x) ifelse(is.finite(x), print_amount(x), "Unlimited")
  layer <- ifelse(is.na(grid$limit), "", paste(amount(grid$limit), "xs", print_amount(grid$retention)))
  # (said only when they differ between the programmes)
  if (length(unique(stats::na.omit(grid$reinstatements[is.finite(grid$limit)]))) > 1) {
    several <- !is.na(grid$limit) & is.finite(grid$limit)
    layer[several] <- paste0(layer[several], ", ", ifelse(is.finite(grid$reinstatements[several]), grid$reinstatements[several], "unlimited"), " reinst.")
  }
  share <- ifelse(grid$quota_share > 0, paste0("QS ", format(100 * grid$quota_share, trim = TRUE, digits = 4, drop0trailing = TRUE), "%"), "")
  out <- paste0(share, ifelse(nzchar(share) & nzchar(layer), " and ", ""), layer)
  out[!nzchar(out)] <- "No reinsurance"
  # (retentions less than 1 apart would share a name)
  make.unique(out)
}

# The figures of `programmes`, the first of them no reinsurance, on simulated `claims`: the columns of
# compare_reinsurance()'s summary with each layer's premium, and in `parts` the same for each part of the years.
# The programmes are tried a chunk at a time, on worker processes when `parallel` says so.
search_run <- function(claims, programmes, premium, loading, sd_loading, minimum_rate, level, coc_rate, smallest, parts, parallel = FALSE, workers = NULL) {
  # claims up to the smallest retention never reach a layer: their sum by year is enough
  large <- claims$sizes > smallest
  by_year <- claims_by_year(cumsum(tabulate(rep.int(seq_len(claims$n), claims$counts)[large], claims$n)))
  sizes <- claims$sizes[large]
  claims <- list(n = claims$n, sizes = sizes, by_year = by_year, gross = claims$gross, small = claims$gross - by_year(sizes))
  years <- c(list(seq_len(claims$n)), if (!is.null(parts)) split(seq_len(claims$n), parts))
  # at most 25 programmes in a chunk, as each keeps its result of every year, and enough chunks to share out
  size <- min(25, ceiling(length(programmes) / 24))
  chunks <- split(programmes, (seq_along(programmes) - 1) %/% size)
  try_chunk <- search_chunk(chunks, claims, years, level, coc_rate,
                            list(premium = premium, loading = loading, sd_loading = sd_loading, minimum_rate = minimum_rate))
  done <- search_chunks(length(chunks), try_chunk, parallel, workers, search_bytes(claims, size))
  joined <- lapply(seq_along(years), function(k) do.call(rbind, lapply(done, function(d) d$figures[[k]])))
  list(summary = data.frame(layer_premium = unlist(lapply(done, `[[`, "upfront"), use.names = FALSE), joined[[1]], row.names = NULL), parts = joined[-1])
}

# A function of the number of a chunk of programmes that gives their figures on the claims: over all the years and each
# part of them. (Made on its own, so that what goes to a worker with it is what it needs and no more.)
search_chunk <- function(chunks, claims, years, level, coc_rate, terms) {
  none <- programme_result(list(), claims, terms$premium, terms$loading)$result
  unreinsured <- vapply(years, function(rows) programme_capital(none[rows], level), numeric(1))
  rm(none)
  # (a promise would take the environment it comes from with it)
  force(chunks)
  force(coc_rate)
  function(i) {
    runs <- lapply(chunks[[i]], function(p) do.call(programme_result, c(list(p, claims), terms)))
    figures <- lapply(seq_along(years), function(k) {
      rows <- years[[k]]
      results <- vapply(runs, function(r) r$result[rows], numeric(length(rows)))
      of <- function(what) vapply(runs, function(r) mean(r[[what]][rows]), numeric(1))
      programmes_summary(seq_along(runs), results, of("ceded"), of("paid"), level, coc_rate, unreinsured[k])[-1]
    })
    list(figures = figures, upfront = vapply(runs, `[[`, numeric(1), "layer_premium"))
  }
}

# What a worker is sent of the claims, and the memory it needs to try `size` programmes at a time, in bytes: R and
# the package, some copies of the claims, and the results of every year.
search_bytes <- function(claims, size) {
  sent <- 8 * length(claims$sizes) + 28 * claims$n
  list(sent = sent, memory = 1e8 + 6 * 8 * length(claims$sizes) + 3 * 8 * claims$n * size)
}

# The results of the chunks 1 to n of a search, in order: here, or on worker processes when `parallel` is TRUE, or
# when it is "auto" and they are expected to be faster, by the time the last chunk takes here (the first has the
# programmes without a layer, which are quicker). An "auto" run whose workers fail, or cannot be started, runs here.
search_chunks <- function(n, try_chunk, parallel, workers, bytes) {
  auto <- identical(parallel, "auto")
  netsimr_last_run$parallel <- FALSE
  netsimr_last_run$workers <- 0L
  done <- vector("list", n)
  remaining <- seq_len(n)
  # (all the workers together within 2 GB)
  most <- max(1L, min(netsimr_available_cores(), as.integer(2e9 / bytes$memory)))
  planned <- if (is.numeric(workers)) workers else most
  if (auto && n >= 2) {
    started <- proc.time()[["elapsed"]]
    done[[n]] <- try_chunk(n)
    seconds <- proc.time()[["elapsed"]] - started
    remaining <- seq_len(n - 1)
    is_cluster <- inherits(workers, "cluster")
    planned <- netsimr_parallel_plan(claims = 0, simulations = 0, n_chunks = n - 1, running = if (is_cluster) length(workers),
                                     start = if (is.numeric(workers)) workers else seq_len(most), single = seconds * (n - 1),
                                     send = bytes$sent / netsimr_parallel_costs$bytes)
  }
  on_workers <- function() {
    cluster <- if (is.function(workers)) workers() else workers
    if (!inherits(cluster, "cluster")) {
      cluster <- netsimr_start_workers(planned)
      on.exit(netsimr_stop_workers(cluster))
    }
    out <- run_chunks_on_workers(cluster, try_chunk, NULL, remaining)
    netsimr_last_run$parallel <- TRUE
    netsimr_last_run$workers <- length(cluster)
    out
  }
  shared <- if (auto && n >= 2 && planned > 0) tryCatch(on_workers(), error = function(e) NULL) else if (isTRUE(parallel)) on_workers()
  done[remaining] <- if (is.null(shared)) lapply(remaining, try_chunk) else shared
  done
}

#' @export
print.netsimr_programme_search <- function(x, ...) {
  p <- x$programmes
  cat("Search of ", nrow(p) - 1, " reinsurance programme", if (nrow(p) != 2) "s", ", ", format(x$n, big.mark = ",", scientific = FALSE), " simulated years, capital at ",
      format(100 * x$level), "%\n\n", sep = "")
  if (is.na(x$best)) {
    cat("No programme is within the capital or the budget. The lowest capital is ", print_amount(min(p$capital)), ", and the lowest reinsurance premium above 0 is ",
        print_amount(min(p$reinsurance_premium[-1])), ".\n", sep = "")
    return(invisible(x))
  }
  b <- p[x$best, ]
  cat(c(value = "Highest value", capital = "Lowest capital", margin = "Lowest margin")[[x$objective]], ": ", b$programme, "\n", sep = "")
  others <- sum(p$close, na.rm = TRUE) - 1
  if (!is.na(b$close)) cat("As good, as far as these years can tell: ", if (others > 0) paste(others, if (others == 1) "other" else "others") else "no other", "\n", sep = "")
  if (length(search_edges(x))) cat("It has ", paste(search_edges(x), collapse = " and "), " tried: a better one may be beyond it.\n", sep = "")
  cat("\nThe programmes that no other beats on both margin and capital:\n")
  shown <- p[p$efficient, ]
  shown <- shown[order(shown$margin), ]
  print(data.frame(programme = shown$programme, margin = print_amount(shown$margin), capital = print_amount(shown$capital),
                   relief = print_amount(shown$capital_relief), value = print_amount(shown$value), stringsAsFactors = FALSE),
        row.names = FALSE, right = TRUE)
  invisible(x)
}
