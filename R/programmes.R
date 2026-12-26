##############
#Comparing reinsurance programmes
##############

#' Compare reinsurance programmes
#'
#' @description Simulates the claims of a portfolio once and puts them through each of
#'   several reinsurance programmes (a surplus treaty, a quota share, an excess of loss
#'   layer on each claim and an aggregate stop loss, alone or together), to compare what
#'   each costs
#'   with the capital it saves: the expected ceded losses, the reinsurance premiums, the
#'   margin paid to the reinsurers, the net result, its value at risk and the capital it
#'   needs.
#'
#' @details Every programme sees the same simulated claims. In each, the surplus treaty
#'   cedes its share of every claim first, then the quota share its share of what is
#'   left; the excess of loss layer then recovers from each retained claim the part above
#'   its deductible, up to its limit, and at most
#'   \eqn{(1 + \textrm{reinstatements})} limits a year; the stop loss last recovers the
#'   part of the year's retained claims above its attachment, up to its limit.
#'
#'   A surplus treaty cedes of each risk the part of its sum insured above the
#'   \code{retention}, up to \code{lines} retentions, and that share of the risk's
#'   premium and of each of its claims: nothing of a risk within the retention, and
#'   \eqn{\min(S - R, \textrm{lines} \times R) / S} of a risk of sum insured \eqn{S}
#'   above the retention \eqn{R}. Each simulated claim falls on one of the risks of
#'   \code{sum_insured}, drawn with the chances \code{weights} (the same risk in every
#'   programme with the same risks), and its size is drawn as every other claim's,
#'   whatever the sum insured of its risk. The treaty's premium is given or, when it is
#'   not, the subject premium times the ceded share of the risks, weighted by
#'   \code{weights}, so give each risk's premium as its weight.
#'
#'   The premium of a quota share is its share of the subject premium (of what the
#'   surplus treaty leaves of it), less its ceding commission. The surplus treaty and the quota share
#'   can each have a loss corridor, a loss ratio cap, a commission that slides with the loss ratio and a
#'   profit commission. Of the year's ceded losses, the cedant first keeps \code{share} of the part
#'   between the loss ratios \code{from} and \code{to} of the corridor, and the reinsurer then pays at
#'   most the cap; the sliding commission and the profit commission go by the losses the reinsurer pays.
#'   What the cedant keeps counts towards its stop loss, not its excess of loss layer. The profit
#'   commission is \code{share} of what is left of the ceded premium after the losses, the commission
#'   and the reinsurer's \code{expenses}, if any is: a year's loss is not carried forward to the next,
#'   which would make it a little smaller.
#'
#'   A layer's or stop loss's
#'   premium is given or, when it is not, priced at
#'   the expected ceded loss with \code{loading} as the share of the premium for the
#'   reinsurer's expenses and profit (\code{\link{technical_premium}}, with the
#'   reinstatements the simulations use). The excess of loss layer's annual aggregate deductible
#'   comes off the year's recoveries, before the limit of the reinstatements. Its reinstatement
#'   premiums are paid pro rata to the cover reinstated and, with \code{reinstatement_time}, to the
#'   part of the year left when each loss happens, the losses falling evenly over the year.
#'
#'   The net result of a year is the subject premium less the reinsurance premiums paid,
#'   plus the ceding commission, less the retained claims (before other expenses). The
#'   capital a programme needs is the mean net result less its \eqn{1 - \textrm{level}}
#'   quantile: what a bad year at that level costs against an average one. The capital
#'   relief is the capital without reinsurance less the programme's, and its value is
#'   \code{coc_rate} of the relief less the margin paid for it: positive when the
#'   programme saves more in the cost of capital than it costs.
#' @param frequency,frequency_params The claim count distribution and its parameters,
#'   as in \code{\link{simulate_claims}}, such as "Poisson" (lambda) or "Negative
#'   Binomial" (r, beta).
#' @param severity,severity_params The claim size distribution and its parameters, as
#'   in \code{\link{simulate_claims}}, such as "LogNormal" (meanlog, sdlog) or "Pareto"
#'   (alpha, x_m).
#' @param pareto_thresholds,pareto_alphas Pareto slices of the claim size, as in
#'   \code{\link{simulate_claims}}: increasing claim sizes above which the tail of the
#'   severity is a Pareto, and the alpha of each. \code{NULL} (the default) for none.
#' @param programmes A named list of programmes, each a list with any of:
#'   \code{surplus}, a list with the \code{retention} (a line), the \code{lines} ceded
#'   above it, \code{sum_insured} (the sum insured of each risk, or of each band of
#'   risks), and optionally \code{weights} (the chance a claim falls on each risk and
#'   its share of the premium, such as its premium; equal by default), \code{premium}
#'   (the ceded premium) and \code{commission} (the ceding commission, a share of the
#'   ceded premium); \code{quota_share} (the share ceded) and \code{commission} (the
#'   ceding commission, a share of the ceded premium); \code{xl}, a list with the
#'   \code{deductible},
#'   \code{limit}, \code{reinstatements} (\code{Inf}, the default, for unlimited),
#'   \code{reinstatement_rate} (the share of the upfront premium paid for each limit
#'   reinstated, 1 by default, as in \code{\link{technical_premium}}; 0 for free
#'   reinstatements; or one for each reinstatement), \code{reinstatement_time} (\code{TRUE} to pay
#'   them pro rata to the time left too), \code{aggregate_deductible} (0 by default) and optionally
#'   \code{premium}; and
#'   \code{stop_loss}, a list with the \code{attachment}, \code{limit} and optionally
#'   \code{premium}. "No reinsurance" is added as the first programme.
#'
#'   For the terms of the quota share, a programme can also have, and for those of a surplus treaty its
#'   list: \code{sliding_scale}, in place of \code{commission}, a list with increasing
#'   \code{loss_ratio}s and the \code{commission} at each, which moves in a straight line between
#'   them and stays level beyond the first and the last; \code{profit_commission}, a list with the
#'   \code{share} of the profit and the reinsurer's \code{expenses} (a share of the ceded premium, 0 by
#'   default); \code{loss_corridor}, a list with the loss ratios \code{from} and \code{to} and the
#'   \code{share} the cedant keeps between them (1 by default); and \code{loss_ratio_cap}, the most the
#'   reinsurer pays as a share of the ceded premium.
#' @param premium The subject premium of the year.
#' @param n The number of simulated years.
#' @param level The level of the value at risk, such as 0.995.
#' @param loading The share of a priced layer's or stop loss's premium for the
#'   reinsurer's expenses and profit.
#' @param coc_rate The cost of capital a year, for the value of the capital relief.
#' @param seed A whole number for a reproducible run, or \code{NULL}. The stream of the
#'   R session is restored after a run with a seed.
#' @return An object of class \code{netsimr_programmes}, a list with \code{summary}, a
#'   data frame with a row per programme (the expected ceded loss, the reinsurance
#'   premium and margin, the net mean result and its standard deviation, the
#'   probability of a loss-making year, the value at risk of the net result, the
#'   capital, the capital relief and its value), \code{results}, the simulated net
#'   result of each programme (a column each), \code{treaties}, a data frame with a row for each
#'   surplus treaty and quota share (its ceded premium, its mean loss ratio before and after the
#'   corridor and the cap, its mean commission and the 5\% and 95\% quantiles of it, and its mean profit
#'   commission, all as shares of the ceded premium), and the settings.
#' @seealso \code{\link{simulate_claims}}, \code{\link{technical_premium}} and
#'   \code{\link{run_shiny_reinsurance_pricing_tool}}, which compares programmes on its
#'   Programmes tab.
#' @export
#' @examples
#' programmes <- list(
#'   `Quota share 30%` = list(quota_share = 0.3, commission = 0.25),
#'   `XL 4m xs 1m` = list(xl = list(deductible = 1e6, limit = 4e6, reinstatements = 1)),
#'   `Stop loss 30m xs 45m` = list(stop_loss = list(attachment = 45e6, limit = 30e6)),
#'   # four lines above a retention of 1m, on bands of sum insured weighted by premium
#'   `Surplus 4 lines` = list(surplus = list(retention = 1e6, lines = 4, commission = 0.3,
#'                                           sum_insured = c(0.5e6, 1e6, 2e6, 5e6, 10e6),
#'                                           weights = c(20, 15, 12, 8, 5)))
#' )
#' cmp <- compare_reinsurance("Poisson", 200, "LogNormal", c(11, 1.5), programmes,
#'                            premium = 60e6, n = 5000, seed = 1)
#' cmp
#'
#' # a commission that slides from 35\% at a loss ratio of 50\% to 25\% at 65\%, a profit commission,
#' # and a loss corridor
#' quota_share <- list(
#'   `Flat commission` = list(quota_share = 0.3, commission = 0.3),
#'   `Sliding commission` = list(quota_share = 0.3,
#'                               sliding_scale = list(loss_ratio = c(0.5, 0.65),
#'                                                    commission = c(0.35, 0.25)),
#'                               loss_corridor = list(from = 0.8, to = 0.9)),
#'   `Profit commission` = list(quota_share = 0.3, commission = 0.27,
#'                              profit_commission = list(share = 0.2, expenses = 0.05))
#' )
#' compare_reinsurance("Poisson", 200, "LogNormal", c(11, 1.5), quota_share,
#'                     premium = 60e6, n = 5000, seed = 1)$treaties
compare_reinsurance <- function(frequency, frequency_params, severity, severity_params, programmes, premium, n = 10000,
                                level = 0.995, loading = 0.25, coc_rate = 0.1, seed = NULL, pareto_thresholds = NULL,
                                pareto_alphas = NULL) {
  programmes_check(programmes)
  model <- gross_model(frequency, frequency_params, severity, severity_params, premium, n, level, loading, pareto_thresholds, pareto_alphas)
  if (!is.null(seed)) {
    check_seed(seed)
    netsimr_local_seed(seed)
  }
  claims <- gross_claims(model, n, surplus = any(vapply(programmes, function(p) !is.null(p$surplus), logical(1))),
                         by_time = any(vapply(programmes, function(p) isTRUE(p$xl$reinstatement_time), logical(1))))
  all <- c(list(`No reinsurance` = list()), programmes)
  runs <- lapply(all, programme_result, claims = claims, premium = premium, loading = loading)
  results <- vapply(runs, function(r) r$result, numeric(n))
  colnames(results) <- names(all)
  summary <- programmes_summary(names(all), results, vapply(runs, function(r) mean(r$ceded), numeric(1)),
                                vapply(runs, function(r) mean(r$paid), numeric(1)), level, coc_rate)
  treaties <- do.call(rbind, lapply(names(runs), function(name) {
    if (length(runs[[name]]$treaties)) data.frame(programme = name, do.call(rbind, runs[[name]]$treaties), stringsAsFactors = FALSE, row.names = NULL)
  }))
  structure(list(summary = summary, results = results, treaties = treaties, gross = claims$gross, premium = premium, level = level, loading = loading,
                 coc_rate = coc_rate, n = n, programmes = programmes),
            class = "netsimr_programmes")
}

# The gross portfolio of compare_reinsurance() and optimise_reinsurance(), with what they both take checked:
# the ids of its distributions, their parameters and the Pareto slices.
gross_model <- function(frequency, frequency_params, severity, severity_params, premium, n, level, loading, pareto_thresholds, pareto_alphas) {
  if (!is.numeric(premium) || length(premium) != 1 || !is.finite(premium) || premium < 0) {
    stop("premium must be the subject premium, at least 0.", call. = FALSE)
  }
  if (!is.numeric(n) || length(n) != 1 || !is.finite(n) || n < 100 || n != round(n)) stop("n must be a whole number of at least 100.", call. = FALSE)
  check_probability(level, "level")
  if (!is.numeric(loading) || length(loading) != 1 || !is.finite(loading) || loading < 0 || loading >= 1) {
    stop("loading must be a share of the premium, from 0 to below 1.", call. = FALSE)
  }
  frequency_id <- claims_distribution_id(frequency, freq_dist_options, "frequency")
  severity_id <- claims_distribution_id(severity, sev_dist_options, "severity")
  fp <- claims_distribution_params(frequency_params, freq_dist_options[[frequency_id]], "frequency_params")
  sp <- claims_distribution_params(severity_params, sev_dist_options[[severity_id]], "severity_params")
  n_slices <- length(pareto_thresholds)
  if (length(pareto_alphas) != n_slices) {
    stop("pareto_alphas and pareto_thresholds must have the same length: one alpha per threshold.", call. = FALSE)
  }
  if (n_slices > 0) {
    if (n_slices > max_number_of_pareto_slices) stop("At most ", max_number_of_pareto_slices, " Pareto slices are allowed.", call. = FALSE)
    if (!is.numeric(pareto_thresholds) || any(!is.finite(pareto_thresholds)) || any(pareto_thresholds <= 0) ||
        any(diff(pareto_thresholds) <= 0)) {
      stop("pareto_thresholds must be increasing claim sizes above 0.", call. = FALSE)
    }
    if (!is.numeric(pareto_alphas) || any(!is.finite(pareto_alphas)) || any(pareto_alphas <= 0)) {
      stop("pareto_alphas must be above 0.", call. = FALSE)
    }
  }
  list(frequency = frequency_id, frequency_params = fp, severity = severity_id, severity_params = sp, thresholds = pareto_thresholds,
       alphas = pareto_alphas)
}

# The claims of n years of a gross_model(), as programme_result() takes them: with the risks they fall on for a
# `surplus` treaty and when they happen for reinstatements paid `by_time`.
gross_claims <- function(model, n, surplus = FALSE, by_time = FALSE) {
  # the claims of every year, once for all the programmes, drawn as the simulator draws them
  counts <- freq_dist_options[[model$frequency]]@simulate_func(n, model$frequency_params)
  total <- sum(counts)
  sizes <- sev_dist_options[[model$severity]]@simulate_func(total, model$severity_params)
  # Pareto slices: the claims above the first threshold are redrawn from the spliced tail
  if (length(model$thresholds) > 0) {
    slices <- pareto_splice(severity_model(sev_dist_options[[model$severity]], model$severity_params), model$thresholds, model$alphas)
    above <- sizes > slices$first_threshold
    if (any(above)) sizes[above] <- slices$draw_above_first(sum(above))
  }
  ends <- cumsum(counts)
  by_year <- claims_by_year(ends)
  gross <- by_year(sizes)
  # where each claim falls among the risks of a surplus treaty, drawn after the claims (the
  # claims of a seed are the same with or without a surplus treaty)
  place <- if (surplus) stats::runif(total) else NULL
  # when in the year each claim happens, for the reinstatements paid by time. (The sizes of a year are in no
  # order, so they are taken to be in that of the times.)
  when <- if (by_time) {
    u <- stats::runif(total)
    u[order(rep(seq_len(n), counts), u)]
  }
  # the sum of a year's claims before each of them
  before <- function(x) {
    running <- c(0, cumsum(x))
    running[seq_along(x)] - rep(running[c(0, ends)[seq_len(n)] + 1], counts)
  }

  list(n = n, counts = counts, sizes = sizes, place = place, by_year = by_year, gross = gross, when = when, before = before)
}

# A function that sums what it is given for each claim by year, as differences of the running total at the `ends` of
# the years. (On its own, so that what goes to a worker with the function is `ends` alone.)
claims_by_year <- function(ends) {
  force(ends)
  function(x) diff(c(0, c(0, cumsum(x))[ends + 1]))
}

# The figures of programmes from the net result of each year (a column each) and their mean ceded losses and
# reinsurance premiums. Their capital relief is against the capital without reinsurance: that of the first, unless
# it is given.
programmes_summary <- function(names, results, ceded, paid, level, coc_rate, unreinsured = NULL) {
  capital <- apply(results, 2, programme_capital, level = level)
  if (is.null(unreinsured)) unreinsured <- capital[1]
  data.frame(
    programme = names,
    expected_ceded = ceded,
    reinsurance_premium = paid,
    margin = paid - ceded,
    mean_result = colMeans(results),
    sd_result = apply(results, 2, stats::sd),
    p_loss = colMeans(results < 0),
    var_result = apply(results, 2, stats::quantile, probs = 1 - level, names = FALSE),
    capital = capital,
    capital_relief = unreinsured - capital,
    value = coc_rate * (unreinsured - capital) - (paid - ceded),
    stringsAsFactors = FALSE, row.names = NULL
  )
}
programme_capital <- function(result, level) mean(result) - stats::quantile(result, 1 - level, names = FALSE)

# Stops with a message unless `programmes` is a named list of programmes, as compare_reinsurance()
# takes them, each with valid treaties.
programmes_check <- function(programmes) {
  if (!is.list(programmes) || (length(programmes) > 0 && (is.null(names(programmes)) || any(!nzchar(names(programmes)))))) {
    stop("programmes must be a named list of programmes.", call. = FALSE)
  }
  if (anyDuplicated(c("No reinsurance", names(programmes)))) stop("Each programme needs its own name.", call. = FALSE)
  check <- function(x, name, positive = FALSE, share = FALSE, whole = FALSE) {
    if (!is.numeric(x) || length(x) != 1 || is.na(x) || x < 0 || (positive && x == 0) || (share && x > 1) ||
        (whole && is.finite(x) && x != round(x))) {
      stop(name, " must be ", if (share) "a share from 0 to 1." else if (whole) "a whole number of at least 0 (Inf for unlimited)." else
        if (positive) "above 0." else "at least 0.", call. = FALSE)
    }
  }
  for (name in names(programmes)) {
    p <- programmes[[name]]
    if (!is.list(p)) stop("Programme '", name, "' must be a list.", call. = FALSE)
    # a misspelled part (quotashare, comission) used to be left out without a word
    known <- function(x, allowed, what) {
      unknown <- setdiff(names(x), allowed)
      if (is.list(x) && (length(unknown) > 0 || (length(x) > 0 && is.null(names(x))))) {
        stop(what, " has ", if (length(unknown)) paste0("parts it does not know: ", paste0("'", unknown, "'", collapse = ", ")) else
               "parts without names", "; it takes ", paste(allowed, collapse = ", "), ".", call. = FALSE)
      }
    }
    terms <- c("commission", "sliding_scale", "profit_commission", "loss_corridor", "loss_ratio_cap")
    known(p, c("surplus", "quota_share", terms, "xl", "stop_loss"), paste0("Programme '", name, "'"))
    known(p$surplus, c("retention", "lines", "sum_insured", "weights", "premium", terms), paste0("The surplus treaty of '", name, "'"))
    known(p$xl, c("deductible", "limit", "reinstatements", "reinstatement_rate", "reinstatement_time", "aggregate_deductible", "premium"),
          paste0("The layer of '", name, "'"))
    # the terms of a quota share or a surplus treaty
    treaty_check <- function(x, of) {
      known(x$sliding_scale, c("loss_ratio", "commission"), paste("The sliding scale of", of))
      known(x$profit_commission, c("share", "expenses"), paste("The profit commission of", of))
      known(x$loss_corridor, c("from", "to", "share"), paste("The loss corridor of", of))
      if (!is.null(x$commission)) check(x$commission, paste("The commission of", of), share = TRUE)
      s <- x$sliding_scale
      if (!is.null(s)) {
        if (!is.null(x$commission)) stop("Give ", of, " a commission or a sliding scale, not both.", call. = FALSE)
        numbers <- function(v) is.numeric(v) && length(v) >= 2 && all(is.finite(v)) && all(v >= 0)
        if (!is.list(s) || !numbers(s$loss_ratio) || !numbers(s$commission) || length(s$loss_ratio) != length(s$commission) ||
            any(diff(s$loss_ratio) <= 0) || any(diff(s$commission) > 0) || any(s$commission > 1)) {
          stop("The sliding scale of ", of, " needs increasing loss ratios, and at each a commission from 0 to 1 that does not rise with them.", call. = FALSE)
        }
      }
      if (!is.null(x$profit_commission)) {
        check(x$profit_commission$share, paste("The share of the profit commission of", of), share = TRUE)
        if (!is.null(x$profit_commission$expenses)) check(x$profit_commission$expenses, paste("The expenses of the profit commission of", of), share = TRUE)
      }
      if (!is.null(x$loss_corridor)) {
        check(x$loss_corridor$from, paste("The start of the loss corridor of", of))
        check(x$loss_corridor$to, paste("The end of the loss corridor of", of), positive = TRUE)
        if (x$loss_corridor$to <= x$loss_corridor$from) stop("The loss corridor of ", of, " must end above its start.", call. = FALSE)
        if (!is.null(x$loss_corridor$share)) check(x$loss_corridor$share, paste("The share kept in the loss corridor of", of), share = TRUE)
      }
      if (!is.null(x$loss_ratio_cap)) check(x$loss_ratio_cap, paste("The loss ratio cap of", of), positive = TRUE)
    }
    known(p$stop_loss, c("attachment", "limit", "premium"), paste0("The stop loss of '", name, "'"))
    if (!is.null(p$surplus)) {
      s <- p$surplus
      if (!is.list(s)) stop("The surplus treaty of '", name, "' must be a list.", call. = FALSE)
      check(s$retention, paste0("The surplus retention of '", name, "'"), positive = TRUE)
      check(s$lines, paste0("The surplus lines of '", name, "'"), positive = TRUE)
      if (!is.finite(s$retention)) stop("The surplus retention of '", name, "' must be finite.", call. = FALSE)
      si <- s$sum_insured
      if (!is.numeric(si) || length(si) == 0 || any(!is.finite(si)) || any(si <= 0)) {
        stop("The surplus treaty of '", name, "' needs sum_insured, the sums insured of the risks, above 0.", call. = FALSE)
      }
      w <- s$weights
      if (!is.null(w) && (!is.numeric(w) || length(w) != length(si) || any(!is.finite(w)) || any(w < 0) || sum(w) <= 0)) {
        stop("The surplus weights of '", name, "' must be a weight of at least 0 for each sum insured, not all 0.", call. = FALSE)
      }
      if (!is.null(s$premium)) check(s$premium, paste0("The surplus premium of '", name, "'"))
      treaty_check(s, paste0("the surplus treaty of '", name, "'"))
    }
    if (!is.null(p$quota_share)) {
      check(p$quota_share, paste0("The quota share of '", name, "'"))
      if (p$quota_share > 1) stop("The quota share of '", name, "' must be at most 1.", call. = FALSE)
    }
    treaty_check(p, paste0("'", name, "'"))
    # (a commission without one is of no matter, but terms given for nothing are a mistake)
    alone <- intersect(names(p), setdiff(terms, "commission"))
    if (is.null(p$quota_share) && length(alone)) {
      stop("Programme '", name, "' has ", paste(alone, collapse = ", "), " but no quota_share: those of a surplus treaty go in its own list.", call. = FALSE)
    }
    if (!is.null(p$xl)) {
      check(p$xl$deductible, paste0("The deductible of '", name, "'"))
      check(p$xl$limit, paste0("The limit of '", name, "'"), positive = TRUE)
      if (!is.null(p$xl$reinstatements)) check(p$xl$reinstatements, paste0("The reinstatements of '", name, "'"), whole = TRUE)
      rates <- p$xl$reinstatement_rate
      for (rate in rates) check(rate, paste0("The reinstatement rate of '", name, "'"))
      if (length(rates) > 1 && !identical(as.numeric(length(rates)), as.numeric(p$xl$reinstatements))) {
        stop("Give the layer of '", name, "' one reinstatement rate, or one for each reinstatement.", call. = FALSE)
      }
      by_time <- p$xl$reinstatement_time
      if (!is.null(by_time) && !(is.logical(by_time) && length(by_time) == 1 && !is.na(by_time))) {
        stop("The reinstatement_time of '", name, "' must be TRUE or FALSE.", call. = FALSE)
      }
      if (!is.null(p$xl$aggregate_deductible)) {
        check(p$xl$aggregate_deductible, paste0("The aggregate deductible of '", name, "'"))
        if (!is.finite(p$xl$aggregate_deductible)) stop("The aggregate deductible of '", name, "' must be finite.", call. = FALSE)
      }
      if (!is.null(p$xl$premium)) check(p$xl$premium, paste0("The layer premium of '", name, "'"))
    }
    if (!is.null(p$stop_loss)) {
      check(p$stop_loss$attachment, paste0("The stop loss attachment of '", name, "'"))
      check(p$stop_loss$limit, paste0("The stop loss limit of '", name, "'"), positive = TRUE)
      if (!is.null(p$stop_loss$premium)) check(p$stop_loss$premium, paste0("The stop loss premium of '", name, "'"))
    }
  }
  invisible(programmes)
}

# One programme `p` of compare_reinsurance() on the simulated `claims` (their number of years n,
# the claim sizes, where each falls among a surplus treaty's risks, by_year() that sums claims
# by year, and the gross losses of each year): each year's result, ceded losses and
# reinsurance premium. `claims$small` are each year's claims that are too small for any layer, when they were
# left out of the sizes. A layer without a premium is priced at its expected loss and `sd_loading` of its
# standard deviation, over 1 - loading, and at least at `minimum_rate` of its limit.
programme_result <- function(p, claims, premium, loading, sd_loading = 0, minimum_rate = 0) {
  n <- claims$n
  sizes <- claims$sizes
  place <- claims$place
  by_year <- claims$by_year
  gross <- claims$gross
  small <- or_default(claims$small, 0)
  after_surplus <- sizes
  surplus_premium <- 0
  treaties <- list()
  if (!is.null(p$surplus)) {
    s <- p$surplus
    weights <- if (is.null(s$weights)) rep(1, length(s$sum_insured)) else s$weights
    weights <- weights / sum(weights)
    ceded_share <- pmin(pmax(s$sum_insured - s$retention, 0), s$lines * s$retention) / s$sum_insured
    risk <- pmin(findInterval(place, cumsum(weights)) + 1, length(weights))
    after_surplus <- (1 - ceded_share[risk]) * sizes
    surplus_premium <- if (!is.null(s$premium)) s$premium else premium * sum(weights * ceded_share)
    treaties$surplus <- proportional_treaty(s, surplus_premium, by_year(sizes - after_surplus))
  }
  q <- if (is.null(p$quota_share)) 0 else p$quota_share
  retained_claims <- (1 - q) * after_surplus
  qs_premium <- q * max(premium - surplus_premium, 0)
  if (!is.null(p$quota_share)) treaties$quota_share <- proportional_treaty(p, qs_premium, by_year(q * after_surplus) + q * small)
  commission <- Reduce(`+`, lapply(treaties, `[[`, "commission"), 0)
  # (what a loss corridor or cap leaves with the cedant)
  returned <- Reduce(`+`, lapply(treaties, `[[`, "returned"), 0)
  xl_recovery <- rep(0, n)
  xl_premium <- 0
  reinstatement <- rep(0, n)
  if (!is.null(p$xl)) {
    x <- p$xl
    reinstatements <- if (is.null(x$reinstatements)) Inf else x$reinstatements
    rate <- if (is.null(x$reinstatement_rate)) 1 else x$reinstatement_rate
    per_claim <- pmin(pmax(retained_claims - x$deductible, 0), x$limit)
    # (an unlimited layer has no limit to reinstate)
    if (is.infinite(x$limit)) reinstatements <- 0
    # what the layer pays of a year's losses to it
    paid_of <- function(total) pmin(pmax(total - or_default(x$aggregate_deductible, 0), 0), (reinstatements + 1) * x$limit)
    xl_recovery <- paid_of(by_year(per_claim))
    # the reinstatement premiums of a year as a share of the upfront premium. (Unlimited reinstatements are
    # paid at the rate as limited ones are, as in technical_premium(); a rate of 0 makes them free.)
    charge_of <- function(recovery) reinstatement_premium(pmin(recovery / x$limit, reinstatements), 1, rate)
    charge <- if (reinstatements == 0) {
      rep(0, n)
    } else if (isTRUE(x$reinstatement_time)) {
      # each claim's part of it, for the part of the year left when it happens
      before <- claims$before(per_claim)
      by_year((charge_of(paid_of(before + per_claim)) - charge_of(paid_of(before))) * (1 - claims$when))
    } else {
      charge_of(xl_recovery)
    }
    # the premium that covers the losses and the loading with what the reinstatements bring, as in
    # technical_premium()
    xl_premium <- if (!is.null(x$premium)) x$premium else {
      load <- if (sd_loading > 0) sd_loading * stats::sd(xl_recovery) else 0
      max((mean(xl_recovery) + load) / (1 - loading) / (1 + mean(charge)), if (minimum_rate > 0) minimum_rate * x$limit)
    }
    reinstatement <- xl_premium * charge
  }
  retained <- by_year(retained_claims) + (1 - q) * small + returned - xl_recovery
  sl_recovery <- rep(0, n)
  sl_premium <- 0
  if (!is.null(p$stop_loss)) {
    s <- p$stop_loss
    sl_recovery <- pmin(pmax(retained - s$attachment, 0), s$limit)
    sl_premium <- if (!is.null(s$premium)) s$premium else mean(sl_recovery) / (1 - loading)
  }
  net_claims <- retained - sl_recovery
  paid <- surplus_premium + qs_premium - commission + xl_premium + reinstatement + sl_premium
  list(result = premium - paid - net_claims, ceded = gross - net_claims, paid = rep_len(paid, n), layer_premium = xl_premium,
       treaties = lapply(names(treaties), function(kind) {
         data.frame(treaty = c(surplus = "Surplus", quota_share = "Quota share")[[kind]], as.list(treaties[[kind]]$figures))
       }))
}

# A surplus treaty or a quota share with its terms (see compare_reinsurance()), on the losses ceded to it each
# year: the commission it pays, the profit commission included, the losses it returns to the cedant, and
# its figures as shares of the ceded premium.
proportional_treaty <- function(terms, premium, losses) {
  corridor <- terms$loss_corridor
  kept <- if (is.null(corridor)) 0 else or_default(corridor$share, 1) * pmin(pmax(losses - corridor$from * premium, 0), (corridor$to - corridor$from) * premium)
  borne <- pmin(losses - kept, or_default(terms$loss_ratio_cap, Inf) * premium)
  if (premium == 0) borne <- losses - kept
  ratio <- if (premium > 0) borne / premium else rep(0, length(losses))
  scale <- terms$sliding_scale
  commission <- if (is.null(scale)) rep(or_default(terms$commission, 0), length(losses)) else stats::approx(scale$loss_ratio, scale$commission, ratio, rule = 2)$y
  profit <- terms$profit_commission
  profit <- if (is.null(profit)) rep(0, length(losses)) else profit$share * pmax(1 - or_default(profit$expenses, 0) - commission - ratio, 0)
  spread <- stats::quantile(commission, c(0.05, 0.95), names = FALSE)
  list(commission = premium * (commission + profit), returned = losses - borne,
       figures = c(ceded_premium = premium, loss_ratio = if (premium > 0) mean(losses) / premium else NA_real_, loss_ratio_paid = if (premium > 0) mean(ratio) else NA_real_,
                   commission = mean(commission), commission_low = spread[1], commission_high = spread[2], profit_commission = mean(profit)))
}

#' @export
print.netsimr_programmes <- function(x, ...) {
  s <- x$summary
  cat("Reinsurance programmes, ", format(x$n, big.mark = ",", scientific = FALSE), " simulated years, capital at ", format(100 * x$level), "%\n\n", sep = "")
  shown <- data.frame(programme = s$programme, ceded = print_amount(s$expected_ceded), margin = print_amount(s$margin),
                      mean_result = print_amount(s$mean_result), capital = print_amount(s$capital), relief = print_amount(s$capital_relief),
                      value = print_amount(s$value), stringsAsFactors = FALSE)
  print(shown, row.names = FALSE, right = TRUE)
  invisible(x)
}
