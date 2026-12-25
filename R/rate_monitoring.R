##############
#Rate monitoring: the risk-adjusted rate change, price adequacy and plan against actual
##############

# The columns of a book of renewals that are numbers, and those a policy may leave out.
rate_change_numbers <- c("expiring_premium", "renewing_premium", "expiring_exposure", "renewing_exposure", "expiring_limit",
                         "renewing_limit", "expiring_deductible", "renewing_deductible", "expiring_share", "renewing_share",
                         "expiring_term", "renewing_term", "other_change", "technical_premium")
# Those that come in pairs, last year's and this year's, and those of them that are amounts of money.
rate_change_pairs <- c("share", "term", "exposure", "limit", "deductible")
rate_change_amounts <- c("expiring_premium", "renewing_premium", "technical_premium", "expiring_limit", "renewing_limit",
                         "expiring_deductible", "renewing_deductible", "expiring_exposure", "renewing_exposure")

# How the cover of one class is valued, from an entry of `terms`: a function of the deductible,
# the limit in excess of it and the exposure that gives the share of the risk's claims in the
# cover (up to a constant), its description, and whether it needs the exposure (a sum insured).
rate_change_cover <- function(spec, class = NULL) {
  where <- if (is.null(class)) "terms" else paste0("terms, class '", class, "'")
  fail <- function(...) stop(where, ": ", ..., call. = FALSE)
  if (is.null(spec)) return(NULL)
  known <- c("curve", "doubling", "severity", "severity_params")
  if (!is.list(spec) || is.null(names(spec)) || !all(names(spec) %in% known) ||
      sum(c("curve", "doubling", "severity") %in% names(spec)) != 1) {
    fail("give one of curve, doubling or severity (with severity_params), such as list(curve = \"Y3\").")
  }
  if (!is.null(spec$curve)) {
    curve <- tryCatch(pricing_curve(spec$curve), error = function(e) fail(conditionMessage(e)))
    return(list(value = function(d, l, m) curve$fn(pmin((d + l) / m, 1)) - curve$fn(pmin(d / m, 1)), exposure = TRUE,
                label = paste0("exposure curve ", curve$label, " on the sum insured")))
  }
  if (!is.null(spec$doubling)) {
    z <- spec$doubling
    if (!is.numeric(z) || length(z) != 1 || !is.finite(z) || z <= 0 || z >= 1) {
      fail("doubling must be between 0 and 1: 0.2 when twice the limit costs 20% more.")
    }
    a <- log2(1 + z)
    return(list(value = function(d, l, m) (d + l)^a - d^a, exposure = FALSE,
                label = paste0(format(100 * z), "% more for each doubling of the limit (Riebesell)")))
  }
  lev <- tryCatch(pricing_lev(spec$severity, spec$severity_params), error = function(e) fail(conditionMessage(e)))
  list(value = function(d, l, m) lev$fn(d + l) - lev$fn(d), exposure = FALSE,
       label = paste0(lev$label, " claim sizes (", paste(names(lev$params), pricing_param_text(lev$params), sep = " = ", collapse = ", "), ")"))
}

# The cover of each class from the argument `terms`: one entry for every policy, or a list named
# by class; a class without an entry is not valued.
rate_change_covers <- function(terms, classes) {
  if (is.null(terms)) return(stats::setNames(vector("list", length(classes)), classes))
  if (!is.list(terms)) stop("terms must be a list, such as list(curve = \"Y3\"), or a list of these named by class.", call. = FALSE)
  one <- length(terms) > 0 && !is.null(names(terms)) && !any(vapply(terms, is.list, logical(1)))
  if (one) {
    cover <- rate_change_cover(terms)
    return(stats::setNames(rep(list(cover), length(classes)), classes))
  }
  if (is.null(names(terms)) || anyDuplicated(names(terms))) stop("terms must be named by class, each class once.", call. = FALSE)
  unknown <- setdiff(names(terms), classes)
  if (length(unknown)) stop("terms has a class that the renewals do not have: ", paste0("'", unknown, "'", collapse = ", "), ".", call. = FALSE)
  stats::setNames(lapply(classes, function(class) rate_change_cover(terms[[class]], class)), classes)
}

# A column of classes as a factor in the order of its values, with a name for the policies without one.
rate_change_class <- function(x) {
  text <- as.character(x)
  none <- is.na(text) | !nzchar(text)
  droplevels(factor(ifelse(none, "(no class)", text), levels = unique(c(as.character(sort(unique(x[!none]))), "(no class)"))))
}

# The sums of a rate_change() at each value of the factor `by`: `p` its policies.
rate_change_sums <- function(p, by) {
  renewed <- p$status == "renewed"
  assessed <- !is.na(p$rate_change)
  charged <- p$status %in% c("renewed", "new")
  priced <- charged & !is.na(p$adequacy)
  add <- function(v, keep) {
    out <- tapply(ifelse(keep, v, 0), by, sum)
    as.numeric(ifelse(is.na(out), 0, out))
  }
  step <- function(v) add(v, assessed)
  out <- data.frame(
    renewed = add(1, renewed), new = add(1, p$status == "new"), lapsed = add(1, p$status == "lapsed"),
    assessed = add(1, assessed),
    expiring_premium = step(p$expiring_premium), share_effect = step(p$share_effect), exposure_effect = step(p$exposure_effect), limit_effect = step(p$limit_effect),
    deductible_effect = step(p$deductible_effect), other_effect = step(p$other_effect), as_if_premium = step(p$as_if_premium),
    rate_effect = step(p$renewing_premium - p$as_if_premium), renewing_premium = step(p$renewing_premium)
  )
  out$premium_change <- out$renewing_premium / out$expiring_premium - 1
  out$rate_change <- out$renewing_premium / out$as_if_premium - 1
  renewable <- p$status %in% c("renewed", "lapsed")
  out$retention <- add(p$expiring_premium, renewed) / add(p$expiring_premium, renewable)
  out$new_premium <- add(p$renewing_premium, p$status == "new")
  out$priced_premium <- add(p$renewing_premium, priced)
  out$technical_premium <- add(p$technical_premium, priced)
  # (the new business among those priced, and the policies that are not)
  out$priced_new_premium <- add(p$renewing_premium, priced & p$status == "new")
  out$unpriced <- add(1, charged & !priced)
  out$unpriced_premium <- add(p$renewing_premium, charged & !priced)
  out$adequacy <- out$priced_premium / out$technical_premium
  out$share_below <- add(p$renewing_premium, priced & p$adequacy < 1 - 1e-9) / out$priced_premium
  number <- vapply(out, is.numeric, logical(1))
  out[number] <- lapply(out[number], function(x) ifelse(is.finite(x), x, NA_real_))
  out
}

# The figures of a rate_change() by the values of one column, its policies' `p`.
rate_change_by <- function(p, x, name) {
  used <- p$status != "left out"
  # (a blank value has no name to show)
  if (is.character(x)) x[!nzchar(trimws(x))] <- NA
  level <- rate_impact_levels(x[used], 10)
  data.frame(by = rep(name, nlevels(level)), level = levels(level), rate_change_sums(p[used, , drop = FALSE], level), stringsAsFactors = FALSE)
}

#' The risk-adjusted rate change and price adequacy of a book of renewals
#'
#' @description Splits the change of the premium of each renewed policy into what the risk
#'   changed (its exposure, limit, deductible and other terms) and what is left, the change
#'   of the rate: the risk-adjusted rate change (RARC). It adds the retention of the
#'   expiring premium, and the price adequacy, the premium charged over the technical
#'   premium, for the policies renewed and the new ones.
#' @param renewals A data frame with a row per policy and the columns
#'   \describe{
#'     \item{\code{expiring_premium}, \code{renewing_premium}}{the premium of last year and of
#'       this year. Without the first the policy is new; without the second it lapsed. They are
#'       for the same share and term, unless the next columns say how these changed.}
#'     \item{\code{expiring_share}, \code{renewing_share}}{optional: your share of the policy, such
#'       as the signed line, when the premiums are of that share. Shares or percentages, the same
#'       in both years.}
#'     \item{\code{expiring_term}, \code{renewing_term}}{optional: the length of the policy, in
#'       months or any other unit, the same in both years.}
#'     \item{\code{expiring_exposure}, \code{renewing_exposure}}{optional: the exposure, such as
#'       the sum insured, the turnover or the number of vehicles. In property classes valued
#'       with an exposure curve it is the sum insured (or the maximum possible loss).}
#'     \item{\code{expiring_limit}, \code{renewing_limit}}{optional: the limit, in excess of the
#'       deductible; empty in both years for none.}
#'     \item{\code{expiring_deductible}, \code{renewing_deductible}}{optional: the deductible;
#'       empty in both years for none.}
#'     \item{\code{other_change}}{optional: what other changes of the cover are worth, as a share
#'       of the premium: -0.03 for an exclusion worth 3\% less. Empty for none.}
#'     \item{\code{technical_premium}}{optional: this year's premium by the pricing model.}
#'     \item{\code{class}}{optional: the class of business, which \code{terms} can name.}
#'     \item{\code{currency}}{the currency of the policy's amounts, needed with
#'       \code{exchange_rates}.}
#'   }
#'   Any other column is kept, and can be named in \code{by}.
#' @param terms How a change of the limit or the deductible is valued: one of
#'   \code{list(curve = "Y3")}, an exposure curve on the sum insured
#'   (\code{\link{property_exposure_rating}} says which); \code{list(doubling = 0.2)},
#'   20\% more for each doubling of the limit (Riebesell's rule); or \code{list(severity =
#'   "LogNormal", severity_params = c(10, 2))}, the capped mean of a claim size
#'   distribution, as in \code{\link{casualty_exposure_rating}}. For several classes, a list of
#'   these named by \code{class}. \code{NULL}, or a class left out, for none.
#' @param by The names of the columns to show the figures by.
#' @param exchange_rates For policies in several currencies, what one unit of each is worth in the
#'   currency of the results, named by the values of the column \code{currency}: \code{c(GBP = 1,
#'   EUR = 0.85)}. Both years are converted at the same rate, so that a move of the currencies is
#'   not taken for one of the premium. \code{NULL} (the default) when all are in one.
#' @return An object of class \code{netsimr_rate_change}, a list with
#'   \item{policies}{the renewals with, for each, its \code{status} (\code{"renewed"},
#'     \code{"new"}, \code{"lapsed"} or \code{"left out"}); the amounts that its share and term
#'     (\code{share_effect}), exposure, limit,
#'     deductible and other changes add to the expiring premium; the \code{as_if_premium}, their
#'     sum, which is the premium at last year's rate for this year's risk; the
#'     \code{rate_change}, the \code{adequacy}, and the \code{problem} of a policy without a rate
#'     change. With \code{exchange_rates} the premiums, limits, deductibles and exposures are in the
#'     currency of the results, and \code{exchange_rate} has the rate used.}
#'   \item{total}{one row with the counts, the premiums, the amounts of each step, the
#'     premium change, the rate change, the retention, and the price adequacy with the share of
#'     the premium written below the technical premium and the policies without one
#'     (\code{unpriced}).}
#'   \item{by}{the same for each value of the columns of \code{by}.}
#'   \item{problems}{the reasons policies have no rate change, with their number and premium.}
#'   \item{terms}{how each class was valued.}
#' @details For each renewed policy
#'   \deqn{RARC = \frac{\textrm{renewing premium}}{\textrm{expiring premium} \times S \times E
#'     \times L \times D \times (1 + o)} - 1}
#'   where \eqn{S} is the ratio of the shares times that of the terms, \eqn{E} the ratio of the exposures, \eqn{L} and \eqn{D} the ratios of the value of
#'   the cover after and before the change of the limit and then of the deductible, and \eqn{o}
#'   the other changes. A cover of \eqn{l} in excess of \eqn{d} is worth \eqn{G((d + l) / M) -
#'   G(d / M)} of a sum insured \eqn{M} with an exposure curve, \eqn{(d + l)^a - d^a} with
#'   \eqn{a = \log_2(1 + z)} for \eqn{z} more a doubling, and the difference of the capped means
#'   with a claim size distribution. With an exposure curve, \eqn{E} also has the value of the old
#'   terms on the new sum insured, as the same limit covers less of a larger risk. The steps are
#'   taken in that order; another order would move amounts between them, not change the rate
#'   change.
#'
#'   The rate change of several policies is their total renewing premium over their total as-if
#'   premium, less 1, so that a large policy counts for more. The premium is taken to follow the
#'   expected claims: expenses that do not grow with the cover are not allowed for. Claims
#'   inflation is not part of the rate change: a rate change below it is a fall in real terms.
#'
#'   A policy whose limit or deductible changed in a class that \code{terms} does not value, or
#'   that has one of a pair of values and not the other, has no rate change: \code{problems}
#'   lists them, and they are in no rate change figure.
#' @references Mack, T. and Fackler, M. (2003). Exposure rating in liability reinsurance. ASTIN
#'   Bulletin 33(2), 229-238, for Riebesell's rule.
#' @seealso \code{\link{plan_against_actual}}, \code{\link{rate_impact}} for the effect of new rates
#'   before they are charged, and \code{\link{run_shiny_rate_change_tool}}.
#' @export
#' @examples
#' # the premium is up 10%, and the rate down 4.8%
#' rate_change(data.frame(expiring_premium = 100000, renewing_premium = 110000,
#'                        expiring_exposure = 10, renewing_exposure = 11, other_change = 0.05))
#'
#' book <- rate_change(renewal_book, by = c("class", "underwriter"),
#'                     terms = list(Property = list(curve = "Y3"), Liability = list(doubling = 0.2),
#'                                  Cyber = list(severity = "LogNormal", severity_params = c(11, 2))))
#' book
#' book$by[, c("level", "premium_change", "rate_change", "adequacy")]
rate_change <- function(renewals, terms = NULL, by = NULL, exchange_rates = NULL) {
  if (!is.data.frame(renewals) || nrow(renewals) == 0) stop("renewals must be a data frame with a row per policy.", call. = FALSE)
  needed <- setdiff(c("expiring_premium", "renewing_premium"), names(renewals))
  if (length(needed)) stop("renewals needs the column ", paste(needed, collapse = " and "), ".", call. = FALSE)
  for (pair in rate_change_pairs) {
    has <- paste0(c("expiring_", "renewing_"), pair) %in% names(renewals)
    if (sum(has) == 1) stop("renewals has the ", pair, " of one year only: it needs both, or neither.", call. = FALSE)
  }
  n <- nrow(renewals)
  value <- function(name) {
    x <- renewals[[name]]
    if (is.null(x)) return(rep(NA_real_, n))
    if (!is.numeric(x) && !all(is.na(x))) stop("the column ", name, " must hold numbers.", call. = FALSE)
    x <- as.numeric(x)
    x[is.nan(x)] <- NA
    x
  }
  v <- lapply(stats::setNames(nm = rate_change_numbers), value)
  if (!is.null(by) && (!is.character(by) || !all(by %in% names(renewals)))) stop("by must name columns of renewals.", call. = FALSE)
  if (any(v$other_change <= -1, na.rm = TRUE)) stop("other_change must be above -1 (-100%).", call. = FALSE)
  to_results <- rate_change_currencies(renewals[["currency"]], exchange_rates, n)
  if (!is.null(exchange_rates)) v[rate_change_amounts] <- lapply(v[rate_change_amounts], `*`, ifelse(is.na(to_results), 1, to_results))

  class <- if (is.null(renewals[["class"]])) rep("All policies", n) else as.character(rate_change_class(renewals[["class"]]))
  covers <- rate_change_covers(terms, unique(class))

  # what became of each policy
  p0 <- v$expiring_premium
  p1 <- v$renewing_premium
  there0 <- !is.na(p0) & p0 > 0
  there1 <- !is.na(p1) & p1 > 0
  bad <- (!is.na(p0) & (p0 < 0 | is.infinite(p0))) | (!is.na(p1) & (p1 < 0 | is.infinite(p1)))
  # (an amount in an unknown currency can be added to nothing)
  no_rate <- is.na(to_results)
  status <- ifelse(bad | no_rate | (!there0 & !there1), "left out", ifelse(there0 & there1, "renewed", ifelse(there1, "new", "lapsed")))

  problem <- rep(NA_character_, n)
  note <- function(which, text) problem[which & is.na(problem)] <<- text
  note(bad, "a premium is negative or infinite")
  note(no_rate, "its currency has no exchange rate")
  note(status == "left out", "it has no premium in either year")
  renewed <- status == "renewed"

  pair <- function(what) list(old = v[[paste0("expiring_", what)]], new = v[[paste0("renewing_", what)]])
  given <- function(what) paste0("expiring_", what) %in% names(renewals)
  # our share of the policy and its length
  share <- rep(1, n)
  for (what in Filter(given, c("share", "term"))) {
    s <- pair(what)
    note(renewed & (is.na(s$old) | is.na(s$new)), paste("a", what, "is missing"))
    note(renewed & (s$old <= 0 | s$new <= 0 | is.infinite(s$old) | is.infinite(s$new)) %in% TRUE, paste("a", what, "is not above 0"))
    share <- share * s$new / s$old
  }
  m <- pair("exposure")
  if (given("exposure")) {
    note(renewed & (is.na(m$old) | is.na(m$new)), "an exposure is missing")
    note(renewed & (m$old <= 0 | m$new <= 0 | is.infinite(m$old) | is.infinite(m$new)) %in% TRUE, "an exposure is not above 0")
  }
  l <- pair("limit")
  note(renewed & xor(is.na(l$old), is.na(l$new)), "a limit is given for one year only")
  note(renewed & (l$old <= 0 | l$new <= 0) %in% TRUE, "a limit is not above 0")
  d <- pair("deductible")
  note(renewed & xor(is.na(d$old), is.na(d$new)), "a deductible is given for one year only")
  note(renewed & (d$old < 0 | d$new < 0 | is.infinite(d$old) | is.infinite(d$new)) %in% TRUE, "a deductible is negative or infinite")
  l <- lapply(l, function(x) ifelse(is.na(x), Inf, x))
  d <- lapply(d, function(x) ifelse(is.na(x), 0, x))

  exposure <- if (given("exposure")) m$new / m$old else rep(1, n)
  limit <- deductible <- rep(1, n)
  changed <- l$old != l$new | d$old != d$new
  for (name in unique(class)) {
    cover <- covers[[name]]
    mine <- renewed & is.na(problem) & class == name
    if (is.null(cover)) {
      note(mine & changed, "the limit or the deductible changed, and its class has no way to value it")
      next
    }
    at <- which(mine & (changed | (cover$exposure & given("exposure") & (is.finite(l$old) | d$old > 0) & exposure != 1)))
    if (length(at) == 0) next
    if (cover$exposure && !given("exposure")) {
      note(seq_len(n) %in% at, "an exposure curve needs the sum insured of both years")
      next
    }
    worth <- function(d, l, m) suppressWarnings(cover$value(d[at], l[at], m[at]))
    v0 <- worth(d$old, l$old, m$old)
    v1 <- if (cover$exposure) worth(d$old, l$old, m$new) else v0
    v2 <- ifelse(l$old[at] == l$new[at], v1, worth(d$old, l$new, m$new))
    v3 <- ifelse(d$old[at] == d$new[at], v2, worth(d$new, l$new, m$new))
    fine <- is.finite(v0) & is.finite(v1) & is.finite(v2) & is.finite(v3) & v0 > 0 & v1 > 0 & v2 > 0 & v3 > 0
    # (an unlimited cover has no finite value under some curves, though its ratios of 1 are known)
    note(seq_len(n) %in% at[!fine], "its class's curve gives no value for these terms")
    k <- at[fine]
    exposure[k] <- exposure[k] * (v1 / v0)[fine]
    limit[k] <- (v2 / v1)[fine]
    deductible[k] <- (v3 / v2)[fine]
  }
  other <- 1 + ifelse(is.na(v$other_change), 0, v$other_change)
  assessed <- renewed & is.na(problem)
  only <- function(x) ifelse(assessed, x, NA_real_)
  at_share <- p0 * share
  as_if <- at_share * exposure * limit * deductible * other

  technical <- ifelse(is.finite(v$technical_premium) & v$technical_premium > 0, v$technical_premium, NA_real_)
  added <- data.frame(
    status = status,
    share_effect = only(at_share - p0),
    exposure_effect = only(at_share * (exposure - 1)), limit_effect = only(at_share * exposure * (limit - 1)),
    deductible_effect = only(at_share * exposure * limit * (deductible - 1)),
    other_effect = only(at_share * exposure * limit * deductible * (other - 1)),
    as_if_premium = only(as_if), premium_change = ifelse(renewed, p1 / p0 - 1, NA_real_), rate_change = only(p1 / as_if - 1),
    adequacy = ifelse(there1 & !bad & !no_rate, p1 / technical, NA_real_), problem = problem, stringsAsFactors = FALSE
  )
  kept <- renewals[setdiff(names(renewals), c(names(added), if (!is.null(exchange_rates)) "exchange_rate"))]
  if (!is.null(exchange_rates)) {
    for (name in intersect(rate_change_amounts, names(kept))) kept[[name]] <- ifelse(no_rate, NA_real_, v[[name]])
    added$exchange_rate <- to_results
  }
  policies <- cbind(kept, added)
  sums <- cbind(data.frame(lapply(v[c("expiring_premium", "renewing_premium", "technical_premium")], identity)), added)
  sums$technical_premium <- technical

  total <- rate_change_sums(sums, factor(rep("Total", n)))
  tables <- if (length(by)) do.call(rbind, lapply(by, function(name) {
    rate_change_by(sums, if (name == "class") rate_change_class(renewals[[name]]) else renewals[[name]], name)
  }))
  why <- problem[!is.na(problem)]
  reasons <- unique(why)
  problems <- data.frame(problem = reasons, policies = vapply(reasons, function(r) sum(why == r), numeric(1)),
                         expiring_premium = vapply(reasons, function(r) sum(p0[problem %in% r & there0 & is.finite(p0) & !no_rate]), numeric(1)),
                         stringsAsFactors = FALSE, row.names = NULL)
  how <- vapply(covers, function(x) if (is.null(x)) "Not valued" else x$label, character(1))
  structure(list(policies = policies, total = total, by = tables, problems = problems,
                 terms = data.frame(class = names(covers), valued = unname(how), stringsAsFactors = FALSE)),
            class = "netsimr_rate_change")
}

# What one unit of each policy's `currency` is worth in the results' (rate_change()'s argument
# `exchange_rates`), 1 for all without it, NA for a policy whose currency has no rate.
rate_change_currencies <- function(currency, exchange_rates, n) {
  if (is.null(exchange_rates)) {
    several <- unique(currency[!is.na(currency) & nzchar(trimws(as.character(currency)))])
    if (length(several) > 1) {
      warning("The policies are in ", length(several), " currencies, and their premiums are added as they are: give exchange_rates.", call. = FALSE)
    }
    return(rep(1, n))
  }
  rates <- unlist(exchange_rates)
  if (!is.numeric(rates) || length(rates) == 0 || any(!is.finite(rates) | rates <= 0) || is.null(names(rates)) || anyDuplicated(names(rates))) {
    stop("exchange_rates must be rates above 0, each named by its currency once, such as c(GBP = 1, EUR = 0.85).", call. = FALSE)
  }
  if (is.null(currency)) stop("exchange_rates needs the column currency in renewals.", call. = FALSE)
  unname(rates[match(trimws(as.character(currency)), names(rates))])
}

# The steps from the expiring to the renewing premium, of a row of rate_change()'s totals; that of the
# share and the term only when they changed.
rate_change_steps <- function(total) {
  steps <- data.frame(step = c("Expiring premium", "Share and term", "Exposure", "Limit", "Deductible", "Other terms", "Rate", "Renewing premium"),
                      amount = c(total$expiring_premium, total$share_effect, total$exposure_effect, total$limit_effect, total$deductible_effect,
                                 total$other_effect, total$rate_effect, total$renewing_premium), stringsAsFactors = FALSE)
  if (rate_change_shared(total)) steps else data.frame(steps[-2, ], row.names = NULL)
}
# Whether a share or a term changed in any of the rows of rate_change()'s totals.
rate_change_shared <- function(totals) any(abs(totals$share_effect) > 1e-9 * totals$expiring_premium, na.rm = TRUE)

#' @rdname rate_change
#' @param x The result of \code{rate_change()}.
#' @param ... Not used.
#' @export
print.netsimr_rate_change <- function(x, ...) {
  t <- x$total
  cat("Rate monitoring: ", print_amount(t$renewed), " renewed, ", print_amount(t$new), " new, ", print_amount(t$lapsed), " lapsed\n", sep = "")
  if (t$assessed > 0) {
    s <- rate_change_steps(t)
    cat("\n", paste0(format(s$step), "  ", format(print_amount(s$amount), justify = "right"), "\n"), sep = "")
    cat("\nPremium change:            ", netsimr_percent(t$premium_change), "\n", sep = "")
    cat("Risk-adjusted rate change: ", netsimr_percent(t$rate_change), "\n", sep = "")
  }
  if (is.finite(t$retention)) cat("Retention (of premium):    ", netsimr_percent(t$retention), "\n", sep = "")
  if (is.finite(t$adequacy)) {
    cat("Price adequacy:            ", netsimr_percent(t$adequacy), " (", netsimr_percent(t$share_below), " of the premium is below technical)\n", sep = "")
  }
  if (nrow(x$problems)) {
    cat("\nWithout a rate change:\n")
    cat(paste0("  ", print_amount(x$problems$policies), ": ", x$problems$problem, "\n"), sep = "")
  }
  invisible(x)
}

#' Planned loss ratios and rate changes against what happened
#'
#' @description Compares the loss ratio planned for each underwriting year with the current view
#'   of it: the difference, how much of it comes from a rate change other than the one planned,
#'   the years over plan, and each year's loss ratio brought to the latest year's rates, the
#'   basis for the next plan.
#' @param results A data frame with a row per underwriting year (and class) and the columns
#'   \code{year}, \code{premium}, \code{plan_loss_ratio} and \code{actual_loss_ratio} (the current
#'   ultimate loss ratio, 0.65 for 65\%); optionally \code{plan_rate_change} and
#'   \code{actual_rate_change} (against the year before, 0.05 for 5\%) and \code{class}.
#' @param trend The claims trend a year, over the growth of the exposure: 0.04 for 4\%.
#' @param next_rate_change The rate change planned for the year after the latest.
#' @return An object of class \code{netsimr_plan_actual}, a list with
#'   \item{by_year}{the results with the \code{difference} of the loss ratios (actual less
#'     plan), its \code{rate_effect} and the rest (\code{claims_effect}), and
#'     \code{on_level_loss_ratio}, the actual one at the latest year's rates and claims level.}
#'   \item{all_years}{the same for each year, all classes together.}
#'   \item{by_class}{for each class, and for the total: the premium, the plan and the actual loss
#'     ratio, their difference, the number of \code{years}, those \code{over} plan, and
#'     \code{chance}, the probability of at least as many years over plan if each were as likely
#'     to be over as under; the mean \code{on_level_loss_ratio} and the \code{next_loss_ratio}, for
#'     the year after the latest (\code{next_year}).}
#' @details With the planned rate change \eqn{p} and the achieved one \eqn{r}, the loss ratio
#'   planned would have been \eqn{plan (1 + p) / (1 + r)}: the rate effect is that less the plan,
#'   the claims effect the rest. The on-level loss ratio of year \eqn{y} is the actual one times
#'   \eqn{(1 + trend) / (1 + r)} of each later year. Loss ratios of several years or classes are
#'   weighted by premium, those on level by on-level premium.
#'
#'   Rate changes compare each year with the one before, so the years of a class must follow each
#'   other; without them for every year after the first, the class has no on-level loss ratio. The
#'   chance takes the years as independent, which a market cycle makes them not: with few years
#'   it is an indication.
#' @seealso \code{\link{rate_change}} for the rate change achieved, \code{\link{rate_index}} for the
#'   changes of several years together, \code{\link{on_level_premium}} and
#'   \code{\link{indicated_rate_change}}.
#' @export
#' @examples
#' plan <- plan_against_actual(plan_history, trend = 0.04, next_rate_change = 0.03)
#' plan
#' plan$all_years[, c("year", "plan_loss_ratio", "actual_loss_ratio", "rate_effect", "claims_effect")]
plan_against_actual <- function(results, trend = 0, next_rate_change = 0) {
  if (!is.data.frame(results) || nrow(results) == 0) stop("results must be a data frame with a row per year.", call. = FALSE)
  needed <- setdiff(c("year", "premium", "plan_loss_ratio", "actual_loss_ratio"), names(results))
  if (length(needed)) stop("results needs the column", if (length(needed) > 1) "s", " ", paste(needed, collapse = ", "), ".", call. = FALSE)
  for (x in c("trend", "next_rate_change")) {
    value <- get(x)
    if (!is.numeric(value) || length(value) != 1 || !is.finite(value) || value <= -1) stop(x, " must be one share above -1, 0.05 for 5%.", call. = FALSE)
  }
  r <- as.data.frame(results, stringsAsFactors = FALSE)
  numbers <- c("year", "premium", "plan_loss_ratio", "actual_loss_ratio")
  for (name in numbers) {
    if (!is.numeric(r[[name]]) || any(!is.finite(r[[name]]))) stop("the column ", name, " needs a number in every row.", call. = FALSE)
  }
  if (any(r$year != round(r$year))) stop("the years must be whole numbers.", call. = FALSE)
  if (any(r$premium <= 0)) stop("the premiums must be above 0.", call. = FALSE)
  if (any(r$plan_loss_ratio < 0) || any(r$actual_loss_ratio < 0)) stop("the loss ratios must not be negative.", call. = FALSE)
  for (name in c("plan_rate_change", "actual_rate_change")) {
    if (is.null(r[[name]])) r[[name]] <- NA_real_
    if (!is.numeric(r[[name]]) && !all(is.na(r[[name]]))) stop("the column ", name, " must hold numbers.", call. = FALSE)
    r[[name]] <- as.numeric(r[[name]])
    if (any(r[[name]] <= -1 | is.infinite(r[[name]]), na.rm = TRUE)) stop("the rate changes must be above -1 (-100%).", call. = FALSE)
  }
  r$class <- if (is.null(r[["class"]])) "All business" else as.character(r[["class"]])
  r$class[is.na(r$class) | !nzchar(r$class)] <- "(no class)"
  if (any(r$class == "Total")) stop("a class cannot be called Total: the total of the classes has that name.", call. = FALSE)
  if (anyDuplicated(r[c("class", "year")])) stop("each class can have one row a year.", call. = FALSE)
  classes <- unique(r$class)
  if (length(unique(vapply(classes, function(k) max(r$year[r$class == k]), numeric(1)))) > 1) {
    stop("the classes must have the same latest year, whose rates the loss ratios are brought to.", call. = FALSE)
  }
  r <- r[order(match(r$class, classes), r$year), ]
  rownames(r) <- NULL
  last <- max(r$year)

  r$difference <- r$actual_loss_ratio - r$plan_loss_ratio
  r$rate_effect <- r$plan_loss_ratio * ((1 + r$plan_rate_change) / (1 + r$actual_rate_change) - 1)
  r$claims_effect <- r$difference - r$rate_effect
  # what the rates did after each year
  r$rate_since <- NA_real_
  for (k in classes) {
    at <- which(r$class == k)
    if (length(at) > 1 && any(diff(r$year[at]) != 1)) stop("the years of '", k, "' must follow each other: one is missing.", call. = FALSE)
    later <- c(1 + r$actual_rate_change[at][-1], 1)
    r$rate_since[at] <- rev(cumprod(rev(later)))
  }
  trended <- (1 + trend)^(last - r$year)
  r$on_level_loss_ratio <- r$actual_loss_ratio * trended / r$rate_since

  pooled <- function(x) {
    on_level <- sum(x$premium * x$rate_since)
    share <- function(v) sum(x$premium * v) / sum(x$premium)
    data.frame(premium = sum(x$premium), plan_loss_ratio = share(x$plan_loss_ratio), actual_loss_ratio = share(x$actual_loss_ratio),
               difference = share(x$difference), rate_effect = share(x$rate_effect), claims_effect = share(x$claims_effect),
               on_level_loss_ratio = sum(x$premium * x$rate_since * x$on_level_loss_ratio) / on_level)
  }
  years <- sort(unique(r$year))
  all_years <- cbind(year = years, do.call(rbind, lapply(years, function(y) pooled(r[r$year == y, ]))))
  count <- function(difference) {
    over <- sum(difference > 1e-9)
    decided <- sum(abs(difference) > 1e-9)
    data.frame(years = length(difference), over = over,
               chance = if (decided > 0) stats::pbinom(over - 1, decided, 0.5, lower.tail = FALSE) else NA_real_)
  }
  rows <- lapply(classes, function(k) cbind(class = k, pooled(r[r$class == k, ]), count(r$difference[r$class == k])))
  if (length(classes) > 1) rows <- c(rows, list(cbind(class = "Total", pooled(r), count(all_years$difference))))
  by_class <- do.call(rbind, rows)
  by_class$next_loss_ratio <- by_class$on_level_loss_ratio * (1 + trend) / (1 + next_rate_change)
  structure(list(by_year = r[setdiff(names(r), "rate_since")], all_years = all_years, by_class = by_class, trend = trend,
                 next_rate_change = next_rate_change, next_year = last + 1), class = "netsimr_plan_actual")
}

#' @rdname plan_against_actual
#' @param x The result of \code{plan_against_actual()}.
#' @param ... Not used.
#' @export
print.netsimr_plan_actual <- function(x, ...) {
  b <- x$by_class
  cat("Plan against actual, ", min(x$by_year$year), " to ", max(x$by_year$year), "\n\n", sep = "")
  print(data.frame(class = b$class, plan = netsimr_percent(b$plan_loss_ratio), actual = netsimr_percent(b$actual_loss_ratio),
                   difference = netsimr_percent(b$difference), `years over` = paste(b$over, "of", b$years),
                   `on level` = netsimr_percent(b$on_level_loss_ratio), `next year` = netsimr_percent(b$next_loss_ratio),
                   check.names = FALSE), row.names = FALSE)
  cat("\nNext year: ", x$next_year, ", with a claims trend of ", netsimr_percent(x$trend), " and a rate change of ",
      netsimr_percent(x$next_rate_change), "\n", sep = "")
  invisible(x)
}

#' The cumulative index of the rates
#'
#' @description Chains the rate changes of the underwriting years into an index: where the rates
#'   stand against those of a base year, where the plans would have taken them, and where they
#'   stand once the claims trend is allowed for.
#' @param results A data frame with a row per underwriting year (and class) and the columns
#'   \code{year} and \code{actual_rate_change} (against the year before, 0.05 for 5\%); optionally
#'   \code{plan_rate_change}, \code{class}, and \code{premium}, which several classes need for their
#'   total. The \code{by_year} of \code{\link{plan_against_actual}} is one.
#' @param trend The claims trend a year, over the growth of the exposure: 0.04 for 4\%.
#' @param base_year The year whose index is 100, by default the first. A class that starts later has
#'   100 in its own first year.
#' @return A data frame with a row per class and year, and with several classes a row per year for
#'   the \code{Total}: the \code{rate_change}, the \code{index}, the \code{plan_index} had each
#'   year's planned rate change been achieved, and the \code{real_index}, the index over the claims
#'   trend since the base year. A real index below 100 says that the rates have not kept up with the
#'   claims.
#' @details The index of a year is that of the year before times 1 plus its rate change. The rate
#'   change of the total is the premium of the classes over their premium at the year before's
#'   rates, less 1. A class without a rate change in its first year, which may be against nothing,
#'   counts from the year after it. After a year without a rate change there is no index.
#' @seealso \code{\link{plan_against_actual}} and \code{\link{rate_change}}.
#' @export
#' @examples
#' index <- rate_index(plan_history, trend = 0.04)
#' index[index$class == "Total", ]
rate_index <- function(results, trend = 0, base_year = NULL) {
  if (!is.data.frame(results) || nrow(results) == 0) stop("results must be a data frame with a row per year.", call. = FALSE)
  needed <- setdiff(c("year", "actual_rate_change"), names(results))
  if (length(needed)) stop("results needs the column", if (length(needed) > 1) "s", " ", paste(needed, collapse = ", "), ".", call. = FALSE)
  if (!is.numeric(trend) || length(trend) != 1 || !is.finite(trend) || trend <= -1) stop("trend must be one share above -1, 0.05 for 5%.", call. = FALSE)
  year <- results$year
  if (!is.numeric(year) || any(!is.finite(year) | year != round(year))) stop("the years must be whole numbers.", call. = FALSE)
  change <- function(name) {
    x <- results[[name]]
    if (is.null(x)) return(rep(NA_real_, nrow(results)))
    if (!is.numeric(x) && !all(is.na(x))) stop("the column ", name, " must hold numbers.", call. = FALSE)
    x <- as.numeric(x)
    if (any(x <= -1 | is.infinite(x), na.rm = TRUE)) stop("the rate changes must be above -1 (-100%).", call. = FALSE)
    x
  }
  class <- if (is.null(results[["class"]])) rep("All business", nrow(results)) else as.character(results[["class"]])
  class[is.na(class) | !nzchar(class)] <- "(no class)"
  r <- data.frame(class = class, year = year, rate_change = change("actual_rate_change"), planned = change("plan_rate_change"),
                  premium = or_default(results[["premium"]], NA_real_), stringsAsFactors = FALSE)
  classes <- unique(class)
  if (any(classes == "Total")) stop("a class cannot be called Total: the total of the classes has that name.", call. = FALSE)
  if (anyDuplicated(r[c("class", "year")])) stop("each class can have one row a year.", call. = FALSE)
  r <- r[order(match(r$class, classes), r$year), ]
  for (k in classes) if (any(diff(r$year[r$class == k]) != 1)) stop("the years of '", k, "' must follow each other: one is missing.", call. = FALSE)
  if (is.null(base_year)) base_year <- min(year)
  if (!is.numeric(base_year) || length(base_year) != 1 || !base_year %in% year) stop("base_year must be one of the years of results.", call. = FALSE)

  if (length(classes) > 1) {
    if (!is.numeric(r$premium) || any(!is.finite(r$premium) | r$premium <= 0)) {
      stop("the total of several classes needs the column premium, above 0 in every row.", call. = FALSE)
    }
    first <- r$year == stats::ave(r$year, r$class, FUN = min)
    before <- r$premium / (1 + r$rate_change)
    r <- rbind(r, do.call(rbind, lapply(sort(unique(year)), function(y) {
      at <- which(r$year == y & !(first & is.na(r$rate_change)))
      data.frame(class = "Total", year = y, rate_change = sum(r$premium[at]) / sum(before[at]) - 1,
                 planned = sum(before[at] * (1 + r$planned[at])) / sum(before[at]) - 1, premium = sum(r$premium[r$year == y]))
    })))
    r[c("rate_change", "planned")] <- lapply(r[c("rate_change", "planned")], function(x) ifelse(is.finite(x), x, NA_real_))
  }
  out <- do.call(rbind, lapply(unique(r$class), function(k) {
    x <- r[r$class == k, ]
    # (a class of later years starts at 100 too)
    from <- max(base_year, x$year[1])
    index <- function(v) {
      # (what the first year changed is against a year that is not here)
      level <- cumprod(1 + c(0, v[-1]))
      100 * level / level[match(from, x$year)]
    }
    level <- index(x$rate_change)
    data.frame(class = k, year = x$year, rate_change = x$rate_change, index = level, plan_index = index(x$planned),
               real_index = level / (1 + trend)^(x$year - from), stringsAsFactors = FALSE)
  }))
  rownames(out) <- NULL
  out
}
