##############
#Simulated claim histories: triangles whose true reserve is known
##############

#' Simulate claims from their loss to their last payment
#'
#' @description Simulates each claim of several accident years with its reporting delay,
#'   its payments and its case estimates, and makes the listing and the triangles of what
#'   was known at a valuation date. As the rest of each claim is simulated too, the
#'   reserve that turned out to be needed is known, which real triangles never tell: use it
#'   to try a reserving method, or to see which one copes with a portfolio like yours.
#'
#' @details Each accident year has a Poisson number of claims, with loss dates spread evenly
#'   over it. A claim is reported after an exponential delay with mean \code{report_delay}
#'   years, and settled after a further gamma delay (shape 2) with mean
#'   \code{settlement_delay}, longer for large claims when \code{size_effect} is above 0:
#'   the mean is multiplied by the claim's size over the median size, to that power (and no
#'   more than 5 times). It is paid in one or more payments, one of them at settlement, in
#'   random shares; the claim sizes are in the money of the start of the first year, and
#'   each payment is inflated to its date.
#'
#'   The case estimate at reporting is the rest of the claim times \code{case_adequacy} and
#'   a lognormal error with a mean of 1; it moves towards the rest of the claim with each
#'   payment, and is 0 at settlement. \code{settlement_speed} above 1 for later years of
#'   reporting is a claims department that has speeded up, which misleads a chain ladder of
#'   payments; \code{case_adequacy} that changes misleads one of incurred claims.
#' @param first_year,years The first accident year and the number of them. The valuation is
#'   at the end of the last.
#' @param claims The expected number of claims of a year: one number, or one for each year.
#' @param severity,severity_params The claim size distribution and its parameters, as for
#'   \code{\link{simulate_claims}}.
#' @param severity_cap The largest claim size, or \code{NULL} for none.
#' @param report_delay,settlement_delay The mean time in years from loss to reporting, and
#'   from reporting to settlement.
#' @param payments The mean number of payments of a claim, at least 1.
#' @param size_effect How much longer large claims take to settle: 0 (the default) for no
#'   longer.
#' @param inflation The claims inflation a year: one rate, or one for each calendar year
#'   from the first (the last is used for the later ones).
#' @param settlement_speed The speed of settlement: one number, or one for each calendar year
#'   of reporting (the last is used for the later ones). 2 halves the delays.
#' @param case_adequacy The case estimate at reporting over the claim's true cost, on
#'   average: one number, or one for each calendar year of reporting.
#' @param case_error The coefficient of variation of the error of the first case estimate.
#' @param loss_ratio The expected loss ratio that the premiums are set for, with the inflation up to the
#'   payment of the claims.
#' @param seed A whole number for a reproducible run, or \code{NULL}.
#' @return A list of class \code{netsimr_claim_histories}: \code{transactions}, the listing
#'   known at the valuation date, a row for each report and payment with the claim, its
#'   dates, and the movement of its paid and incurred amounts; \code{paid},
#'   \code{incurred} and \code{counts}, the cumulative triangles by year of the payments,
#'   of the incurred claims and of the number of claims reported; \code{by_origin}, each
#'   year's premium, claims, paid and incurred to date and true ultimate;
#'   \code{claims}, every claim with its dates and true cost, reported or not;
#'   \code{future}, the transactions after the valuation date; and \code{valuation_date}.
#' @seealso \code{\link{compare_reserving_methods}}, \code{\link{claims_triangle}},
#'   \code{\link{average_cost_reserve}}, \code{\link{large_losses}}.
#' @export
#' @examples
#' claims <- simulate_claim_histories(years = 8, claims = 200, seed = 1)
#' claims
#' # the chain ladder's reserve against the one that turned out to be needed
#' c(chain_ladder = chain_ladder(claims$paid)$total[["ibnr"]],
#'   needed = sum(claims$by_origin$ultimate - claims$by_origin$paid))
simulate_claim_histories <- function(first_year = 2016, years = 10, claims = 200, severity = "LogNormal", severity_params = c(8, 1.2),
                                     severity_cap = NULL, report_delay = 0.4, settlement_delay = 1.5, payments = 3, size_effect = 0, inflation = 0,
                                     settlement_speed = 1, case_adequacy = 1, case_error = 0.4, loss_ratio = 0.7, seed = NULL) {
  settings <- claim_history_settings(first_year, years, claims, severity, severity_params, severity_cap, report_delay, settlement_delay, payments,
                                     size_effect, inflation, settlement_speed, case_adequacy, case_error, loss_ratio)
  if (!is.null(seed)) {
    check_seed(seed)
    netsimr_local_seed(seed)
  }
  h <- claim_history_draw(settings)
  first <- settings$first_year
  last <- first + settings$years - 1
  valuation <- as.Date(paste0(last, "-12-31"))
  # (a time of 2020.25 is a quarter through 2020, and the end of a year is still in it; the days
  # are counted, as a claim that takes thousands of years to settle has a year no text gives)
  year_start <- function(year) 365 * (year - 1970) + (year - 1969) %/% 4 - (year - 1901) %/% 100 + (year - 1601) %/% 400
  as_date <- function(t) {
    year <- floor(t)
    as.Date(year_start(year) + floor((t - year) * (year_start(year + 1) - year_start(year))), origin = "1970-01-01")
  }
  c <- h$claims
  id <- sprintf(paste0("C%0", max(4, nchar(nrow(c))), "d"), seq_len(nrow(c)))
  t <- h$transactions
  # each movement is that of the claim's rounded total, so that the paid and the incurred of a settled
  # claim agree to the cent: rounded one by one, half of them were left with 0.01 or 0.02 outstanding
  report <- seq_along(t$claim) <= nrow(c)
  cents <- function(total) {
    total <- round(total, 2)
    later <- total[!report]
    before <- c(0, later)[seq_along(later)]
    first <- !duplicated(t$claim[!report])
    before[first] <- total[report][t$claim[!report][first]]
    round(replace(total, !report, later - before), 2)
  }
  all <- data.frame(claim = id[t$claim], loss_date = as_date(c$loss)[t$claim], report_date = as_date(c$report)[t$claim], transaction_date = as_date(t$time),
                    type = ifelse(t$paid > 0, "Payment", "Report"), paid = cents(t$paid_total), incurred = cents(t$incurred_total), stringsAsFactors = FALSE)
  known <- t$time < last + 1
  triangles <- claim_history_triangles(h, settings)
  listed <- data.frame(claim = id, loss_date = as_date(c$loss), report_date = as_date(c$report), settlement_date = as_date(c$settle), ultimate = c$ultimate,
                       reported = c$report < last + 1, stringsAsFactors = FALSE)
  # in the order of their dates, as a claims system gives them
  arrange <- function(x) {
    # (the claims' names are all as long as one another, so the radix method, far faster on text, gives the same order)
    x <- x[order(x$transaction_date, x$claim, method = "radix"), ]
    rownames(x) <- NULL
    x
  }
  structure(list(transactions = arrange(all[known, ]), paid = triangles$paid, incurred = triangles$incurred, counts = triangles$counts,
                 by_origin = triangles$by_origin, claims = listed, future = arrange(all[!known, ]), valuation_date = valuation, settings = settings),
            class = "netsimr_claim_histories")
}

# The settings of simulate_claim_histories(), checked
claim_history_settings <- function(first_year, years, claims, severity, severity_params, severity_cap, report_delay, settlement_delay, payments,
                                   size_effect, inflation, settlement_speed, case_adequacy, case_error, loss_ratio) {
  one <- function(x, name, from = 0, strict = FALSE, whole = FALSE) {
    if (!is.numeric(x) || length(x) != 1 || !is.finite(x) || x < from || (strict && x == from) || (whole && x != round(x))) {
      stop(name, " must be one ", if (whole) "whole ", "number ", if (strict) "above " else "of at least ", from, ".", call. = FALSE)
    }
    x
  }
  several <- function(x, name, from, strict) {
    if (!is.numeric(x) || length(x) < 1 || any(!is.finite(x)) || any(x < from) || (strict && any(x == from))) {
      stop(name, " must be ", if (strict) "above " else "at least ", from, ": one number, or one for each year.", call. = FALSE)
    }
    x
  }
  one(first_year, "first_year", 1900, whole = TRUE)
  one(years, "years", 2, whole = TRUE)
  if (years > 50) stop("years must be at most 50.", call. = FALSE)
  several(claims, "claims", 0, TRUE)
  if (!(length(claims) %in% c(1, years))) stop("claims must be one number, or one for each of the ", years, " years.", call. = FALSE)
  if (sum(rep_len(claims, years)) > 1e6) stop("claims must add up to at most a million claims.", call. = FALSE)
  one(report_delay, "report_delay")
  one(settlement_delay, "settlement_delay")
  one(payments, "payments", 1)
  one(size_effect, "size_effect")
  several(inflation, "inflation", -1, TRUE)
  several(settlement_speed, "settlement_speed", 0, TRUE)
  several(case_adequacy, "case_adequacy", 0, FALSE)
  one(case_error, "case_error")
  one(loss_ratio, "loss_ratio", 0, TRUE)
  if (!is.null(severity_cap)) one(severity_cap, "severity_cap", 0, TRUE)
  id <- claims_distribution_id(severity, sev_dist_options, "severity")
  params <- claims_distribution_params(severity_params, sev_dist_options[[id]], "severity_params")
  problem <- distribution_param_problems(sev_dist_options[[id]], params)
  if (length(problem)) stop("severity_params: ", paste(problem, collapse = "; "), ".", call. = FALSE)
  list(first_year = first_year, years = years, claims = rep_len(claims, years), severity = id, severity_params = params, severity_cap = severity_cap,
       report_delay = report_delay, settlement_delay = settlement_delay, payments = payments, size_effect = size_effect, inflation = inflation,
       settlement_speed = settlement_speed, case_adequacy = case_adequacy, case_error = case_error, loss_ratio = loss_ratio)
}

# One set of claims and their transactions, in years (2020.25 a quarter through 2020)
claim_history_draw <- function(s) {
  number <- stats::rpois(s$years, s$claims)
  n <- sum(number)
  origin <- rep(seq_len(s$years), number)
  size <- sev_dist_options[[s$severity]]@simulate_func(n, s$severity_params)
  size <- pmax(size, 0)
  if (!is.null(s$severity_cap)) size <- pmin(size, s$severity_cap)
  loss <- s$first_year + origin - 1 + stats::runif(n)
  report <- loss + if (s$report_delay > 0) stats::rexp(n, 1 / s$report_delay) else 0
  in_year <- function(x, time) x[pmin(pmax(floor(time) - s$first_year + 1, 1), length(x))]
  middle <- if (n) stats::median(size[size > 0]) else 1
  slower <- if (s$size_effect > 0 && is.finite(middle)) pmin((size / middle)^s$size_effect, 5) else 1
  settle <- report + if (s$settlement_delay > 0) stats::rgamma(n, 2, 2 / s$settlement_delay) * slower / in_year(s$settlement_speed, report) else 0

  # the payments: one at settlement, the others in between, in random shares of the claim
  k <- 1 + stats::rpois(n, s$payments - 1)
  claim <- rep(seq_len(n), k)
  time <- report[claim] + stats::runif(length(claim)) * (settle - report)[claim]
  final <- cumsum(k)
  time[final] <- settle
  weight <- stats::rgamma(length(claim), 2)
  o <- order(claim, time)
  time <- time[o]
  share <- weight / rowsum(weight, claim, reorder = FALSE)[claim]
  paid <- size[claim] * share * claim_history_inflation(time, s)
  ultimate <- numeric(n)
  if (n) ultimate <- as.numeric(rowsum(paid, claim, reorder = FALSE))

  # the case estimates after the report and after each payment: the rest of the claim, with an
  # error that goes as the claim is paid
  sdlog <- sqrt(log1p(s$case_error^2))
  error <- in_year(s$case_adequacy, report) * exp(stats::rnorm(n, -sdlog^2 / 2, sdlog))
  so_far <- if (n) stats::ave(paid, claim, FUN = cumsum) else numeric(0)
  step <- sequence(k)
  left <- pmax(ultimate[claim] - so_far, 0)
  left[step == k[claim]] <- 0
  case <- left * (1 + (error[claim] - 1) * (1 - step / k[claim]))
  first <- ultimate * error
  before <- case
  before[step > 1] <- case[which(step > 1) - 1]
  before[step == 1] <- first
  list(claims = data.frame(origin = origin, loss = loss, report = report, settle = settle, ultimate = ultimate),
       transactions = data.frame(claim = c(seq_len(n), claim), time = c(report, time), paid = c(numeric(n), paid),
                                 incurred = c(first, paid + case - before), paid_total = c(numeric(n), so_far), incurred_total = c(first, so_far + case)))
}

# The level of claims costs at each time, against the start of the first year
claim_history_inflation <- function(time, s) {
  whole <- pmax(floor(time) - s$first_year, 0)
  rate <- function(year) s$inflation[pmin(year + 1, length(s$inflation))]
  most <- if (length(whole)) max(whole) else 0
  level <- c(1, cumprod(1 + rate(seq_len(max(most, 1)) - 1)))
  level[whole + 1] * (1 + rate(whole))^(time - floor(time))
}

# The triangles of a set of claims at the end of the last year, and each year's truth
claim_history_triangles <- function(h, s, premium = claim_history_premium(s)) {
  m <- s$years
  labels <- as.character(s$first_year + seq_len(m) - 1)
  c <- h$claims
  t <- h$transactions
  end <- s$first_year + m
  triangle <- function(origin, time, amount) {
    keep <- time < end
    cells <- matrix(0, m, m, dimnames = list(labels, as.character(seq_len(m))))
    if (any(keep)) {
      at <- origin[keep] + m * (floor(time[keep]) - s$first_year - origin[keep] + 1)
      sums <- rowsum(amount[keep], at)
      cells[as.integer(rownames(sums))] <- sums
    }
    for (j in seq_len(m)[-1]) cells[, j] <- cells[, j] + cells[, j - 1]
    cells[row(cells) + col(cells) > m + 1] <- NA
    cells
  }
  of <- function(x) {
    out <- numeric(m)
    sums <- rowsum(x, c$origin)
    out[as.integer(rownames(sums))] <- sums
    out
  }
  paid <- triangle(c$origin[t$claim], t$time, t$paid)
  incurred <- triangle(c$origin[t$claim], t$time, t$incurred)
  counts <- triangle(c$origin, c$report, rep(1, nrow(c)))
  diagonal <- cbind(seq_len(m), rev(seq_len(m)))
  list(paid = paid, incurred = incurred, counts = counts,
       by_origin = data.frame(origin = labels, premium = premium, claims = of(rep(1, nrow(c))), reported = counts[diagonal], paid = paid[diagonal],
                              incurred = incurred[diagonal], ultimate = of(c$ultimate), stringsAsFactors = FALSE))
}

# The premium an underwriter would have set for each year: the expected claims, with the inflation up
# to their payments, over the loss ratio (a change of settlement speed is not foreseen). The inflation
# is averaged over evenly spread points of the loss date, the delays, the time of the payment and,
# where large claims are slower, the claim size, as a single average date is short of it (by 16% with
# one payment a claim, 3 years to settle and inflation of 10%)
claim_history_premium <- function(s) {
  expected <- s$claims * claim_history_mean_size(s) / s$loss_ratio
  if (all(s$inflation == 0)) return(expected)
  at <- claim_history_points(s)
  level <- function(origin, delay) mean(claim_history_inflation(s$first_year + origin - 1 + delay, s))
  growth <- vapply(seq_len(s$years), function(i) at$share * level(i, at$settled) + (1 - at$share) * level(i, at$before), numeric(1))
  expected * growth
}

# The share of the first year's claims that is paid after its last development year, which a method of paid claims
# without a tail factor leaves out
claim_history_after <- function(s) {
  at <- claim_history_points(s)
  level <- function(delay) claim_history_inflation(s$first_year + delay, s)
  paid <- function(from) at$share * mean(level(at$settled) * (at$settled > from)) + (1 - at$share) * mean(level(at$before) * (at$before > from))
  paid(s$years) / paid(-1)
}

# When the claims of a year are paid, at evenly spread points of an amount paid: `settled`, the years from the start of
# the year of loss to the settlement, when `share` of a claim is paid on average, and `before`, to a payment before it
claim_history_points <- function(s, points = 4096) {
  # (the points of the R5 sequence: the powers of the root of g^6 = g + 1)
  at <- function(j) (0.5 + seq_len(points) * 1.13472413840152^-j) %% 1
  slower <- 1
  if (s$size_effect > 0) {
    size <- function(p) {
      x <- pmax(sev_dist_options[[s$severity]]@tail_quantile_func(p, s$severity_params), 0)
      if (is.null(s$severity_cap)) x else pmin(x, s$severity_cap)
    }
    # (the size of the claim that an amount paid is of: large claims have more of the amounts than of the claims, and the
    # few largest most of them where the tail is heavy, so the points are of the amounts)
    chance <- exp(-300 * (0:60000 / 60000)^2)
    x <- size(sqrt(chance[-1] * chance[-60001]))
    amounts <- cumsum(ifelse(is.finite(x), x, 0) * -diff(chance))
    whole <- size(seq(0.0005, 0.9995, by = 0.001))
    if (amounts[60000] > 0 && any(whole > 0)) {
      claim <- x[pmin(findInterval(at(5) * amounts[60000], amounts) + 1, 60000)]
      slower <- pmin((claim / stats::median(whole[whole > 0]))^s$size_effect, 5)
    }
  }
  report <- if (s$report_delay > 0) stats::qexp(at(1), 1 / s$report_delay) else 0
  settle <- if (s$settlement_delay > 0) stats::qgamma(at(2), 2, 2 / s$settlement_delay) * slower / s$settlement_speed[1] else 0
  # the share of a claim that is paid at its settlement, on average: the mean of 1 over the number of
  # payments. The rest is spread evenly from the report to the settlement
  others <- s$payments - 1
  last <- if (others > 0) -expm1(-others) / others else 1
  delay <- at(3) + report
  list(share = last, settled = delay + settle, before = delay + at(4) * settle)
}

# The mean claim size, with the cap: from the moments, or from the survival function up to the cap
claim_history_mean_size <- function(s) {
  model <- sev_dist_options[[s$severity]]
  mean <- model@moments_func(s$severity_params)[[1]]
  # (a claim size below zero counts as zero)
  if (s$severity == "Normal" && s$severity_params[2] > 0) {
    z <- s$severity_params[1] / s$severity_params[2]
    mean <- s$severity_params[1] * stats::pnorm(z) + s$severity_params[2] * stats::dnorm(z)
  }
  if (is.null(s$severity_cap)) {
    if (!is.finite(mean)) stop("The mean claim size is infinite: give severity_cap.", call. = FALSE)
    return(mean)
  }
  if (is.null(model@survival_func)) return(min(mean, s$severity_cap))
  x <- s$severity_cap * ((seq_len(4000) - 0.5) / 4000)^3
  edges <- s$severity_cap * (0:4000 / 4000)^3
  sum(model@survival_func(x, s$severity_params) * diff(edges))
}

#' @export
#' @keywords internal
print.netsimr_claim_histories <- function(x, ...) {
  b <- x$by_origin
  cat(print_amount(nrow(x$claims)), "simulated claims, known as at", format(x$valuation_date), "\n\n")
  shown <- data.frame(origin = c(b$origin, "Total"), claims = c(b$claims, sum(b$claims)), reported = c(b$reported, sum(b$reported)),
                      paid = c(b$paid, sum(b$paid)), incurred = c(b$incurred, sum(b$incurred)), ultimate = c(b$ultimate, sum(b$ultimate)))
  shown[-1] <- lapply(shown[-1], print_amount)
  names(shown)[6] <- "true ultimate"
  print(shown, row.names = FALSE)
  invisible(x)
}

#' How well each reserving method finds a known reserve
#'
#' @description Simulates a portfolio many times with
#'   \code{\link{simulate_claim_histories}}, reserves each with every method, and compares
#'   the reserves with those that turned out to be needed: which method is right on average,
#'   and which is close each time.
#' @param n The number of portfolios to simulate.
#' @param ... The arguments of \code{\link{simulate_claim_histories}} other than \code{seed}.
#' @param methods The methods: any of \code{"chain ladder paid"}, \code{"chain ladder incurred"},
#'   \code{"bornhuetter-ferguson"} (of paid claims, with the loss ratio the premiums are set
#'   for), \code{"cape cod"} (paid), \code{"payments per claim"} and \code{"average cost"}
#'   (both with the inflation given to \code{\link{simulate_claim_histories}}).
#' @param seed A whole number for a reproducible run, or \code{NULL}.
#' @param progress An optional function called with the fraction of the portfolios done, as they are (on
#'   worker processes, only before and after them).
#' @param parallel "auto" (the default) to share the portfolios between worker processes when that is expected
#'   to be at least a quarter faster, which takes a run of some seconds; TRUE to do so always, or FALSE to
#'   run them all in this session. The results are the same either way.
#' @param workers The workers of a parallel run, as for \code{\link{optimise_reinsurance}}.
#' @return A list of class \code{netsimr_method_comparison}: \code{summary}, a data frame
#'   with a row for each method: the mean reserve, its bias (the mean error over the mean
#'   reserve needed), its error (the root mean squared error over the same), the share of
#'   the portfolios in which it was too low, and those it could not reserve (the bias and
#'   the error are \code{NA} when no portfolio needs a reserve);
#'   \code{reserves}, the reserves of each portfolio and the one needed; and
#'   \code{needed}, the mean reserve needed; and \code{after}, the share of the first year's
#'   claims that is paid after its last development year. The chain ladders,
#'   Bornhuetter-Ferguson and Cape Cod have no tail factor here, so those of paid claims leave
#'   that share out of every year: with many years, or claims settled fast, it is next to nothing.
#' @seealso \code{\link{simulate_claim_histories}}, \code{\link{backtest_development}}.
#' @export
#' @examples
#' # claims settled twice as fast from 2023: the chain ladder of payments is misled
#' compare_reserving_methods(20, years = 8, claims = 200, seed = 1,
#'                           settlement_speed = c(1, 1, 1, 1, 1, 1, 1, 2))$summary
compare_reserving_methods <- function(n = 100, ..., methods = c("chain ladder paid", "chain ladder incurred", "bornhuetter-ferguson", "cape cod",
                                                               "payments per claim", "average cost"), seed = NULL, progress = NULL,
                                      parallel = "auto", workers = NULL) {
  methods <- match.arg(methods, several.ok = TRUE)
  check_whole(n, "n")
  netsimr_check_parallel(parallel, workers)
  given <- list(...)
  defaults <- lapply(formals(simulate_claim_histories), eval)
  if (length(given) && (is.null(names(given)) || !all(names(given) %in% setdiff(names(defaults), "seed")))) {
    stop("Give the arguments of simulate_claim_histories() by their names.", call. = FALSE)
  }
  defaults[names(given)] <- given
  s <- do.call(claim_history_settings, defaults[setdiff(names(defaults), "seed")])
  # a stream of random numbers for each portfolio, so that it is the same wherever it is simulated
  # (without a seed one is drawn, so that set.seed() before the call gives the same run)
  if (is.null(seed)) seed <- sample.int(.Machine$integer.max, 1L) else check_seed(seed)
  netsimr_local_seed(seed, kind = "L'Ecuyer-CMRG")
  streams <- netsimr_random_streams(n)
  # the inflation between the average costs of one calendar year and the next, up to the last year
  # and after it: half of it is of the first year's rate, and half of the second's
  rate <- s$inflation[pmin(seq_len(3 * s$years), length(s$inflation))]
  level <- cumprod(c(1, 1 + rate[-length(rate)])) * ifelse(abs(rate) < 1e-8, 1, rate / log1p(rate))
  steps <- level[-1] / level[-length(level)] - 1
  past <- steps[seq_len(s$years - 1)]
  future <- steps[-seq_len(s$years - 1)]
  # (enough chunks to share out, and to time one of)
  chunks <- split(streams, (seq_len(n) - 1) %/% ceiling(n / 24))
  one_chunk <- reserving_methods_chunk(chunks, s, claim_history_premium(s), methods, past, future)
  done <- netsimr_run_chunks(length(chunks), one_chunk, parallel, workers, first = 1:2, progress = progress,
                             bytes = list(sent = 0, memory = 1.5e8 + sum(s$claims) * (300 + 150 * s$payments)))
  out <- do.call(rbind, done)
  needed <- out[, 1]
  rows <- lapply(methods, function(method) {
    ok <- is.finite(out[, method])
    error <- out[ok, method] - needed[ok]
    base <- mean(needed[ok])
    if (!isTRUE(base > 0)) base <- NA_real_
    data.frame(method = method, reserve = mean(out[ok, method]), bias = mean(error) / base, error = sqrt(mean(error^2)) / base,
               too_low = mean(error < 0), failed = sum(!ok), stringsAsFactors = FALSE)
  })
  structure(list(summary = do.call(rbind, rows), needed = mean(needed), after = claim_history_after(s), reserves = as.data.frame(out, check.names = FALSE), n = n, settings = s),
            class = "netsimr_method_comparison")
}

# What to say of a comparison whose claims are still paid after the last development year, NULL when next to none are
method_comparison_after <- function(x) {
  if (isTRUE(x$after >= 0.002)) {
    paste0("Of the first year's claims, ", netsimr_percent(x$after), " is paid after its last development year. The methods of paid claims have no tail factor here ",
           "and leave that out, but the reserve needed has it: a part of their being too low is this. In a real reserve, use a tail factor.")
  }
}

# A function of the number of a chunk of portfolios, each given by its stream of random numbers, that simulates them
# and gives a row for each: the reserve needed, and each method's. (Made on its own, as netsimr_run_chunks() asks.)
reserving_methods_chunk <- function(chunks, s, premium, methods, past, future) {
  # (a promise would take the environment it comes from with it)
  for (x in list(chunks, s, premium, methods, past, future)) force(x)
  reserve <- function(method, t) {
    b <- t$by_origin
    paid <- sum(b$paid)
    switch(method,
           `chain ladder paid` = chain_ladder(t$paid)$total[["ultimate"]] - paid,
           `chain ladder incurred` = chain_ladder(t$incurred)$total[["ultimate"]] - paid,
           `bornhuetter-ferguson` = sum(bornhuetter_ferguson(t$paid, b$premium, s$loss_ratio)$by_origin$ultimate) - paid,
           `cape cod` = sum(cape_cod(t$paid, b$premium)$by_origin$ultimate) - paid,
           average_cost_reserve(t$counts, t$paid, method, past = past, future = future)$total[["ibnr"]])
  }
  function(i) {
    out <- matrix(NA_real_, length(chunks[[i]]), length(methods) + 1, dimnames = list(NULL, c("needed", methods)))
    for (j in seq_along(chunks[[i]])) {
      assign(".Random.seed", chunks[[i]][[j]], envir = globalenv())
      t <- claim_history_triangles(claim_history_draw(s), s, premium)
      out[j, 1] <- sum(t$by_origin$ultimate - t$by_origin$paid)
      for (method in methods) out[j, method] <- suppressWarnings(tryCatch(reserve(method, t), error = function(e) NA_real_))
      # (what the sums of a fully paid portfolio leave is rounding, not a reserve)
      out[j, which(abs(out[j, ]) < 1e-9 * sum(t$by_origin$ultimate))] <- 0
    }
    out
  }
}

#' @export
#' @keywords internal
print.netsimr_method_comparison <- function(x, ...) {
  s <- x$summary
  cat(x$n, "simulated portfolios; the mean reserve needed is", print_amount(x$needed), "\n\n")
  print(data.frame(Method = s$method, Reserve = print_amount(s$reserve), Bias = netsimr_percent(s$bias), Error = netsimr_percent(s$error),
                   `Too low` = netsimr_percent(s$too_low), check.names = FALSE), row.names = FALSE)
  if (!is.null(method_comparison_after(x))) cat("\n", paste0(strwrap(method_comparison_after(x), 80), collapse = "\n"), "\n", sep = "")
  invisible(x)
}
