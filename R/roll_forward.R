# The roll-forward from one valuation to the next: the claims development expected by the
# previous valuation against the actual, and the change in the ultimates and the IBNR split
# into what the claims did and what was chosen differently.

# The methods of the selected ultimates, one for all origins or one for each, checked, with
# the premiums and a priori loss ratios of each origin (NA where there is none).
reserving_check_methods <- function(method, premium, loss_ratio, m) {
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
  list(method = method, premium = premium, loss_ratio = loss_ratio)
}

# The ultimate of each origin of a chain ladder by its method (the premiums, loss ratios and
# methods of the origins in the chain ladder's order).
reserving_selected_ultimates <- function(cl, method, premium, loss_ratio, decay = 1) {
  out <- cl$by_origin$ultimate
  claims <- cl$by_origin$latest
  developed <- unname(1 / cl$cdf[cl$latest_period])
  bf <- method %in% c("bornhuetter-ferguson", "benktander")
  if (any(bf)) {
    ultimate <- claims + (1 - developed) * premium * loss_ratio
    ultimate <- ifelse(method == "benktander", claims + (1 - developed) * ultimate, ultimate)
    out[bf] <- ultimate[bf]
  }
  cc <- method == "cape cod"
  if (any(cc)) out[cc] <- cape_cod(cl, premium, decay = decay)$by_origin$ultimate[cc]
  out
}

#' A reserving valuation
#'
#' @description Records a valuation of a claims triangle: the ultimate selected for each
#'   origin, the development factors and the choices behind them, so that the next
#'   valuation can be compared with it by \code{\link{roll_forward}}.
#' @param triangle A triangle of cumulative claims, as for \code{\link{chain_ladder}}.
#' @param method The method of the selected ultimates, one for all origins or one for
#'   each: \code{"chain ladder"} (the default), \code{"bornhuetter-ferguson"},
#'   \code{"benktander"} or \code{"cape cod"}.
#' @param premium,loss_ratio The premium and the a priori loss ratio of each origin (one
#'   loss ratio for all will do), for the methods that need them.
#' @param decay The decay of the \code{\link{cape_cod}} method.
#' @param ... Arguments of \code{\link{chain_ladder}}, such as \code{average},
#'   \code{periods}, \code{exclude}, \code{factors} and \code{tail}.
#' @return An object of class \code{netsimr_valuation}, a list with \code{by_origin}, a
#'   data frame with each origin's number of development periods, claims, ultimate, IBNR,
#'   method, premium and a priori loss ratio; \code{total}, the claims, ultimate and IBNR
#'   of all origins; \code{factors} and \code{tail}, the development factors selected;
#'   \code{chain_ladder}, the \code{\link{chain_ladder}} they come from; and the choices
#'   made, which \code{roll_forward()} applies to the next triangle.
#' @seealso \code{\link{roll_forward}}
#' @export
#' @examples
#' reserving_valuation(raa_triangle, tail = 1.01)
reserving_valuation <- function(triangle, method = "chain ladder", premium = NULL, loss_ratio = NULL, decay = 1, ...) {
  arguments <- list(...)
  cl <- do.call(chain_ladder, c(list(triangle), arguments))
  m <- nrow(cl$triangle)
  known <- reserving_check_methods(method, premium, loss_ratio, m)
  per_origin <- function(x) if (is.null(x)) rep(NA_real_, m) else rep_len(as.numeric(x), m)
  if (!is.null(premium) && length(premium) != m) stop("premium must have a value for each origin.", call. = FALSE)
  if (!is.null(loss_ratio) && !(length(loss_ratio) %in% c(1, m))) {
    stop("loss_ratio must be one a priori loss ratio, or one for each origin.", call. = FALSE)
  }
  excluded <- arguments[["exclude"]]
  if (!is.null(excluded)) excluded <- matrix(excluded %in% TRUE, nrow(excluded), dimnames = dimnames(cl$link_ratios))
  choices <- list(
    average = cl$average, periods = arguments[["periods"]], excluded = rsv_exclusion_labels(excluded),
    tail = or_default(arguments[["tail"]], 1), tail_from = or_default(arguments[["tail_from"]], 1),
    tail_periods = or_default(arguments[["tail_periods"]], 100), sigma = or_default(arguments[["sigma"]], "log-linear")[1],
    factors = {
      entered <- reserving_entered_factors(arguments[["factors"]], names(cl$factors))
      if (!all(is.na(entered))) entered[!is.na(entered)]
    }
  )
  n <- length(cl$factors)
  reserving_new_valuation(
    origin = rownames(cl$triangle), age = cl$latest_period, latest = cl$by_origin$latest,
    ultimate = reserving_selected_ultimates(cl, known$method, known$premium, known$loss_ratio, decay),
    method = known$method, premium = per_origin(premium), loss_ratio = per_origin(loss_ratio), decay = decay,
    periods = colnames(cl$triangle), factors = cl$factors, tail = cl$tail, later = reserving_later_factors(cl),
    sigma = unname(cl$sigma[seq_len(n)]), factor_se = unname(cl$factor_se[seq_len(n)]),
    choices = choices, chain_ladder = cl
  )
}

# A valuation from its parts, which are a chain ladder's or a settings file's: `later` are the
# factors its tail is made of, period by period, `sigma` and `factor_se` Mack's of each factor.
reserving_new_valuation <- function(origin, age, latest, ultimate, method, premium, loss_ratio, decay, periods, factors, tail,
                                    later, sigma, factor_se, choices, chain_ladder = NULL) {
  structure(list(
    by_origin = data.frame(origin = origin, periods = as.integer(age), latest = latest, ultimate = ultimate, ibnr = ultimate - latest,
                           method = method, premium = premium, loss_ratio = loss_ratio, stringsAsFactors = FALSE, row.names = NULL),
    total = c(latest = sum(latest), ultimate = sum(ultimate), ibnr = sum(ultimate - latest)),
    factors = factors, tail = tail, later = later, sigma = sigma, factor_se = factor_se, decay = decay, periods = periods,
    choices = choices, chain_ladder = chain_ladder
  ), class = "netsimr_valuation")
}

# The development factors of the periods after a chain ladder's last, which its tail stands
# for: those of its tail curve, or for a tail entered, the tail spread as an exponential curve
# fitted to the factors decays. NULL without a tail, or when no curve can be fitted.
reserving_later_factors <- function(cl, periods = 40) {
  if (cl$tail == 1) return(NULL)
  n <- length(cl$factors)
  curve <- cl$tail_curve
  if (!is.null(curve)) return(curve$fitted(n + seq_len(min(periods, curve$periods))))
  curve <- tryCatch(reserving_tail_curve(cl$factors, "exponential"), error = function(e) NULL)
  if (is.null(curve) || curve$stopped) return(NULL)
  steps <- log(curve$fitted(n + seq_len(curve$periods)))
  cl$tail^(steps[seq_len(min(periods, length(steps)))] / sum(steps))
}

# The shares of a tail paid in each period after the triangle's last, which sum to 1: as its curve
# falls (reserving_later_factors()), or, with `payments`, evenly over that number of periods or in the
# shares given. All in the next period for a chain ladder whose tail has no curve, or none (NULL).
# Those of a curve have the attribute "curve" for reserving_inflate(): "falling" when it is followed only
# while the payments fall (the default), "always" with `payments` "curve". Such shares can be given again
# as `payments`. `name` is the argument that errors are about.
reserving_tail_shares <- function(cl, payments = NULL, name = "tail_payments") {
  always <- identical(payments, "curve")
  if (!is.null(payments) && !always) {
    ok <- is.numeric(payments) && length(payments) > 0 && all(is.finite(payments))
    if (ok && length(payments) == 1 && payments >= 1 && payments == round(payments)) return(rep(1 / payments, payments))
    if (ok && length(payments) > 1 && all(payments >= 0) && abs(sum(payments) - 1) < 1e-6) return(payments / sum(payments))
    stop(name, " must be a whole number of at least 1, the shares of the tail paid in each period, which sum to 1, or \"curve\".", call. = FALSE)
  }
  later <- if (!is.null(cl)) reserving_later_factors(cl, Inf)
  if (is.null(later)) return(1)
  developed <- cumprod(later)
  end <- length(developed)
  if (developed[end] == 1) return(1)
  shares <- diff(c(1, developed)) / (developed[end] - 1)
  # (the last ten-thousandth of the tail is paid with the period before it)
  kept <- max(1, sum(rev(cumsum(rev(shares))) > 1e-4))
  structure(c(shares[seq_len(kept - 1)], sum(shares[kept:end])), curve = if (always) "always" else "falling")
}

#' @rdname reserving_valuation
#' @param x The result of \code{reserving_valuation()}.
#' @export
print.netsimr_valuation <- function(x, ...) {
  cat("Reserving valuation:", nrow(x$by_origin), "origins,", x$by_origin$origin[1], "to", x$by_origin$origin[nrow(x$by_origin)], "\n\n")
  b <- x$by_origin
  shown <- data.frame(origin = c(b$origin, "Total"), latest = print_amount(c(b$latest, x$total[["latest"]])),
                      ultimate = print_amount(c(b$ultimate, x$total[["ultimate"]])), ibnr = print_amount(c(b$ibnr, x$total[["ibnr"]])),
                      method = c(b$method, ""), stringsAsFactors = FALSE)
  print(shown, row.names = FALSE, right = TRUE)
  invisible(x)
}

# The triangle as it stood `h` development periods before its latest claims, whatever the
# length of an origin against a development period (years developed by quarter): the origins
# still developing are the same number of periods apart.
reserving_cut_periods <- function(C, h) {
  latest <- unname(rowSums(!is.na(C)))
  calendar <- reserving_calendar(latest, ncol(C))
  short <- which(calendar$reached < calendar$newest & latest < ncol(C))
  if (length(short)) {
    stop("The triangle cannot be taken back to an earlier date: origin ", rownames(C)[short[1]],
         " stops before the latest claims of the others.", call. = FALSE)
  }
  kept <- calendar$cell <= calendar$newest - h & !is.na(C)
  if (sum(rowSums(kept) > 0) < 2 || sum(colSums(kept) > 0) < 2) {
    stop("The triangle is too small to take back ", h, " period", if (h > 1) "s", ".", call. = FALSE)
  }
  reserving_cut_triangle(C, h)
}

# The valuation as it would have been `h` periods before `current`, by the same choices, with
# the development beyond the earlier triangle's last period taken from the current factors.
reserving_rebuilt_valuation <- function(current, h) {
  if (!is.numeric(h) || length(h) != 1 || !is.finite(h) || h < 1 || h != round(h)) {
    stop("previous must be a reserving_valuation(), or a whole number of periods to go back.", call. = FALSE)
  }
  cl <- current$chain_ladder
  if (is.null(cl)) stop("current must have its triangle: make it with reserving_valuation().", call. = FALSE)
  X <- reserving_cut_periods(cl$triangle, h)
  rows <- match(rownames(X), current$by_origin$origin)
  n <- ncol(X)
  choices <- current$choices
  b <- current$by_origin[rows, ]
  arguments <- reserving_choice_arguments(choices, reserving_link_ratios(X))
  arguments$tail <- unname(cl$cdf[n])
  v <- suppressWarnings(do.call(reserving_valuation, c(
    list(X, method = b$method, premium = b$premium, loss_ratio = b$loss_ratio, decay = current$decay), arguments)))
  v$later <- c(unname(cl$factors[seq_along(cl$factors) >= n]), current$later)
  v$choices <- choices
  v
}

# The arguments of chain_ladder() that apply a valuation's choices to a triangle with the link
# ratios `ratios`: the link ratios left out and the factors entered that it has.
reserving_choice_arguments <- function(choices, ratios) {
  factors <- choices$factors[names(choices$factors) %in% colnames(ratios)]
  list(average = choices$average, periods = choices$periods, exclude = rsv_exclusion_matrix(choices$excluded, ratios),
       tail = choices$tail, tail_from = min(choices$tail_from, ncol(ratios)), tail_periods = choices$tail_periods, sigma = choices$sigma,
       factors = if (length(factors)) factors)
}

#' Roll a reserving valuation forward
#'
#' @description Compares a valuation with the one before it: how the claims developed
#'   since then against what the previous valuation expected, and how much of the change
#'   in the ultimates and the IBNR comes from the claims and how much from other choices.
#'
#' @details The previous valuation expected an origin with IBNR \eqn{R} and a share
#'   \eqn{p_0} of its ultimate developed to develop by \eqn{R (p_1 - p_0) / (1 - p_0)} up
#'   to its age now, where \eqn{p_1} is the share developed at that age by the previous
#'   factors. For the chain ladder that is the claims times the factors less 1, as in
#'   \code{\link{actual_vs_expected}}, which estimates the factors again; here they are the
#'   ones selected at the time, whatever the method. The standard error is Mack's, of the
#'   chain ladder's development over the periods since (process and parameter error), and
#'   \code{z} the difference over it: beyond about 2 either way is worth a look. An origin
#'   that went past the previous triangle's last period develops by the previous tail: along
#'   its curve or, for a tail entered, as an exponential curve of the factors decays. It
#'   has no standard error, and is left out of the total's.
#'
#'   The change in the ultimates is then split by moving from the previous valuation to
#'   this one a step at a time, on the claims as they are now:
#'   \enumerate{
#'     \item actual less expected development: the previous factors, methods, premiums and
#'       loss ratios, with the new claims;
#'     \item factors updated with the new claims: the previous choices (the average, the
#'       periods, the link ratios left out, the factors entered and the tail) made again on
#'       the new triangle;
#'     \item changed factors and tail: this valuation's choices of them;
#'     \item changed premiums and loss ratios, and the Cape Cod decay;
#'     \item changed methods.
#'   }
#'   The steps add up to the change exactly, but the split depends on their order. When the
#'   claims develop just as expected, the first step is zero for the chain ladder and
#'   Bornhuetter-Ferguson; Benktander and Cape Cod also move as they give the claims more
#'   weight. If the previous choices cannot be applied to the new triangle, steps 2 and 3
#'   are one. Origins that are new, or no longer in the triangle, have lines of their own.
#' @param current This valuation, a \code{\link{reserving_valuation}}.
#' @param previous The previous valuation, a \code{reserving_valuation()} of the triangle as
#'   it stood then, or a number of development periods to go back (1 by default). With a
#'   number the previous valuation is rebuilt from the current triangle and choices: what
#'   they would have given, not what was estimated at the time.
#' @return An object of class \code{netsimr_roll_forward}, a list with:
#'   \item{walk}{a data frame of the steps from the previous valuation to this one, with the
#'     claims, the IBNR and the ultimate of each, which add up down and across;}
#'   \item{by_origin}{each origin's previous and current figures, its expected and actual
#'     development, their difference and ratio, its standard error and \code{z}, and the
#'     steps of the change in its ultimate (\code{experience}, \code{updated_factors},
#'     \code{changed_factors}, \code{changed_premiums}, \code{changed_methods});}
#'   \item{total}{the same for the origins of both valuations;}
#'   \item{previous, current}{the two valuations;}
#'   \item{rebuilt}{whether the previous valuation was rebuilt;}
#'   \item{notes}{messages, such as on claims restated since.}
#' @seealso \code{\link{reserving_valuation}}, \code{\link{actual_vs_expected}},
#'   \code{\link{claims_development}}
#' @export
#' @examples
#' # the RAA triangle a year ago, valued with a tail, and now, with the latest 5 years' factors
#' a_year_ago <- raa_triangle[1:9, 1:9]
#' a_year_ago[row(a_year_ago) + col(a_year_ago) > 10] <- NA
#' then <- reserving_valuation(a_year_ago, tail = 1.01)
#' now <- reserving_valuation(raa_triangle, tail = 1.01, periods = 5)
#' rolled <- roll_forward(now, then)
#' rolled
#' rolled$by_origin[, c("origin", "expected", "actual", "z", "change")]
#'
#' # without a record of the previous valuation
#' roll_forward(now, previous = 1)$walk
roll_forward <- function(current, previous = 1) {
  if (!inherits(current, "netsimr_valuation") || is.null(current$chain_ladder)) {
    stop("current must be a reserving_valuation().", call. = FALSE)
  }
  rebuilt <- !inherits(previous, "netsimr_valuation")
  if (rebuilt) previous <- reserving_rebuilt_valuation(current, previous)
  problem <- reserving_roll_problem(previous, current)
  if (!is.null(problem)) stop(problem, call. = FALSE)

  old <- previous$by_origin
  new <- current$by_origin
  cl <- current$chain_ladder
  C <- cl$triangle
  both <- old$origin[old$origin %in% new$origin]
  before <- match(both, old$origin)
  now <- match(both, new$origin)
  added <- setdiff(seq_len(nrow(new)), now)
  dropped <- setdiff(seq_len(nrow(old)), before)
  notes <- character()

  # the previous factors for every period of the new triangle: those past the previous
  # triangle's last take their part of its tail
  n0 <- length(previous$periods)
  factors <- cl$factors
  factors[seq_len(n0 - 1)] <- previous$factors
  past <- seq_along(factors)[seq_along(factors) >= n0]
  spread <- c(previous$later, rep(NA_real_, length(past)))[seq_along(past)]
  factors[past] <- ifelse(is.finite(spread), spread, 1)
  tail <- previous$tail / prod(factors[past])
  if (length(past) && previous$tail != 1 && !all(is.finite(spread))) {
    notes <- c(notes, "The previous tail could not be spread over the periods after its triangle's last, so no development was expected in them.")
  }
  # (its averages are not used: every factor is given)
  as_then <- suppressWarnings(chain_ladder(C, factors = factors, tail = tail))
  developed <- unname(1 / as_then$cdf)

  # the expected development of each origin, and its standard error by Mack's formulas
  from <- old$periods[before]
  to <- new$periods[now]
  claims <- old$latest[before]
  open <- 1 - developed[from]
  expected <- ifelse(abs(open) > 1e-12, old$ibnr[before] * (developed[to] - developed[from]) / open, 0)
  actual <- new$latest[now] - claims
  alpha <- c(volume = 1, simple = 0, regression = 2)[[previous$choices$average]]
  process <- rep(0, length(both))
  # (how much each origin's development moves with each factor)
  slope <- matrix(0, length(both), max(n0 - 1, 1))
  f <- unname(factors)
  for (i in seq_along(both)) {
    if (to[i] > n0) {
      process[i] <- NA_real_
      next
    }
    ages <- seq_len(n0 - 1)
    ages <- ages[ages >= from[i] & ages < to[i]]
    at <- claims[i]
    for (k in ages) {
      process[i] <- process[i] * f[k]^2 + previous$sigma[k]^2 * abs(at)^(2 - alpha)
      at <- at * f[k]
    }
    slope[i, ages] <- at / f[ages]
  }
  parameter_se <- previous$factor_se
  parameter_se[!is.finite(parameter_se)] <- 0
  se <- sqrt(process + as.vector(slope^2 %*% parameter_se^2))
  counted <- is.finite(se) & se > 0
  difference <- actual - expected

  # the ultimates a step at a time, each on the new claims: `values` are the premiums, loss
  # ratios and methods of the previous valuation, with this one's for the new origins
  carried <- function(name) {
    x <- new[[name]]
    x[now] <- old[[name]][before]
    x
  }
  premium <- carried("premium")
  loss_ratio <- carried("loss_ratio")
  method <- carried("method")
  if (any(method == "cape cod")) {
    without <- !(is.finite(premium) & premium > 0)
    if (any(without)) {
      stop("The previous valuation used the Cape Cod method, which needs every origin's premium: ",
           paste(new$origin[without], collapse = ", "), if (sum(without) > 1) " have none." else " has none.", call. = FALSE)
    }
  }
  ultimates <- function(cl, premium, loss_ratio, method, decay) reserving_selected_ultimates(cl, method, premium, loss_ratio, decay)
  experience <- ultimates(as_then, premium, loss_ratio, method, previous$decay)
  updated <- tryCatch(
    suppressWarnings(do.call(chain_ladder, c(list(C), reserving_choice_arguments(previous$choices, cl$link_ratios)))),
    error = function(e) e)
  one_step <- inherits(updated, "error")
  if (one_step) {
    notes <- c(notes, paste0("The previous choices of factors cannot be applied to the new triangle, so the factors updated and ",
                             "changed are one step. ", conditionMessage(updated)))
  }
  refitted <- if (one_step) experience else ultimates(updated, premium, loss_ratio, method, previous$decay)
  chosen <- ultimates(cl, premium, loss_ratio, method, previous$decay)
  # (a premium or loss ratio this valuation no longer needs, and has not, stays as it was)
  premiums <- ultimates(cl, ifelse(is.finite(new$premium), new$premium, premium),
                        ifelse(is.finite(new$loss_ratio), new$loss_ratio, loss_ratio), method, current$decay)

  steps <- cbind(experience = experience[now] - old$ultimate[before], updated_factors = (refitted - experience)[now],
                 changed_factors = (chosen - refitted)[now], changed_premiums = (premiums - chosen)[now],
                 changed_methods = new$ultimate[now] - premiums[now])
  # rounding of the arithmetic is no change
  steps[abs(steps) < 1e-9 * pmax(1, abs(old$ultimate[before]))] <- 0
  if (one_step) steps[, "updated_factors"] <- NA_real_
  if (any(!is.finite(steps[, setdiff(colnames(steps), if (one_step) "updated_factors")]))) {
    stop("An ultimate between the two valuations cannot be found: check the premiums and loss ratios of each origin.", call. = FALSE)
  }

  # claims restated since: the new triangle's claims at the previous age against the previous
  restated <- C[cbind(now, from)] - claims
  moved <- abs(restated) > 1e-6 * pmax(1, abs(claims))
  if (any(moved)) {
    notes <- c(notes, paste0("The new triangle's claims at the previous valuation are not those recorded then for ",
                             paste(both[moved], collapse = ", "), " (", formatC(sum(restated[moved]), format = "f", digits = 0, big.mark = ",", flag = "+"),
                             " in all): the difference is in the actual development."))
  }

  by_origin <- data.frame(origin = new$origin, stringsAsFactors = FALSE)
  put <- function(x) {
    out <- rep(NA_real_, nrow(new))
    out[now] <- x
    out
  }
  figures <- list(
    previous_periods = from, periods = to, previous_latest = claims, previous_ibnr = old$ibnr[before], previous_ultimate = old$ultimate[before],
    expected = expected, actual = actual, difference = difference,
    actual_to_expected = ifelse(abs(expected) > 1e-9 * pmax(1, abs(claims)), actual / expected, NA_real_),
    se = ifelse(counted, se, NA_real_), z = ifelse(counted, difference / se, NA_real_)
  )
  for (name in names(figures)) by_origin[[name]] <- put(figures[[name]])
  for (name in colnames(steps)) by_origin[[name]] <- put(steps[, name])
  by_origin$latest <- new$latest
  by_origin$ibnr <- new$ibnr
  by_origin$ultimate <- new$ultimate
  by_origin$periods <- new$periods
  by_origin$change <- put(new$ultimate[now] - old$ultimate[before])
  by_origin$change_ratio <- by_origin$change / by_origin$previous_ultimate

  sums <- vapply(by_origin[now, c("previous_latest", "previous_ibnr", "previous_ultimate", "expected", "actual", "difference",
                                  colnames(steps), "latest", "ibnr", "ultimate", "change")], sum, numeric(1))
  total_se <- if (any(counted)) sqrt(sum(process[counted]) + sum(colSums(slope[counted, , drop = FALSE])^2 * parameter_se^2)) else NA_real_
  total <- c(sums, actual_to_expected = if (sums[["expected"]] != 0) sums[["actual"]] / sums[["expected"]] else NA_real_,
             se = total_se, z = if (any(counted)) sum(difference[counted]) / total_se else NA_real_,
             change_ratio = sums[["change"]] / sums[["previous_ultimate"]])

  # the walk: claims + IBNR = ultimate on every line, and the lines add up to this valuation
  line <- function(item, claims, ultimate) data.frame(item = item, claims = claims, ibnr = ultimate - claims, ultimate = ultimate,
                                                      stringsAsFactors = FALSE)
  walk <- rbind(
    line("Previous valuation", previous$total[["latest"]], previous$total[["ultimate"]]),
    if (length(dropped)) line("Origins no longer in the triangle", -sum(old$latest[dropped]), -sum(old$ultimate[dropped])),
    line("Expected development", sums[["expected"]], 0),
    line("Actual less expected development", sums[["difference"]], sums[["experience"]]),
    if (one_step) line("Factors updated and changed", 0, sums[["changed_factors"]]) else rbind(
      line("Factors updated with the new claims", 0, sums[["updated_factors"]]),
      line("Changed factors and tail", 0, sums[["changed_factors"]])),
    line("Changed premiums and loss ratios", 0, sums[["changed_premiums"]]),
    line("Changed methods", 0, sums[["changed_methods"]]),
    if (length(added)) line("New origins", sum(new$latest[added]), sum(new$ultimate[added])),
    line("This valuation", current$total[["latest"]], current$total[["ultimate"]])
  )
  if (length(dropped)) {
    notes <- c(notes, paste0("No longer in the triangle: ", paste(old$origin[dropped], collapse = ", "), "."))
  }
  structure(list(walk = walk, by_origin = by_origin, total = total, previous = previous, current = current, rebuilt = rebuilt,
                 new_origins = new$origin[added], notes = notes),
            class = "netsimr_roll_forward")
}

# Why a valuation cannot be the previous one of `current`, or NULL when it can: it must have an
# ultimate for every origin, the same development periods and earlier claims of the same origins.
reserving_roll_problem <- function(previous, current) {
  old <- previous$by_origin
  new <- current$by_origin
  for (v in list(list(old, "previous"), list(new, "current"))) {
    missing <- !is.finite(v[[1]]$ultimate)
    if (any(missing)) return(paste0("The ", v[[2]], " valuation has no ultimate for ", paste(v[[1]]$origin[missing], collapse = ", "), "."))
  }
  at <- match(old$origin, new$origin)
  if (all(is.na(at))) {
    return(paste0("The two valuations have no origin in common: the previous one's are ", old$origin[1], " to ", old$origin[nrow(old)],
                  ", this one's ", new$origin[1], " to ", new$origin[nrow(new)], "."))
  }
  n0 <- length(previous$periods)
  if (n0 > length(current$periods)) return("The previous valuation has more development periods than this one.")
  if (!identical(as.character(previous$periods), as.character(current$periods[seq_len(n0)]))) {
    return(paste0("The two valuations have different development periods: the previous one's are ", paste(utils::head(previous$periods, 3), collapse = ", "),
                  ", ..., this one's ", paste(utils::head(current$periods, 3), collapse = ", "), ", ..."))
  }
  known <- !is.na(at)
  since <- new$periods[at[known]] - old$periods[known]
  if (any(since < 0)) {
    return(paste0("The previous valuation is of later claims than this one: ", old$origin[known][since < 0][1], " had ",
                  old$periods[known][since < 0][1], " development periods, and has ", new$periods[at[known]][since < 0][1], " now."))
  }
  if (all(since == 0)) {
    return("The two valuations reach the same development period for every origin: they are of the same date, or less than a development period apart.")
  }
  NULL
}

#' @rdname roll_forward
#' @param x The result of \code{roll_forward()}.
#' @param ... Not used.
#' @export
print.netsimr_roll_forward <- function(x, ...) {
  cat("Roll-forward from the previous valuation", if (x$rebuilt) " (rebuilt from this triangle and its choices)", "\n\n", sep = "")
  shown <- x$walk
  shown[-1] <- lapply(shown[-1], function(v) formatC(round(v) + 0, format = "f", digits = 0, big.mark = ","))
  shown$item <- format(shown$item)
  names(shown) <- c("", "Claims", "IBNR", "Ultimate")
  print(shown, row.names = FALSE, right = TRUE)
  t <- x$total
  cat("\nActual to expected development: ", formatC(100 * t[["actual_to_expected"]], format = "f", digits = 1), "%",
      if (is.finite(t[["z"]])) paste0(", ", formatC(t[["z"]], format = "f", digits = 2), " standard errors from the expected"), "\n", sep = "")
  if (length(x$notes)) cat("\n", paste(x$notes, collapse = "\n"), "\n", sep = "")
  invisible(x)
}
