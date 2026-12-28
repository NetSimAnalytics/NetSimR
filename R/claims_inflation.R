##############
#Claims inflation: the trends of frequency and severity, and the cost of claims to come
##############

# One number of at least `least`, or a clear error.
inflation_number <- function(x, name, least = -Inf, above = FALSE) {
  if (!is.numeric(x) || length(x) != 1 || !is.finite(x) || x < least || (above && x <= least)) {
    stop(name, " must be one number", if (is.finite(least)) paste0(if (above) " above " else " of at least ", least), ".", call. = FALSE)
  }
  as.numeric(x)
}

# The claims of a listing as numbers: `index` their period, counted in periods of `m` months from year 0,
# `amount` and `type`, those with no date, no amount or an amount of 0 or less left out and counted in `left_out`.
inflation_claims <- function(claims, m) {
  if (!is.data.frame(claims) || !all(c("date", "amount") %in% names(claims))) {
    stop("claims must be a data frame with the columns date and amount.", call. = FALSE)
  }
  if (nrow(claims) == 0) stop("claims has no rows.", call. = FALSE)
  date <- claims$date
  if (is.numeric(date)) {
    years <- date[!is.na(date)]
    if (m != 12 || !length(years) || any(years != round(years) | years < 1900 | years > 2200)) {
      stop("The dates of claims are numbers: give dates, such as 2024-03-31, or whole years, such as 2024, with periods of a year.", call. = FALSE)
    }
    index <- as.integer(date)
  } else {
    date <- claims_listing_dates(date, "date")
    index <- claims_period_index(date, m)
  }
  amount <- reserving_numbers(claims$amount, "amount")
  type <- if (is.null(claims$type)) rep("All claims", nrow(claims)) else trimws(as.character(claims$type))
  type[is.na(type) | !nzchar(type)] <- "(no type)"
  undated <- is.na(index)
  blank <- !undated & !is.finite(amount)
  nil <- !undated & !blank & amount <= 0
  keep <- !undated & !blank & !nil
  if (!any(keep)) stop("No claim has a date and an amount above 0.", call. = FALSE)
  list(index = index[keep], amount = amount[keep], type = type[keep], latest = if (inherits(date, "Date")) max(date[keep]),
       left_out = c(`without a date` = sum(undated), `without an amount` = sum(blank), `of 0 or less` = sum(nil)))
}

# The number of a period, counted from year 0, from its label: 2024, 2024 H1 or 2024 Q1. NA for another text.
inflation_label_index <- function(label, period) {
  label <- toupper(trimws(as.character(label)))
  a_year <- inflation_periods_a_year(period)
  form <- c(year = "^([0-9]{4})()$", half = "^([0-9]{4}) *H([12])$", quarter = "^([0-9]{4}) *Q([1-4])$")[[period]]
  known <- grepl(form, label)
  out <- rep(NA_integer_, length(label))
  part <- function(i) as.integer(sub(form, paste0("\\", i), label[known]))
  out[known] <- part(1) * a_year + if (a_year > 1) part(2) - 1L else 0L
  out
}

# The first and the last period of an analysis: those of the claims, or those of `span`, which may have periods without claims
# before and after them.
inflation_span <- function(index, span, period) {
  claims <- range(index)
  if (is.null(span)) return(claims)
  if (length(span) != 2) stop("span must be the first and the last period, such as c(\"2016\", \"2025\").", call. = FALSE)
  given <- inflation_label_index(span, period)
  bad <- which(is.na(given) & !is.na(span))
  if (length(bad)) stop("The period ", span[bad[1]], " is not written as the others are: ", claims_period_labels(claims[1], period), ".", call. = FALSE)
  given <- ifelse(is.na(given), claims, given)
  if (given[1] > claims[1]) stop("There are claims before ", span[1], ", the first period given: the first is of ", claims_period_labels(claims[1], period), ".", call. = FALSE)
  if (given[2] < claims[2]) stop("There are claims after ", span[2], ", the last period given: the last is of ", claims_period_labels(claims[2], period), ".", call. = FALSE)
  as.integer(given)
}

# Whether the last period, `index`, has only begun: its `n` claims stop so long before its end, at `latest`, that this would hardly be
# chance if they came evenly over it.
inflation_unfinished <- function(index, latest, n, m) {
  day <- function(i) as.Date(sprintf("%04d-%02d-01", (i * m) %/% 12, (i * m) %% 12 + 1))
  gone <- (as.numeric(latest - day(index)) + 1) / as.numeric(day(index + 1) - day(index))
  gone < 0.92 && gone^n < 0.01
}

# The columns of `periods` for the labels of the periods: the exposure and the development factors.
inflation_periods <- function(periods, labels) {
  out <- data.frame(exposure = rep(NA_real_, length(labels)), count_factor = 1, amount_factor = 1)
  if (is.null(periods)) return(out)
  if (!is.data.frame(periods) || !"period" %in% names(periods)) {
    stop("periods must be a data frame with the column period, and any of exposure, count_factor and amount_factor.", call. = FALSE)
  }
  given <- trimws(as.character(periods$period))
  if (anyDuplicated(given)) stop("periods has ", given[duplicated(given)][1], " twice.", call. = FALSE)
  at <- match(labels, given)
  if (all(is.na(at))) stop("periods has none of the periods of the claims, which are written ", labels[1], ".", call. = FALSE)
  # (whether there were no claims then, or the listing does not go so far, only the user knows)
  beyond <- given[!given %in% labels & if (is.null(periods$exposure)) FALSE else !is.na(periods$exposure)]
  if (length(beyond)) {
    warning("There are no claims of ", paste(beyond, collapse = ", "), ", which periods has an exposure for, so ", if (length(beyond) == 1) "it is" else "they are",
            " not used. If there were none, give the first and the last period as span: they count in the frequency.", call. = FALSE)
  }
  for (name in intersect(names(out), names(periods))) {
    x <- reserving_numbers(periods[[name]], name)[at]
    bad <- which(!is.na(x) & (!is.finite(x) | x <= 0))
    if (length(bad)) stop("The ", name, " of ", labels[bad[1]], " must be above 0.", call. = FALSE)
    out[[name]] <- if (name == "exposure") x else ifelse(is.na(x), 1, x)
  }
  out
}

# The index of inflation of the types' costs, by the method of Geary and Khamis for prices: `n` the claims and
# `cost` their total cost, by period and type. Each period's index is its cost over what its claims would cost at
# prices that are the same for every period, and a type's price is its average cost in all periods, each at its
# index. Unlike a chain of the changes from period to period, it does not drift when there are few claims.
# Returns the `index`, 1 in the last period, and the `mix`, the average of the prices over the period's claims.
inflation_index <- function(n, cost, labels) {
  # (types that share no period with the others have no price in common with them)
  group <- seq_len(nrow(n))
  repeat {
    before <- group
    for (k in seq_len(ncol(n))) {
      with <- group %in% group[n[, k] > 0]
      group[with] <- min(group[with])
    }
    if (identical(before, group)) break
  }
  if (length(unique(group)) > 1) {
    other <- which(group != group[1])[1]
    stop("The types of claim up to ", labels[other - 1], " share no period with those of ", labels[other], ": give the types the same names in every period.", call. = FALSE)
  }
  # the shares of the periods in each type's claims, and of the types in each period's cost
  price <- colSums(cost) / colSums(n)
  for (step in seq_len(5000)) {
    index <- rowSums(cost) / as.numeric(n %*% price)
    index <- index / index[length(index)]
    new <- colSums(cost / index) / colSums(n)
    done <- max(abs(new / price - 1)) < 1e-12
    price <- new
    if (done) break
  }
  mix <- as.numeric(n %*% price) / rowSums(n)
  list(index = unname(rowSums(cost) / rowSums(n) / mix), mix = mix, price = price)
}

# The change of the average cost between two periods in its parts: `i0`, `i1` their index, `m0`, `m1` the cost of
# their mix at constant prices and `l0`, `l1` the cost above the threshold per claim. They add up to the change.
inflation_step <- function(i0, i1, m0, m1, l0, l1) {
  list(inflation = (i1 - i0) * (m0 + m1) / 2, mix = (m1 - m0) * (i0 + i1) / 2, large = l1 - l0)
}

# The periods in a year.
inflation_periods_a_year <- function(period) c(year = 1L, half = 2L, quarter = 4L)[[period]]

# A trend: the line of log(y) by the time in years, weighted by the claims, with a level for each season of the
# year when there are any. `slope` fixes it. NULL when there are too few periods.
inflation_fit <- function(y, time, weight, season = NULL, slope = NULL) {
  use <- is.finite(y) & y > 0 & weight > 0
  # (a line whose slope is given needs one period for its level)
  if (length(unique(time[use])) < if (is.null(slope)) 2 else 1) return(NULL)
  if (!is.null(season) && (length(unique(season[use])) < 2 || !all(season %in% season[use]) || sum(use) < length(unique(season)) + 3)) season <- NULL
  x <- cbind(level = rep(1, length(time)), if (is.null(slope)) cbind(time = time),
             if (!is.null(season)) stats::model.matrix(~ factor(season))[, -1, drop = FALSE])
  z <- log(y[use]) - if (is.null(slope)) 0 else slope * time[use]
  w <- weight[use] / mean(weight[use])
  root <- sqrt(w)
  q <- qr(x[use, , drop = FALSE] * root)
  if (q$rank < ncol(x)) return(NULL)
  b <- qr.coef(q, z * root)
  df <- sum(use) - ncol(x)
  rss <- sum(w * (z - x[use, , drop = FALSE] %*% b)^2)
  sigma2 <- if (df > 0) rss / df else NA_real_
  unscaled <- chol2inv(qr.R(q))[order(q$pivot), order(q$pivot), drop = FALSE]
  if (is.null(slope)) slope <- b[["time"]]
  list(b = b, slope = slope, fixed = !"time" %in% colnames(x), df = df, sigma2 = sigma2, unscaled = unscaled, weight = mean(weight[use]), n = sum(use),
       se = if ("time" %in% colnames(x)) sqrt(sigma2 * unscaled[2, 2]) else 0, seasons = if (!is.null(season)) levels(factor(season)))
}

# The trend of a frequency: the line of the log of the expected claims by the time in years, with the claims as counts (a
# quasi-Poisson model). A line through the logs of the frequencies, weighted by the claims, would lean to the good or the bad periods, and
# leave out those without claims: with few claims a period, both are too high. `keep` are the periods to use and `exposure`
# the exposure the claims so far are of. As inflation_fit() otherwise.
inflation_count_fit <- function(claims, exposure, time, keep, season = NULL, slope = NULL) {
  use <- keep & is.finite(exposure) & exposure > 0
  some <- use & claims > 0
  if (length(unique(time[some])) < if (is.null(slope)) 2 else 1) return(NULL)
  if (!is.null(season) && (length(unique(season[some])) < 2 || !all(season %in% season[some]) || sum(use) < length(unique(season)) + 3)) season <- NULL
  x <- cbind(level = rep(1, length(time)), if (is.null(slope)) cbind(time = time),
             if (!is.null(season)) stats::model.matrix(~ factor(season))[, -1, drop = FALSE])
  fit <- tryCatch(suppressWarnings(stats::glm.fit(x[use, , drop = FALSE], claims[use], offset = log(exposure[use]) + if (is.null(slope)) 0 else slope * time[use],
                                                  family = stats::quasipoisson(), control = list(epsilon = 1e-12, maxit = 100))), error = function(e) NULL)
  if (is.null(fit) || !fit$converged || fit$rank < ncol(x)) return(NULL)
  b <- fit$coefficients
  mu <- fit$fitted.values
  df <- sum(use) - ncol(x)
  sigma2 <- if (df > 0) sum((claims[use] - mu)^2 / mu) / df else NA_real_
  unscaled <- chol2inv(chol(crossprod(x[use, , drop = FALSE] * sqrt(mu))))
  if (is.null(slope)) slope <- b[["time"]]
  list(b = b, slope = slope, fixed = !"time" %in% colnames(x), df = df, sigma2 = sigma2, unscaled = unscaled, weight = 1, n = sum(use),
       se = if ("time" %in% colnames(x)) sqrt(sigma2 * unscaled[2, 2]) else 0, seasons = if (!is.null(season)) levels(factor(season)))
}
# The same for the `periods` of a claims_inflation(), of which it is asked to `keep` some. The claims so far are of the exposure over the factor
# of those still to be reported.
inflation_frequency_fit <- function(p, time, keep, season = NULL, slope = NULL) {
  inflation_count_fit(p$claims, p$exposure * ifelse(p$claims > 0, p$claims / p$ultimate_claims, 1 / p$count_factor), time, keep, season, slope)
}
# The average of a period's figures over the middle of them, which a line through their logs gives: the average of what the line leaves
# (Duan's smearing estimator), widened for the parameters the line took. 1 when too few periods tell.
inflation_average_over_middle <- function(fit, y, time, weight, season = NULL) {
  use <- is.finite(y) & weight > 0
  if (fit$df <= 0) return(1)
  left <- log(y[use]) - inflation_at(fit, time[use], season[use])$log
  stats::weighted.mean(exp(left * sqrt(fit$n / fit$df)), weight[use])
}
# The periods the trends may use: not those left out, and only the latest `trend_periods`.
inflation_kept <- function(labels, exclude, trend_periods) {
  !labels %in% exclude & seq_along(labels) > length(labels) - or_default(trend_periods, length(labels))
}

# The log of the value of a fit at `time` (and `season`), with the variance of the line and of a period with
# `weight` claims.
inflation_at <- function(fit, time, season = NULL, weight = fit$weight) {
  x <- cbind(rep(1, length(time)), if (!fit$fixed) time,
             if (!is.null(fit$seasons)) outer(as.character(season), fit$seasons[-1], "==") + 0)
  list(log = as.numeric(x %*% fit$b) + if (fit$fixed) fit$slope * time else 0,
       line = fit$sigma2 * rowSums((x %*% fit$unscaled) * x), period = fit$sigma2 * fit$weight / weight)
}

# A fit as a row: the change a year, with its interval.
inflation_row <- function(measure, fit, level) {
  if (is.null(fit)) return(data.frame(measure = measure, trend = NA_real_, lower = NA_real_, upper = NA_real_, periods = 0L, stringsAsFactors = FALSE))
  t <- if (fit$df > 0) stats::qt((1 + level) / 2, fit$df) else NA_real_
  data.frame(measure = measure, trend = expm1(fit$slope), lower = expm1(fit$slope - t * fit$se), upper = expm1(fit$slope + t * fit$se), periods = fit$n, stringsAsFactors = FALSE)
}

#' Claims inflation: what changed the average cost of a claim, and the trends
#'
#' @description Splits the change in the average cost of claims from period to period into inflation, the
#'   mix of the types of claim and the large losses, and measures the trends a year of the frequency, of the
#'   inflation and of the cost of claims, each with its interval. The average cost alone misleads: it rises when
#'   there are fewer small claims, and jumps with one large loss, without any inflation.
#' @param claims A data frame with a row per claim and the columns \code{date} (when it happened: dates, or
#'   whole years with periods of a year), \code{amount} (its cost, such as the incurred amount) and, optional,
#'   \code{type} (the type of claim, such as the peril or the cover). Claims without a date or an amount, and those
#'   of 0 or less, are left out.
#' @param periods A data frame with a row per period, for those there are figures for, and the columns
#'   \code{period} (written as in the results: 2024, 2024 H1 or 2024 Q1) and any of \code{exposure} (such as the
#'   vehicle years, for the frequency), \code{count_factor} (the ultimate number of claims over the number
#'   reported so far) and \code{amount_factor} (the ultimate average cost over that so far). NULL for none.
#' @param period The length of a period: \code{"year"}, \code{"half"} or \code{"quarter"}. With halves and quarters,
#'   the trends allow for the seasons when there are enough periods.
#' @param large_loss An amount: what a claim costs above it is the large losses, at the level of prices of the
#'   latest period. NULL for none.
#' @param threshold_trend The change of \code{large_loss} a year, as a share: about the inflation itself. A
#'   threshold that stays the same as the costs rise moves inflation to the large losses.
#' @param trend_periods The number of the latest periods the trends are measured on; NULL for all.
#' @param exclude The periods the trends leave out, such as a year of lockdowns or an unfinished one.
#' @param level The level of the intervals of the trends.
#' @param span The first and the last period, such as \code{c("2016", "2025")}, when there are periods without claims
#'   before the first claim or after the last one: they count in the frequency, and the periods to come start after the last of them. NULL
#'   for those of the claims.
#' @details The index of inflation is that of Geary and Khamis for prices. Each type of claim has a price, its average cost
#'   below the threshold over all periods, each period at its index; and each period's index is its cost over what
#'   its claims would cost at those prices. It is 1 in the latest period. It does not change with the mix, and,
#'   unlike a chain of the changes from one period to the next, it does not drift when there are few claims.
#'
#'   A period's average cost is its index times the cost of its mix at those prices, and the cost above the
#'   threshold per claim. The change between two periods is the change of each, at the average of the two periods'
#'   other one: the inflation, the mix and the large losses add up to it.
#'
#'   The trends of the costs are straight lines through the logs, weighted by the number of claims. That of the frequency is of the
#'   numbers of claims (a quasi-Poisson model), so that a period without claims counts too. The interval of a trend is
#'   that of the line, with Student's distribution: it is wide when there are few periods, or when they do not
#'   follow a line.
#'
#'   The latest periods are not finished: more claims are reported and their costs change. Give their
#'   development factors, such as those of a triangle of numbers and of average costs, or leave them out. A last period whose claims
#'   stop well before its end is pointed out: \code{unfinished} of the result has it.
#'
#'   The factor of a period's costs is the same for all its types. Where one type develops more than the others, the trends of the types
#'   lean to the average, and that of all claims stands.
#' @return An object of class \code{netsimr_claims_inflation}, a list with \code{periods} (a row per period: its
#'   claims, reported and ultimate, exposure, frequency, average cost, the part below the threshold and the large
#'   losses per claim, the cost per unit of exposure, the index of inflation, the cost of the mix at constant prices,
#'   the inflation on the period before, and whether the trends use it), \code{steps} (the change of the average cost from the period before in its three parts),
#'   \code{trends} (the trends a year with their intervals), \code{types} (the claims, costs and inflation of each type),
#'   \code{sizes} (the trends of the small and the large claims: the quantiles of the amounts), \code{windows} (the
#'   trends on fewer of the latest periods), \code{left_out}, \code{unfinished} (the last period and the date of its last claim, when it seems to
#'   have only begun) and the settings.
#' @seealso \code{\link{project_claims}} for the cost of the periods to come, \code{\link{claims_triangle}} for a
#'   triangle from a listing, and \code{\link{run_shiny_claims_inflation_tool}}.
#' @export
#' @examples
#' claims <- data.frame(date = motor_claims_history$accident_date,
#'                      amount = motor_claims_history$incurred,
#'                      type = motor_claims_history$type)
#' x <- claims_inflation(claims, motor_exposure_history, large_loss = 50000,
#'                       threshold_trend = 0.05, exclude = "2020")
#' x
#' x$steps
#' project_claims(x, periods = 3)
claims_inflation <- function(claims, periods = NULL, period = c("year", "half", "quarter"), large_loss = NULL, threshold_trend = 0,
                             trend_periods = NULL, exclude = NULL, level = 0.9, span = NULL) {
  period <- match.arg(period)
  a_year <- inflation_periods_a_year(period)
  m <- 12L / a_year
  if (!is.null(large_loss)) inflation_number(large_loss, "large_loss", 0, above = TRUE)
  inflation_number(threshold_trend, "threshold_trend", -1, above = TRUE)
  inflation_number(level, "level", 0, above = TRUE)
  if (level >= 1) stop("level must be below 1.", call. = FALSE)
  if (!is.null(trend_periods) && (inflation_number(trend_periods, "trend_periods", 2) != round(trend_periods))) {
    stop("trend_periods must be a whole number.", call. = FALSE)
  }
  listing <- inflation_claims(claims, m)
  ends <- inflation_span(listing$index, span, period)
  if (diff(ends) >= 200) stop("The claims span ", netsimr_count(diff(ends) + 1), " periods: check their dates, or use longer periods. At most 200 are used.", call. = FALSE)
  if (diff(range(listing$index)) < 1) stop("The claims are all of one period: the change of the cost needs at least two.", call. = FALSE)
  index <- seq(ends[1], ends[2])
  labels <- claims_period_labels(index, period)
  time <- (index - max(index)) / a_year
  season <- if (a_year > 1) index %% a_year
  extra <- inflation_periods(periods, labels)
  exclude <- trimws(as.character(exclude))
  unknown <- setdiff(exclude, labels)
  if (length(unknown)) stop("There are no claims of ", unknown[1], ", a period to leave out: the periods are written ", labels[1], ".", call. = FALSE)

  at <- match(listing$index, index)
  k <- factor(listing$type)
  if (nlevels(k) > 50) stop("claims has ", nlevels(k), " types: group them into at most 50.", call. = FALSE)
  amount <- listing$amount * extra$amount_factor[at]
  threshold <- if (is.null(large_loss)) rep(Inf, length(index)) else large_loss * (1 + threshold_trend)^time
  below <- pmin(amount, threshold[at])
  row <- factor(at, seq_along(index))
  sums <- function(v) {
    out <- tapply(v, list(row, k), sum)
    out[is.na(out)] <- 0
    matrix(out, nrow = length(index), dimnames = list(labels, levels(k)))
  }
  n <- sums(rep(1, length(at)))
  capped <- sums(below)
  count <- unname(rowSums(n))
  cost <- capped / n
  large <- unname(rowSums(sums(amount)) - rowSums(capped)) / count
  p <- data.frame(period = labels, claims = count, ultimate_claims = count * extra$count_factor, exposure = extra$exposure, stringsAsFactors = FALSE, row.names = NULL)
  p$count_factor <- extra$count_factor
  p$amount_factor <- extra$amount_factor
  p$frequency <- p$ultimate_claims / p$exposure
  p$average_cost <- rowSums(capped) / count + large
  p$below_threshold <- rowSums(capped) / count
  p$large_losses <- large
  p$large_claims <- as.numeric(tapply(as.numeric(amount > threshold[at]), row, sum))
  p$large_claims[is.na(p$large_claims)] <- 0
  p$claims_cost <- p$frequency * p$average_cost

  # the index and the mix, and the change from each period with claims to the next
  has <- which(count > 0)
  found <- inflation_index(n[has, , drop = FALSE], capped[has, , drop = FALSE], labels[has])
  p$index <- p$mix <- p$inflation <- NA_real_
  p$index[has] <- found$index
  p$mix[has] <- found$mix
  b <- has[-1]
  a <- has[-length(has)]
  p$inflation[b] <- p$index[b] / p$index[a] - 1
  change <- inflation_step(p$index[a], p$index[b], p$mix[a], p$mix[b], large[a], large[b])
  steps <- data.frame(period = labels[b], from = p$average_cost[a], inflation = change$inflation, mix = change$mix, large_losses = change$large,
                      to = p$average_cost[b], stringsAsFactors = FALSE)
  kept <- inflation_kept(labels, exclude, trend_periods)
  p$used <- count > 0 & kept
  if (sum(p$used) < 2) stop("The trends need at least two periods with claims: leave out fewer.", call. = FALSE)

  trend_of <- function(y, use = p$used, weight = p$claims) inflation_fit(y, time, ifelse(use, weight, 0), season)
  measures <- list(Frequency = p$frequency, Inflation = p$index, `Average cost` = p$average_cost, `Claims cost` = p$claims_cost)
  measure_fit <- function(name, keep) {
    if (name == "Frequency") inflation_frequency_fit(p, time, keep, season) else trend_of(measures[[name]], keep & count > 0)
  }
  trends <- do.call(rbind, lapply(names(measures), function(name) inflation_row(name, measure_fit(name, kept), level)))

  first <- which(p$used)[1]
  last <- max(which(p$used))
  types <- do.call(rbind, lapply(levels(k), function(type) {
    row <- inflation_row(type, trend_of(cost[, type], weight = n[, type]), level)
    names(row)[1] <- "type"
    cbind(row["type"], claims = sum(n[, type]), first_share = n[first, type] / count[first], last_share = n[last, type] / count[last],
          first_cost = cost[first, type], last_cost = cost[last, type], row[c("trend", "lower", "upper")])
  }))
  types[c("first_cost", "last_cost")] <- lapply(types[c("first_cost", "last_cost")], function(x) ifelse(is.finite(x), x, NA_real_))
  types <- types[order(-types$claims), ]
  rownames(types) <- NULL

  probabilities <- c(0.25, 0.5, 0.75, 0.9, 0.95)
  by_period <- split(amount, row)
  sizes <- do.call(rbind, lapply(probabilities, function(q) {
    # (a quantile needs a claim or more beyond it)
    y <- vapply(by_period, function(x) if (length(x) * min(q, 1 - q) >= 1) stats::quantile(x, q, names = FALSE) else NA_real_, numeric(1))
    row <- inflation_row("", trend_of(y), level)
    data.frame(quantile = q, first = y[[first]], last = y[[last]], row[c("trend", "lower", "upper")])
  }))
  spans <- unique(pmin(c(length(index), 10 * a_year, 5 * a_year, 3 * a_year), length(index)))
  windows <- do.call(rbind, lapply(spans, function(s) {
    use <- inflation_kept(labels, exclude, s)
    if (sum(use & count > 0) < 3) return(NULL)
    get <- function(name) inflation_row(name, measure_fit(name, use), level)$trend
    data.frame(periods = s, from = labels[length(index) - s + 1], frequency = get("Frequency"), inflation = get("Inflation"),
               average_cost = get("Average cost"), claims_cost = get("Claims cost"), stringsAsFactors = FALSE)
  }))

  structure(list(periods = p, steps = steps, trends = trends, types = types, sizes = sizes, windows = windows, left_out = listing$left_out,
                 period = period, large_loss = large_loss, threshold_trend = threshold_trend, trend_periods = trend_periods,
                 exclude = exclude, level = level, last_index = max(index),
                 unfinished = if (p$used[nrow(p)] && !is.null(listing$latest) && inflation_unfinished(max(index), listing$latest, count[length(count)], m)) {
                   list(period = labels[length(labels)], latest = listing$latest)
                 }), class = "netsimr_claims_inflation")
}

# The line of the trend of a column of the periods, in its own units; NA where there is none.
inflation_line <- function(x, column) {
  p <- x$periods
  a_year <- inflation_periods_a_year(x$period)
  index <- x$last_index + seq_len(nrow(p)) - nrow(p)
  season <- if (a_year > 1) index %% a_year
  time <- (index - x$last_index) / a_year
  fit <- if (column == "frequency") inflation_frequency_fit(p, time, inflation_kept(p$period, x$exclude, x$trend_periods), season) else
    inflation_fit(p[[column]], time, ifelse(p$used, p$claims, 0), season)
  if (is.null(fit)) return(rep(NA_real_, nrow(p)))
  out <- exp(inflation_at(fit, time, season)$log)
  out[seq_len(nrow(p)) < min(which(p$used))] <- NA
  out
}

# The change of the average cost from the first period with claims to the last, in its parts.
inflation_total <- function(x) {
  p <- x$periods[x$periods$claims > 0, ]
  a <- p[1, ]
  b <- p[nrow(p), ]
  c(list(from = a$average_cost), inflation_step(a$index, b$index, a$mix, b$mix, a$large_losses, b$large_losses), list(to = b$average_cost))
}

# What to say of a last period that seems to have only begun.
inflation_unfinished_words <- function(x) {
  u <- x$unfinished
  paste0("The last claim of ", u$period, " is of ", format(u$latest), ": the period seems unfinished. Its claims and exposure count as a whole period's unless it is left out.")
}

#' @export
print.netsimr_claims_inflation <- function(x, ...) {
  p <- x$periods
  total <- inflation_total(x)
  cat(netsimr_count(sum(p$claims)), " claims, ", p$period[1], " to ", p$period[nrow(p)], "\n", sep = "")
  if (any(x$left_out > 0)) cat("Left out:", paste(netsimr_count(x$left_out[x$left_out > 0]), names(x$left_out)[x$left_out > 0], collapse = ", "), "\n")
  cat("\nAverage cost from ", netsimr_amount(total$from), " to ", netsimr_amount(total$to), ": inflation ", netsimr_amount(total$inflation),
      ", mix ", netsimr_amount(total$mix), ", large losses ", netsimr_amount(total$large), "\n", sep = "")
  cat("\nTrends a year, with their ", netsimr_percent_typed(x$level), " intervals\n", sep = "")
  if (!is.null(x$unfinished)) cat("\n", inflation_unfinished_words(x), "\n", sep = "")
  t <- x$trends[is.finite(x$trends$trend), ]
  print(data.frame(Trend = netsimr_signed_percent(t$trend), From = netsimr_signed_percent(t$lower), To = netsimr_signed_percent(t$upper), row.names = t$measure))
  invisible(x)
}

#' The cost of the claims of the periods to come
#'
#' @description Projects the number of claims, their average cost and their total cost with the trends of
#'   \code{\link{claims_inflation}}, or with your own.
#' @param x The result of \code{\link{claims_inflation}}. The number of claims needs the exposure of its periods.
#' @param periods The number of periods to project.
#' @param frequency_trend,inflation The change a year of the frequency and of the costs from the latest period on, as shares, such as 0.05;
#'   NULL for the trends measured. The level they start from is that of the trends measured.
#' @param exposure_growth The change of the exposure a year, as a share.
#' @param mix_trend Whether the mix goes on changing as it did: with FALSE it stays that of the latest year, and with
#'   TRUE its cost at constant prices follows its own trend.
#' @param level The level of the intervals.
#' @details The frequency starts from the level of its line at the latest period, not from the latest figure,
#'   which may be a good or a bad one; and so does the index of inflation, at the mix of claims of the latest year; with halves or
#'   quarters each season keeps its own mix. The line is of logs, whose middle is below the average cost: the average is raised by what the
#'   periods show of that. The large losses per claim are the average of the periods used,
#'   each brought to the latest prices with the inflation. The exposure is that of the same period of the latest
#'   year, of the periods the trends use, so a period left out as unfinished does not count.
#'
#'   The intervals are of a period's figure: they allow for the uncertainty of the lines, for that of the
#'   average large losses, for how far single periods fall from them, and for the mix. They do not allow for a
#'   trend that changes, for your own trends being wrong, or for errors in the development factors.
#' @return An object of class \code{netsimr_claims_projection}, a list with \code{projection} (a row per period: its
#'   exposure, frequency, claims, average cost and claims cost, with the lower and upper ends of the intervals),
#'   the trends used, those \code{measured} and \code{level}. Without exposure, it has the average cost only.
#' @seealso \code{\link{claims_inflation}}.
#' @export
#' @examples
#' claims <- data.frame(date = motor_claims_history$accident_date,
#'                      amount = motor_claims_history$incurred,
#'                      type = motor_claims_history$type)
#' x <- claims_inflation(claims, motor_exposure_history, large_loss = 50000,
#'                       threshold_trend = 0.05, exclude = "2020")
#' project_claims(x, periods = 3)
#' # with an inflation of your own, and 2% more vehicles a year
#' project_claims(x, periods = 3, inflation = 0.04, exposure_growth = 0.02)
project_claims <- function(x, periods = 3, frequency_trend = NULL, inflation = NULL, exposure_growth = 0, mix_trend = FALSE, level = 0.8) {
  if (!inherits(x, "netsimr_claims_inflation")) stop("x must be the result of claims_inflation().", call. = FALSE)
  if (inflation_number(periods, "periods", 1) != round(periods) || periods > 40) stop("periods must be a whole number from 1 to 40.", call. = FALSE)
  if (!is.null(frequency_trend)) inflation_number(frequency_trend, "frequency_trend", -1, above = TRUE)
  if (!is.null(inflation)) inflation_number(inflation, "inflation", -1, above = TRUE)
  inflation_number(exposure_growth, "exposure_growth", -1, above = TRUE)
  inflation_number(level, "level", 0, above = TRUE)
  if (level >= 1) stop("level must be below 1.", call. = FALSE)
  if (!isTRUE(mix_trend) && !isFALSE(mix_trend)) stop("mix_trend must be TRUE or FALSE.", call. = FALSE)
  p <- x$periods
  a_year <- inflation_periods_a_year(x$period)
  index <- x$last_index + seq_len(nrow(p)) - nrow(p)
  time <- (index - x$last_index) / a_year
  season <- if (a_year > 1) index %% a_year
  ahead <- x$last_index + seq_len(periods)
  h <- (ahead - x$last_index) / a_year
  weight <- ifelse(p$used, p$claims, 0)
  last <- max(which(p$used))
  seasons <- if (a_year > 1) ahead %% a_year
  # the figures to come of a fit: along its line, or with a trend of the user's from its level at the latest period
  at <- function(fit, own = NULL) {
    if (is.null(own)) return(inflation_at(fit, h, seasons, p$claims[last]))
    out <- inflation_at(fit, 0 * h, seasons, p$claims[last])
    out$log <- out$log + log1p(own) * h
    out
  }
  freedom <- function(fit) if (fit$df > 0) fit$df else NA_real_

  fit <- inflation_fit(p$index, time, weight, season)
  measured <- expm1(fit$slope)
  s <- or_default(inflation, measured)
  cost <- at(fit, inflation)
  mix <- inflation_fit(p$mix, time, weight, season)
  mixed <- at(mix)
  # (the mix of the latest year varies as that of the period to come does)
  if (!mix_trend) {
    flat <- inflation_fit(p$mix, time, weight, season, slope = 0)
    of_season <- function(i) if (is.null(flat$seasons)) 0 * i else inflation_at(flat, 0 * i, i %% a_year)$log
    recent <- which(p$used & index > index[last] - a_year)
    level_now <- stats::weighted.mean(p$mix[recent] / exp(of_season(index[recent])), weight[recent])
    mixed <- list(log = log(level_now) + of_season(ahead), line = mixed$period, period = mixed$period)
  }
  # (the middle of what a period may cost, and its average, which is above it when few claims make it uneven)
  middle <- exp(mixed$log + cost$log)
  below <- middle * inflation_average_over_middle(fit, p$index, time, weight, season)
  # the large losses per claim at the latest prices: their average, and how the periods vary around it
  w <- weight / sum(weight)
  latest <- p$large_losses * (1 + measured)^(-time)
  latest[weight == 0] <- 0
  large <- sum(w * latest)
  effective <- 1 / sum(w^2)
  spread <- if (effective > 1) sum(w * (latest - large)^2) / (1 - sum(w^2)) else NA_real_
  growth <- (1 + s)^h
  average <- below + large * growth
  centre <- middle + large * growth
  average_variance <- (below^2 * (cost$line + cost$period + mixed$line + mixed$period) + spread * (1 + 1 / effective) * growth^2) / average^2

  out <- data.frame(period = claims_period_labels(ahead, x$period), average_cost = average, stringsAsFactors = FALSE)
  band <- function(value, variance, df) {
    half <- stats::qt((1 + level) / 2, df) * sqrt(variance)
    data.frame(lower = value * exp(-half), upper = value * exp(half))
  }
  df <- freedom(fit)
  b <- band(centre, average_variance, df)
  out$average_cost_lower <- b$lower
  out$average_cost_upper <- b$upper
  frequency <- inflation_frequency_fit(p, time, inflation_kept(p$period, x$exclude, x$trend_periods), season)
  # (one period with claims has a level but no trend: that is the user's)
  own_only <- is.null(frequency) && !is.null(frequency_trend)
  if (own_only) frequency <- inflation_frequency_fit(p, time, inflation_kept(p$period, x$exclude, x$trend_periods), season, log1p(frequency_trend))
  if (!is.null(frequency)) {
    # the exposure of the same period of the latest year there is one for, of the periods the trends use: one
    # that has only begun has a part of its exposure
    known <- which(is.finite(p$exposure) & p$used)
    exposure <- vapply(ahead, function(i) {
      same <- known[(i - index[known]) %% a_year == 0]
      from <- if (length(same)) max(same) else max(known)
      p$exposure[from] * (1 + exposure_growth)^((i - index[from]) / a_year)
    }, numeric(1))
    out$exposure <- exposure
    f <- at(frequency, if (!own_only) frequency_trend)
    # (a period's own claims vary around the number expected of its exposure)
    f$period <- frequency$sigma2 / (exposure * exp(f$log))
    out$frequency <- exp(f$log)
    b <- band(out$frequency, f$line + f$period, freedom(frequency))
    out$frequency_lower <- b$lower
    out$frequency_upper <- b$upper
    out$claims <- exposure * out$frequency
    out$claims_cost <- out$claims * average
    b <- band(out$claims * centre, f$line + f$period + average_variance, min(df, freedom(frequency)))
    out$claims_cost_lower <- b$lower
    out$claims_cost_upper <- b$upper
    out$cost_per_exposure <- out$claims_cost / exposure
    out <- out[c("period", "exposure", "frequency", "frequency_lower", "frequency_upper", "claims", "average_cost", "average_cost_lower",
                 "average_cost_upper", "claims_cost", "claims_cost_lower", "claims_cost_upper", "cost_per_exposure")]
  }
  measured <- c(frequency = if (is.null(frequency) || own_only) NA_real_ else expm1(frequency$slope), inflation = measured)
  structure(list(projection = out, frequency_trend = or_default(frequency_trend, measured[["frequency"]]), inflation = s, measured = measured,
                 own = c(frequency = !is.null(frequency_trend), inflation = !is.null(inflation)), exposure_growth = exposure_growth,
                 mix_trend = if (mix_trend) expm1(mix$slope) else 0, level = level),
            class = "netsimr_claims_projection")
}

#' @export
print.netsimr_claims_projection <- function(x, ...) {
  p <- x$projection
  cat("Projected claims, with inflation of ", netsimr_percent(x$inflation), " a year",
      if (is.finite(x$frequency_trend)) paste0(" and a frequency trend of ", netsimr_signed_percent(x$frequency_trend)),
      if (x$mix_trend != 0) paste0("; the mix adds ", netsimr_signed_percent(x$mix_trend)), "\n\n", sep = "")
  shown <- data.frame(Period = p$period, stringsAsFactors = FALSE)
  if (!is.null(p$claims)) {
    shown$Claims <- netsimr_count(p$claims)
  }
  shown$`Average cost` <- netsimr_amount(p$average_cost)
  main <- if (is.null(p$claims_cost)) "average_cost" else "claims_cost"
  if (main == "claims_cost") shown$`Claims cost` <- netsimr_amount(p$claims_cost)
  shown$From <- netsimr_amount(p[[paste0(main, "_lower")]])
  shown$To <- netsimr_amount(p[[paste0(main, "_upper")]])
  print(shown, row.names = FALSE)
  cat("\nFrom and To: the ", netsimr_percent_typed(x$level), " interval of the ", if (main == "claims_cost") "claims cost" else "average cost", "\n", sep = "")
  invisible(x)
}
