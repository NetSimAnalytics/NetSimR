##############
#Catastrophe model output: event and year loss tables, exceedance curves and occurrence layers
##############

#' Read a catastrophe model's loss table
#'
#' @description Reads the output of a catastrophe model as a year loss table: from a year
#'   loss table (a row for each event of each simulated year), or from an event loss table (a
#'   row for each event with its annual rate and loss), whose years are then simulated. The
#'   result gives exceedance curves (\code{\link{cat_exceedance}}), prices occurrence layers
#'   (\code{\link{cat_layer}}) and its annual losses can be a line of
#'   \code{\link{simulate_portfolio}}.
#'
#' @details An event loss table is sampled as usual: the number of events of a year is
#'   Poisson with the total rate, and each is an event of the table with a probability in
#'   proportion to its rate. With a standard deviation and an exposure, an event's loss is
#'   drawn from a beta distribution of the exposure with the event's mean and standard
#'   deviation (secondary uncertainty); without them it is the mean loss. When the standard
#'   deviation is given in two parts, the independent and the correlated one, give both
#'   columns: they are added, as the event's losses are taken as a whole.
#' @param data A data frame, a row per event (and year).
#' @param type \code{"ylt"} for a year loss table, \code{"elt"} for an event loss table.
#' @param loss The name of the column of losses (an event's mean loss, in an event loss
#'   table).
#' @param year The name of the column of the simulated year, for a year loss table.
#' @param years The number of simulated years. For a year loss table, the years the model
#'   ran, as those without an event are often left out of the file; by default the
#'   largest year number. For an event loss table, the years to simulate (10,000 by default).
#' @param rate The name of the column of annual rates, for an event loss table.
#' @param sd The names of one or two columns of standard deviations, or \code{NULL}.
#' @param exposure The name of the column of the event's exposed value (its largest loss),
#'   needed with \code{sd}.
#' @param event The name of the column of event identifiers, or \code{NULL}.
#' @param order The name of a column that orders the events of a year (a day or a date), or
#'   \code{NULL} for the order of the rows. It decides which events use up a layer's
#'   reinstatements first.
#' @param seed A whole number for a reproducible simulation, or \code{NULL}.
#' @return A list of class \code{netsimr_ylt}: \code{events}, a data frame with the year, event
#'   and loss of each event in order; \code{years}, the number of years;
#'   \code{annual}, the total loss of each year (0 for the years without an event); and
#'   \code{type}.
#' @seealso \code{\link{cat_exceedance}}, \code{\link{cat_layer}}.
#' @export
#' @examples
#' elt <- data.frame(event = 1:4, rate = c(0.1, 0.04, 0.01, 0.002),
#'                   mean_loss = c(2e6, 1e7, 4e7, 2e8), sd = c(1e6, 6e6, 2e7, 8e7),
#'                   exposure = c(5e7, 2e8, 5e8, 1e9))
#' ylt <- cat_loss_table(elt, "elt", loss = "mean_loss", rate = "rate", sd = "sd",
#'                       exposure = "exposure", years = 20000, seed = 1)
#' cat_exceedance(ylt)
cat_loss_table <- function(data, type = c("ylt", "elt"), loss, year = NULL, years = NULL, rate = NULL, sd = NULL, exposure = NULL, event = NULL,
                           order = NULL, seed = NULL) {
  type <- match.arg(type)
  if (!is.data.frame(data) || !nrow(data)) stop("data must be a data frame with a row for each event.", call. = FALSE)
  column <- function(name, what, optional = FALSE, positive = FALSE) {
    if (is.null(name) && optional) return(NULL)
    if (!is.character(name) || length(name) != 1 || !(name %in% names(data))) stop(what, " must be the name of a column of data.", call. = FALSE)
    x <- suppressWarnings(as.numeric(if (is.character(data[[name]]) || is.factor(data[[name]])) gsub(",", "", as.character(data[[name]])) else data[[name]]))
    if (any(!is.finite(x))) stop("The column ", name, " has a value that is not a number (row ", which(!is.finite(x))[1], ").", call. = FALSE)
    if (any(x < 0) || (positive && any(x == 0))) stop("The column ", name, " must be ", if (positive) "above 0" else "at least 0", " (row ", which(x < 0 | (positive & x == 0))[1], ").", call. = FALSE)
    x
  }
  losses <- column(loss, "loss")
  if (!is.null(event) && !(event %in% names(data))) stop("event must be the name of a column of data.", call. = FALSE)
  ids <- if (is.null(event)) seq_len(nrow(data)) else as.character(data[[event]])
  whole <- function(x, name, from = 1, to = 1e7) {
    if (!is.numeric(x) || length(x) != 1 || !is.finite(x) || x < from || x > to || x != round(x)) stop(name, " must be a whole number from ", from, " to ", format(to, big.mark = ",", scientific = FALSE), ".", call. = FALSE)
    x
  }

  if (type == "ylt") {
    y <- column(year, "year")
    if (any(y != round(y)) || any(y < 1)) stop("The simulated years must be whole numbers from 1.", call. = FALSE)
    years <- if (is.null(years)) max(y) else whole(years, "years")
    if (max(y) > years) stop("The table has year ", format(max(y), scientific = FALSE), ", beyond the ", format(years, scientific = FALSE), " years given.", call. = FALSE)
    when <- if (is.null(order)) seq_along(y) else {
      if (!(order %in% names(data))) stop("order must be the name of a column of data.", call. = FALSE)
      data[[order]]
    }
    o <- base::order(y, when)
    events <- data.frame(year = y[o], event = ids[o], loss = losses[o], stringsAsFactors = FALSE)
  } else {
    rates <- column(rate, "rate")
    if (sum(rates) <= 0) stop("The rates of the events add up to 0.", call. = FALSE)
    years <- if (is.null(years)) 10000 else whole(years, "years")
    if (sum(rates) * years > 2e7) stop("The table's ", format(sum(rates)), " events a year over ", format(years, scientific = FALSE), " years are too many: use fewer years.", call. = FALSE)
    if (!is.null(sd) && is.null(exposure)) stop("The standard deviations need the exposure column too.", call. = FALSE)
    spread <- if (!is.null(sd)) {
      if (length(sd) > 2) stop("sd must be one or two columns.", call. = FALSE)
      Reduce(`+`, lapply(sd, column, what = "sd"))
    }
    most <- column(exposure, "exposure", optional = TRUE)
    if (!is.null(spread)) {
      if (any(losses > most)) stop("An event's mean loss is above its exposure (row ", which(losses > most)[1], ").", call. = FALSE)
      drawn <- spread > 0 & losses > 0 & losses < most
      # the largest standard deviation that a loss between 0 and the exposure can have
      if (any(spread[drawn]^2 >= losses[drawn] * (most - losses)[drawn])) {
        stop("The standard deviation of an event is more than a loss up to its exposure can have (row ",
             which(drawn)[which(spread[drawn]^2 >= losses[drawn] * (most - losses)[drawn])[1]], ").", call. = FALSE)
      }
    }
    if (!is.null(seed)) {
      if (!is.numeric(seed) || length(seed) != 1 || !is.finite(seed)) stop("seed must be a whole number, or NULL.", call. = FALSE)
      netsimr_local_seed(seed)
    }
    number <- stats::rpois(years, sum(rates))
    pick <- if (sum(number)) sample.int(length(rates), sum(number), replace = TRUE, prob = rates) else integer(0)
    drawn_loss <- losses[pick]
    if (!is.null(spread) && length(pick)) {
      use <- drawn[pick]
      m <- (losses / most)[pick][use]
      v <- ((spread / most)[pick][use])^2
      size <- m * (1 - m) / v - 1
      drawn_loss[use] <- most[pick][use] * stats::rbeta(sum(use), m * size, (1 - m) * size)
    }
    events <- data.frame(year = rep(seq_len(years), number), event = ids[pick], loss = drawn_loss, stringsAsFactors = FALSE)
  }
  annual <- numeric(years)
  if (nrow(events)) {
    sums <- rowsum(events$loss, events$year)
    annual[as.integer(rownames(sums))] <- sums
  }
  structure(list(events = events, years = years, annual = annual, type = type), class = "netsimr_ylt")
}

# The annual largest and total loss of a year loss table
cat_annual <- function(ylt) {
  largest <- numeric(ylt$years)
  if (nrow(ylt$events)) {
    o <- order(ylt$events$year, -ylt$events$loss)
    first <- o[!duplicated(ylt$events$year[o])]
    largest[ylt$events$year[first]] <- ylt$events$loss[first]
  }
  list(largest = largest, total = ylt$annual)
}

#' Exceedance curves of a catastrophe model
#'
#' @description The average annual loss, and the loss of each return period by occurrence (the
#'   largest event of a year, OEP) and in aggregate (the year's total, AEP), with the tail
#'   value at risk of each.
#' @param ylt A \code{\link{cat_loss_table}} result.
#' @param return_periods The return periods in years.
#' @return A list of class \code{netsimr_exceedance}: \code{aal}, the average annual loss and
#'   its standard deviation; \code{curve}, a data frame with a row for each return period: the
#'   OEP and AEP losses and their TVaR; \code{events_a_year}; and \code{years}. A return
#'   period longer than the years simulated gives \code{NA}.
#' @seealso \code{\link{cat_loss_table}}, \code{\link{cat_layer}}.
#' @export
#' @examples
#' ylt <- cat_loss_table(data.frame(year = c(1, 1, 3, 7), loss = c(5, 20, 8, 60)), "ylt",
#'                       loss = "loss", year = "year", years = 10)
#' cat_exceedance(ylt, return_periods = c(2, 5, 10))
cat_exceedance <- function(ylt, return_periods = c(2, 5, 10, 25, 50, 100, 200, 250, 500, 1000)) {
  if (!inherits(ylt, "netsimr_ylt")) stop("ylt must be a cat_loss_table() result.", call. = FALSE)
  if (!is.numeric(return_periods) || any(!is.finite(return_periods)) || any(return_periods <= 1)) stop("return_periods must be above 1.", call. = FALSE)
  a <- cat_annual(ylt)
  n <- ylt$years
  # the loss passed or met in 1 year in T: the k-th largest, k = n / T
  worst <- lapply(a, sort, decreasing = TRUE)
  k <- floor(n / return_periods + 1e-9)
  at <- function(x) ifelse(k >= 1, x[pmax(k, 1)], NA_real_)
  tail <- function(x) vapply(k, function(j) if (j >= 1) mean(x[seq_len(j)]) else NA_real_, numeric(1))
  structure(list(aal = c(mean = mean(a$total), sd = stats::sd(a$total)),
                 curve = data.frame(return_period = return_periods, oep = at(worst$largest), aep = at(worst$total), oep_tvar = tail(worst$largest), aep_tvar = tail(worst$total)),
                 events_a_year = nrow(ylt$events) / n, years = n), class = "netsimr_exceedance")
}

#' @export
#' @keywords internal
print.netsimr_exceedance <- function(x, ...) {
  money <- function(v) ifelse(is.na(v), "", format(round(v), big.mark = ",", scientific = FALSE, trim = TRUE))
  cat("Average annual loss ", money(x$aal[["mean"]]), " (standard deviation ", money(x$aal[["sd"]]), ") over ", money(x$years), " years\n\n", sep = "")
  print(data.frame(`Return period` = format(x$curve$return_period), OEP = money(x$curve$oep), AEP = money(x$curve$aep), `OEP TVaR` = money(x$curve$oep_tvar),
                   `AEP TVaR` = money(x$curve$aep_tvar), check.names = FALSE), row.names = FALSE)
  invisible(x)
}

#' Price an occurrence layer on a catastrophe model's losses
#'
#' @description Applies an excess of loss layer to each event of a year loss table, with its
#'   reinstatements and aggregate deductible in the order the events happen, and prices it:
#'   the expected recovery, its standard deviation, and the technical premium with a load for
#'   the capital or the volatility.
#'
#' @details Each event recovers \eqn{\min(\max(loss - retention, 0), limit)}. The year's
#'   recoveries, less the aggregate deductible, are paid up to \code{(reinstatements + 1)}
#'   limits, and the cover used is reinstated, up to the reinstatements, for a premium pro rata
#'   to the amount at \code{reinstatement_rate} of the upfront premium.
#'
#'   The technical premium is the one from which the reinsurer expects its recoveries plus
#'   the load: the upfront premium \eqn{P} solves
#'   \eqn{P (1 + E[reinstated share]) (1 - expenses) = E[recovery] + load}, with the load
#'   \code{sd_load} standard deviations of the recovery, or \code{coc_rate} of the capital at
#'   \code{level} (the recovery's TVaR less its mean) when that is given.
#' @param ylt A \code{\link{cat_loss_table}} result.
#' @param retention,limit The retention and limit of each event.
#' @param reinstatements The number of reinstatements, or \code{Inf}.
#' @param reinstatement_rate The premium rate of the reinstatements: one for all, or one for
#'   each.
#' @param aggregate_deductible The annual aggregate deductible of the recoveries.
#' @param sd_load The load as a share of the standard deviation of the annual recovery.
#' @param coc_rate The cost of capital rate, or \code{NULL} (the default) to load by the
#'   standard deviation.
#' @param level The level of the capital, with \code{coc_rate}.
#' @param expenses The reinsurer's expenses and brokerage as a share of the premium.
#' @return A list of class \code{netsimr_cat_layer}: \code{summary}, a named vector with the
#'   expected recovery, its standard deviation, the load, the upfront and expected
#'   reinstatement premiums, the rate on line, the loss on line (the expected recovery over
#'   the limit), the probability that the layer is reached (attached) and that it is all used
#'   (exhausted), and the capital; and \code{annual}, a data frame with each year's
#'   recovery, reinstated share and net loss before premiums.
#' @seealso \code{\link{cat_loss_table}}, \code{\link{cat_exceedance}}.
#' @export
#' @examples
#' elt <- data.frame(rate = c(0.1, 0.04, 0.01), mean_loss = c(2e6, 1e7, 4e7))
#' ylt <- cat_loss_table(elt, "elt", loss = "mean_loss", rate = "rate", years = 20000, seed = 1)
#' cat_layer(ylt, retention = 5e6, limit = 2e7, reinstatements = 1, sd_load = 0.3)
cat_layer <- function(ylt, retention, limit, reinstatements = 1, reinstatement_rate = 1, aggregate_deductible = 0, sd_load = 0.3, coc_rate = NULL,
                      level = 0.995, expenses = 0) {
  if (!inherits(ylt, "netsimr_ylt")) stop("ylt must be a cat_loss_table() result.", call. = FALSE)
  pricing_check_layer(retention, limit)
  if (!is.numeric(reinstatements) || length(reinstatements) != 1 || is.na(reinstatements) || reinstatements < 0 || (is.finite(reinstatements) && reinstatements != round(reinstatements))) {
    stop("reinstatements must be a whole number of at least 0, or Inf.", call. = FALSE)
  }
  share <- function(x, name, below = Inf) {
    if (!is.numeric(x) || length(x) != 1 || !is.finite(x) || x < 0 || x >= below) stop(name, " must be at least 0", if (is.finite(below)) paste(" and below", below), ".", call. = FALSE)
    x
  }
  share(aggregate_deductible, "aggregate_deductible")
  share(sd_load, "sd_load")
  share(expenses, "expenses", 1)
  if (!is.null(coc_rate)) share(coc_rate, "coc_rate")
  if (!is.numeric(level) || length(level) != 1 || !is.finite(level) || level <= 0 || level >= 1) stop("level must be a probability between 0 and 1.", call. = FALSE)
  n <- ylt$years
  e <- ylt$events
  each <- pmin(pmax(e$loss - retention, 0), limit)
  before <- numeric(n)
  if (nrow(e)) {
    sums <- rowsum(each, e$year)
    before[as.integer(rownames(sums))] <- sums
  }
  recovery <- pmin(pmax(before - aggregate_deductible, 0), if (is.finite(reinstatements)) (reinstatements + 1) * limit else Inf)
  used <- pmin(recovery / limit, reinstatements)
  # (the premium of the cover reinstated, for an upfront premium of 1)
  rates <- if (length(reinstatement_rate) == 1 || is.infinite(reinstatements)) reinstatement_rate else rep_len(reinstatement_rate, max(reinstatements, 1))
  if (length(reinstatement_rate) > 1 && is.finite(reinstatements) && length(reinstatement_rate) != reinstatements) {
    stop("reinstatement_rate must be one rate, or one for each of the ", reinstatements, " reinstatements.", call. = FALSE)
  }
  reinstated <- reinstatement_premium(used, 1, rates)
  mean <- base::mean(recovery)
  sd <- stats::sd(recovery)
  worst <- max(1, ceiling(n * (1 - level) - 1e-9))
  capital <- base::mean(sort(recovery, decreasing = TRUE)[seq_len(worst)]) - mean
  load <- if (is.null(coc_rate)) sd_load * sd else coc_rate * capital
  upfront <- (mean + load) / ((1 + base::mean(reinstated)) * (1 - expenses))
  structure(list(summary = c(expected_recovery = mean, sd = sd, load = load, upfront_premium = upfront, reinstatement_premium = upfront * base::mean(reinstated),
                             rate_on_line = upfront / limit, loss_on_line = mean / limit, attachment = base::mean(before > 0),
                             exhaustion = if (is.finite(reinstatements)) base::mean(recovery >= (reinstatements + 1) * limit * (1 - 1e-12)) else 0, capital = capital),
                 annual = data.frame(year = seq_len(n), gross = ylt$annual, recovery = recovery, reinstated_share = reinstated, net = ylt$annual - recovery),
                 retention = retention, limit = limit, reinstatements = reinstatements, reinstatement_rate = reinstatement_rate,
                 aggregate_deductible = aggregate_deductible, standard_error = sd / sqrt(n)),
            class = "netsimr_cat_layer")
}

#' @export
#' @keywords internal
print.netsimr_cat_layer <- function(x, ...) {
  money <- function(v) format(round(v), big.mark = ",", scientific = FALSE, trim = TRUE)
  s <- x$summary
  percent <- function(v) paste0(sprintf("%.2f", 100 * v), "%")
  cat("Layer ", money(x$limit), " xs ", money(x$retention), ", ", if (is.finite(x$reinstatements)) x$reinstatements else "unlimited", " reinstatement", if (!identical(as.numeric(x$reinstatements), 1)) "s", "\n\n", sep = "")
  print(data.frame(Measure = c("Expected recovery", "Standard deviation", "Upfront premium", "Expected reinstatement premium", "Rate on line", "Loss on line",
                               "Years the layer is reached", "Years it is all used"),
                   Value = c(money(s[c("expected_recovery", "sd", "upfront_premium", "reinstatement_premium")]), percent(s[c("rate_on_line", "loss_on_line", "attachment", "exhaustion")]))),
        row.names = FALSE, right = FALSE)
  invisible(x)
}
