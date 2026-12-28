# Refining a fitted GLM into a tariff: relativities smoothed, limited or set by hand, and the
# rest of the model fitted again around them.

# The effect of a refined rating factor for each value of x: a level's own, and for a number
# the straight line between the table's values, flat beyond the first and the last. A number rated in
# bands (glm_bands_of()) has the effect of its band, and a code (a number made levels by factor()) its
# own: there is nothing between code 2 and code 4.
refined_effect <- function(table, variable, x, bands = NULL, code = FALSE) {
  values <- table[[variable]]
  if (!is.null(bands)) x <- glm_band_text(bands, suppressWarnings(as.numeric(as.character(x))))
  if (is.numeric(values) && !code) {
    x <- suppressWarnings(as.numeric(as.character(x)))
    if (length(values) == 1) return(ifelse(is.na(x), NA_real_, table$effect))
    return(stats::approx(values, table$effect, xout = x, rule = 2)$y)
  }
  # (a code read as text, "1e+05", is the number 100000)
  if (is.numeric(values) && is.null(bands)) x <- suppressWarnings(as.numeric(as.character(x)))
  table$effect[match(glm_level_text(x), glm_level_text(values))]
}

# The offset of the rest of the model for each row of the data: the sum of the refined effects, and
# without a refit the other terms' effects as the model had them
tariff_offset <- function(tariff, data) {
  total <- rep(0, nrow(data))
  for (variable in names(tariff$changes)) {
    if (is.null(data[[variable]])) stop("the data has no column '", variable, "', which the tariff needs", call. = FALSE)
    total <- total + refined_effect(tariff$rates$factors[[variable]], variable, data[[variable]], tariff$rates$bands[[variable]],
                                    variable %in% tariff$rates$codes)
  }
  if (!tariff$refit && length(tariff$kept)) {
    rows <- glm_known_levels(tariff$original, data)$data
    total <- total + glm_predict_complete(tariff$original, rows, function(x) rowSums(stats::predict(tariff$original, x, type = "terms", terms = tariff$kept)))
  }
  total
}

# The relativities to set of a number rated in bands, by its bands: a list may have them by the values
# of an earlier version's rate table, one of which stands for its band
refine_set_bands <- function(change, bands) {
  if (is.null(bands) || !is.list(change) || is.null(names(change$set))) return(change)
  numbers <- suppressWarnings(as.numeric(names(change$set)))
  band <- ifelse(is.na(numbers), NA, glm_band_text(bands, numbers))
  names(change$set) <- ifelse(is.na(band), names(change$set), band)
  change$set <- change$set[!duplicated(data.frame(names(change$set), change$set))]
  change
}

# The rows of the data that the model was fitted to, those with every value it needs
glm_rows_used <- function(model, data) {
  used <- match(rownames(model$model), rownames(data))
  if (anyNA(used)) stop("data must be the data the model was fitted to: some of the model's rows are not in it.", call. = FALSE)
  data[used, , drop = FALSE]
}

# One change as asked for, checked against the rating factor it is for
check_refinement <- function(change, variable, table) {
  if (!is.list(change)) stop("the change of '", variable, "' must be a list, such as list(smooth = 4).", call. = FALSE)
  known <- c("smooth", "min", "max", "set", "reason")
  unknown <- setdiff(names(change), known)
  if (length(change) == 0 || is.null(names(change)) || length(unknown)) {
    stop("the change of '", variable, "' can have smooth, min, max, set and reason",
         if (length(unknown)) paste0(", not ", paste0("'", unknown, "'", collapse = ", ")), ".", call. = FALSE)
  }
  number <- function(x) is.numeric(x) && length(x) == 1 && is.finite(x)
  values <- table[[variable]]
  if (!is.null(change$smooth)) {
    if (!is.numeric(values)) stop("'", variable, "' has levels, not numbers, so it cannot be smoothed: limit or set its relativities.", call. = FALSE)
    if (length(values) < 3) stop("'", variable, "' has fewer than three values, too few to smooth.", call. = FALSE)
    if (!number(change$smooth) || change$smooth < 1 || change$smooth != round(change$smooth)) {
      stop("smooth is the degrees of freedom of the curve, a whole number from 1 (a straight line).", call. = FALSE)
    }
  }
  if (!is.null(change$min) && (!number(change$min) || change$min <= 0 || change$min > 1)) {
    stop("min is a relativity above 0 and at most 1, as the base's is 1.", call. = FALSE)
  }
  if (!is.null(change$max) && (!number(change$max) || change$max < 1)) {
    stop("max is a relativity of at least 1, as the base's is 1.", call. = FALSE)
  }
  if (!is.null(change$set)) {
    set <- change$set
    if (!is.numeric(set) || is.null(names(set)) || !all(is.finite(set)) || any(set <= 0)) {
      stop("set must be relativities above 0 named by the value they are for, such as c(North = 1.1).", call. = FALSE)
    }
    if (anyDuplicated(names(set))) stop("set has the value '", names(set)[anyDuplicated(names(set))], "' twice.", call. = FALSE)
    missing <- setdiff(names(set), glm_level_text(values))
    if (length(missing)) stop("'", variable, "' has no value ", paste0("'", missing, "'", collapse = ", "), " in its rate table.", call. = FALSE)
    base <- glm_level_text(values)[table$base]
    if (base %in% names(set) && abs(set[[base]] - 1) > 1e-12) {
      stop("'", base, "' is the base of '", variable, "', whose relativity is 1: set the others relative to it.", call. = FALSE)
    }
  }
  change
}

#' Refine the relativities of a fitted model into a tariff
#'
#' @description A fitted generalised linear model is seldom the tariff that is charged. This
#'   smooths, limits or sets the relativities of chosen rating factors, and fits the rest of the
#'   model again around them, so that the other factors and the base rate make up for what
#'   was changed.
#'
#' @details The relativities of a factor are taken from the model at each of its values, 1 at its
#'   base: the most common level, or the value nearest the median of a number. The
#'   changes are applied in this order:
#'   \enumerate{
#'     \item \code{smooth}: a natural cubic spline with this many degrees of freedom (1 for a straight
#'       line) is fitted to the logarithms of a number's relativities, each weighted by
#'       the model's information on it, and moved to give 1 at the base.
#'     \item \code{min} and \code{max}: relativities outside these limits are brought to them.
#'     \item \code{set}: these values take the relativity given, whatever the limits.
#'   }
#'   The model is then fitted again to the same rows with the logarithms of the refined
#'   relativities as an offset. With the canonical link (such as the log link of a Poisson
#'   model) the total of the predictions is that of the response, as it was before.
#'
#'   A number between two values of its table has the relativity of the straight line between their
#'   logarithms, and one beyond the table that of its first or last value. A number that the model has as
#'   levels, by \code{factor}, has them only at its own values unless it is smoothed.
#'
#'   A number the model uses only in bands, by \code{cut} with its breaks, has a relativity for each band,
#'   named as in \code{set = c("Over 25 to 40" = 0.9)}. To \code{smooth} it instead makes a curve of
#'   its values.
#'
#'   A factor that is part of an interaction cannot be refined, as its relativity depends on
#'   the other variable.
#'
#' @param model A model fitted by \code{\link[stats]{glm}} with the log link (relativities) or the
#'   logit link (odds ratios).
#' @param data The data the model was fitted to, a data frame.
#' @param changes A named list with an element for each rating factor to change, named by its column. Each
#'   is a list with any of \code{smooth}, \code{min}, \code{max}, \code{set} (relativities named by the
#'   value they are for) and \code{reason} (text, kept for the record).
#' @param refit Whether the other rating factors are fitted again: \code{TRUE} (the default), or
#'   \code{FALSE} for the base rate alone.
#' @param max_values The most values shown for a number; one with more is shown at that many
#'   quantiles.
#'
#' @return A list of class \code{"netsimr_tariff"}: \code{relativities}, a data frame with every value of
#'   every rating factor, its relativity as \code{fitted} and in the \code{tariff} and whether it was \code{refined};
#'   \code{base_rate}, as fitted and in the tariff (with the logit link, the base odds); \code{deviance}, of
#'   the model and of the tariff on the same rows; \code{changes}; and \code{model}, the rest of the model
#'   fitted again. \code{predict(tariff, newdata)} gives its predictions.
#'
#' @seealso \code{\link{suggest_bands}} for the bands of a number, \code{\link{rate_impact}} for the
#'   change of each policy's premium, and \code{\link{run_shiny_glm_fitting_tool}}, whose Rates tab does this.
#'
#' @references Goldburd, M., Khare, A., Tevet, D. and Guller, D. (2020) \emph{Generalized Linear Models
#'   for Insurance Rating}, second edition, CAS Monograph 5.
#'
#' @examples
#' frequency <- glm(claim_count ~ offset(log(exposure)) + splines::ns(age, 5) + region + vehicle,
#'                  family = poisson(), data = motor_policies)
#' tariff <- refine_relativities(frequency, motor_policies, list(
#'   age = list(smooth = 3, max = 1.8, reason = "No more than 80% above the base"),
#'   region = list(set = c(East = 0.9), reason = "Agreed with underwriting")
#' ))
#' tariff
#' head(predict(tariff, motor_policies))
#' @export
refine_relativities <- function(model, data, changes, refit = TRUE, max_values = 100) {
  if (!inherits(model, "glm")) stop("model must be a model fitted by glm().", call. = FALSE)
  if (!model$family$link %in% c("log", "logit")) {
    stop("Only a model with the log or the logit link has relativities to refine, and this one has the ", model$family$link, " link.", call. = FALSE)
  }
  if (!is.data.frame(data)) stop("data must be the data frame the model was fitted to.", call. = FALSE)
  # (an offset outside the formula is not in the model's terms, and predict() of another model would not know it)
  if (!is.null(model$call$offset)) {
    stop("The model has its offset as an argument of glm(). Fit it with the offset in the formula, as in ", "claims ~ age + offset(log(exposure)).", call. = FALSE)
  }
  if (!is.list(changes) || length(changes) == 0 || is.null(names(changes)) || any(!nzchar(names(changes)))) {
    stop("changes must be a list named by rating factor, such as list(age = list(smooth = 4)).", call. = FALSE)
  }
  if (anyDuplicated(names(changes))) stop("changes has '", names(changes)[anyDuplicated(names(changes))], "' twice.", call. = FALSE)
  if (!isTRUE(refit) && !isFALSE(refit)) stop("refit must be TRUE or FALSE.", call. = FALSE)
  data <- as.data.frame(data)
  fitted_rows <- glm_rows_used(model, data)
  # (a curve is through the values of a number, whether or not the model has it in bands)
  curves <- names(changes)[vapply(changes, function(x) is.list(x) && !is.null(x$smooth), logical(1))]
  before <- glm_rate_table(model, fitted_rows, max_values, points = curves)
  variables_of <- lapply(before$factors, function(f) glm_factor_variables(f))
  for (variable in names(changes)) {
    if (!variable %in% names(before$factors)) {
      stop("The model has no rating factor '", variable, "'. It has ", paste0("'", names(before$factors), "'", collapse = ", "), ".", call. = FALSE)
    }
    if (sum(vapply(variables_of, function(v) variable %in% v, logical(1))) > 1 || length(variables_of[[variable]]) > 1) {
      stop("'", variable, "' is part of an interaction, so its relativity depends on the other variable and cannot be refined.", call. = FALSE)
    }
    changes[[variable]] <- refine_set_bands(changes[[variable]], before$bands[[variable]])
    check_refinement(changes[[variable]], variable, before$factors[[variable]])
  }
  after <- before
  # (a curve is through the values of a code too, which are then read as a number's)
  after$codes <- setdiff(before$codes, curves)
  for (variable in names(changes)) {
    after$factors[[variable]] <- refine_factor(before$factors[[variable]], variable, changes[[variable]],
                                               fitted_rows[[variable]], model$weights)
  }
  # the terms of the factors that are not changed
  labels <- attr(stats::terms(model), "term.labels")
  of_change <- vapply(labels, function(label) any(all.vars(str2lang(label)) %in% names(changes)), logical(1))
  kept <- labels[!of_change]
  tariff <- structure(list(rates = after, before = before, changes = changes, refit = refit, kept = kept, original = model),
                      class = "netsimr_tariff")

  # the rest of the model again, with the refined effects as an offset
  rest <- fitted_rows
  rest$netsimr_refined <- tariff_offset(tariff, fitted_rows)
  rest$netsimr_weights <- model$prior.weights
  rest$netsimr_start <- model$linear.predictors
  offsets <- attr(stats::terms(model), "offset")
  offsets <- vapply(as.list(attr(stats::terms(model), "variables"))[-1][offsets], function(x) paste(deparse(x, width.cutoff = 500), collapse = " "), character(1))
  right <- paste(c("1", offsets, "offset(netsimr_refined)", if (refit) kept), collapse = " + ")
  formula <- stats::as.formula(paste("netsimr_response ~", right), env = environment(stats::formula(model)))
  # (the response as the model has it, a transformation or a matrix of successes included)
  rest$netsimr_response <- stats::model.response(model$model)
  # (glm() looks for the weights among the data's columns)
  rest_model <- eval(bquote(stats::glm(.(formula), family = model$family, data = rest, weights = netsimr_weights,
                                      etastart = netsimr_start, na.action = stats::na.exclude)))
  if (!isTRUE(rest_model$converged)) stop("The rest of the model did not converge around the changes: change less, or fit only the base rate again (refit = FALSE).",
                                         call. = FALSE)
  tariff$model <- rest_model
  if (refit) {
    again <- glm_rate_table(rest_model, rest, max_values, shown_at = lapply(before$factors, attr, "values"))
    for (name in intersect(names(again$factors), names(after$factors))) {
      # the same values and base as before, with the effects fitted again
      after$factors[[name]]$effect <- again$factors[[name]]$effect
      after$factors[[name]]$relativity <- again$factors[[name]]$relativity
    }
    constant <- again$constant
  } else {
    # the base rate alone moved: the intercept, and the other terms' effects at the base values
    base_row <- fitted_rows[1, , drop = FALSE]
    for (v in names(before$base)) {
      value <- if (is.null(before$bands[[v]])) before$base[[v]] else before$bands[[v]]$base
      base_row[[v]] <- if (is.factor(fitted_rows[[v]])) factor(value, levels = levels(fitted_rows[[v]])) else value
    }
    constant <- unname(stats::coef(rest_model)[1]) + tariff_offset(tariff, base_row)
  }
  after$constant <- constant
  after$base_rate <- model$family$linkinv(constant)
  if (!is.null(after$base_odds)) after$base_odds <- exp(constant)
  # a refined number is read off its table, so the table gives every prediction
  after$exact <- all(vapply(names(after$factors), function(name) name %in% names(changes) || isTRUE(attr(after$factors[[name]], "exact")), logical(1)))
  tariff$rates <- after
  tariff$deviance <- c(fitted = model$deviance, tariff = rest_model$deviance)
  level <- function(rates) if (identical(rates$link, "logit")) rates$base_odds else rates$base_rate
  tariff$base_rate <- c(fitted = level(before), tariff = level(after))
  tariff$relativities <- compare_rate_tables(before, after, names(changes))
  tariff
}

# One rating factor's table with its change applied
refine_factor <- function(table, variable, change, x, weights) {
  effect <- table$effect
  if (!is.null(change$smooth)) {
    values <- table[[variable]]
    # the weight of the rows nearest each value: the model's information on it
    nearest <- findInterval(x, (values[-1] + values[-length(values)]) / 2) + 1
    weight <- as.numeric(tapply(weights, factor(nearest, levels = seq_along(values)), sum, default = 0))
    weight <- pmax(weight, max(weight) * 1e-9)
    df <- min(change$smooth, length(values) - 1)
    basis <- if (df == 1) cbind(values) else splines::ns(values, df = df)
    effect <- unname(stats::lm.wfit(cbind(1, basis), effect, weight)$fitted.values)
    effect <- effect - effect[table$base]
  }
  if (!is.null(change$min)) effect <- pmax(effect, log(change$min))
  if (!is.null(change$max)) effect <- pmin(effect, log(change$max))
  if (!is.null(change$set)) effect[match(names(change$set), glm_level_text(table[[variable]]))] <- log(unname(change$set))
  table$effect <- effect
  table$relativity <- exp(effect)
  table
}

# Two rate tables side by side, a row per value of each rating factor: the relativity in each,
# and the change from the first to the second. A value one of them does not have is NA there.
compare_rate_tables <- function(first, second, refined = character(0)) {
  long <- function(rates) {
    table <- glm_rate_table_long(rates)[-1, , drop = FALSE]
    names(table)[4] <- "relativity"
    table
  }
  a <- long(first)
  b <- long(second)
  key <- function(t) paste(t$rating_factor, t$level, sep = "\r")
  keys <- union(key(a), key(b))
  parts <- strsplit(keys, "\r", fixed = TRUE)
  out <- data.frame(rating_factor = vapply(parts, `[`, character(1), 1), level = vapply(parts, `[`, character(1), 2),
                    fitted = a$relativity[match(keys, key(a))], tariff = b$relativity[match(keys, key(b))], stringsAsFactors = FALSE)
  out$change <- out$tariff / out$fitted - 1
  out$refined <- out$rating_factor %in% refined
  out
}

#' @export
predict.netsimr_tariff <- function(object, newdata, type = c("response", "link"), ...) {
  type <- match.arg(type)
  p <- glm_predict_all(object, as.data.frame(newdata))$predicted
  if (type == "link") object$original$family$linkfun(p) else p
}

#' @export
print.netsimr_tariff <- function(x, ...) {
  odds <- identical(x$rates$link, "logit")
  cat("Tariff: ", length(x$changes), " of ", length(x$rates$factors), " rating factors refined, ",
      if (x$refit) "the others fitted again" else "the base rate fitted again", "\n\n", sep = "")
  for (name in names(x$changes)) {
    change <- x$changes[[name]]
    cat("  ", name, ": ", refinement_text(change), if (length(change$reason) && nzchar(change$reason)) paste0(" (", change$reason, ")"), "\n", sep = "")
  }
  cat("\n", if (odds) "Base odds: " else "Base rate: ", netsimr_fmt(x$base_rate[["fitted"]], 5), " as fitted, ", netsimr_fmt(x$base_rate[["tariff"]], 5), " in the tariff\n", sep = "")
  cat("Deviance: ", netsimr_fmt(x$deviance[["fitted"]], 7), " as fitted, ", netsimr_fmt(x$deviance[["tariff"]], 7), " in the tariff\n\n", sep = "")
  shown <- x$relativities[x$relativities$refined, c("rating_factor", "level", "fitted", "tariff")]
  few <- utils::head(shown, 12)
  few$fitted <- round(few$fitted, 3)
  few$tariff <- round(few$tariff, 3)
  print(few, row.names = FALSE)
  if (nrow(shown) > 12) cat("... and ", nrow(shown) - 12, " more in $relativities\n", sep = "")
  invisible(x)
}

# A change in words: "smoothed with 3 degrees of freedom, at most 1.8, 2 values set"
refinement_text <- function(change) {
  n <- length(change$set)
  paste(c(
    if (!is.null(change$smooth)) if (change$smooth == 1) "smoothed to a straight line" else paste("smoothed with", change$smooth, "degrees of freedom"),
    if (!is.null(change$min)) paste("at least", format(change$min)),
    if (!is.null(change$max)) paste("at most", format(change$max)),
    if (n) paste0(paste0(utils::head(names(change$set), 4), " set to ", format(utils::head(unname(change$set), 4), trim = TRUE), collapse = ", "),
                  if (n > 4) paste0(" and ", n - 4, " more"))
  ), collapse = ", ")
}

#' Suggest the bands of a number for a tariff
#'
#' @description Tariffs often rate a number, such as age, in bands. This finds the limits
#'   that separate the experience best: the splits of a regression tree on the one variable.
#'
#' @details Starting from a single band, each step splits one band in two where the Poisson deviance of
#'   the claims falls the most, until there are \code{bands} of them or no split is left that gives
#'   both sides at least \code{min_share} of the exposure. With \code{exposure} the claims expected by a model
#'   without the variable, the bands follow what that model leaves unexplained.
#'
#'   The limits are chosen for this data, so they flatter it. Check them on rows held out,
#'   and round them to limits that can be explained.
#'
#' @param x The variable, numbers.
#' @param claims The claim counts or amounts of the same rows, 0 or more.
#' @param exposure The exposure of the same rows, or the claims a model expects; 1 each by default.
#' @param bands The largest number of bands.
#' @param min_share The smallest share of the exposure in a band.
#'
#' @return A list with \code{breaks}, the limits between the bands with \code{-Inf} and \code{Inf} at the ends
#'   (a band takes its upper limit, as \code{\link[base]{cut}} does); \code{table}, a row per band with its exposure,
#'   claims and \code{rate} against the overall one; and \code{explained}, the share of the deviance of \code{x}'s
#'   own values that the bands keep.
#'
#' @seealso \code{\link{refine_relativities}}
#'
#' @examples
#' bands <- suggest_bands(motor_policies$age, motor_policies$claim_count, motor_policies$exposure)
#' bands$table
#' frequency <- glm(claim_count ~ offset(log(exposure)) + cut(age, bands$breaks),
#'                  family = poisson(), data = motor_policies)
#' @export
suggest_bands <- function(x, claims, exposure = NULL, bands = 6, min_share = 0.05) {
  if (!is.numeric(x)) stop("x must be numbers.", call. = FALSE)
  if (is.null(exposure)) exposure <- rep(1, length(x))
  if (!is.numeric(claims) || !is.numeric(exposure) || length(claims) != length(x) || length(exposure) != length(x)) {
    stop("claims and exposure must be numbers, one for each of x.", call. = FALSE)
  }
  if (!is.numeric(bands) || length(bands) != 1 || !is.finite(bands) || bands < 2) stop("bands must be a number of at least 2.", call. = FALSE)
  if (!is.numeric(min_share) || length(min_share) != 1 || !is.finite(min_share) || min_share < 0 || min_share > 0.5) {
    stop("min_share must be a share of the exposure from 0 to 0.5.", call. = FALSE)
  }
  keep <- is.finite(x) & is.finite(claims) & is.finite(exposure) & exposure > 0
  if (any(claims[keep] < 0)) stop("claims must be 0 or more.", call. = FALSE)
  if (!any(keep) || sum(claims[keep]) <= 0) stop("There are no claims to separate the bands by.", call. = FALSE)
  value <- sort(unique(x[keep]))
  if (length(value) < 2) stop("x has a single value, so there is nothing to split.", call. = FALSE)
  at <- match(x[keep], value)
  a <- as.numeric(tapply(claims[keep], factor(at, seq_along(value)), sum))
  e <- as.numeric(tapply(exposure[keep], factor(at, seq_along(value)), sum))
  e <- e * sum(a) / sum(e)
  part <- function(a, e) ifelse(a > 0, a * log(a / e), 0)
  # the last value of each band but the last
  ends <- integer(0)
  while (length(ends) + 1 < bands) {
    from <- c(1, ends + 1)
    to <- c(ends, length(value))
    best <- list(gain = 1e-9, at = NA)
    for (k in seq_along(from)) {
      i <- from[k]:to[k]
      if (length(i) < 2) next
      ca <- cumsum(a[i])
      ce <- cumsum(e[i])
      n <- length(i)
      left <- seq_len(n - 1)
      gain <- part(ca[left], ce[left]) + part(ca[n] - ca[left], ce[n] - ce[left]) - part(ca[n], ce[n])
      small <- pmin(ce[left], ce[n] - ce[left]) < min_share * sum(e)
      gain[small] <- -Inf
      if (max(gain) > best$gain) best <- list(gain = max(gain), at = i[which.max(gain)])
    }
    if (is.na(best$at)) break
    ends <- sort(c(ends, best$at))
  }
  # a limit is a round number between the two values it separates
  limits <- vapply(ends, function(i) round_between(value[i], value[i + 1]), numeric(1))
  breaks <- c(-Inf, limits, Inf)
  band <- cut(value, breaks)
  sums <- function(v) as.numeric(tapply(v, band, sum))
  raw <- as.numeric(tapply(exposure[keep], factor(at, seq_along(value)), sum))
  table <- data.frame(band = levels(band), exposure = sums(raw), claims = sums(a), rate = sums(a) / sums(e), stringsAsFactors = FALSE)
  all_values <- sum(part(a, e))
  list(breaks = breaks, table = table, explained = if (all_values > 0) sum(part(sums(a), sums(e))) / all_values else NA_real_)
}

# The roundest number that is at least the lower and below the upper
round_between <- function(lower, upper) {
  for (digits in 0:17) {
    unit <- 10^(ceiling(log10(max(abs(c(lower, upper)), 1e-300))) - digits)
    candidate <- ceiling(lower / unit - 1e-9) * unit
    if (candidate >= lower && candidate < upper) return(signif(candidate, 15))
  }
  lower
}
