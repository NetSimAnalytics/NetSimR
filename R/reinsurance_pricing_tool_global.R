#' Run the reinsurance pricing application
#'
#' @description Opens NetTreaty, a shiny application for pricing an excess of loss
#'   layer: it rates the layer on its loss experience, with the burning cost and a
#'   Pareto model of the large losses, and on its exposure, with a risk profile and
#'   an MBBEFD exposure curve (property) or a claim size distribution (casualty),
#'   blends the two with a credibility weight, and gives the technical premium,
#'   with reinstatements, rate on line and payback. It also compares reinsurance
#'   programmes, prices an occurrence layer on a catastrophe model's losses, and
#'   sets the premiums quoted at a renewal against the technical ones.
#' @return A shiny app object. Printing it, as happens when the function is
#'   called at the console, opens the application; it can also be passed to
#'   \code{shiny::runApp()}.
#' @seealso \code{\link{burning_cost}}, \code{\link{pareto_rating}},
#'   \code{\link{property_exposure_rating}}, \code{\link{casualty_exposure_rating}}
#'   and \code{\link{technical_premium}}, the methods of the application;
#'   \code{\link{compare_reinsurance}}, \code{\link{cat_layer}} and
#'   \code{\link{compare_quotes}}, those of its other tabs; and the package's other
#'   applications.
#' @export
#' @examples
#' if (interactive()) {
#'   run_shiny_reinsurance_pricing_tool()
#' }
run_shiny_reinsurance_pricing_tool <- function() {
  shinyApp(ui = reinsurance_pricing_tool_UI, server = reinsurance_pricing_tool_Server, onStart = shiny_tool_on_start)
}

# Internal helpers for the reinsurance pricing tool.

# The example risk profiles, by the label the Exposure tab shows.
xlp_profile_examples <- c(
  "Property: bands of sum insured" = "property",
  "Casualty: premium by policy limit" = "casualty"
)

# The exposure curves of the property rating, by label.
xlp_curves <- c("Swiss Re Y1 (c = 1.5)" = "Y1", "Swiss Re Y2 (c = 2)" = "Y2", "Swiss Re Y3 (c = 3)" = "Y3",
                "Swiss Re Y4 (c = 4)" = "Y4", "Lloyd's (c = 5)" = "Lloyds", "Swiss Re, any c" = "c",
                "MBBEFD, b and g" = "bg")

# The claim size distributions of the casualty rating, with the labels and defaults
# of their parameters.
xlp_severities <- list(
  LogNormal = list(label = "LogNormal", params = c("meanlog", "sdlog"), defaults = c(10, 2)),
  Gamma = list(label = "Gamma", params = c("shape", "scale"), defaults = c(0.5, 200000)),
  Exponential = list(label = "Exponential", params = "rate", defaults = 1e-5),
  Pareto = list(label = "Pareto", params = c("alpha", "x_m (minimum)"), defaults = c(1.5, 100000)),
  Weibull = list(label = "Weibull", params = c("shape", "scale"), defaults = c(0.4, 50000)),
  Burr = list(label = "Burr", params = c("alpha", "gamma", "scale"), defaults = c(1.8, 0.9, 100000)),
  Generalised_Pareto = list(label = "Generalised Pareto", params = c("location", "scale", "shape"), defaults = c(0, 60000, 0.6)),
  Riebesell = list(label = "Riebesell (increased limits)", params = "Rise when the limit doubles (0.2 for 20%)", defaults = 0.2)
)

# The colours of the pricing charts, for the light or dark theme.
xlp_chart_colours <- function(dark = FALSE) {
  if (isTRUE(dark)) {
    list(accent = "#fb7185", accent_soft = "#fb71858c", layer = "#fb718533", muted = "#94a3b8")
  } else {
    list(accent = "#e11d48", accent_soft = "#e11d4866", layer = "#e11d481f", muted = "#64748b")
  }
}

# Said where the programmes are compared on the claims the page opens with, beside data of the user's own
xlp_example_claims_note <- paste("The programmes are compared on the example's claim count and claim size, not on your portfolio's:",
                                 "enter yours in Gross portfolio on the Programmes tab, or load a fitted model.")

# A layer as "4,000,000 xs 1,000,000", an unlimited one as "Unlimited xs ...".
xlp_layer_label <- function(deductible, limit) {
  paste(if (is.finite(limit)) netsimr_amount(limit) else "Unlimited", "xs", netsimr_amount(deductible))
}

# The two columns that a file must have, by their names: c(first, second) of `numbers`, the columns of
# numbers, by a pattern each. One whose name says nothing is "", for the user to choose, as a wrong one
# would give a rate without an error; it may be the one column of numbers that is left. `not` are columns
# known to be something else, and numbers of claims or policies are never taken.
xlp_guess_pair <- function(numbers, first, second, not = NULL) {
  names <- setdiff(numbers, c(not, "none"))
  named <- names[!grepl("(^|[^a-z])(no|nr|num|number|id|ref|reference)([^a-z]|$)", names, ignore.case = TRUE)]
  one <- or_default(netsimr_guess_column(named, first), "")
  two <- or_default(netsimr_guess_column(named, second, one), "")
  if (nzchar(one) != nzchar(two) && length(names) == 2) {
    left <- setdiff(names, c(one, two))
    if (nzchar(one)) two <- left else one <- left
  }
  c(one, two)
}

# The columns of a risk profile's sizes and premiums, c(size, premium). The size is a risk's: a band's average
# comes first, and the total of its risks or its lower end only where nothing says that a row has several risks.
xlp_guess_profile <- function(numbers, ratio) {
  has <- function(pattern) grepl(pattern, numbers, ignore.case = TRUE)
  size <- "sum|insured|tsi|mpl|pml|limit|size|value|(^|[^a-z])si([^a-z]|$)"
  sizes <- has(size) & !has("prem|gnpi|epi")
  counts <- has("(no|nr|num|number|count)[^a-z]*(of)?[^a-z]*(risk|polic|locat|building)|^(risks|policies|locations|buildings)$|(risk|policy|location|building).?count")
  # (a TSI is a risk's own total, unless the rows have numbers of risks)
  of_band <- sizes & !has("average|avg|mean|per.?risk") & (has("(^|[^a-z])(total|tot|lower|min|from|low|agg|aggregate)([^a-z]|$)") | (any(counts) & has("(^|[^a-z])tsi([^a-z]|$)")))
  bands <- any(sizes & !of_band) || any(counts)
  xlp_guess_pair(numbers[order(!has("average|avg|mean|per.?risk"))], size, "prem|gnpi|epi", c(ratio, numbers[counts], if (bands) numbers[of_band]))
}

# The columns of the losses' years and amounts, c(year, amount): a column of numbers named as a year, or
# without one a column of dates (`dates`), by preference the date of loss.
xlp_guess_losses <- function(numbers, dates) {
  year <- "year|uwy|(^|[^a-z])[au]y([^a-z]|$)|accident|underwriting|period"
  # (the year of the loss before the one it was reported or paid in, and none of them for the amount)
  numbers <- numbers[!grepl("claimant|(number|count|no|nr) of |year.{0,3}(built|construct)|(built|construct).{0,6}year", numbers, ignore.case = TRUE)]
  years <- numbers[grepl("year|uwy|(^|[^a-z])[au]y([^a-z]|$)", numbers, ignore.case = TRUE)]
  years <- years[order(grepl("report|notif|paid|pay|clos|settle", years, ignore.case = TRUE))]
  # (what a loss comes to before the part of it that is paid or still to be paid)
  whole <- grepl("incurred|ultimate|total", numbers, ignore.case = TRUE)
  part <- grepl("paid|payment|outstanding|reserve|recover|deductible|excess", numbers, ignore.case = TRUE)
  guess <- xlp_guess_pair(numbers[order(part & !whole, !whole)], year, "amount|loss|incurred|claim|value|cost|gross|paid", years[-1])
  if (length(dates) == 0 || grepl(year, guess[1], ignore.case = TRUE)) return(guess)
  # (the date of loss, before that of the policy, before those of what happened to the claim since)
  later <- grepl("report|notif|advis|paid|pay|clos|settle|valu|extract|updat", dates, ignore.case = TRUE)
  happened <- grepl("loss|accident|occur|event|incident", dates, ignore.case = TRUE)
  written <- grepl("incep|underwrit|start|policy", dates, ignore.case = TRUE)
  c(dates[order(later, !happened, !written)][1],
    if (!nzchar(guess[2]) && length(numbers) == 1) numbers else guess[2])
}

# The losses and their years from an uploaded table, as numbers. A date gives its calendar year.
xlp_upload_losses <- function(df, year, amount, dec = ".") {
  has <- function(column) !is.null(column) && nzchar(column) && column %in% names(df)
  if (!has(year) || !has(amount)) {
    stop("Choose the ", if (has(amount)) "year column" else if (has(year)) "amount column" else "year and amount columns",
         " of the losses: the names in the file do not say which ", if (has(year) || has(amount)) "it is" else "they are", ".", call. = FALSE)
  }
  if (identical(year, amount)) stop("Choose different columns for the year and the amount.", call. = FALSE)
  years <- if (length(netsimr_date_columns(df[year]))) as.numeric(format(claims_listing_dates(df[[year]], year), "%Y")) else
    netsimr_as_numeric(df[[year]], dec)
  amounts <- netsimr_as_numeric(df[[amount]], dec)
  keep <- !is.na(years) | !is.na(amounts)
  years <- years[keep]
  amounts <- amounts[keep]
  if (length(years) == 0) stop("The file has no losses.", call. = FALSE)
  if (anyNA(years) || any(years != round(years))) stop("Every loss needs a year, a whole number, or a date.", call. = FALSE)
  if (anyNA(amounts)) stop("Every loss needs an amount.", call. = FALSE)
  if (any(amounts < 0)) stop("The loss amounts must not be negative.", call. = FALSE)
  data.frame(year = years, amount = amounts)
}

# The risk profile from an uploaded table: the band label (optional), the sum insured
# or policy limit, the premium and the loss ratio (optional) of each row.
xlp_upload_profile <- function(df, type, size, premium, loss_ratio = NULL, band = NULL, dec = ".") {
  has <- function(column) !is.null(column) && nzchar(column) && !identical(column, "none") && column %in% names(df)
  size_label <- if (identical(type, "casualty")) "policy limit" else "sum insured"
  if (!has(size) || !has(premium)) {
    stop("Choose the ", if (has(premium)) paste(size_label, "column") else if (has(size)) "premium column" else paste(size_label, "and premium columns"),
         " of the profile: the names in the file do not say which ", if (has(size) || has(premium)) "it is" else "they are", ".", call. = FALSE)
  }
  chosen <- c(size, premium, if (has(loss_ratio)) loss_ratio, if (has(band)) band)
  if (anyDuplicated(chosen)) stop("Choose a different column for each of the profile's values.", call. = FALSE)
  sizes <- netsimr_as_numeric(df[[size]], dec)
  premiums <- netsimr_as_numeric(df[[premium]], dec)
  keep <- !is.na(sizes) | !is.na(premiums)
  if (!any(keep)) stop("The profile has no rows.", call. = FALSE)
  if (anyNA(sizes[keep]) || any(sizes[keep] <= 0)) stop("Every row needs a positive ", size_label, ".", call. = FALSE)
  if (anyNA(premiums[keep]) || any(premiums[keep] < 0)) stop("Every row needs a premium of at least 0.", call. = FALSE)
  out <- data.frame(band = if (has(band)) as.character(df[[band]])[keep] else netsimr_amount(sizes[keep]), stringsAsFactors = FALSE)
  out[[if (identical(type, "casualty")) "policy_limit" else "sum_insured"]] <- sizes[keep]
  out$premium <- premiums[keep]
  if (has(loss_ratio)) {
    ratios <- netsimr_as_numeric(df[[loss_ratio]], dec)[keep]
    if (anyNA(ratios) || any(ratios < 0)) stop("Every row needs a loss ratio of at least 0, as a share such as 0.65.", call. = FALSE)
    # (a column in percent, 65 for 65%, would be read as 6,500%)
    if (any(ratios > 5)) {
      stop("The loss ratios are shares, such as 0.65 for 65%: the column has ",
           paste(utils::head(format(ratios[ratios > 5]), 3), collapse = ", "), ". Divide a column in percent by 100.",
           call. = FALSE)
    }
    out$loss_ratio <- ratios
  }
  out
}

# The example risk profile of a type, with a band label and a description.
xlp_example_profile <- function(type) {
  if (identical(type, "casualty")) {
    profile <- NetSimR::xl_casualty_profile
    profile <- data.frame(band = netsimr_amount(profile$policy_limit), profile, stringsAsFactors = FALSE)
    return(list(profile = profile, type = "casualty",
                description = "A simulated liability portfolio: the premium written at each policy limit."))
  }
  profile <- NetSimR::xl_property_profile
  list(profile = profile[, c("band", "sum_insured", "premium")], type = "property", data = profile,
       description = "A simulated property portfolio: bands of sum insured with their risks, average sum insured and premium.")
}

# The places of the `most` largest values of x, in their order: all of them when there are no more
xlp_largest <- function(x, most) if (length(x) <= most) seq_along(x) else sort(order(x, decreasing = TRUE)[seq_len(most)])

# The indexed losses of each year against the layer: a band shaded between the
# deductible and the exhaustion point, the losses as markers (those in the layer
# filled). Of very many losses the largest are drawn: a page is slow to draw each of
# 100,000, and those against the layer are the largest.
xlp_losses_chart <- function(detail, years, deductible, limit, dark = FALSE, most = 3000) {
  all_losses <- nrow(detail) <= most
  detail <- detail[xlp_largest(detail$indexed, most), , drop = FALSE]
  colours <- xlp_chart_colours(dark)
  plot_colours <- netsimr_plot_colours(dark)
  top <- deductible + limit
  values <- detail$indexed
  ylim <- netsimr_zero_range(c(values, deductible, if (is.finite(top)) top))
  legend <- list(list(label = "Loss in the layer", colour = colours$accent, type = "marker", pch = 19),
                 list(label = "Below the layer", colour = plot_colours$muted, type = "marker", pch = 1),
                 list(label = "Layer", colour = colours$layer, type = "bar"))
  x <- match(detail$year, years)
  # losses of the same year spread out a little, so they do not hide each other
  offset <- stats::ave(seq_along(x), x, FUN = function(i) (seq_along(i) - (length(i) + 1) / 2) * min(0.5 / length(i), 0.08))
  inside <- values > deductible
  year_names <- as.character(detail$year)
  layers <- list(
    netsimr_layer_rects(0, length(years) + 1, deductible, min(top, ylim[2]), colours$layer, "Layer", tip = FALSE),
    netsimr_layer_hline(c(deductible, if (is.finite(top) && top <= ylim[2]) top), colours$accent, key = "Layer"),
    netsimr_layer_points(x[!inside] + offset[!inside], values[!inside], plot_colours$muted, "Below the layer", pch = 1,
                         size = 0.9, labels = year_names[!inside]),
    netsimr_layer_points(x[inside] + offset[inside], values[inside], colours$accent, "Loss in the layer", pch = 19,
                         size = 0.95, lwd = 1, labels = year_names[inside])
  )
  title <- paste0("Loss in the money of the rating year", if (!all_losses) paste0(" (the ", netsimr_count(most), " largest)"))
  netsimr_chart_model(c(0.4, length(years) + 0.6), ylim, "Year", title, layers, legend,
                      dark, x_labels = years)
}

# The share of the large losses above each size, observed and fitted by the Pareto.
xlp_pareto_chart <- function(losses, threshold, alpha, dark = FALSE, estimated = FALSE) {
  x <- sort(losses)
  n <- length(x)
  grid <- exp(seq(log(threshold), log(max(x) * 1.5), length.out = 200))
  # (of very many losses, those evenly spread by the log of their rank from the largest, which draw the same line)
  at <- if (n > 3000) sort(unique(n + 1 - round(exp(seq(0, log(n), length.out = 3000))))) else seq_len(n)
  series <- list(
    list(name = "Losses (share above)", x = c(threshold, x[at]), y = c(1, (n - at) / n), colour = netsimr_palette[1], step = TRUE),
    list(name = paste0("Pareto, alpha ", formatC(alpha, format = "f", digits = 2)), x = grid, y = pareto_share_above(grid, threshold, alpha, if (estimated) n),
         colour = xlp_chart_colours(dark)$accent)
  )
  netsimr_line_chart(series, "Loss in the money of the rating year", "Share of large losses above", dark, x_log = TRUE,
                 ylim = c(0, 1.02), y_percent = TRUE)
}

# The exposure curve of the property rating: the share of the expected loss below a
# deductible of each share of the sum insured, against total losses only.
xlp_property_curve_chart <- function(curve, dark = FALSE) {
  x <- seq(0, 1, length.out = 201)
  series <- list(
    list(name = curve$label, x = x, y = mbbefd_curve(x, curve$b, curve$g), colour = xlp_chart_colours(dark)$accent),
    list(name = "Total losses only", x = x, y = x, colour = "muted", lwd = 1.5)
  )
  netsimr_line_chart(series, "Deductible as a share of the sum insured", "Share of the expected loss below it", dark,
                 ylim = c(0, 1.02), x_percent = TRUE, y_percent = TRUE)
}

# The limited expected value of the casualty claim size distribution, with the layer.
xlp_casualty_curve_chart <- function(lev, label, limits, deductible, limit, dark = FALSE) {
  top <- max(limits, if (is.finite(limit)) deductible + limit else deductible)
  x <- seq(0, top, length.out = 201)
  # (the Riebesell curve has no mean claim: it is shown as factors of the largest limit's)
  factors <- identical(label, "Riebesell curve")
  y <- if (factors) lev(x) / lev(top) else lev(x)
  series <- list(list(name = label, x = x, y = y, colour = xlp_chart_colours(dark)$accent))
  netsimr_line_chart(series, if (factors) "Limit" else "Claim size cap", if (factors) paste("Factor, over that of a limit of", netsimr_amount(top)) else "Limited expected value", dark,
                 vlines = c(deductible, if (is.finite(limit)) deductible + limit))
}

# The claim count and claim size distributions of the Programmes tab's gross portfolio, by
# the name compare_reinsurance() takes: each with its id in the simulator (and in the
# simulator's settings files, which NetDisFit's Export tab writes), the labels of its
# parameters, in the order of simulate_claims(), and their defaults (a mean claim of about
# 185,000 and about 200 claims a year, as the LogNormal and the Poisson the tab starts with).
xlp_prog_frequencies <- list(
  Poisson = list(id = "Poisson", params = "Mean (lambda)", defaults = 200),
  `Negative Binomial` = list(id = "Negative_Binomial", params = c("r (shape)", "beta (scale)"), defaults = c(100, 2)),
  `Zero-inflated Poisson` = list(id = "Zero_Inflated_Poisson", params = c("Mean (lambda)", "Extra zeros (probability)"),
                                 defaults = c(220, 0.1)),
  `Zero-inflated Negative Binomial` = list(id = "Zero_Inflated_Negative_Binomial",
                                           params = c("r (shape)", "beta (scale)", "Extra zeros (probability)"),
                                           defaults = c(110, 2, 0.1))
)
xlp_prog_severities <- list(
  LogNormal = list(id = "LogNormal", params = c("meanlog", "sdlog"), defaults = c(11, 1.5)),
  Gamma = list(id = "Gamma", params = c("shape", "scale"), defaults = c(0.5, 4e5)),
  Pareto = list(id = "Pareto", params = c("alpha", "x_m (minimum)"), defaults = c(2, 1e5)),
  Exponential = list(id = "Exponential", params = "rate", defaults = 5e-6),
  Weibull = list(id = "Weibull", params = c("shape", "scale"), defaults = c(0.7, 1.5e5)),
  Burr = list(id = "Burr", params = c("alpha", "gamma", "scale"), defaults = c(2, 1.2, 2e5)),
  `Generalised Pareto` = list(id = "Generalised_Pareto", params = c("location", "scale", "shape"), defaults = c(0, 1.2e5, 0.3)),
  Normal = list(id = "Normal", params = c("mean", "sd"), defaults = c(2e5, 5e4))
)

# The gross portfolio of the Programmes tab from the values of a simulator settings file,
# such as the one NetDisFit's Export tab saves: the `frequency` and the `severity` (each a
# `name` of the lists above and its `params`; NULL when the file leaves it out or the tab
# does not simulate it), the Pareto `slices` (a data frame of thresholds and alphas, or
# NULL) and `notes` on what was left out.
xlp_fit_from_settings <- function(v) {
  number <- function(id) {
    x <- v[[id]]
    if (is.numeric(x) && length(x) == 1 && is.finite(x)) as.numeric(x) else NA_real_
  }
  notes <- character(0)
  pick <- function(id, models, options, what) {
    if (!(is.character(id) && length(id) == 1 && !is.na(id))) return(NULL)
    at <- match(id, vapply(models, function(m) m$id, character(1)))
    if (is.na(at)) {
      notes <<- c(notes, paste0("this tab has no ", gsub("_", " ", id), " ", what))
      return(NULL)
    }
    params <- vapply(options[[id]]@paramIDs, number, numeric(1))
    if (anyNA(params)) {
      notes <<- c(notes, paste0("the file does not give every parameter of the ", names(models)[at], " ", what))
      return(NULL)
    }
    list(name = names(models)[at], params = unname(params))
  }
  frequency <- pick(v$freqDistr, xlp_prog_frequencies, freq_dist_options, "claim count")
  severity <- pick(v$sevDistr, xlp_prog_severities, sev_dist_options, "claim size")
  # the slices belong to the severity: without it they are left out
  slices <- NULL
  k <- number("pareto_slice_times")
  if (!is.null(severity) && is.finite(k) && k >= 1) {
    j <- seq_len(min(k, max_number_of_pareto_slices))
    # (the alpha in the odd fields, the threshold in the even ones)
    slices <- data.frame(threshold = vapply(paste0("slice_pareto_param_", 2 * j), number, numeric(1)),
                         alpha = vapply(paste0("slice_pareto_param_", 2 * j - 1), number, numeric(1)), row.names = NULL)
    usable <- !anyNA(slices) && all(slices$threshold > 0) && all(slices$alpha > 0) && all(diff(slices$threshold) > 0)
    if (!usable) {
      notes <- c(notes, "the Pareto slices of the file are not usable")
      slices <- NULL
    }
  }
  if (!is.null(severity) && isTRUE(v$sevCapBinary)) notes <- c(notes, "the severity cap of the file is not applied")
  # the comparison draws the Normal untruncated, with some negative claims
  if (!is.null(severity) && isTRUE(v$sevTruncateAtZero) && identical(v$sevDistr, "Normal")) {
    notes <- c(notes, "the truncation at zero of the file is not applied")
  }
  list(frequency = frequency, severity = severity, slices = slices, notes = notes)
}

# The settings file of the reinsurance pricing tool (see write_settings_file()): the
# tool, the version and the inputs it keeps with their kind. "column" inputs refer to
# columns of an uploaded file and are applied once a file with that column is read;
# each year's premium, rate index, development and inclusion are kept by year.
xlp_settings_tool <- "Reinsurance pricing tool"
xlp_settings_version <- 1L
xlp_settings_inputs <- c(
  deductible = "numeric", limit = "numeric", reinstatements = "numeric", reinstatement_rate = "numeric",
  aggregate_deductible = "numeric", rating_year = "numeric", rating_premium = "numeric", loading = "numeric",
  loss_source = "radio", loss_header = "switch", loss_sep = "radio", loss_dec = "radio",
  loss_year_col = "column", loss_amount_col = "column", first_year = "numeric", last_year = "numeric",
  inflation = "numeric", threshold = "numeric", weights = "radio", pareto_threshold = "numeric", pareto_alpha = "numeric",
  profile_source = "radio", profile_example = "select", profile_type = "radio", profile_header = "switch",
  profile_sep = "radio", profile_dec = "radio", band_col = "column", size_col = "column", premium_col = "column",
  loss_ratio_col = "column", loss_ratio = "numeric", curve = "select", curve_c = "numeric", curve_b = "numeric",
  curve_g = "numeric", severity = "select", severity_p1 = "numeric", severity_p2 = "numeric", severity_p3 = "numeric",
  severity_tail = "switch", severity_tail_threshold = "numeric", severity_tail_alpha = "numeric",
  experience_method = "radio", experience_weight = "slider", full_credibility = "numeric",
  prog_frequency = "select", prog_severity = "select", prog_f1 = "numeric", prog_f2 = "numeric", prog_f3 = "numeric",
  prog_s1 = "numeric", prog_s2 = "numeric", prog_s3 = "numeric", prog_n = "numeric", prog_level = "select",
  prog_loading = "numeric", prog_coc = "numeric", prog_seed = "numeric",
  srch_retentions = "text", srch_limits = "text", srch_shares = "text", srch_commission = "numeric", srch_reinstatements = "text",
  srch_objective = "select", srch_sd = "numeric", srch_minimum = "numeric", srch_capital = "numeric", srch_budget = "numeric",
  cat_settings_inputs, cat_years = "numeric", cat_reinstatement_rate = "numeric", cat_aggregate_deductible = "numeric", cat_load = "radio",
  cat_sd_load = "numeric", cat_coc = "numeric", cat_level = "select", cat_expenses = "numeric", rnw_text = "textarea"
)

# The terms of the programmes of a comparison, for the report: their names need not say them
xlp_programme_terms_table <- function(cmp) {
  premium <- function(x, otherwise) if (is.null(x$premium)) otherwise else paste(netsimr_amount(x$premium), "given")
  rows <- lapply(names(cmp$programmes), function(name) {
    p <- cmp$programmes[[name]]
    s <- p$surplus
    x <- p$xl
    l <- p$stop_loss
    paid <- function(terms) paste0(", ", paste(xlp_treaty_terms_text(terms), collapse = ", "))
    list(name,
         if (is.null(s)) netsimr_dash else paste0(netsimr_fmt(s$lines), if (s$lines == 1) " line above " else " lines above ", netsimr_amount(s$retention), paid(s)),
         if (is.null(p$quota_share)) netsimr_dash else paste0(netsimr_percent_typed(p$quota_share), paid(p)),
         if (is.null(x)) netsimr_dash else paste0(xlp_layer_label(x$deductible, x$limit), ", ", xlp_reinstatement_text(x$reinstatements, x$reinstatement_rate), if (isTRUE(x$reinstatement_time)) " pro rata to amount and time",
                                                  if (!is.null(x$aggregate_deductible)) paste0(", annual aggregate deductible ", netsimr_amount(x$aggregate_deductible)),
                                                  ", premium ", premium(x, "priced")),
         if (is.null(l)) netsimr_dash else paste0(xlp_layer_label(l$attachment, l$limit), ", premium ", premium(l, "priced")))
  })
  list(header = c("Programme", "Surplus treaty", "Quota share", "Layer", "Stop loss"), rows = rows,
       note = paste0("In the order they apply. Priced: the expected loss with the reinsurer's loading of ", netsimr_percent_typed(cmp$loading), " of the premium."))
}

# The commission and the loss ratio terms of a quota share or a surplus treaty in words, one for each
xlp_treaty_terms_text <- function(p) {
  percent <- netsimr_percent_typed
  s <- p$sliding_scale
  profit <- p$profit_commission
  corridor <- p$loss_corridor
  last <- length(s$commission)
  c(if (is.null(s)) paste("commission", percent(or_default(p$commission, 0))) else
      paste0("commission sliding from ", percent(s$commission[1]), " up to a loss ratio of ", percent(s$loss_ratio[1]), " to ", percent(s$commission[last]), " from ", percent(s$loss_ratio[last])),
    if (!is.null(profit)) paste0("profit commission ", percent(profit$share), " after ", percent(or_default(profit$expenses, 0)), " expenses"),
    if (!is.null(corridor)) paste0(percent(or_default(corridor$share, 1)), " kept of the losses from a loss ratio of ", percent(corridor$from), " to ", percent(corridor$to)),
    if (!is.null(p$loss_ratio_cap)) paste("losses capped at a loss ratio of", percent(p$loss_ratio_cap)))
}

# The loss ratio and the commissions of each surplus treaty and quota share of a comparison, over the simulated
# years; NULL when every one has a flat commission and nothing else, which its terms say already
xlp_treaty_table <- function(cmp) {
  t <- cmp$treaties
  special <- vapply(cmp$programmes, function(p) {
    any(vapply(list(p, p$surplus), function(x) any(c("sliding_scale", "profit_commission", "loss_corridor", "loss_ratio_cap") %in% names(x)), logical(1)))
  }, logical(1))
  if (is.null(t) || !any(special)) return(NULL)
  rows <- lapply(seq_len(nrow(t)), function(i) {
    spread <- if (t$commission_high[i] - t$commission_low[i] > 1e-9) paste(netsimr_percent(t$commission_low[i]), "to", netsimr_percent(t$commission_high[i])) else netsimr_dash
    list(t$programme[i], t$treaty[i], netsimr_amount(t$ceded_premium[i], scale = t$ceded_premium), netsimr_percent(t$loss_ratio[i]), netsimr_percent(t$loss_ratio_paid[i]),
         netsimr_percent(t$commission[i]), spread, netsimr_percent(t$profit_commission[i]))
  })
  list(header = c("Programme", "Treaty", "Ceded premium", "Loss ratio", "Paid by the reinsurer", "Commission", "In 9 years of 10", "Profit commission"), rows = rows, stack = TRUE,
       note = paste("Means over the simulated years, as shares of the ceded premium. Paid by the reinsurer: the loss ratio after the loss corridor and the cap.",
                    "The commissions go by it, year by year, so a sliding commission's mean is not the one at the mean loss ratio."))
}

# The reinstatements of a layer in words: "1 reinstatement at 100%"
xlp_reinstatement_text <- function(n, rate) {
  if (n == 0) return("no reinstatements")
  paste0(if (is.finite(n)) format(n) else "unlimited", " reinstatement", if (n != 1) "s", " at ", netsimr_percent_typed(rate))
}

# The claim size distribution of a casualty exposure rating with its parameters, as the
# report and downloads state it: "Gamma (shape = 0.6, scale = 3e+05)".
xlp_severity_text <- function(severity) {
  tails <- severity$tails
  paste0(severity$label, " (", paste(names(severity$params), pricing_param_text(severity$params), sep = " = ", collapse = ", "), ")",
         if (!is.null(tails) && nrow(tails)) paste0(" with a Pareto tail above ", paste0(
           format(tails$threshold, big.mark = ",", scientific = FALSE, trim = TRUE), " (alpha ", pricing_param_text(tails$alpha), ")",
           collapse = ", then above ")))
}

# The exposure rating's bands for a download, with the claim sizes of a casualty rating.
xlp_exposure_download <- function(e) {
  if (is.null(e)) return(NULL)
  bands <- e$bands
  if (!identical(e$type, "property")) bands$claim_sizes <- xlp_severity_text(e$severity)
  bands
}

# The payback of a layer in years, or "none" when the layer is expected to have no losses
# (the premium is then never paid back by the losses: technical_premium() gives Inf)
xlp_payback_text <- function(payback) {
  if (length(payback) != 1 || !is.finite(payback)) "none (no expected loss)" else paste(formatC(payback, format = "f", digits = 1), "years")
}

# Whether a layer has annual terms: an aggregate deductible, or a limit on its reinstatements
xlp_annual_terms <- function(layer) is.finite(layer$aggregate_limit) || layer$aggregate_deductible > 0
