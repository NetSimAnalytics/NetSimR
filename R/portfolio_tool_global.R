#' Run the portfolio capital application
#'
#' @description Opens NetCapital, a shiny application for the capital of a
#'   portfolio of several lines of business: each line's annual losses are
#'   simulated from a frequency and a severity, or uploaded (simulated by the
#'   claims simulator or another model), a catastrophe model's losses can be a line
#'   of their own, and they are joined by a Gaussian, t, Gumbel or survival Clayton
#'   copula with a correlation for every pair of lines or a matrix, or keep the
#'   order of the years they were uploaded in. It gives the value at
#'   risk and tail value at risk of each line and of the total, the
#'   diversification benefit, each line's share of the capital (co-TVaR) and its
#'   return on it, charts and a report.
#' @return A shiny app object. Printing it, as happens when the function is
#'   called at the console, opens the application; it can also be passed to
#'   \code{shiny::runApp()}.
#' @seealso \code{\link{simulate_portfolio}}, the function behind the
#'   application; \code{\link{return_on_capital}}; \code{\link{run_shiny_simulator}}, whose simulated losses it can
#'   take, and the package's other applications.
#' @export
#' @examples
#' if (interactive()) {
#'   run_shiny_portfolio_tool()
#' }
run_shiny_portfolio_tool <- function() {
  shinyApp(ui = portfolio_tool_UI, server = portfolio_tool_Server, onStart = shiny_tool_on_start)
}

# Internal helpers for the portfolio tool.

# The most lines a portfolio of the tool can have.
pfo_max_lines <- 8L

# The claim count and claim size distributions a line can have, by their names in
# simulate_claims(), with the labels and defaults of their parameters.
# (the most claims a year that a line's losses are simulated from, on average)
pfo_max_claims <- 1e7
pfo_frequencies <- list(
  Poisson = list(params = "Mean (lambda)", defaults = 10),
  `Negative Binomial` = list(params = c("r (shape)", "beta (scale)"), defaults = c(4, 2.5))
)
pfo_severities <- list(
  LogNormal = list(params = c("meanlog", "sdlog"), defaults = c(8, 1.2)),
  Gamma = list(params = c("shape", "scale"), defaults = c(2, 5000)),
  Pareto = list(params = c("alpha", "x_m (minimum)"), defaults = c(1.8, 20000)),
  Exponential = list(params = "rate", defaults = 1e-4)
)

# The lines of a new portfolio: motor, property and liability.
pfo_default_lines <- data.frame(
  name = c("Motor", "Property", "Liability", "Marine", "Health", "Line 6", "Line 7", "Line 8"),
  frequency = c("Poisson", "Poisson", "Negative Binomial", "Poisson", "Poisson", "Poisson", "Poisson", "Poisson"),
  f1 = c(50, 5, 4, 3, 200, 10, 10, 10),
  f2 = c(NA, NA, 2, NA, NA, NA, NA, NA),
  severity = c("LogNormal", "Pareto", "LogNormal", "Pareto", "Gamma", "LogNormal", "LogNormal", "LogNormal"),
  s1 = c(8, 1.8, 9, 1.5, 2, 8, 8, 8),
  s2 = c(1, 20000, 1.5, 50000, 500, 1.2, 1.2, 1.2),
  stringsAsFactors = FALSE
)

# The levels of the value at risk the tool offers.
pfo_levels <- c("99.5% (1 in 200)" = "0.995", "99% (1 in 100)" = "0.99", "99.9% (1 in 1,000)" = "0.999",
                "90% (1 in 10)" = "0.9")

# The colours of the portfolio charts, for the light or dark theme.
pfo_chart_colours <- function(dark = FALSE) {
  if (isTRUE(dark)) {
    list(accent = "#4ade80", accent_soft = "#4ade808c", points = "#4ade8040", var = "#f87171", muted = "#94a3b8")
  } else {
    list(accent = "#15803d", accent_soft = "#15803d59", points = "#15803d2e", var = "#dc2626", muted = "#64748b")
  }
}

# The correlation matrix of the lines from the inputs: one correlation for every pair, or the
# values above the diagonal of a matrix, by row (r12, r13, ..., r23, ...).
pfo_correlation_matrix <- function(k, upper) {
  R <- diag(k)
  if (length(upper) == 1) {
    R[upper.tri(R)] <- upper
  } else {
    R[lower.tri(R)] <- upper
    R <- t(R)
  }
  R[lower.tri(R)] <- t(R)[lower.tri(R)]
  R
}

# Each line's losses from an uploaded table: the chosen columns, as numbers; a line must
# have a finite loss in every row.
# The columns of uploaded losses taken for lines without a choice: every numeric column
# but a simulation number or a total (such as the total column of this tool's own
# simulated losses), at most the most lines.
pfo_guess_columns <- function(numbers) {
  # (not counts, largest claims or reinstatements, as in the claims simulator's download, and
  # its gross claims beside its total claims, the same line before the layers. A line of
  # Accountants or Identity theft is not a count or an identifier)
  other <- paste0("^(sim|simulation|year|id|index|row)s?([^a-z]|id|no|num|number|index|year|$)|^total$|",
                  "(^|[^a-z]|claim|loss)counts?([^a-z]|$)|number_of|largest|reinstatement")
  losses <- numbers[!grepl(other, numbers, ignore.case = TRUE)]
  # (a line is its net claims, where the file has them)
  if ("net_claims" %in% losses) losses <- setdiff(losses, c("gross_claims", "total_claims"))
  if ("total_claims" %in% losses) losses <- setdiff(losses, "gross_claims")
  utils::head(losses, pfo_max_lines)
}

# Several files of simulated losses side by side, with a column for each of theirs and the attributes `lines`, those
# taken for the lines, and `files`, the file each column is from. A file with one line gives it its name (without the
# extension); the other columns are named "file: column", as two files can have the same ones.
pfo_join_files <- function(tables, files, dec = ".") {
  rows <- vapply(tables, nrow, integer(1))
  if (length(unique(rows)) > 1) {
    stop("The files must have the same number of years, one per row: ", paste0(files, " has ", netsimr_count(rows), collapse = ", "), ".", call. = FALSE)
  }
  labels <- make.unique(sub("[.][^.]*$", "", files), sep = " ")
  taken <- lapply(tables, function(df) pfo_guess_columns(netsimr_numeric_columns(df, dec)))
  columns <- Map(function(df, label, line) ifelse(length(line) == 1 & names(df) == line[1], label, paste0(label, ": ", names(df))), tables, labels, taken)
  lines <- unlist(Map(function(df, names, line) names[names(df) %in% line], tables, columns, taken), use.names = FALSE)
  out <- do.call(data.frame, c(unname(lapply(tables, as.list)), list(check.names = FALSE, stringsAsFactors = FALSE)))
  names(out) <- make.unique(unlist(columns, use.names = FALSE), sep = " ")
  structure(out, lines = lines, files = stats::setNames(rep(files, lengths(columns)), names(out)))
}

# The uploaded files for the sign-off, each with a fingerprint of its own: one, still to be uploaded, or several
pfo_sign_files <- function(files) {
  if (length(files$name) < 2) return(list(upload_file = files))
  stats::setNames(lapply(seq_along(files$name), function(i) list(name = files$name[i], datapath = files$datapath[i])),
                  c("upload_file", paste0("upload_file_", seq_along(files$name)[-1])))
}

# Simulated years in a random order, the same for the same seed
pfo_mix_years <- function(losses, seed) {
  netsimr_local_seed(seed)
  losses[sample.int(length(losses))]
}

# What to know of uploaded lines that already have a dependence, which a copula replaces: NULL when it could be chance.
pfo_file_dependence_note <- function(losses, files = 1) {
  if (length(losses) < 2) return(NULL)
  R <- portfolio_rank_correlation(losses)
  R[!upper.tri(R)] <- 0
  most <- which.max(abs(R))
  if (abs(R[most]) < max(0.05, 4 / sqrt(length(losses[[1]])))) return(NULL)
  pair <- names(losses)[arrayInd(most, dim(R))]
  paste0("The years of the uploaded lines already go together: ", pair[1], " and ", pair[2], " have a correlation of ", netsimr_fmt(R[most], 2),
         if (sum(R != 0) > 1) ", the most of any pair", ". A copula replaces that dependence. If they were simulated together, choose As uploaded on the Dependence tab to keep it.",
         if (files > 1) " If each file was simulated on its own, it comes from the same seed, and a copula is right.")
}

pfo_upload_lines <- function(df, columns, dec = ".", least = 2) {
  columns <- intersect(columns, names(df))
  if (length(columns) < least) {
    stop("Choose at least ", if (least == 1) "one column, one per line." else "two columns, one per line (one is enough beside a catastrophe line).",
         call. = FALSE)
  }
  total <- columns[tolower(columns) == "total"]
  if (length(total) > 0) {
    stop("Leave out the column '", total[1], "': a total of the lines would count them twice, and the tool adds them up itself.",
         call. = FALSE)
  }
  values <- lapply(columns, function(column) netsimr_as_numeric(df[[column]], dec))
  bad <- columns[vapply(values, function(v) anyNA(v) || any(!is.finite(v)), logical(1))]
  if (length(bad) > 0) {
    first <- which(!is.finite(values[[match(bad[1], columns)]]))[1]
    stop("Every row needs a loss in each line's column: ", paste0("'", bad, "'", collapse = ", "),
         if (length(bad) == 1) " has" else " have", " missing or non-numeric values (the first in row ", first,
         if (length(bad) > 1) paste0(" of '", bad[1], "'"), ").", call. = FALSE)
  }
  if (nrow(df) < 1000) {
    stop("The file has ", nrow(df), if (nrow(df) == 1) " row" else " rows", ": the capital needs at least 1,000 simulations, one per row.",
         call. = FALSE)
  }
  stats::setNames(values, columns)
}

# Capital by line: each line's value at risk on its own (bars) and its share of the
# portfolio's TVaR (co-TVaR, a line).
pfo_capital_chart <- function(summary, level, dark = FALSE) {
  colours <- pfo_chart_colours(dark)
  lines <- summary[summary$line != "total", ]
  label <- paste0(format(100 * level), "%")
  netsimr_category_chart(lines$line, bars = list(name = paste("TVaR on its own,", label), values = lines$tvar,
                                             colour = colours$accent_soft),
                     lines = list(list(name = paste("Allocated TVaR (co-TVaR),", label), values = lines$capital,
                                       colour = netsimr_palette[1])),
                     x_title = "Line", y_title = "Amount", dark = dark)
}

# The distribution of the portfolio's total losses, with its mean, value at risk and tail
# value at risk. With a heavy tail the worst few years, many times the TVaR, would leave the others
# in one or two bars: they are left out, and the axis says how many.
pfo_total_chart <- function(total, var, tvar, dark = FALSE) {
  colours <- pfo_chart_colours(dark)
  top <- max(1.25 * tvar, stats::quantile(total, 0.999, names = FALSE))
  beyond <- if (top > 0 && max(total) > 1.5 * top) sum(total > top) else 0
  h <- graphics::hist(if (beyond > 0) total[total <= top] else total, breaks = 80, plot = FALSE)
  chart <- netsimr_histogram_chart(h$breaks, h$counts, "Total annual loss", "Simulations", dark)
  if (beyond > 0) chart$x_title <- paste0("Total annual loss (", netsimr_count(beyond), " larger ", if (beyond == 1) "year" else "years", " not drawn)")
  keys <- c(paste("Mean", netsimr_amount(mean(total))), paste("VaR", netsimr_amount(var)), paste("TVaR", netsimr_amount(tvar)))
  chart$layers <- c(chart$layers, list(netsimr_layer_vline(mean(total), colours$muted, lty = 2, lwd = 1.5, key = keys[1]),
                                       netsimr_layer_vline(var, colours$var, lty = 2, lwd = 1.8, key = keys[2]),
                                       netsimr_layer_vline(tvar, colours$var, lty = 3, lwd = 1.8, key = keys[3])))
  chart$legend <- list(list(label = keys[1], colour = colours$muted, type = "line", lty = 2),
                       list(label = keys[2], colour = colours$var, type = "line", lty = 2),
                       list(label = keys[3], colour = colours$var, type = "line", lty = 3))
  chart$y_format <- list(type = "count")
  chart
}

# The dependence of two lines: each simulation's rank of their losses, as shares from 0 to 1.
# Independent lines fill the square evenly; dependent ones gather along the diagonal, and a t
# copula's in its corners. At most 5,000 simulations are drawn. Tied losses, such as the years
# in which a line has no claims, are put in a random order, so that they show as a band and not
# as a line; that order comes from a seed of the chart's own, so the chart, and the report that
# holds it, are the same each time the same results are drawn, and the session's random numbers
# are left as they were.
pfo_rank_chart <- function(x, y, x_name, y_name, dark = FALSE) {
  colours <- pfo_chart_colours(dark)
  n <- length(x)
  netsimr_local_seed(1)
  u <- (rank(x, ties.method = "random") - 0.5) / n
  v <- (rank(y, ties.method = "random") - 0.5) / n
  shown <- if (n > 5000) round(seq(1, n, length.out = 5000)) else seq_len(n)
  layers <- list(
    netsimr_layer_points(u[shown], v[shown], colours$points, "Simulation", pch = 16, size = 0.45, lwd = 1),
    netsimr_layer_rects(0.95, 1, 0.95, 1, NA, border = colours$var, border_auto = FALSE, lwd = 1.2, tip = FALSE)
  )
  netsimr_chart_model(c(0, 1), c(0, 1), paste("Rank of", x_name), paste("Rank of", y_name), layers, dark = dark,
                      x_format = list(type = "amount", digits = 3), y_format = list(type = "amount", digits = 3))
}

# The settings file of the portfolio tool (see write_settings_file()): the inputs it keeps
# with their kind; each line's name, distributions and parameters, the correlation matrix
# and the uploaded columns are kept as vectors.
pfo_settings_tool <- "Portfolio capital tool"
pfo_settings_version <- 1L
pfo_settings_inputs <- c(
  line_source = "radio", n_lines = "numeric", upload_header = "switch", upload_sep = "radio", upload_dec = "radio",
  copula = "radio", copula_df = "numeric", corr_mode = "radio", corr_all = "numeric", n_sims = "numeric",
  upload_order = "radio", level = "select", seed = "numeric", allocation_measure = "radio", roc_measure = "radio", roc_method = "select", roc_target = "numeric", cat_name = "text", cat_settings_inputs
)

# The copulas the tool offers, and the name of one in a sentence or a tile
pfo_copulas <- c("Gaussian" = "gaussian", "t" = "t", "Gumbel" = "gumbel", "Survival Clayton" = "survival clayton")
pfo_copula_label <- function(copula, df = NULL) {
  if (copula == "as given") return("None, the years as uploaded")
  if (copula == "t") paste0("t, ", format(df), " degrees of freedom") else names(pfo_copulas)[match(copula, pfo_copulas)]
}

# The capital of the total at each return period, in years, and how far it rests on the simulations: the
# VaR and its 95% range (the ranks between which a quantile lies, by the binomial distribution of the
# years above it), the TVaR and its standard error, and the lines' own VaR. The upper end is NA when there
# are too few years to have one. A catastrophe table of fewer years than the simulations (`p$table_years`) is
# repeated in them, so the range and the error are those of its own years.
pfo_return_periods <- function(p, periods = c(5, 10, 20, 50, 100, 200, 500, 1000)) {
  n <- p$n
  own <- min(n, p$table_years)
  sorted <- lapply(p$losses, sort)
  do.call(rbind, lapply(periods, function(period) {
    level <- round(1 - 1 / period, 12)
    var <- vapply(sorted, stats::quantile, numeric(1), probs = level, names = FALSE)
    worst <- max(1, ceiling(n * (1 - level) - 1e-9))
    tail <- sorted$total[(n - worst + 1):n]
    ends <- stats::qbinom(c(0.025, 0.975), own, level) + c(0, 1)
    at <- if (own < n) c(floor((ends[1] - 1) / own * n) + 1, ceiling(ends[2] / own * n)) else ends
    beyond <- own * (1 - level)
    alone <- sum(var[names(var) != "total"])
    data.frame(return_period = period, var = var[["total"]], var_low = sorted$total[max(at[1], 1)], var_high = if (ends[2] > own) NA_real_ else sorted$total[at[2]], tvar = mean(tail),
               tvar_se = if (worst > 1 && beyond > 1 + 1e-9) sqrt((stats::var(tail) + level * (mean(tail) - var[["total"]])^2) / min(worst, beyond)) else NA_real_,
               stand_alone_var = alone, diversification = if (alone > 0) 1 - var[["total"]] / alone else NA_real_)
  }))
}

# The return periods as a table
pfo_return_table <- function(p) {
  r <- pfo_return_periods(p)
  money <- function(x) netsimr_amount(x, scale = r$var)
  list(header = c("Return period", "VaR", "95% range of the VaR", "TVaR", "Standard error of the TVaR", "Lines' VaR", "Diversification"),
       rows = lapply(seq_len(nrow(r)), function(i) {
         list(paste("1 in", netsimr_count(r$return_period[i])), money(r$var[i]),
              if (is.na(r$var_high[i])) paste("From", money(r$var_low[i])) else paste(money(r$var_low[i]), "to", money(r$var_high[i])),
              money(r$tvar[i]), money(r$tvar_se[i]), money(r$stand_alone_var[i]), netsimr_percent(r$diversification[i]))
       }),
       note = paste0("The range and the standard error are those of the simulation alone, from ",
                     if (isTRUE(p$table_years < p$n)) paste0("the ", netsimr_count(p$table_years), " years of the catastrophe table, which the ", netsimr_count(p$n), " simulations repeat") else
                       paste(netsimr_count(p$n), "years"), ", taken as independent: not of the ",
                     "lines' parameters or the choice of copula. ", if (isTRUE(p$table_years < p$n)) "A table of more years narrows them, more simulations do not." else
                       "More simulations narrow them.", " With a heavy tail the error of a TVaR of few years can be larger ",
                     "than they show."))
}

# How often the lines' worst years come together, a row for each pair
pfo_dependence_table <- function(p) {
  d <- p$dependence
  list(header = c("Pair", "Correlation", "Kendall's tau", "Tail dependence", "Worst 5% shared", "Worst 1% shared"),
       rows = lapply(seq_len(nrow(d)), function(i) {
         list(paste(d$line[i], "and", d$with[i]), netsimr_fmt(d$correlation[i], 3), if (is.na(d$tau[i])) netsimr_dash else netsimr_fmt(d$tau[i], 3), netsimr_percent(d$tail_dependence[i]),
              netsimr_percent(d$shared_95[i]), netsimr_percent(d$shared_99[i]))
       }),
       note = paste("Worst 5% shared: of the years in the worst 5% of one line, the share that are in the other's worst 5% too, in this run (5% if the",
                    "lines were independent).", if (identical(p$copula, "as given")) paste("The correlation is the one of a Gaussian copula with the rank",
                    "correlation of the years as uploaded, which use no copula.") else
                      "The tail dependence is what that share tends to at ever rarer levels: 0 for the Gaussian copula."))
}

# The copulas compared: the capital under each, and each line's share of it
pfo_copula_table <- function(x) {
  s <- x$summary
  label <- paste0(format(100 * x$level), "%")
  list(header = c("Copula", "Tail dependence", paste("VaR", label), paste("TVaR", label), "Diversification", paste("Share of", x$allocation$line)),
       rows = lapply(seq_len(nrow(s)), function(i) {
         c(list(pfo_copula_label(s$copula[i], x$df), netsimr_percent(s$tail_dependence[i]), netsimr_amount(s$var[i], scale = s$var),
                netsimr_amount(s$tvar[i], scale = s$tvar), netsimr_percent(s$diversification[i])),
           as.list(netsimr_percent(x$allocation[[s$copula[i]]])))
       }),
       note = paste(c(if ("as given" %in% s$copula) "The first row is the years as uploaded, and the copulas have the rank correlations of those.",
                      "The same simulated lines joined by each copula at the same strength (Kendall's tau). The spread between the rows is the part of the capital that rests",
                      "on the choice of copula, and the simulation error (see the capital by return period), which a small difference may be.",
                      "Tail dependence: the mean over the pairs of lines.", x$notes), collapse = " "))
}

# A note when the TVaR and its allocation rest on few simulated years (the 0.1% worst of
# 1,000 years is one year), NULL otherwise.
pfo_tail_note <- function(p) {
  years <- p$tail_years
  if (is.null(years) || years >= 20) return(NULL)
  paste0("The TVaR and its allocation are the mean of only ", years, " simulated year", if (years > 1) "s", " beyond the VaR: ",
         "run more simulations for steadier figures (about ", format(ceiling(20 / (1 - p$level)), big.mark = ",", scientific = FALSE),
         " for 20 years at this level).")
}

# The settings of a run of the Capital tab, as columns for its downloads: what produced the
# figures.
pfo_run_settings <- function(r) {
  p <- r$portfolio
  data.frame(level = p$level, copula = p$copula, df = if (identical(p$copula, "t")) p$df else NA_real_, simulations = p$n,
             seed = if (is.null(r$spec$seed)) NA_real_ else r$spec$seed, source = r$spec$source, check.names = FALSE,
             stringsAsFactors = FALSE)
}

# The standard formula's segments with a total row, for its CSV and the workbook.
pfo_sf_download <- function(s) {
  b <- s$by_segment
  t <- s$total
  total <- b[1, , drop = FALSE]
  total[1, ] <- NA
  total$name <- "Total"
  total$premium <- sum(b$premium)
  total$reserve <- sum(b$reserve)
  total$sd <- t[["sd"]]
  total$volume <- t[["volume"]]
  total$capital <- t[["capital"]]
  out <- rbind(b, total)
  rownames(out) <- NULL
  out
}

# The standard formula's totals as the tab's tiles show them.
pfo_sf_totals <- function(s) {
  t <- s$total
  data.frame(measure = c("Capital requirement", "Combined standard deviation", "Volume measure", "Premium risk alone",
                         "Reserve risk alone", "Segments on their own", "Diversification"),
             value = c(t[["capital"]], t[["sd"]], t[["volume"]], s$premium_risk, s$reserve_risk, t[["standalone"]],
                       t[["diversification"]]), check.names = FALSE, stringsAsFactors = FALSE)
}

# The portfolio of a run's `spec`. Each line goes to worker processes when that is expected to be
# faster ("auto" of simulate_claims(), with the same results), which takes a run of some seconds a
# line; never in a web browser, where none can be started. A run that fails with them, as on a
# computer that does not let R start any, is run again without, which also gives the error of a
# line that cannot be simulated.
pfo_simulate <- function(spec, parallel = netsimr_tool_parallel()) {
  lines <- lapply(spec$lines, function(line) if (is.list(line)) c(line, list(parallel = parallel)) else line)
  run <- function(lines) simulate_portfolio(lines, correlation = spec$correlation, copula = spec$copula, df = spec$df, n = spec$n,
                                            level = spec$level, seed = spec$seed)
  if (identical(parallel, FALSE)) return(run(lines))
  tryCatch(run(lines), error = function(e) pfo_simulate(spec, parallel = FALSE))
}
