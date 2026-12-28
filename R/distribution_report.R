##############
#Report of the distribution fitting tool
##############

#' Writes the report of the distribution fitting tool
#'
#' @description An HTML page with the fits of each analysis that has been run: its
#'   figures, its table of fitted distributions and its charts, as on the tool's tabs.
#' @param file The path of the HTML file to write.
#' @param r A list with the \code{source} of the data, its \code{rows} and
#'   \code{columns}, and, for each analysis that has run (\code{frequency},
#'   \code{severity}, \code{sliced}, \code{piecewise}, \code{exposure} and \code{limits}; \code{NULL} otherwise), a list
#'   with its \code{settings} (labels and values), a \code{headline} (a \code{label}, a
#'   \code{value} and a \code{note}) for the key results, its \code{tiles}, its
#'   \code{table} (the arguments of \code{netsimr_html_table()}, with the columns of text in
#'   \code{text_cols}) and its \code{charts}, each a list with a \code{draw} function of
#'   the theme (\code{TRUE} for dark), an \code{alt} text, a \code{title}, a
#'   \code{note} and, optionally, \code{wide = TRUE} to draw it across the page. The
#'   severity may also hold \code{cte}, the table of conditional tail expectations, and
#'   \code{hill}, the Hill plot.
#' @param generated The time shown on the report.
#' @return \code{file}, invisibly.
#' @noRd
write_distribution_report <- function(file, r, generated = Sys.time(), sign_off = NULL) {
  parts <- c(frequency = "Frequency", severity = "Severity", sliced = "Sliced severity", piecewise = "Piecewise Pareto",
             exposure = "Exposure curve", limits = "Increased limits factors")
  omitted <- netsimr_report_omitted(stats::setNames(r[names(parts)], parts))
  parts <- parts[vapply(names(parts), function(part) !is.null(r[[part]]) && !inherits(r[[part]], "error"), logical(1))]
  count <- function(n) format(n, big.mark = ",", scientific = FALSE)

  headlines <- lapply(unname(r[names(parts)]), function(a) a$headline)
  headlines <- Filter(Negate(is.null), headlines)
  tiles <- c(
    list(Data = list(value = if (is.null(r$rows)) netsimr_dash else paste(count(r$rows), "rows"), note = r$source)),
    stats::setNames(lapply(headlines, function(h) list(value = h$value, note = h$note)),
                    vapply(headlines, function(h) h$label, character(1)))
  )
  key <- list(id = "key-results", title = "Key results", content = tagList(
    netsimr_report_tiles(tiles),
    if (length(parts) == 0 && is.null(omitted)) div(class = "callout callout-warning", tags$ul(tags$li(
      "No analysis has been run. Choose the columns on a tab of the tool and click Run analysis, then save the report again.")))
  ))

  settings <- list(id = "settings", title = "Data and settings", content = netsimr_report_settings(c(
    list(Data = list(Source = r$source, Rows = if (!is.null(r$rows)) count(r$rows),
                     Columns = if (!is.null(r$columns)) count(r$columns))),
    stats::setNames(lapply(names(parts), function(part) r[[part]]$settings), unname(parts))
  )))

  intros <- c(
    frequency = "The distributions fitted to the claim counts by maximum likelihood.",
    severity = "The distributions fitted to the claim sizes by maximum likelihood.",
    sliced = "A LogNormal body with one or two Pareto tails above the slicing points.",
    piecewise = "A Pareto in each layer between the thresholds.",
    exposure = "An MBBEFD exposure curve fitted by maximum likelihood to the losses as shares of their sums insured.",
    limits = "What the same policy costs at other limits, from the mean claim up to each limit of a fitted severity."
  )
  analyses <- lapply(names(parts), function(part) {
    a <- r[[part]]
    list(id = part, title = parts[[part]], content = tagList(
      tags$p(class = "section-intro", intros[[part]]),
      if (length(a$tiles) > 0) netsimr_report_tiles(a$tiles),
      netsimr_report_html_table(a$table, switch(part, exposure = "Curves compared", limits = "Factors", "Fitted distributions"),
                                if (is.null(a$text_cols)) 1 else a$text_cols),
      netsimr_report_chart_rows(a$charts),
      if (!is.null(a$cte)) netsimr_report_html_table(a$cte, "Conditional tail expectations"),
      if (!is.null(a$hill)) netsimr_report_chart_rows(list(c(a$hill, wide = TRUE)))
    ))
  })

  guide <- list(id = "how-to-read", title = "How to read this report", content = div(class = "callout", tags$ul(
    tags$li("Each analysis is the one last run on its tab of the tool, with the columns and options under Data and settings."),
    tags$li("Frequency: the AIC weighs the fit against the number of parameters, and the lowest is the best. ",
            "A zero-inflated model adds periods without a claim to a Poisson or a Negative Binomial."),
    tags$li("Severity: the model marked has the lowest AIC, as for the frequency. The K-S distance is the largest gap between a fitted and the empirical cumulative distribution; the ",
            "Anderson-Darling statistic weighs the tails more. For both, lower is closer. The Q-Q plot shows how ",
            "the tail fits, the P-P plot the body."),
    tags$li("The conditional tail expectation at a level is the mean claim above that percentile; a Hill plot that is ",
            "level shows a Pareto tail, with the alpha it reads."),
    tags$li("The sliced and piecewise models fit Pareto tails above the points chosen in the tool: move them there ",
            "and save the report again to compare."),
    tags$li("Exposure curve: G(d) is the share of a risk's expected loss below a deductible of d times its sum insured. ",
            "The fit allows for losses below their deductibles that were not reported, and for losses paid at a limit."),
    if (!is.null(r$limits)) tags$li("Increased limits factors: the claims cost at a limit over that at the basic limit. They take the number of claims to be the same at every limit."),
    tags$li("The tool's Export tab sends a fitted frequency and severity to NetSimulator, the claims simulator.")
  )))

  netsimr_write_report(file, "Distribution Fitting Report", "NetDisFit by NetSimR",
                       c(list(key, settings), analyses, if (!is.null(omitted)) list(omitted), list(guide)),
                       accent = c(glow = "rgba(167, 139, 250, 0.35)", dark = "#1e1b4b", middle = "#4c1d95", bright = "#7c3aed",
                                  eyebrow = "#c4b5fd"),
                       generated = generated, sign_off = sign_off)
}
