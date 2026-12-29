##############
#Report of the portfolio capital tool
##############

# What each line of a run is: its claim count and claim size distributions with their parameters, or the
# file its losses are from, and the catastrophe line's table and layer. For the report and the workbook.
pfo_line_rows <- function(spec, lines) {
  described <- spec$described
  # (100000, not 1e+05)
  text_of <- function(name, params) {
    number <- function(x) format(x, digits = 10, scientific = if (abs(x) >= 1e-6 && abs(x) < 1e15) FALSE else NA)
    paste0(name, " (", paste(vapply(params, number, ""), collapse = ", "), ")")
  }
  rows <- if (!is.null(described)) {
    netsimr_report_frame(Line = names(described),
          `Claim count` = vapply(described, function(l) text_of(l$frequency, l$frequency_params), character(1)),
          `Claim size` = vapply(described, function(l) text_of(l$severity, l$severity_params), character(1)), row.names = NULL)
  } else {
    # (of several files, the one each line is from)
    netsimr_report_frame(Line = lines, Source = if (is.null(spec$files)) rep(spec$source, length(lines)) else unname(spec$files[lines]))
  }
  cat_line <- spec$catastrophe
  if (!is.null(cat_line)) {
    text <- paste0(cat_line$source, ", ", or_default(cat_line$layer, "gross"), if (!is.null(cat_line$years)) paste0(", ", netsimr_count(cat_line$years), " years"), " (gross average annual loss ", netsimr_amount(cat_line$gross_mean), ")")
    if (!is.null(described)) rows <- rbind(rows, netsimr_report_frame(Line = cat_line$name, `Claim count` = "Catastrophe table", `Claim size` = text)) else
      rows$Source[rows$Line == cat_line$name] <- text
  }
  rows
}

# Writes the portfolio tool's report: the capital of the portfolio, its lines and their
# dependence, each line's figures and capital, and the charts. `portfolio` is the result of
# simulate_portfolio(), `spec` the run's settings (the lines described, the source, the
# seed), `sf` the Standard formula tab's sii_premium_reserve_risk() result, the error that says why there is none, or NULL,
# and `returns` the return_on_capital() of the lines, or NULL.
write_portfolio_report <- function(file, portfolio, spec, sf = NULL, generated = Sys.time(), sign_off = NULL, copulas = NULL, allocation = NULL, returns = NULL) {
  omitted <- netsimr_report_omitted(list(`Standard formula` = sf))
  if (inherits(sf, "error")) sf <- NULL
  p <- portfolio
  s <- p$summary
  total <- s[s$line == "total", ]
  lines <- s[s$line != "total", ]
  d <- p$diversification
  label <- paste0(format(100 * p$level), "%")

  key <- list(id = "key-results", title = "Key results", content = tagList(
    tags$p(class = "section-intro", paste0(nrow(lines), " lines, ", format(p$n, big.mark = ",", scientific = FALSE), " simulated years, ",
                                           if (p$copula == "as given") "in the order they were uploaded in" else if (p$copula == "t") paste0("t copula with ", format(p$df), " degrees of freedom") else
                                             paste(pfo_copula_label(p$copula), "copula"), ".")),
    netsimr_report_tiles(stats::setNames(list(
      list(value = netsimr_amount(total$mean), note = paste("Standard deviation", netsimr_amount(total$sd))),
      list(value = netsimr_amount(total$var), note = "Of the total"),
      list(value = netsimr_amount(total$tvar), note = "The mean beyond the VaR"),
      list(value = netsimr_amount(d[["benefit"]]), note = paste0(netsimr_percent(d[["benefit_share"]]), " of the lines' VaR")),
      list(value = netsimr_amount(d[["stand_alone_var"]]), note = "The sum of the lines' own VaR")
    ), c("Mean total loss", paste("VaR", label), paste("TVaR", label), "Diversification benefit", "Lines' VaR")),
    tail = c(paste("VaR", label), paste("TVaR", label)))
  ))

  described <- spec$described
  line_rows <- pfo_line_rows(spec, lines$line)
  R <- p$correlation
  # (two decimals, or more when the correlations have them)
  given <- p$copula == "as given"
  decimals <- if (given) 3 else Find(function(d) max(abs(R - round(R, d))) < 1e-9, 2:4, nomatch = 5)
  corr <- netsimr_report_frame(Line = rownames(R), stats::setNames(as.data.frame(formatC(R, format = "f", digits = decimals), stringsAsFactors = FALSE),
                                                    colnames(R)))
  model <- list(id = "model", title = "Lines and dependence", content = tagList(
    div(class = "two-col",
        netsimr_report_table(line_rows, text_cols = seq_along(line_rows), title = "Lines",
                             note = if (!is.null(described)) "Each line simulated with simulate_claims(): its claim count and claim size distributions, with their parameters." else
                               paste0("Simulated losses uploaded from ", spec$source, ".")),
        netsimr_report_table(corr, title = if (given) "Correlations of the lines" else "Correlations of the copula",
                             note = if (given) {
                               "Measured from the ranks of the uploaded years, which keep their own order: that of a Gaussian copula with the same rank correlation. No copula is used."
                             } else if (p$copula %in% c("gumbel", "survival clayton")) {
                               "The strength of the copula is that of the Kendall's tau of this correlation, the same for every pair of lines."
                             } else "The correlations of the copula's normal draws, which give the ranks of the lines' losses.")),
    netsimr_report_settings(list(Simulation = list(
      Simulations = format(p$n, big.mark = ",", scientific = FALSE), Level = label,
      Copula = pfo_copula_label(p$copula, p$df),
      Seed = if (is.null(spec$seed)) "None" else format(spec$seed),
      `Seed of the catastrophe events` = if (!is.null(spec$catastrophe$seed)) format(spec$catastrophe$seed))))
  ))

  by_line <- rbind(netsimr_report_frame(Line = lines$line, Mean = netsimr_amount(lines$mean), `Standard deviation` = netsimr_amount(lines$sd),
                         VaR = netsimr_amount(lines$var), TVaR = netsimr_amount(lines$tvar), `Allocated TVaR` = netsimr_amount(lines$capital),
                         Share = netsimr_percent(lines$capital_share)),
                   netsimr_report_frame(Line = "Total", Mean = netsimr_amount(total$mean), `Standard deviation` = netsimr_amount(total$sd),
                         VaR = netsimr_amount(total$var), TVaR = netsimr_amount(total$tvar), `Allocated TVaR` = netsimr_amount(total$capital),
                         Share = netsimr_percent(total$capital_share)))
  names(by_line)[4:5] <- paste(c("VaR", "TVaR"), label)
  capital <- list(id = "capital", title = "TVaR allocated by line", content = tagList(
    netsimr_report_table(by_line, note = paste(c(
      "Each line's VaR and TVaR are its own. Its allocated TVaR is its mean loss in the years when the total is at or beyond",
      "its VaR (co-TVaR, the Euler allocation of the TVaR), so they add up to the total's TVaR; it includes the line's",
      "expected loss.", pfo_tail_note(p)), collapse = " ")),
    netsimr_report_chart(function(dark) pfo_capital_chart(s, p$level, dark), "Each line's own TVaR and its allocated TVaR",
                         title = "TVaR allocated by line"),
    if (!is.null(allocation)) netsimr_report_html_table(pfo_allocation_table(allocation), "The capital shared by other methods"),
    netsimr_report_html_table(pfo_return_table(p), "Capital by return period, with its simulation error")
  ))

  earned <- if (!is.null(returns)) list(id = "return-on-capital", title = "Return on capital by line", content = tagList(
    netsimr_report_html_table(pfo_return_on_capital_table(returns)),
    netsimr_report_chart(function(dark) pfo_return_chart(returns, dark), "Each line's return on capital and the target", title = "Return on capital by line"),
    if (length(returns$methods) > 1) netsimr_report_html_table(pfo_return_methods_table(returns), "The return under each method of sharing the capital")
  ))

  dependence <- list(id = "dependence", title = "Dependence in the bad years", content = tagList(
    netsimr_report_html_table(pfo_dependence_table(p), "How often the lines' worst years come together"),
    if (!is.null(copulas)) netsimr_report_html_table(pfo_copula_table(copulas), "The capital under each copula")
  ))

  standard <- if (!is.null(sf)) {
    b <- sf$by_segment
    t <- sf$total
    rows <- netsimr_report_frame(Segment = paste0(b$segment, ". ", b$name), `Premium volume` = netsimr_amount(b$premium),
                  `Reserve volume` = netsimr_amount(b$reserve), `Premium SD` = netsimr_percent(b$premium_sd, 1),
                  `Reserve SD` = netsimr_percent(b$reserve_sd, 1),
                  `Geographical diversification` = formatC(b$geographical_diversification, format = "f", digits = 4),
                  `NP adjustment` = ifelse(b$np_adjustment, "Yes", "No"), `Capital alone` = netsimr_amount(b$capital))
    list(id = "standard-formula", title = "Standard formula", content = tagList(
      netsimr_report_tiles(stats::setNames(list(
        list(value = netsimr_amount(t[["capital"]]), note = paste("Combined standard deviation", netsimr_percent(t[["sd"]], 2))),
        list(value = netsimr_amount(sf$premium_risk), note = "Premium risk alone"),
        list(value = netsimr_amount(sf$reserve_risk), note = "Reserve risk alone"),
        list(value = netsimr_amount(t[["diversification"]]), note = paste("Of", netsimr_amount(t[["standalone"]]), "for the segments on their own"))
      ), c("Capital requirement", "Premium risk", "Reserve risk", "Diversification"))),
      netsimr_report_table(rows, text_cols = c(1, 7), title = "Premium and reserve risk by segment",
                           note = paste("The Solvency II standard formula's non-life premium and reserve risk: three times the combined",
                                        "standard deviation times the volume measure, the segments joined with the correlations of Annex IV.",
                                        "It is VaR-based and excludes the expected loss, unlike the allocated TVaR above."))
    ))
  }

  pair <- utils::head(lines$line, 2)
  charts <- list(id = "charts", title = "Charts", content = tagList(
    netsimr_report_chart(function(dark) pfo_total_chart(p$losses$total, total$var, total$tvar, dark),
                         "Distribution of the portfolio's total losses", title = "Total losses",
                         note = "Dashed lines mark the mean and the VaR, the dotted line the TVaR."),
    netsimr_report_chart(function(dark) pfo_rank_chart(p$losses[[pair[1]]], p$losses[[pair[2]]], pair[1], pair[2], dark),
                         paste("Ranks of", pair[1], "and", pair[2]), title = paste("Dependence of", pair[1], "and", pair[2]),
                         note = "Each point is a simulated year at the ranks of the two lines' losses; the square holds the years in the worst 5% of both.",
                         height = 5)
  ))

  guide <- list(id = "how-to-read", title = "How to read this report", content = div(class = "callout", tags$ul(
    tags$li(paste0("The VaR at ", label, " is the loss exceeded in ", format(100 * (1 - p$level)), "% of the years; the TVaR is the mean of those years.")),
    tags$li("The diversification benefit is the sum of the lines' VaR on their own less the VaR of their total."),
    tags$li(if (given) "The lines keep the order of years they were uploaded in, and with it the dependence they were simulated with." else
      "Each line keeps its own distribution: the copula only orders the lines' losses, so that their ranks have its dependence."),
    tags$li("The figures are those of the simulations: with more simulations, the tail figures move less from one run to another.")
  )))

  netsimr_write_report(file, "Portfolio Capital Report", "NetCapital by NetSimR", Filter(Negate(is.null), list(key, model, capital, earned, dependence, standard, charts, omitted, guide)),
                       accent = c(glow = "rgba(74, 222, 128, 0.30)", dark = "#052e16", middle = "#14532d", bright = "#15803d",
                                  eyebrow = "#86efac"),
                       generated = generated, sign_off = sign_off)
}
