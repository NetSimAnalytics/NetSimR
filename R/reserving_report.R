##############
#Report of the reserving tool
##############

# Writes the reserving tool's report: an HTML page of the triangle's data and settings, the
# development factors, the ultimates of each method and the selected ones, Mack's and the
# one-year standard errors, the checks and methods of the More methods tab, the Munich chain
# ladder with incurred claims, and the bootstrap when it was run, with their charts.
#
# `r` is a list of what the tool shows: source, settings (a named list of labels and
# values), cl (chain_ladder()), results (rsv_method_results()), and optionally one_year
# (merz_wuthrich()), ave (actual_vs_expected()), clark (clark_growth()), inflation
# (inflation_adjusted_chain_ladder()), munich (munich_chain_ladder()), case_outstanding
# (case_outstanding()), mack (mack_tests()), backtest (backtest_development()), boot (bootstrap_chain_ladder()) and tails (the
# tail comparison), claims_development (claims_development()), and averages_ibnr (the chain
# ladder's IBNR without the factors entered) and roll_forward (roll_forward()), NULL or an error when missing;
# average_cost (average_cost_reserve()), net (gross_to_net_reserve()) and horizons (risk_adjustment_horizons());
# the report lists the parts that are errors, and why, in its section of what it leaves out.
write_reserving_report <- function(file, r, generated = Sys.time(), sign_off = NULL) {
  sections <- list(
    rsv_key_report_section(r),
    list(id = "settings", title = "Data and settings", content = netsimr_report_settings(r$settings)),
    rsv_development_report_section(r),
    rsv_ultimates_report_section(r),
    rsv_roll_report_section(r),
    rsv_uncertainty_report_section(r),
    rsv_ifrs17_report_section(r),
    rsv_more_report_section(r),
    if (netsimr_report_has(r$net)) rsv_large_report_section(r$net),
    rsv_munich_report_section(r),
    rsv_omitted_report_section(r),
    rsv_guide_report_section(r))
  netsimr_write_report(file, "Reserving Report", "NetReserve by NetSimR",
                       sections,
                       accent = c(glow = "rgba(251, 146, 60, 0.35)", dark = "#431407", middle = "#7c2d12", bright = "#ea580c",
                                  eyebrow = "#fdba74"),
                       generated = generated, sign_off = sign_off)
}

# What the one-year figures are over: a year, or the next development period when it is shorter, and as text within
# a sentence
rsv_report_period <- function(r) {
  if (!is.null(r$next_period)) r$next_period else if (netsimr_report_has(r$one_year)) next_period_name(r$one_year) else "One year"
}
rsv_next_period_text <- function(period) if (period == "One year") "next year" else tolower(period)

# The key results
rsv_key_report_section <- function(r) {
  cl <- r$cl
  res <- r$results
  complete <- all(is.finite(res$ultimate))
  premium_known <- all(is.finite(res$premium))
  period <- rsv_report_period(r)
  boot <- if (netsimr_report_has(r$boot)) r$boot
  list(id = "key-results", title = "Key results", content = tagList(
    tags$p(class = "section-intro", paste0(r$source, ": ", nrow(cl$triangle), " origins, ", ncol(cl$triangle),
                                           " development periods.")),
    netsimr_report_tiles(c(
      list(Latest = netsimr_amount(sum(res$latest)),
           `Selected ultimate` = list(value = if (complete) netsimr_amount(sum(res$ultimate)) else netsimr_dash,
                                      note = if (premium_known && complete) paste("Loss ratio", netsimr_percent(sum(res$ultimate) / sum(res$premium)))),
           `Selected IBNR` = if (complete) netsimr_amount(sum(res$ibnr)) else netsimr_dash,
           `Chain ladder IBNR` = list(value = netsimr_amount(cl$total[["ibnr"]]),
                                      note = paste0("Mack standard error ", netsimr_amount(cl$total[["se"]]), ", CV ", netsimr_percent(cl$total[["cv"]])))),
      if (netsimr_report_has(r$one_year)) stats::setNames(list(list(value = netsimr_amount(r$one_year$total[["one_year_se"]]),
                                                    note = "Merz-W\u00fcthrich, plain chain ladder")), next_period_label(period, "standard error")),
      if (!is.null(boot)) list(`Bootstrap 99.5%` = list(value = netsimr_amount(boot$total[["p99.5"]]),
                                                       note = paste("Mean", netsimr_amount(boot$total[["ibnr"]]))))
    ), tail = "Bootstrap 99.5%")
  ))
}

# The development factors, with the tails, the tests, the back-test and the choices made by judgement
rsv_development_report_section <- function(r) {
  cl <- r$cl
  factors <- netsimr_report_frame(Factor = c(names(cl$factors), "Tail"), Selected = rsv_ratio(c(cl$factors, cl$tail), 4),
                   `To ultimate` = rsv_ratio(cl$cdf, 4),
                   `Link ratios used` = c(as.character(colSums(cl$used)), ""))
  tail_table <- if (netsimr_report_has(r$tails)) {
    t <- r$tails
    netsimr_report_table(netsimr_report_frame(Tail = t$method, `Tail factor` = rsv_ratio(t$tail, 4), `Chain ladder IBNR` = netsimr_amount(t$ibnr)),
                         title = "Tail factors compared",
                         note = "The tail each curve gives beyond the last development period, with the chain ladder's IBNR.")
  }
  tests_table <- if (netsimr_report_has(r$mack)) {
    rows <- rsv_mack_test_rows(r$mack)
    netsimr_report_table(netsimr_report_frame(Test = vapply(rows, `[[`, "", 1), Statistic = vapply(rows, `[[`, "", 2),
                               Range = vapply(rows, `[[`, "", 3), Result = vapply(rows, `[[`, "", 4)),
                         title = "Mack's tests",
                         note = paste("Mack's (1994) tests of the chain ladder's assumptions on every link ratio: calendar period",
                                      "effects (Z below its range when diagonals are mostly high or low link ratios) and",
                                      "correlation between neighbouring development factors."))
  }
  backtest_table <- if (netsimr_report_has(r$backtest)) {
    bt <- r$backtest
    t <- bt$table
    netsimr_report_table(netsimr_report_frame(Rank = ifelse(is.na(t$rank), "", t$rank), Choice = ifelse(t$selected, paste(t$choice, "(in use)"), t$choice),
                               `Actual / expected` = rsv_ratio(t$actual_to_expected, 3), RMSE = netsimr_amount(t$rmse),
                               Error = netsimr_percent(t$error), CDR = netsimr_amount(t$cdr), IBNR = netsimr_amount(t$ibnr)),
                         title = "Back-test of the factor choices",
                         note = paste0("Each choice fitted to the triangle without its latest ", bt$diagonals,
                                       if (bt$diagonals == 1) " diagonal" else " diagonals in turn", ", predicting the next; ",
                                       "ranked by RMSE. IBNR from the whole triangle, without a tail."))
  }
  # the factors and tail entered by judgement, with the average each replaces and its reason
  judged <- cl$selections[cl$selections$entered | nzchar(cl$selections$reason), ]
  judgement_table <- if (nrow(judged)) {
    netsimr_report_table(netsimr_report_frame(Factor = ifelse(judged$factor == "tail", "Tail", judged$factor), Average = rsv_ratio(judged$average, 4),
                               Selected = rsv_ratio(judged$selected, 4),
                               Reason = ifelse(nzchar(judged$reason), judged$reason, "No reason given")),
                         text_cols = c(1, 4), title = "Factors selected by judgement",
                         note = if (!is.null(r$averages_ibnr)) paste0("The chain ladder's IBNR is ", netsimr_amount(cl$total[["ibnr"]]),
                                                                       ", against ", netsimr_amount(r$averages_ibnr), " with the averages."))
  }
  # the link ratios left out, and why
  left_out <- if (any(!is.na(cl$link_ratios) & !cl$used)) {
    reason <- or_default(r$exclusion_reason, "")
    if (nzchar(reason)) paste0("Reason for the link ratios left out: ", sub("[.]$", "", reason), ".")
  }
  list(id = "development", title = "Development factors", content = tagList(
    div(class = "two-col",
        netsimr_report_table(factors, title = "Factors",
                             note = paste(c(paste0("Averages: ", tolower(r$settings[["Development"]][["Average"]]), "."), left_out, cl$notes),
                                          collapse = " ")),
        tail_table),
    judgement_table,
    tests_table,
    backtest_table,
    netsimr_report_chart(function(dark) rsv_development_chart(cl, dark), "Cumulative claims by development period",
                         title = "Development", note = "Each line is an origin, from the oldest (lightest) to the latest (darkest)."),
    netsimr_report_chart(function(dark) rsv_link_ratio_chart(cl, dark), "Link ratios with the selected factors",
                         title = "Link ratios"),
    if (!is.null(cl$tail_curve)) netsimr_report_chart(function(dark) rsv_tail_chart(cl, dark), "Tail curve", title = "Tail curve")
  ))
}

# The ultimates of each origin
rsv_ultimates_report_section <- function(r) {
  res <- r$results
  complete <- all(is.finite(res$ultimate))
  premium_known <- all(is.finite(res$premium))
  ultimates_df <- netsimr_report_total(
    netsimr_report_frame(Origin = res$origin, Latest = netsimr_amount(res$latest), Developed = netsimr_percent(res$developed), `Chain ladder` = netsimr_amount(res$chain_ladder),
          BF = netsimr_amount(res$bornhuetter_ferguson), Benktander = netsimr_amount(res$benktander), `Cape Cod` = netsimr_amount(res$cape_cod),
          Selected = res$method, Ultimate = netsimr_amount(res$ultimate), IBNR = netsimr_amount(res$ibnr), `Loss ratio` = netsimr_percent(res$ultimate_loss_ratio)),
    list("Total", netsimr_amount(sum(res$latest)), netsimr_percent(sum(res$latest) / sum(res$chain_ladder)), netsimr_amount(sum(res$chain_ladder)),
         if (all(is.finite(res$bornhuetter_ferguson))) netsimr_amount(sum(res$bornhuetter_ferguson)) else netsimr_dash,
         if (all(is.finite(res$benktander))) netsimr_amount(sum(res$benktander)) else netsimr_dash,
         if (all(is.finite(res$cape_cod))) netsimr_amount(sum(res$cape_cod)) else netsimr_dash, "",
         if (complete) netsimr_amount(sum(res$ultimate)) else netsimr_dash, if (complete) netsimr_amount(sum(res$ibnr)) else netsimr_dash,
         if (complete && premium_known) netsimr_percent(sum(res$ultimate) / sum(res$premium)) else netsimr_dash))
  method_ultimates <- list(`Chain ladder` = res$chain_ladder, `Bornhuetter-Ferguson` = res$bornhuetter_ferguson,
                           Benktander = res$benktander, `Cape Cod` = res$cape_cod)
  method_ultimates <- method_ultimates[vapply(method_ultimates, function(x) any(is.finite(x)), logical(1))]
  cc_ratio <- attr(res, "cape_cod_loss_ratio")
  list(id = "ultimates", title = "Ultimates", content = tagList(
    netsimr_report_table(ultimates_df, text_cols = c(1, 8), title = "By origin",
                         note = paste0("BF: Bornhuetter-Ferguson. The selected method of each origin gives its ultimate.",
                                       if (is.finite(cc_ratio)) paste0(" The Cape Cod loss ratio is ", netsimr_percent(cc_ratio), "."),
                                       if (length(r$settings$Data[["Part of a period"]])) paste0(" ", r$settings$Data[["Part of a period"]]))),
    if (nzchar(or_default(r$method_reason, ""))) {
      div(class = "table-card sign-comments", tags$h3("Reasons for the methods"), tags$p(r$method_reason))
    },
    netsimr_report_chart(function(dark) rsv_ultimate_chart(res$origin, res$latest, res$ibnr, method_ultimates, dark),
                         "Latest claims and IBNR of each origin, with the ultimate of each method", title = "Ultimates by origin")
  ))
}

# The roll-forward from the previous valuation, if there is one
rsv_roll_report_section <- function(r) {
  if (netsimr_report_has(r$roll_forward)) {
    rf <- r$roll_forward
    origins <- rsv_roll_origin_cells(rf)
    list(id = "roll-forward", title = "Roll-forward", content = tagList(
      tags$p(class = "section-intro", paste0("From the previous valuation: ", rsv_valuation_label(rf$previous), ".")),
      netsimr_report_table(rsv_roll_walk_cells(rf), title = "From the previous valuation to this one",
                           note = paste(c("Claims and IBNR make the ultimate on every line, and the lines add up to this valuation.", rf$notes),
                                        collapse = " ")),
      netsimr_report_chart(function(dark) rsv_roll_walk_chart(rf, dark), "The IBNR from the previous valuation to this one, step by step",
                           title = "IBNR walk"),
      # (one table of every column would be wider than a printed page)
      netsimr_report_table(origins[c("Origin", "Claims then", "Expected", "Actual", "Actual / expected", "z")],
                           title = "Actual against expected development by origin"),
      netsimr_report_table(origins[c("Origin", "Ultimate then", "Experience", "Factors updated", "Your changes", "Ultimate now", "Change")],
                           title = "Change in the ultimates by origin",
                           note = paste(setdiff(rsv_roll_origin_note(rf), rf$notes), collapse = " "))
    ))
  }
}

# Mack's and the one-year standard errors, and the bootstrap
rsv_uncertainty_report_section <- function(r) {
  cl <- r$cl
  boot <- if (netsimr_report_has(r$boot)) r$boot
  period <- rsv_report_period(r)
  next_period <- rsv_next_period_text(period)
  b <- cl$by_origin
  mack_df <- netsimr_report_total(
    netsimr_report_frame(Origin = b$origin, IBNR = netsimr_amount(b$ibnr), `Standard error` = netsimr_amount(b$se), CV = netsimr_percent(b$cv),
          Process = netsimr_amount(b$process_se), Parameter = netsimr_amount(b$parameter_se)),
    list("Total", netsimr_amount(cl$total[["ibnr"]]), netsimr_amount(cl$total[["se"]]), netsimr_percent(cl$total[["cv"]]), netsimr_amount(cl$total[["process_se"]]),
         netsimr_amount(cl$total[["parameter_se"]])))
  one_year <- if (netsimr_report_has(r$one_year)) {
    mw <- r$one_year
    one_year_df <- netsimr_report_frame(Origin = mw$by_origin$origin, se = netsimr_amount(mw$by_origin$one_year_se), `Until ultimate` = netsimr_amount(mw$by_origin$mack_se))
    names(one_year_df)[2] <- next_period_label(period, "standard error")
    netsimr_report_table(netsimr_report_total(one_year_df, list("Total", netsimr_amount(mw$total[["one_year_se"]]), netsimr_amount(mw$total[["mack_se"]]))),
      title = if (period == "One year") "One-year view" else period,
      note = paste("Merz and W\u00fcthrich: how much the ultimate can move over the", paste0(next_period, "."), "Their formulas use the",
                   "volume-weighted chain ladder of every link ratio without a tail, whatever the Development tab's choices,",
                   "so the until-ultimate column can differ from Mack's standard errors above."))
  }
  boot_part <- if (!is.null(boot)) {
    shares <- paste0("p", formatC(100 * boot$probs, format = "fg"))
    o <- boot$by_origin
    boot_df <- netsimr_report_frame(Origin = c(o$origin, "Total"), `Mean IBNR` = netsimr_amount(c(o$ibnr, boot$total[["ibnr"]])),
                     `Standard deviation` = netsimr_amount(c(o$se, boot$total[["se"]])))
    for (s in shares) boot_df[[paste0(sub("^p", "", s), "%")]] <- netsimr_amount(c(o[[s]], boot$total[[s]]))
    tagList(
      netsimr_report_table(boot_df, title = "Bootstrap",
                           note = paste0(boot$method, ", ",
                                         if (isTRUE(boot$tail != 1)) paste("tail factor", netsimr_fmt(boot$tail, 4)) else "no tail", ".")),
      netsimr_report_chart(function(dark) rsv_bootstrap_chart(boot$total_reserves, boot$total[["ibnr"]],
                                                              c(`75th percentile` = boot$total[["p75"]],
                                                                `99.5th percentile` = boot$total[["p99.5"]]), dark),
                           "Distribution of the simulated total IBNR", title = "Distribution of the total IBNR")
    )
  } else {
    div(class = "callout", "The bootstrap was not run before the report: run it on the Uncertainty tab to add it.")
  }
  list(id = "uncertainty", title = "Uncertainty", content = tagList(
    div(class = "two-col",
        netsimr_report_table(mack_df, title = "Mack's standard errors",
                             note = "Of the chain ladder: the process and parameter parts of the standard error."),
        one_year),
    boot_part
  ))
}

# The methods of the More methods tab, if any was worked out
rsv_more_report_section <- function(r) {
  cl <- r$cl
  if (!netsimr_report_has(r$ave) && !netsimr_report_has(r$clark) && !netsimr_report_has(r$inflation) && !netsimr_report_has(r$average_cost)) return(NULL)
  parts <- list()
  if (netsimr_report_has(r$ave)) {
    a <- r$ave
    parts$ave <- netsimr_report_table(netsimr_report_total(
      netsimr_report_frame(Origin = a$by_origin$origin, Expected = netsimr_amount(a$by_origin$expected), Actual = netsimr_amount(a$by_origin$actual),
            `Actual / expected` = netsimr_percent(a$by_origin$actual_to_expected, 0), z = netsimr_fmt(a$by_origin$z, 2)),
      list("Total", netsimr_amount(a$total[["expected"]]), netsimr_amount(a$total[["actual"]]), netsimr_percent(a$total[["actual_to_expected"]], 0),
           netsimr_fmt(a$total[["z"]], 2))),
      title = "Actual vs expected, latest period",
      note = "z beyond about 2 either way is worth a look.")
  }
  if (netsimr_report_has(r$clark) || netsimr_report_has(r$inflation) || netsimr_report_has(r$average_cost)) {
    rows <- list(c("Chain ladder", netsimr_amount(cl$total[["ibnr"]]), netsimr_amount(cl$total[["se"]])))
    if (netsimr_report_has(r$clark)) rows[[length(rows) + 1]] <- c(r$clark$method, netsimr_amount(r$clark$total[["ibnr"]]),
                                                   netsimr_amount(r$clark$total[["se"]]))
    if (netsimr_report_has(r$inflation)) rows[[length(rows) + 1]] <- c("Chain ladder with claims inflation", netsimr_amount(r$inflation$total[["ibnr"]]),
                                                       netsimr_dash)
    if (netsimr_report_has(r$average_cost)) rows[[length(rows) + 1]] <- c(r$average_cost$method, netsimr_amount(r$average_cost$total[["ibnr"]]), netsimr_dash)
    m <- do.call(rbind, rows)
    notes <- c(if (netsimr_report_has(r$clark)) rsv_clark_notes(r$clark), if (netsimr_report_has(r$inflation)) c(rsv_inflation_factor_note(cl), rsv_inflation_tail_note(r$inflation), r$inflation$notes))
    parts$methods <- netsimr_report_table(netsimr_report_frame(Method = m[, 1], IBNR = m[, 2], `Standard error` = m[, 3]),
                                          title = "Other methods",
                                          note = if (length(notes)) paste(notes, collapse = " "))
  }
  list(id = "more", title = "More methods", content = tagList(
    div(class = "two-col", unname(parts)),
    if (netsimr_report_has(r$average_cost)) tagList(
      netsimr_report_table(rsv_average_cost_cells(r$average_cost, cl), title = r$average_cost$method, note = paste(c(rsv_average_cost_note(r$average_cost), r$average_cost$notes), collapse = " ")),
      netsimr_report_chart(function(dark) rsv_average_cost_chart(r$average_cost, dark), "Ultimate cost per claim and number of claims of each origin",
                           title = "Number and cost of claims"))
  ))
}

# The methods for paid and incurred claims together, if there are both
rsv_munich_report_section <- function(r) {
  munich_table <- if (netsimr_report_has(r$munich)) {
    mb <- r$munich$by_origin
    mt <- r$munich$total
    netsimr_report_table(netsimr_report_total(
      netsimr_report_frame(Origin = mb$origin, `CL paid` = netsimr_amount(mb$chain_ladder_paid), `CL incurred` = netsimr_amount(mb$chain_ladder_incurred),
            `Munich paid` = netsimr_amount(mb$ultimate_paid), `Munich incurred` = netsimr_amount(mb$ultimate_incurred)),
      list("Total", netsimr_amount(mt[["chain_ladder_paid"]]), netsimr_amount(mt[["chain_ladder_incurred"]]), netsimr_amount(mt[["ultimate_paid"]]),
           netsimr_amount(mt[["ultimate_incurred"]]))),
      title = "Munich chain ladder", note = "The ultimates of paid and incurred claims projected together.")
  }
  case_table <- if (netsimr_report_has(r$case_outstanding)) {
    cb <- r$case_outstanding$by_origin
    ct <- r$case_outstanding$total
    netsimr_report_table(netsimr_report_total(
      netsimr_report_frame(Origin = cb$origin, `Case reserve` = netsimr_amount(cb$latest_case), `Future payments` = netsimr_amount(cb$future_payments),
            Ultimate = netsimr_amount(cb$ultimate), IBNR = netsimr_amount(cb$ibnr)),
      list("Total", netsimr_amount(ct[["latest_case"]]), netsimr_amount(ct[["future_payments"]]), netsimr_amount(ct[["ultimate"]]), netsimr_amount(ct[["ibnr"]]))),
      title = "Case outstanding development",
      note = "Payments and case reserves projected from each origin's case reserve; IBNR is the ultimate less incurred.")
  }
  if (!is.null(munich_table) || !is.null(case_table)) {
    list(id = "munich", title = "Paid and incurred", content = div(class = "two-col", munich_table, case_table))
  }
}

# The discounted reserves, the risk adjustment and the reserve risk capital, if worked out
rsv_ifrs17_report_section <- function(r) {
  if (netsimr_report_has(r$discounted)) {
    d <- r$discounted
    dt <- d$total
    ra <- if (netsimr_report_has(r$risk_adjustment)) r$risk_adjustment
    db <- d$by_origin
    list(id = "ifrs17", title = "IFRS 17 and Solvency II", content = tagList(
      netsimr_report_tiles(c(
        list(`Best estimate` = list(value = netsimr_amount(dt[["discounted"]]),
                                    note = paste0("Discounted from ", netsimr_amount(dt[["reserve"]]),
                                                  if (identical(d$basis, "chain ladder")) ", the chain ladder's IBNR",
                                                  "; mean term ", netsimr_fmt(dt[["mean_term"]], 3), " years"))),
        if (!is.null(ra)) list(`Risk adjustment` = list(value = netsimr_amount(ra$risk_adjustment),
                                                         note = paste0(ra$method, if (is.finite(ra$confidence_level))
                                                           paste0("; confidence level ", netsimr_percent(ra$confidence_level)))),
                               `Liability for incurred claims` = netsimr_amount(dt[["discounted"]] + ra$risk_adjustment)),
        if (netsimr_report_has(r$sii)) list(`Reserve risk (Solvency II)` = list(value = netsimr_amount(r$sii$capital),
                                                                 note = paste0("Segment ", r$sii$segment, ", standard deviation ",
                                                                               netsimr_percent(r$sii$sd))))
      )),
      div(class = "two-col",
          netsimr_report_table(netsimr_report_total(
            netsimr_report_frame(Origin = db$origin, Reserve = netsimr_amount(db$reserve), Discounted = netsimr_amount(db$discounted), Discount = netsimr_amount(db$discount)),
            list("Total", netsimr_amount(dt[["reserve"]]), netsimr_amount(dt[["discounted"]]), netsimr_amount(dt[["discount"]]))),
            title = "Discounted reserves",
            note = paste0(if (identical(d$basis, "chain ladder")) {
                            "The chain ladder's IBNR (not every origin has a selected ultimate), "
                          } else "The selected IBNR, ", "paid as the chain ladder pays it. Spot rates ", paste(formatC(100 * d$yield_curve, format = "f", digits = 2), collapse = ", "),
                          "% for 1, 2, 3, ... years; payments ", c("0" = "at the start", "0.5" = "mid-period", "1" = "at the end")[[
                            as.character(d$timing)]], " of each period", " of a ", rsv_period_name(d$period), ".",
                          if (length(d$notes)) paste0(" ", paste(d$notes, collapse = " ")))),
          netsimr_report_chart(function(dark) {
            cf <- d$cash_flows
            netsimr_category_chart(as.character(cf$period),
                               bars = list(name = "Payments", values = cf$payments, colour = rsv_method_colours[["Chain ladder"]]),
                               lines = list(list(name = "Present value", values = cf$present_value,
                                                 colour = rsv_method_colours[["Cape Cod"]])),
                               x_title = "Future calendar period", y_title = "Amount", dark = dark)
          }, "Future payments and their present value", title = "Cash flows", height = 4.2)),
      if (netsimr_report_has(r$horizons)) netsimr_report_table(rsv_horizon_cells(r$horizons), text_cols = 1:2, title = "Confidence level of the risk adjustment by horizon",
                                               note = paste(rsv_horizon_note(r$horizons), collapse = " ")),
      if (netsimr_report_has(r$claims_development)) {
        cells <- as.data.frame(rsv_claims_development_cells(r$claims_development), stringsAsFactors = FALSE)
        names(cells)[1] <- "Estimate of the ultimate"
        reconciliation <- rsv_claims_reconciliation_cells(r$claims_development)
        tagList(
          netsimr_report_table(cells, title = "Claims development",
                               note = paste(c(rsv_claims_development_note, r$claims_development$notes), collapse = " ")),
          if (nrow(reconciliation) > 1) netsimr_report_table(netsimr_report_frame(Item = reconciliation[, 1], Amount = reconciliation[, 2]),
                                                             title = "Reconciliation to the liability for incurred claims")
        )
      }
    ))
  }
}

# How to read the report
rsv_guide_report_section <- function(r) {
  period <- rsv_report_period(r)
  next_period <- rsv_next_period_text(period)
  list(id = "how-to-read", title = "How to read this report", content = div(class = "callout", tags$ul(
    tags$li("The IBNR is the ultimate less the latest claims: for paid claims it includes the case reserves."),
    tags$li(paste0("Mack's standard error measures the uncertainty of the chain ladder until the claims are all paid; ",
            if (period == "One year") "the one-year standard error" else paste0("the ", next_period, "'s"), ", the part that can emerge over the ", next_period, ".")),
    tags$li("The bootstrap simulates the reserves, so its percentiles, such as 99.5%, give the reserve risk directly."),
    tags$li("Figures follow the choices of the tool when the report was made: the factors, the tail and each origin's method.")
  )))
}

# The parts left out, and why
rsv_omitted_report_section <- function(r) {
  netsimr_report_omitted(list(
    `Tail factors` = r$tails, `One-year view` = r$one_year,
    `Actual against expected` = r$ave, `Clark's growth curves` = r$clark, `Chain ladder with claims inflation` = r$inflation,
    `Munich chain ladder` = r$munich, `Case outstanding development` = r$case_outstanding,
    `Mack's tests` = r$mack, `Back-test of the factor choices` = r$backtest, `Discounted reserves` = r$discounted, `Risk adjustment` = r$risk_adjustment,
    `Reserve risk (Solvency II)` = r$sii, `Claims development` = r$claims_development,
    `Average cost` = r$average_cost, `Large losses and net reserves` = r$net
  ))
}
