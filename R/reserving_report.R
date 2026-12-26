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
  ok <- function(x) !is.null(x) && !inherits(x, "error")
  cl <- r$cl
  res <- r$results
  complete <- all(is.finite(res$ultimate))
  premium_known <- all(is.finite(res$premium))
  amount <- netsimr_amount
  pct <- netsimr_percent
  frame <- function(...) data.frame(..., check.names = FALSE, stringsAsFactors = FALSE)
  with_total <- function(df, total) {
    total <- lapply(total, as.character)
    rbind(df, stats::setNames(as.data.frame(total, stringsAsFactors = FALSE), names(df)))
  }

  # ---------- key results ----------
  boot <- if (ok(r$boot)) r$boot
  # what the one-year figures are over: a year, or the next development period when it is shorter
  period <- if (!is.null(r$next_period)) r$next_period else if (ok(r$one_year)) next_period_name(r$one_year) else "One year"
  next_period <- if (period == "One year") "next year" else tolower(period)
  key <- list(id = "key-results", title = "Key results", content = tagList(
    tags$p(class = "section-intro", paste0(r$source, ": ", nrow(cl$triangle), " origins, ", ncol(cl$triangle),
                                           " development periods.")),
    netsimr_report_tiles(c(
      list(Latest = amount(sum(res$latest)),
           `Selected ultimate` = list(value = if (complete) amount(sum(res$ultimate)) else netsimr_dash,
                                      note = if (premium_known && complete) paste("Loss ratio", pct(sum(res$ultimate) / sum(res$premium)))),
           `Selected IBNR` = if (complete) amount(sum(res$ibnr)) else netsimr_dash,
           `Chain ladder IBNR` = list(value = amount(cl$total[["ibnr"]]),
                                      note = paste0("Mack standard error ", amount(cl$total[["se"]]), ", CV ", pct(cl$total[["cv"]])))),
      if (ok(r$one_year)) stats::setNames(list(list(value = amount(r$one_year$total[["one_year_se"]]),
                                                    note = "Merz-W\u00fcthrich, plain chain ladder")), next_period_label(period, "standard error")),
      if (!is.null(boot)) list(`Bootstrap 99.5%` = list(value = amount(boot$total[["p99.5"]]),
                                                       note = paste("Mean", amount(boot$total[["ibnr"]]))))
    ), tail = "Bootstrap 99.5%")
  ))

  # ---------- data and settings ----------
  settings <- list(id = "settings", title = "Data and settings", content = netsimr_report_settings(r$settings))

  # ---------- development ----------
  factors <- frame(Factor = c(names(cl$factors), "Tail"), Selected = rsv_ratio(c(cl$factors, cl$tail), 4),
                   `To ultimate` = rsv_ratio(cl$cdf, 4),
                   `Link ratios used` = c(as.character(colSums(cl$used)), ""))
  tail_table <- if (ok(r$tails)) {
    t <- r$tails
    netsimr_report_table(frame(Tail = t$method, `Tail factor` = rsv_ratio(t$tail, 4), `Chain ladder IBNR` = amount(t$ibnr)),
                         title = "Tail factors compared",
                         note = "The tail each curve gives beyond the last development period, with the chain ladder's IBNR.")
  }
  tests_table <- if (ok(r$mack)) {
    rows <- rsv_mack_test_rows(r$mack)
    netsimr_report_table(frame(Test = vapply(rows, `[[`, "", 1), Statistic = vapply(rows, `[[`, "", 2),
                               Range = vapply(rows, `[[`, "", 3), Result = vapply(rows, `[[`, "", 4)),
                         title = "Mack's tests",
                         note = paste("Mack's (1994) tests of the chain ladder's assumptions on every link ratio: calendar period",
                                      "effects (Z below its range when diagonals are mostly high or low link ratios) and",
                                      "correlation between neighbouring development factors."))
  }
  backtest_table <- if (ok(r$backtest)) {
    bt <- r$backtest
    t <- bt$table
    netsimr_report_table(frame(Rank = ifelse(is.na(t$rank), "", t$rank), Choice = ifelse(t$selected, paste(t$choice, "(in use)"), t$choice),
                               `Actual / expected` = rsv_ratio(t$actual_to_expected, 3), RMSE = amount(t$rmse),
                               Error = pct(t$error), CDR = amount(t$cdr), IBNR = amount(t$ibnr)),
                         title = "Back-test of the factor choices",
                         note = paste0("Each choice fitted to the triangle without its latest ", bt$diagonals,
                                       if (bt$diagonals == 1) " diagonal" else " diagonals in turn", ", predicting the next; ",
                                       "ranked by RMSE. IBNR from the whole triangle, without a tail."))
  }
  # the factors and tail entered by judgement, with the average each replaces and its reason
  judged <- cl$selections[cl$selections$entered | nzchar(cl$selections$reason), ]
  judgement_table <- if (nrow(judged)) {
    netsimr_report_table(frame(Factor = ifelse(judged$factor == "tail", "Tail", judged$factor), Average = rsv_ratio(judged$average, 4),
                               Selected = rsv_ratio(judged$selected, 4),
                               Reason = ifelse(nzchar(judged$reason), judged$reason, "No reason given")),
                         text_cols = c(1, 4), title = "Factors selected by judgement",
                         note = if (!is.null(r$averages_ibnr)) paste0("The chain ladder's IBNR is ", amount(cl$total[["ibnr"]]),
                                                                       ", against ", amount(r$averages_ibnr), " with the averages."))
  }
  # the link ratios left out, and why
  left_out <- if (any(!is.na(cl$link_ratios) & !cl$used)) {
    reason <- or_default(r$exclusion_reason, "")
    if (nzchar(reason)) paste0("Reason for the link ratios left out: ", sub("[.]$", "", reason), ".")
  }
  development <- list(id = "development", title = "Development factors", content = tagList(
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

  # ---------- ultimates ----------
  ultimates_df <- with_total(
    frame(Origin = res$origin, Latest = amount(res$latest), Developed = pct(res$developed), `Chain ladder` = amount(res$chain_ladder),
          BF = amount(res$bornhuetter_ferguson), Benktander = amount(res$benktander), `Cape Cod` = amount(res$cape_cod),
          Selected = res$method, Ultimate = amount(res$ultimate), IBNR = amount(res$ibnr), `Loss ratio` = pct(res$ultimate_loss_ratio)),
    list("Total", amount(sum(res$latest)), pct(sum(res$latest) / sum(res$chain_ladder)), amount(sum(res$chain_ladder)),
         if (all(is.finite(res$bornhuetter_ferguson))) amount(sum(res$bornhuetter_ferguson)) else netsimr_dash,
         if (all(is.finite(res$benktander))) amount(sum(res$benktander)) else netsimr_dash,
         if (all(is.finite(res$cape_cod))) amount(sum(res$cape_cod)) else netsimr_dash, "",
         if (complete) amount(sum(res$ultimate)) else netsimr_dash, if (complete) amount(sum(res$ibnr)) else netsimr_dash,
         if (complete && premium_known) pct(sum(res$ultimate) / sum(res$premium)) else netsimr_dash))
  method_ultimates <- list(`Chain ladder` = res$chain_ladder, `Bornhuetter-Ferguson` = res$bornhuetter_ferguson,
                           Benktander = res$benktander, `Cape Cod` = res$cape_cod)
  method_ultimates <- method_ultimates[vapply(method_ultimates, function(x) any(is.finite(x)), logical(1))]
  cc_ratio <- attr(res, "cape_cod_loss_ratio")
  ultimates <- list(id = "ultimates", title = "Ultimates", content = tagList(
    netsimr_report_table(ultimates_df, text_cols = c(1, 8), title = "By origin",
                         note = paste0("BF: Bornhuetter-Ferguson. The selected method of each origin gives its ultimate.",
                                       if (is.finite(cc_ratio)) paste0(" The Cape Cod loss ratio is ", pct(cc_ratio), "."))),
    if (nzchar(or_default(r$method_reason, ""))) {
      div(class = "table-card sign-comments", tags$h3("Reasons for the methods"), tags$p(r$method_reason))
    },
    netsimr_report_chart(function(dark) rsv_ultimate_chart(res$origin, res$latest, res$ibnr, method_ultimates, dark),
                         "Latest claims and IBNR of each origin, with the ultimate of each method", title = "Ultimates by origin")
  ))

  # ---------- roll-forward ----------
  roll <- if (ok(r$roll_forward)) {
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

  # ---------- uncertainty ----------
  b <- cl$by_origin
  mack_df <- with_total(
    frame(Origin = b$origin, IBNR = amount(b$ibnr), `Standard error` = amount(b$se), CV = pct(b$cv),
          Process = amount(b$process_se), Parameter = amount(b$parameter_se)),
    list("Total", amount(cl$total[["ibnr"]]), amount(cl$total[["se"]]), pct(cl$total[["cv"]]), amount(cl$total[["process_se"]]),
         amount(cl$total[["parameter_se"]])))
  one_year <- if (ok(r$one_year)) {
    mw <- r$one_year
    one_year_df <- frame(Origin = mw$by_origin$origin, se = amount(mw$by_origin$one_year_se), `Until ultimate` = amount(mw$by_origin$mack_se))
    names(one_year_df)[2] <- next_period_label(period, "standard error")
    netsimr_report_table(with_total(one_year_df, list("Total", amount(mw$total[["one_year_se"]]), amount(mw$total[["mack_se"]]))),
      title = if (period == "One year") "One-year view" else period,
      note = paste("Merz and W\u00fcthrich: how much the ultimate can move over the", paste0(next_period, "."), "Their formulas use the",
                   "volume-weighted chain ladder of every link ratio without a tail, whatever the Development tab's choices,",
                   "so the until-ultimate column can differ from Mack's standard errors above."))
  }
  boot_part <- if (!is.null(boot)) {
    shares <- paste0("p", formatC(100 * boot$probs, format = "fg"))
    o <- boot$by_origin
    boot_df <- frame(Origin = c(o$origin, "Total"), `Mean IBNR` = amount(c(o$ibnr, boot$total[["ibnr"]])),
                     `Standard deviation` = amount(c(o$se, boot$total[["se"]])))
    for (s in shares) boot_df[[paste0(sub("^p", "", s), "%")]] <- amount(c(o[[s]], boot$total[[s]]))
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
  uncertainty <- list(id = "uncertainty", title = "Uncertainty", content = tagList(
    div(class = "two-col",
        netsimr_report_table(mack_df, title = "Mack's standard errors",
                             note = "Of the chain ladder: the process and parameter parts of the standard error."),
        one_year),
    boot_part
  ))

  # ---------- more methods ----------
  more <- NULL
  if (ok(r$ave) || ok(r$clark) || ok(r$inflation) || ok(r$average_cost)) {
    parts <- list()
    if (ok(r$ave)) {
      a <- r$ave
      parts$ave <- netsimr_report_table(with_total(
        frame(Origin = a$by_origin$origin, Expected = amount(a$by_origin$expected), Actual = amount(a$by_origin$actual),
              `Actual / expected` = pct(a$by_origin$actual_to_expected, 0), z = netsimr_fmt(a$by_origin$z, 2)),
        list("Total", amount(a$total[["expected"]]), amount(a$total[["actual"]]), pct(a$total[["actual_to_expected"]], 0),
             netsimr_fmt(a$total[["z"]], 2))),
        title = "Actual vs expected, latest period",
        note = "z beyond about 2 either way is worth a look.")
    }
    if (ok(r$clark) || ok(r$inflation) || ok(r$average_cost)) {
      rows <- list(c("Chain ladder", amount(cl$total[["ibnr"]]), amount(cl$total[["se"]])))
      if (ok(r$clark)) rows[[length(rows) + 1]] <- c(r$clark$method, amount(r$clark$total[["ibnr"]]),
                                                     amount(r$clark$total[["se"]]))
      if (ok(r$inflation)) rows[[length(rows) + 1]] <- c("Chain ladder with claims inflation", amount(r$inflation$total[["ibnr"]]),
                                                         netsimr_dash)
      if (ok(r$average_cost)) rows[[length(rows) + 1]] <- c(r$average_cost$method, amount(r$average_cost$total[["ibnr"]]), netsimr_dash)
      m <- do.call(rbind, rows)
      notes <- c(if (ok(r$clark)) rsv_clark_notes(r$clark), if (ok(r$inflation)) c(rsv_inflation_factor_note(cl), rsv_inflation_tail_note(r$inflation), r$inflation$notes))
      parts$methods <- netsimr_report_table(frame(Method = m[, 1], IBNR = m[, 2], `Standard error` = m[, 3]),
                                            title = "Other methods",
                                            note = if (length(notes)) paste(notes, collapse = " "))
    }
    more <- list(id = "more", title = "More methods", content = tagList(
      div(class = "two-col", unname(parts)),
      if (ok(r$average_cost)) tagList(
        netsimr_report_table(rsv_average_cost_cells(r$average_cost, cl), title = r$average_cost$method, note = paste(c(rsv_average_cost_note(r$average_cost), r$average_cost$notes), collapse = " ")),
        netsimr_report_chart(function(dark) rsv_average_cost_chart(r$average_cost, dark), "Ultimate cost per claim and number of claims of each origin",
                             title = "Number and cost of claims"))
    ))
  }

  # ---------- paid and incurred ----------
  munich_table <- if (ok(r$munich)) {
    mb <- r$munich$by_origin
    mt <- r$munich$total
    netsimr_report_table(with_total(
      frame(Origin = mb$origin, `CL paid` = amount(mb$chain_ladder_paid), `CL incurred` = amount(mb$chain_ladder_incurred),
            `Munich paid` = amount(mb$ultimate_paid), `Munich incurred` = amount(mb$ultimate_incurred)),
      list("Total", amount(mt[["chain_ladder_paid"]]), amount(mt[["chain_ladder_incurred"]]), amount(mt[["ultimate_paid"]]),
           amount(mt[["ultimate_incurred"]]))),
      title = "Munich chain ladder", note = "The ultimates of paid and incurred claims projected together.")
  }
  case_table <- if (ok(r$case_outstanding)) {
    cb <- r$case_outstanding$by_origin
    ct <- r$case_outstanding$total
    netsimr_report_table(with_total(
      frame(Origin = cb$origin, `Case reserve` = amount(cb$latest_case), `Future payments` = amount(cb$future_payments),
            Ultimate = amount(cb$ultimate), IBNR = amount(cb$ibnr)),
      list("Total", amount(ct[["latest_case"]]), amount(ct[["future_payments"]]), amount(ct[["ultimate"]]), amount(ct[["ibnr"]]))),
      title = "Case outstanding development",
      note = "Payments and case reserves projected from each origin's case reserve; IBNR is the ultimate less incurred.")
  }
  munich <- if (!is.null(munich_table) || !is.null(case_table)) {
    list(id = "munich", title = "Paid and incurred", content = div(class = "two-col", munich_table, case_table))
  }

  # ---------- IFRS 17 and Solvency II ----------
  ifrs <- if (ok(r$discounted)) {
    d <- r$discounted
    dt <- d$total
    ra <- if (ok(r$risk_adjustment)) r$risk_adjustment
    db <- d$by_origin
    list(id = "ifrs17", title = "IFRS 17 and Solvency II", content = tagList(
      netsimr_report_tiles(c(
        list(`Best estimate` = list(value = amount(dt[["discounted"]]),
                                    note = paste0("Discounted from ", amount(dt[["reserve"]]),
                                                  if (identical(d$basis, "chain ladder")) ", the chain ladder's IBNR",
                                                  "; mean term ", netsimr_fmt(dt[["mean_term"]], 3), " years"))),
        if (!is.null(ra)) list(`Risk adjustment` = list(value = amount(ra$risk_adjustment),
                                                         note = paste0(ra$method, if (is.finite(ra$confidence_level))
                                                           paste0("; confidence level ", pct(ra$confidence_level)))),
                               `Liability for incurred claims` = amount(dt[["discounted"]] + ra$risk_adjustment)),
        if (ok(r$sii)) list(`Reserve risk (Solvency II)` = list(value = amount(r$sii$capital),
                                                                 note = paste0("Segment ", r$sii$segment, ", standard deviation ",
                                                                               pct(r$sii$sd))))
      )),
      div(class = "two-col",
          netsimr_report_table(with_total(
            frame(Origin = db$origin, Reserve = amount(db$reserve), Discounted = amount(db$discounted), Discount = amount(db$discount)),
            list("Total", amount(dt[["reserve"]]), amount(dt[["discounted"]]), amount(dt[["discount"]]))),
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
      if (ok(r$horizons)) netsimr_report_table(rsv_horizon_cells(r$horizons), text_cols = 1:2, title = "Confidence level of the risk adjustment by horizon",
                                               note = paste(rsv_horizon_note(r$horizons), collapse = " ")),
      if (ok(r$claims_development)) {
        cells <- as.data.frame(rsv_claims_development_cells(r$claims_development), stringsAsFactors = FALSE)
        names(cells)[1] <- "Estimate of the ultimate"
        reconciliation <- rsv_claims_reconciliation_cells(r$claims_development)
        tagList(
          netsimr_report_table(cells, title = "Claims development",
                               note = paste(c(rsv_claims_development_note, r$claims_development$notes), collapse = " ")),
          if (nrow(reconciliation) > 1) netsimr_report_table(frame(Item = reconciliation[, 1], Amount = reconciliation[, 2]),
                                                             title = "Reconciliation to the liability for incurred claims")
        )
      }
    ))
  }

  guide <- list(id = "how-to-read", title = "How to read this report", content = div(class = "callout", tags$ul(
    tags$li("The IBNR is the ultimate less the latest claims: for paid claims it includes the case reserves."),
    tags$li(paste0("Mack's standard error measures the uncertainty of the chain ladder until the claims are all paid; ",
            if (period == "One year") "the one-year standard error" else paste0("the ", next_period, "'s"), ", the part that can emerge over the ", next_period, ".")),
    tags$li("The bootstrap simulates the reserves, so its percentiles, such as 99.5%, give the reserve risk directly."),
    tags$li("Figures follow the choices of the tool when the report was made: the factors, the tail and each origin's method.")
  )))

  omitted <- netsimr_report_omitted(list(
    `Tail factors` = r$tails, `One-year view` = r$one_year,
    `Actual against expected` = r$ave, `Clark's growth curves` = r$clark, `Chain ladder with claims inflation` = r$inflation,
    `Munich chain ladder` = r$munich, `Case outstanding development` = r$case_outstanding,
    `Mack's tests` = r$mack, `Back-test of the factor choices` = r$backtest, `Discounted reserves` = r$discounted, `Risk adjustment` = r$risk_adjustment,
    `Reserve risk (Solvency II)` = r$sii, `Claims development` = r$claims_development,
    `Average cost` = r$average_cost, `Large losses and net reserves` = r$net
  ))
  netsimr_write_report(file, "Reserving Report", "NetReserve by NetSimR",
                       list(key, settings, development, ultimates, roll, uncertainty, ifrs, more, if (ok(r$net)) rsv_large_report_section(r$net), munich, omitted, guide),
                       accent = c(glow = "rgba(251, 146, 60, 0.35)", dark = "#431407", middle = "#7c2d12", bright = "#ea580c",
                                  eyebrow = "#fdba74"),
                       generated = generated, sign_off = sign_off)
}
