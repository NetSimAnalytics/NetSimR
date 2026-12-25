##############
#The reinsurance pricing tool's Catastrophe tab, and its layer's distribution without simulation
##############

# The exceedance curves at each return period
xlp_cat_curve_table <- function(e) {
  c <- e$curve
  cell <- function(x) if (is.na(x)) netsimr_dash else netsimr_amount(x)
  list(header = c("Return period", "Largest event (OEP)", "Year's total (AEP)", "TVaR, largest event", "TVaR, year's total"),
       rows = lapply(seq_len(nrow(c)), function(i) list(paste("1 in", format(c$return_period[i])), cell(c$oep[i]), cell(c$aep[i]), cell(c$oep_tvar[i]), cell(c$aep_tvar[i]))),
       note = paste0("From ", format(e$years, big.mark = ",", scientific = FALSE), " simulated years. A return period longer than those years has no figure, and one near it rests on few of them."))
}

# The layer priced: its terms and its figures, with the expenses as a share of the premium and the level of the capital
xlp_cat_layer_table <- function(l, load_text, expenses, level) {
  s <- l$summary
  row <- function(name, value) list(name, value)
  list(header = c("Layer", paste(netsimr_amount(l$limit), "xs", netsimr_amount(l$retention))),
       rows = list(row("Reinstatements", xlp_reinstatement_text(l$reinstatements, l$reinstatement_rate)),
                   row("Annual aggregate deductible", netsimr_amount(l$aggregate_deductible)), row("Expenses and brokerage, of the premium", netsimr_percent_typed(expenses)),
                   row("Expected recovery", netsimr_amount(s[["expected_recovery"]])), row("Its standard deviation", netsimr_amount(s[["sd"]])),
                   row(paste0("Load (", load_text, ")"), netsimr_amount(s[["load"]])), row("Technical premium, upfront", netsimr_amount(s[["upfront_premium"]])),
                   row("Expected reinstatement premium", netsimr_amount(s[["reinstatement_premium"]])), row("Rate on line", netsimr_percent(s[["rate_on_line"]], 2)),
                   row("Loss on line", netsimr_percent(s[["loss_on_line"]], 2)), row("Years the layer is reached", netsimr_percent(s[["attachment"]], 2)),
                   row("Years its cover is all used", netsimr_percent(s[["exhaustion"]], 2)), row(paste0("Capital (TVaR ", netsimr_percent_typed(level), " less the mean)"), netsimr_amount(s[["capital"]]))),
       note = paste0("Simulation error of the expected recovery: about ", netsimr_amount(l$standard_error), " (one standard error)."))
}

xlp_server_catastrophe <- function(input, output, session, tool) {
  number <- tool$number
  cat_table <- cat_table_server(input, output, session, function(id) tool$loaded$columns[[id]])
  cat_given_years <- reactive(cat_table$uploading() && identical(input$cat_type, "ylt"))
  cat_ylt <- reactive({
    validate(need(cat_table$used(), "Choose the example or upload a catastrophe model's table."))
    years <- number(input$cat_years)
    # (a year table has its own years, and the page then hides this input)
    validate(need(cat_given_years() || (is.finite(years) && years >= 1000 && years <= 1e6 && years == round(years)),
                  "The years to simulate must be a whole number from 1,000 to 1,000,000."))
    withProgress(message = "Reading the catastrophe table", value = 0.4,
                 netsimr_checked(cat_table$table(years)))
  })
  cat_curve <- reactive(cat_exceedance(cat_ylt()))
  cat_load_text <- reactive(if (identical(input$cat_load, "coc")) paste0(format(number(input$cat_coc)), "% of the capital at ", format(100 * as.numeric(or_default(input$cat_level, "0.995"))), "%") else
    paste0(format(number(input$cat_sd_load)), "% of the standard deviation"))
  cat_priced <- reactive({
    ylt <- cat_ylt()
    v <- function(id) number(input[[id]])
    validate(netsimr_need_amount(input, "cat_aggregate_deductible", "the annual aggregate deductible"))
    validate(need(is.finite(v("cat_retention")) && v("cat_retention") >= 0, "Enter the retention of the layer, at least 0."),
             need(is.finite(v("cat_limit")) && v("cat_limit") > 0, "Enter the limit of the layer, above 0."),
             need(is.na(v("cat_reinstatements")) || (v("cat_reinstatements") >= 0 && v("cat_reinstatements") == round(v("cat_reinstatements"))), "The reinstatements must be a whole number of at least 0, or empty for unlimited."),
             need(is.finite(v("cat_reinstatement_rate")) && v("cat_reinstatement_rate") >= 0, "Enter the reinstatement rate, at least 0%."),
             need(is.finite(v("cat_expenses")) && v("cat_expenses") >= 0 && v("cat_expenses") < 100, "The expenses must be from 0% to below 100%."))
    coc <- identical(input$cat_load, "coc")
    load <- v(if (coc) "cat_coc" else "cat_sd_load")
    validate(need(is.finite(load) && load >= 0, "Enter the load, at least 0%."))
    netsimr_checked(tool$attempt(cat_layer(
      ylt, v("cat_retention"), v("cat_limit"), if (is.na(v("cat_reinstatements"))) Inf else v("cat_reinstatements"), v("cat_reinstatement_rate") / 100,
      aggregate_deductible = if (is.finite(v("cat_aggregate_deductible"))) v("cat_aggregate_deductible") else 0, sd_load = if (coc) 0 else load / 100,
      coc_rate = if (coc) load / 100, level = as.numeric(or_default(input$cat_level, "0.995")), expenses = v("cat_expenses") / 100)))
  })

  output$cat_stats <- renderUI({
    e <- cat_curve()
    at <- function(period) netsimr_amount(e$curve$oep[e$curve$return_period == period])
    div(class = "dft-stats",
        netsimr_stat_tile("Average annual loss", netsimr_amount(e$aal[["mean"]]), icon_name = "coins", note = paste("Standard deviation", netsimr_amount(e$aal[["sd"]]))),
        netsimr_stat_tile("1 in 200, largest event", if (e$years >= 200) at(200) else netsimr_dash, icon_name = "house-tsunami", note = paste(netsimr_fmt(e$events_a_year, 3), "events a year")),
        netsimr_stat_tile("Technical premium", quiet_text(netsimr_amount(cat_priced()$summary[["upfront_premium"]])), icon_name = "tags", accent = TRUE, note = "Upfront, for the layer"),
        netsimr_stat_tile("Rate on line", quiet_text(netsimr_percent(cat_priced()$summary[["rate_on_line"]], 2)), icon_name = "percent",
                          note = paste("Loss on line", quiet_text(netsimr_percent(cat_priced()$summary[["loss_on_line"]], 2)))))
  })
  quiet_text <- function(expr) or_default(quiet(expr), netsimr_dash)
  output$cat_curve_table <- renderUI(do.call(netsimr_table, xlp_cat_curve_table(cat_curve())))
  cat_layer_table <- function() xlp_cat_layer_table(cat_priced(), cat_load_text(), number(input$cat_expenses) / 100, as.numeric(or_default(input$cat_level, "0.995")))
  output$cat_layer_table <- renderUI(do.call(netsimr_table, cat_layer_table()))

  tool$add_chart("cat_curve_plot", function(in_dark) {
    a <- cat_annual(cat_ylt())
    n <- length(a$total)
    k <- unique(round(exp(seq(log(5), log(n / 1.5), length.out = 250))))
    k <- k[k >= 1 & k <= n]
    layer <- quiet(cat_priced())
    curves <- list(list(name = "Largest event (OEP)", x = n / k, y = sort(a$largest, decreasing = TRUE)[k], colour = netsimr_palette[1]),
                   list(name = "Year's total (AEP)", x = n / k, y = sort(a$total, decreasing = TRUE)[k], colour = xlp_chart_colours(in_dark)$accent),
                   if (!is.null(layer)) list(name = "Year's total net of the layer", x = n / k, y = sort(layer$annual$net, decreasing = TRUE)[k], colour = netsimr_palette[2]))
    netsimr_line_chart(Filter(Negate(is.null), curves), "Return period (years)", "Loss", in_dark, x_log = TRUE)
  }, alt = "The loss of each return period, of the largest event and of the year, before and after the layer")

  output$download_cat_years <- downloadHandler(
    filename = function() "catastrophe_years.csv",
    content = function(file) utils::write.csv(cat_priced()$annual, file, row.names = FALSE)
  )
  output$download_cat_curve <- downloadHandler(
    filename = function() "exceedance_curves.csv",
    content = function(file) utils::write.csv(cat_curve()$curve, file, row.names = FALSE)
  )

  # the terms of the layer priced, for the settings of the report and the workbook
  cat_terms <- function() {
    l <- cat_priced()
    list(`Occurrence layer` = paste0(xlp_layer_label(l$retention, l$limit), ", ", xlp_reinstatement_text(l$reinstatements, l$reinstatement_rate)),
         `Annual aggregate deductible` = netsimr_amount(l$aggregate_deductible), Load = cat_load_text(), `Expenses and brokerage` = netsimr_percent_typed(number(input$cat_expenses) / 100))
  }

  # the section of the report, when the tab has a table
  cat_report <- function(figure) {
    if (!cat_table$used()) return(NULL)
    e <- cat_curve()
    l <- cat_priced()
    list(tiles = list(Table = list(value = cat_table$source(), note = paste(format(e$years, big.mark = ",", scientific = FALSE), "years")),
                      `Average annual loss` = netsimr_amount(e$aal[["mean"]]), `Technical premium` = list(value = netsimr_amount(l$summary[["upfront_premium"]]), note = "Upfront, for the layer"),
                      `Rate on line` = netsimr_percent(l$summary[["rate_on_line"]], 2)),
         tables = list(list(table = cat_layer_table(), title = "The occurrence layer"), list(table = xlp_cat_curve_table(e), title = "Exceedance curves")),
         charts = list(figure("cat_curve_plot", "Loss by return period", wide = TRUE)))
  }

  # ---- the Layer tab's layer on the Programmes tab's gross portfolio, without simulation
  exact_layer <- reactive({
    lay <- tool$layer()
    f <- tool$prog_model("frequency")
    s <- tool$prog_model("severity")
    zero <- grepl("Extra zeros", f$labels, fixed = TRUE)
    validate(need(all(is.finite(c(f$params, s$params))) && all(f$params[!zero] > 0), "Enter the parameters of the claim count and the claim size."),
             need(!identical(s$name, "Normal"), "The Normal claim size can be negative: the layer needs another distribution."))
    tail <- tool$prog_slices()
    netsimr_checked(tool$attempt(aggregate_distribution(xlp_prog_frequencies[[f$name]]$id, f$params, xlp_prog_severities[[s$name]]$id, s$params, tail$threshold, tail$alpha,
                                                        deductible = lay$deductible, limit = lay$limit, reinstatements = lay$reinstatements, aggregate_deductible = lay$aggregate_deductible)))
  })
  # (the report and the workbook have the comparison's portfolio too, which may be an earlier one)
  exact_portfolio <- function() {
    paste0("claim count ", tool$prog_model_text(tool$prog_model("frequency")), ", claim size ", tool$prog_model_text(tool$prog_model("severity")),
           if (!is.null(tool$prog_tail_text())) paste0(", ", sub("^Pareto tail: (.*)[.]$", "Pareto tail \\1", tool$prog_tail_text())))
  }
  exact_table <- function() {
    a <- exact_layer()
    levels <- c(0.8, 0.9, 0.95, 0.99, 0.995, 0.999)
    q <- stats::quantile(a, levels)
    t <- aggregate_tvar(a, levels)
    list(header = c("Return period", "Percentile", "Loss to the layer (VaR)", "Mean beyond it (TVaR)"),
         rows = lapply(seq_along(levels), function(i) list(paste("1 in", format(round(1 / (1 - levels[i])), big.mark = ",")), paste0(format(100 * levels[i]), "%"), netsimr_amount(q[[i]]), netsimr_amount(t[i]))),
         note = paste0("The layer of ", xlp_layer_label(a$deductible, a$limit), " of the Layer tab, with its annual terms, on the gross portfolio (", exact_portfolio(),
                       "): worked out with a ",
                       "Fourier transform, so the figures have no seed and no simulation error."))
  }
  output$exact_stats <- renderUI({
    a <- exact_layer()
    div(class = "dft-stats",
        netsimr_stat_tile("Expected loss to the layer", netsimr_amount(a$mean), icon_name = "coins", accent = TRUE, note = "A year, after the annual terms"),
        netsimr_stat_tile("Standard deviation", netsimr_amount(a$sd), icon_name = "arrows-left-right"),
        netsimr_stat_tile("Years without a loss", netsimr_percent(a$p_zero), icon_name = "calendar-check"),
        netsimr_stat_tile("Loss on line", netsimr_percent(a$mean / a$limit, 2), icon_name = "percent", note = "Expected loss over the limit"))
  })
  output$exact_table <- renderUI(tagList(do.call(netsimr_table, exact_table()),
                                         netsimr_help("The report and the workbook have this table once the programmes are compared.")))

  list(cat_table = cat_table, cat_given_years = cat_given_years, exact_portfolio = exact_portfolio,
       cat_ylt = cat_ylt, cat_curve = cat_curve, cat_priced = cat_priced, cat_terms = cat_terms, cat_report = cat_report, exact_layer = exact_layer, exact_table = exact_table)
}
