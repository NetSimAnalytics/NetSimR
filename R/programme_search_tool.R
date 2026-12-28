##############
#The search for a layer on NetTreaty's Programmes tab
##############

# The card of the search, below the comparison: what to try, what the layer costs and what is best
xlp_search_card <- function() {
  bslib::card(
    netsimr_card_header("magnifying-glass-chart", "Search for a layer", "Every combination of these retentions and limits, on the gross portfolio above."),
    bslib::card_body(
      div(class = "param-grid-2",
          textInput("srch_retentions", "Retentions to try", value = "500,000, 1,000,000, 2,000,000, 5,000,000, 10,000,000", width = "100%"),
          textInput("srch_limits", "Limits to try", value = "2,000,000, 5,000,000, 10,000,000, 20,000,000, 30,000,000", width = "100%"),
          textInput("srch_shares", "Quota shares to try (%)", value = "0", width = "100%"),
          numericInput("srch_commission", "Commission of the quota share (%)", value = 25, min = 0, max = 100, step = 1, width = "100%"),
          textInput("srch_reinstatements", "Reinstatements to try (empty for unlimited)", value = "1", width = "100%"),
          selectInput("srch_objective", "Best is", c("The highest value" = "value", "The lowest capital" = "capital", "The lowest margin" = "margin"), selectize = FALSE, width = "100%"),
          numericInput("srch_sd", "Layer price: share of the standard deviation (%)", value = 10, min = 0, step = 5, width = "100%"),
          numericInput("srch_minimum", "Layer price: lowest rate on line (%)", value = 1, min = 0, step = 0.5, width = "100%"),
          netsimr_amount_input("srch_capital", "Capital of at most (optional)", value = NA, min = 0),
          netsimr_amount_input("srch_budget", "Reinsurance premium of at most (optional)", value = NA, min = 0)),
      actionButton("run_search", "Search", icon = icon("play"), class = "btn-run"),
      netsimr_help("A layer's price is its expected loss and the share of its standard deviation, over 1 less the reinsurer's loading, and at least the",
                   "lowest rate on line. Set these to what your reinsurers ask: a layer that costs too little looks best. Reinstatements are paid at the",
                   "Layer tab's rate."),
      uiOutput("search_stats"),
      netsimr_plot_output("search_plot"),
      uiOutput("search_tables"),
      div(class = "netsimr-downloads",
          downloadButton("download_search", "Every programme tried (CSV)", class = "btn-outline-dft"),
          actionButton("search_compare", "Add the best to the comparison", icon = icon("plus"), class = "btn-outline-dft"))
    )
  )
}

# The search of NetTreaty's Programmes tab: its outputs and observers. `tool` holds what the earlier tabs
# define; it returns what it defines, for the report.
xlp_server_search <- function(input, output, session, tool) {
  number <- tool$number

  search_spec <- reactive({
    gross <- tool$portfolio_spec()
    amounts <- function(id, what) {
      x <- netsimr_amount_list(input[[id]])
      validate(need(length(x$bad) == 0, paste0("The ", what, " to try have '", x$bad[1], "', which is not an amount above 0.")),
               need(length(x$values) > 0, paste0("Enter the ", what, " to try, such as 1,000,000, 2,000,000.")))
      x$values
    }
    retentions <- amounts("srch_retentions", "retentions")
    limits <- amounts("srch_limits", "limits")
    shares <- netsimr_number_list(input$srch_shares)
    validate(netsimr_need_clear(shares, "The quota shares to try"))
    shares <- shares$values
    if (length(shares) == 0) shares <- 0
    validate(need(!anyNA(shares) && all(shares >= 0 & shares < 100), "The quota shares to try must be percentages from 0 to below 100, such as 0, 10, 20."))
    reinstatements <- netsimr_number_list(input$srch_reinstatements)$values
    if (length(reinstatements) == 0) reinstatements <- Inf
    validate(need(!anyNA(reinstatements) && all(reinstatements >= 0 & (is.infinite(reinstatements) | reinstatements == round(reinstatements))),
                  "The reinstatements to try must be whole numbers of at least 0, such as 1, 2."))
    tried <- length(retentions) * length(limits) * length(unique(shares)) * length(unique(reinstatements))
    validate(need(tried <= 500, paste("That is", format(tried, big.mark = ","), "programmes to try: give fewer amounts, for at most 500.")))
    percent <- function(id, what, most = Inf) {
      x <- number(input[[id]])
      validate(need(is.finite(x) && x >= 0 && x <= most, paste0("Enter ", what, ", ", if (is.finite(most)) paste0("from 0% to ", most, "%.") else "at least 0%.")))
      x / 100
    }
    validate(netsimr_need_amount(input, "srch_capital", "the highest capital"), netsimr_need_amount(input, "srch_budget", "the highest reinsurance premium"))
    most <- function(id) if (is.finite(number(input[[id]]))) number(input[[id]])
    c(gross$arguments, list(
      retentions = retentions, limits = limits, quota_shares = shares / 100, commission = if (any(shares > 0)) percent("srch_commission", "the commission of the quota share", 100) else 0,
      reinstatements = reinstatements, reinstatement_rate = tool$layer()$reinstatement_rate, objective = or_default(input$srch_objective, "value"),
      max_capital = most("srch_capital"), max_premium = most("srch_budget"),
      sd_loading = percent("srch_sd", "the share of the standard deviation in the layer's price"), minimum_rate = percent("srch_minimum", "the lowest rate on line")
    ))
  })

  search_run <- eventReactive(input$run_search, {
    spec <- search_spec()
    withProgress(message = "Trying the programmes", value = 0.3, {
      found <- netsimr_checked(tool$attempt(do.call(optimise_reinsurance, c(spec, list(parallel = netsimr_tool_parallel())))))
      found$spec <- spec
      # the gross portfolio in words, for the report
      found$portfolio <- tool$portfolio_spec()$portfolio
      found
    })
  })
  current_search <- reactive({
    validate(need(isTruthy(input$run_search), "Click Search to try the programmes."))
    search_run()
  })
  search_stale <- reactive(!identical(tryCatch(search_spec(), error = function(e) NULL), current_search()$spec))

  output$search_stats <- renderUI({
    found <- current_search()
    p <- found$programmes
    stale <- if (search_stale()) netsimr_changed_note("search", "Search")
    if (is.na(found$best)) {
      return(tagList(stale, netsimr_help(xlp_search_none(found))))
    }
    b <- p[found$best, ]
    others <- sum(p$close, na.rm = TRUE) - 1
    again <- found$check[nrow(found$check), ]
    tagList(
      stale,
      div(class = "dft-stats",
          netsimr_stat_tile(xlp_search_objectives[[found$objective]], b$programme, icon_name = "trophy", accent = TRUE,
                            note = if (is.na(b$close)) "Simulate more years to see which others are as good" else
                              if (others == 0) "No other is as good" else paste(others, if (others == 1) "other is" else "others are", "as good, within the simulation's error")),
          netsimr_stat_tile("Its margin", netsimr_amount(b$margin), icon_name = "coins", note = paste("Of a net premium of", netsimr_amount(b$reinsurance_premium))),
          netsimr_stat_tile("Its capital", netsimr_amount(b$capital), icon_name = "shield-halved", note = paste(netsimr_amount(b$capital_relief), "less than without reinsurance")),
          netsimr_stat_tile("Its value", netsimr_amount(b$value), icon_name = "scale-balanced", note = paste(netsimr_amount(again$value), "on other simulated years"))),
      if (length(search_edges(found))) netsimr_help(xlp_search_edge_text(found))
    )
  })

  tool$add_chart("search_plot", function(in_dark) xlp_search_chart(current_search(), in_dark),
                 alt = "The margin and the capital of every programme tried, with those no other beats on both")
  output$search_tables <- renderUI({
    found <- current_search()
    tagList(if (!is.null(xlp_search_grid(found))) do.call(netsimr_table, xlp_search_grid(found)),
            div(class = "mt-4", do.call(netsimr_table, xlp_search_table(found))))
  })
  output$download_search <- downloadHandler(filename = function() "reinsurance_search.csv", content = function(file) netsimr_write_csv(current_search()$programmes, file))

  # the best in the first free row of the comparison, at the premium of the search
  observeEvent(input$search_compare, {
    tell <- function(...) showNotification(paste0(...), type = "warning", duration = 8)
    found <- tryCatch(current_search(), error = function(e) NULL)
    if (is.null(found)) return(tell("Click Search first."))
    if (is.na(found$best) || found$best == 1) return(tell("The search found no reinsurance to add."))
    names <- vapply(tool$prog_rows, function(i) trimws(as.character(or_default(tool$prog_value("name", i), ""))), character(1))
    b <- found$programmes[found$best, ]
    if (b$programme %in% names) return(tell(b$programme, " is in the comparison already."))
    row <- tool$prog_rows[!nzchar(names)][1]
    if (is.na(row)) return(tell("The comparison is full: clear a programme's name first."))
    share <- b$quota_share > 0
    values <- c(list(qs = if (share) 100 * b$quota_share, commission = if (share) 100 * found$commission),
                if (!is.na(b$limit)) list(xl_deductible = b$retention, xl_limit = b$limit, xl_reinstatements = if (is.finite(b$reinstatements)) b$reinstatements, xl_premium = round(b$layer_premium)))
    for (field in setdiff(tool$prog_fields, c("name", "xl_time"))) updateNumericInput(session, tool$prog_id(field, row), value = or_default(values[[field]], NA))
    updateSelectInput(session, tool$prog_id("xl_time", row), selected = "0")
    updateTextInput(session, tool$prog_id("name", row), value = b$programme)
    showNotification(paste0(b$programme, " is programme ", row, " of the comparison, at the search's premium. Click Compare to simulate it with the others."), type = "message", duration = 8)
  })

  list(current_search = current_search, search_stale = search_stale)
}

# What to say when no programme is within the capital or the budget
# What the best programme of a search has.
xlp_search_objectives <- c(value = "Highest value", capital = "Lowest capital", margin = "Lowest margin")

xlp_search_none <- function(found) {
  paste0("No programme is within ", paste(c(if (!is.null(found$max_capital)) "the capital", if (!is.null(found$max_premium)) "the reinsurance premium"), collapse = " and "),
         " you entered. The lowest capital of those tried is ", netsimr_amount(min(found$programmes$capital)), ".")
}
xlp_search_edge_text <- function(found) {
  paste0("The best has ", paste(search_edges(found), collapse = " and "), " tried: a better one may be beyond it, so try more.")
}

# The margin and the capital of every programme, with the line of those no other beats on both
xlp_search_chart <- function(found, dark = FALSE) {
  p <- found$programmes
  line <- p[p$efficient, ]
  line <- line[order(line$margin), ]
  colours <- xlp_chart_colours(dark)
  best <- if (!is.na(found$best)) p[found$best, ]
  range_of <- function(x) range(x) + c(-0.04, 0.04) * max(diff(range(x)), max(abs(x)) * 0.02)
  points <- function(rows, colour, name, ...) netsimr_layer_points(rows$margin, rows$capital, colour, name = name, labels = rows$programme, ...)
  legend <- function(label, colour, type) list(label = label, colour = colour, type = type)
  netsimr_chart_model(range_of(p$margin), c(0, max(p$capital) * 1.06), "Margin paid to the reinsurers a year", "Capital", layers = list(
    netsimr_layer_line(line$margin, line$capital, colours$accent, name = "No other beats on both", tip = FALSE),
    points(p[!p$efficient, ], "muted", "Tried", size = 0.7),
    points(line, colours$accent, "No other beats on both"),
    if (!is.null(best)) points(best, netsimr_palette[3], "Best", size = 1.4)
  ), legend = c(list(legend("Tried", "muted", "point"), legend("No other beats on both", colours$accent, "point")), if (!is.null(best)) list(legend("Best", netsimr_palette[3], "point"))),
  dark = dark, x_format = list(type = "amount", digits = 0), y_format = list(type = "amount", digits = 0))
}

# The objective by retention and limit, at the quota share and the reinstatements of the best; NULL for one
# retention or one limit
xlp_search_grid <- function(found) {
  p <- found$programmes
  layers <- p[!is.na(p$limit), ]
  retentions <- sort(unique(layers$retention))
  limits <- sort(unique(layers$limit))
  if (length(retentions) < 2 || length(limits) < 2) return(NULL)
  best <- if (is.na(found$best) || is.na(p$limit[found$best])) layers[1, ] else p[found$best, ]
  shown <- layers[layers$quota_share == best$quota_share & layers$reinstatements == best$reinstatements, ]
  of <- shown[[found$objective]]
  rows <- lapply(retentions, function(r) {
    c(list(netsimr_amount(r)), lapply(limits, function(l) {
      i <- which(shown$retention == r & shown$limit == l)
      text <- netsimr_amount(of[i], scale = of)
      if (identical(shown$programme[i], if (!is.na(found$best)) p$programme[found$best])) paste0(text, " (best)") else text
    }))
  })
  list(header = c("Retention", paste("Limit", netsimr_amount(limits))), rows = rows, stack = TRUE,
       note = paste0("The ", found$objective, " of each layer", if (best$quota_share > 0) paste0(" after a quota share of ", netsimr_percent_typed(best$quota_share)),
                     ", with ", xlp_reinstatement_text(best$reinstatements, found$reinstatement_rate), "."))
}

# The programmes that no other beats on both margin and capital, as far as 15 of them
xlp_search_table <- function(found, most = 15) {
  p <- found$programmes[found$programmes$efficient, ]
  p <- p[order(p$margin), ]
  all <- nrow(p)
  if (all > most) p <- p[unique(round(seq(1, all, length.out = most))), ]
  list(header = c("Programme", "Layer premium", "Margin", "Capital", "Capital relief", "Loss-making years", "Value"), stack = TRUE,
       rows = lapply(seq_len(nrow(p)), function(i) {
         list(p$programme[i], if (is.na(p$limit[i])) netsimr_dash else netsimr_amount(p$layer_premium[i], scale = p$layer_premium), netsimr_amount(p$margin[i], scale = p$margin),
              netsimr_amount(p$capital[i], scale = p$capital), netsimr_amount(p$capital_relief[i], scale = p$capital_relief), netsimr_percent(p$p_loss[i]),
              netsimr_amount(p$value[i], scale = p$value))
       }),
       note = paste0("The programmes that no other beats on both margin and capital", if (all > most) paste0(" (", most, " of ", all, ", spread over the line of the chart)"),
                     ". Priced at the expected loss with ", netsimr_percent_typed(found$sd_loading), " of the standard deviation, a loading of ", netsimr_percent_typed(found$loading),
                     " of the premium and at least ", netsimr_percent_typed(found$minimum_rate), " of the limit."))
}
