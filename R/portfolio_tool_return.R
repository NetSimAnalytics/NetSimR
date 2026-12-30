##############
#The return on capital by line in the portfolio tool
##############

# The premiums and expenses by line and their return on capital, among the results of the Capital tab. `tool` holds what
# the earlier tabs define; it returns what the downloads and the settings file use.
pfo_server_return <- function(input, output, session, tool) {
  current <- tool$current
  number <- tool$number
  kinds <- c("premium", "expenses")

  # each line's inputs go by its key (tool$line_keys()): a line renamed keeps its premium
  roc_id <- function(kind, key) paste0("roc_", kind, "_", key)
  # a loaded settings file's values, a list with a vector for each kind, named by the keys
  loaded_return <- reactiveVal(list())
  roc_value <- function(kind, key) {
    x <- tool$drawn$value(roc_id(kind, key))
    if (is.null(x)) x <- or_default(loaded_return()[[kind]], numeric(0))[key]
    number(unname(x))
  }

  output$roc_inputs <- renderUI({
    keys <- current()$spec$keys
    cells <- isolate(lapply(seq_along(keys), function(i) {
      line <- names(keys)[i]
      cell <- function(control, col, kind, name) netsimr_paste_cell(netsimr_hidden_label(control), i, col, kind, name, line)
      tagList(
        div(class = "netsimr-input-name", line),
        cell(netsimr_amount_input(roc_id("premium", keys[i]), paste("Premium of", line), value = roc_value("premium", keys[i]), min = 0), 1, "amount", "premiums"),
        cell(numericInput(roc_id("expenses", keys[i]), paste0("Expenses of ", line, ", % of premium"), value = roc_value("expenses", keys[i]), min = 0, max = 99,
                          step = 0.5, width = "100%"), 2, "percent", "expenses"))
    }))
    head <- function(x) div(class = "dft-grid-head", x)
    tagList(
      netsimr_paste_grid(
        div(class = "netsimr-grid-wrap", div(class = "netsimr-input-grid pfo-return-grid", head("Line"), head("Premium"), head("Expenses, % of premium"), cells)),
        "line", "lines", "To paste from Excel, copy one or both columns, click the box of the first line and press Ctrl+V."),
      netsimr_help("The premium of the simulated year, net of the cost of reinsurance where the losses are net of it. The expenses",
                   "include commission; empty for none.")
    )
  })

  # the capital shared by each method, once for a run: the premiums can then change without the wait
  shared <- reactive({
    p <- current()$portfolio
    long <- pfo_shapley_long(p)
    out <- netsimr_checked(roc_shared(p$losses[names(p$losses) != "total"], if (identical(input$roc_measure, "var")) "var" else "tvar",
                                      setdiff(names(capital_allocation_methods), if (!is.null(long)) "shapley"), p$level, p$table_years))
    out$left_out <- long
    out
  })
  returns <- reactive({
    keys <- current()$spec$keys
    x <- shared()
    method <- or_default(input$roc_method, "euler")
    target <- number(input$roc_target)
    values <- lapply(stats::setNames(nm = kinds), function(kind) stats::setNames(vapply(keys, function(key) roc_value(kind, key), numeric(1)), names(keys)))
    expenses <- ifelse(is.na(values$expenses), 0, values$expenses)
    do.call(validate, lapply(names(keys), function(line) netsimr_need_amount(input, roc_id("premium", keys[[line]]), paste("the premium of", line))))
    validate(need(method %in% x$methods, paste(x$left_out, "Choose another method.")),
             need(all(values$premium >= 0, na.rm = TRUE), "A premium cannot be below 0."),
             need(all(expenses >= 0 & expenses < 100), "The expenses must be from 0% to below 100% of the premium."),
             need(is.finite(target) && target >= 0, "Enter the target return on capital, of at least 0%."))
    out <- roc_results(x, values$premium, expenses / 100, target / 100, method)
    out$left_out <- x$left_out
    out
  })
  output$roc_table <- renderUI(do.call(netsimr_table, pfo_return_on_capital_table(returns())))
  output$roc_methods_table <- renderUI(do.call(netsimr_table, pfo_return_methods_table(returns())))
  output$roc_plot <- netsimr_chart(function(dark) pfo_return_chart(returns(), dark), alt = "Each line's return on capital and the target")
  # the returns for the downloads: none without a premium, as nobody asked for them
  return_part <- function() {
    x <- quiet(returns())
    if (!is.null(x) && any(is.finite(x$by_line$return_on_capital))) x
  }
  output$roc_given <- reactive(!is.null(return_part()))
  outputOptions(output, "roc_given", suspendWhenHidden = FALSE)

  # the premiums and expenses for the settings file, by the names of the lines as they are set now; nothing without any
  return_settings <- function() {
    keys <- tool$line_keys()
    values <- lapply(stats::setNames(nm = kinds), function(kind) vapply(keys, function(key) roc_value(kind, key), numeric(1), USE.NAMES = FALSE))
    if (any(is.finite(unlist(values)))) list(roc_lines = names(keys), roc_premium = values$premium, roc_expenses = values$expenses)
  }
  # those of a settings file `v`; a file without them clears those there are
  load_return <- function(v) {
    lines <- as.character(v$roc_lines)
    cat <- !identical(v$cat_source, "none")
    keys <- vapply(lines, function(line) {
      if (cat && identical(line, trimws(or_default(v$cat_name, "Catastrophe")))) "cat" else
        if (identical(v$line_source, "upload")) paste0("u", tool$column_number(line)) else as.character(match(line, trimws(v$line_name)))
    }, character(1), USE.NAMES = FALSE)
    values <- lapply(stats::setNames(nm = kinds), function(kind) {
      x <- suppressWarnings(as.numeric(v[[paste0("roc_", kind)]]))
      if (length(x) == length(keys)) stats::setNames(x, keys)[!is.na(keys)] else numeric(0)
    })
    loaded_return(values)
    there <- unique(c(keys[!is.na(keys)], unname(quiet(current()$spec$keys))))
    for (kind in kinds) for (key in there) {
      id <- roc_id(kind, key)
      tool$drawn$replace(id)
      updateNumericInput(session, id, value = unname(values[[kind]][key]))
    }
  }

  list(roc_value = roc_value, returns = returns, return_part = return_part, return_settings = return_settings, load_return = load_return)
}

# Each line's return on capital, from return_on_capital() or the tool's (the arguments of netsimr_table())
pfo_return_on_capital_table <- function(x) {
  b <- x$by_line
  last <- nrow(b)
  percent <- netsimr_percent
  under <- function(text) tagList(tags$br(), tags$small(paste0("(", text, ")")))
  range <- function(i) {
    ends <- c(b$return_low[i], b$return_high[i])
    if (anyNA(ends) || all(is.infinite(ends))) return(NULL)
    under(if (ends[2] == Inf) paste("above", percent(ends[1])) else if (ends[1] == -Inf) paste("below", percent(ends[2])) else paste(percent(ends[1]), "to", percent(ends[2])))
  }
  cells <- function(i) {
    change <- b$premium_for_target[i] / b$premium[i] - 1
    list(if (i == last) "Total" else b$line[i], netsimr_amount(b$premium[i]), netsimr_amount(b$expenses[i]), netsimr_amount(b$expected_loss[i]), netsimr_amount(b$expected_result[i]),
         netsimr_amount(b$capital[i]), tagList(percent(b$return_on_capital[i]), range(i)),
         tagList(netsimr_amount(b$premium_for_target[i]), if (is.finite(change)) under(netsimr_signed_percent(change))))
  }
  measure <- if (x$measure == "tvar") "TVaR" else "VaR"
  lines <- b[-last, ]
  none <- lines$line[lines$capital <= 0]
  list(header = c("Line", "Premium", "Expenses", "Expected loss", "Expected result", "Capital", "Return on capital", paste0("Premium for a ", netsimr_percent_typed(x$target), " return")),
       rows = lapply(seq_len(last - 1), cells), total = cells(last), stack = TRUE,
       note = c(paste0("The capital is the ", measure, " at ", netsimr_percent_typed(x$level), " less the expected loss, which the premium pays, shared by ", roc_method_words[[x$methods[1]]],
                       ". The expected result is the premium less the expenses and the expected loss, before tax and investment income."),
                if (all(is.na(lines$premium))) "Enter the premiums for the returns. The last column needs none: it is what each line has to charge for the target." else
                  if (anyNA(lines$premium)) "The total has a return once every line has a premium.",
                if (x$methods[1] == "euler" && all(is.finite(lines$premium))) "A line above the total's return raises it when it grows by a little, and one below lowers it.",
                if (any(is.finite(b$return_low))) "The range beside a return is the 95% one that the number of simulations leaves; the doubt about the lines' distributions is not in it.",
                if (length(none)) paste0("No return for ", paste(none, collapse = ", "), ": it offsets the other lines' bad years, so it needs no capital of its own.")))
}

# The return of each line under each method of sharing the capital
pfo_return_methods_table <- function(x) {
  r <- x$returns
  cells <- function(i) c(list(if (r$line[i] == "total") "Total" else r$line[i]), as.list(netsimr_percent(unlist(r[i, x$methods]))))
  last <- nrow(r)
  list(header = c("Return on capital", unname(capital_allocation_methods[x$methods])), rows = lapply(seq_len(last - 1), cells), total = cells(last),
       note = c("The same capital in total, shared in other ways: a line above the target by every method is so whatever the choice.", x$left_out))
}

# Each line's return and the total's, with the target across them
pfo_return_chart <- function(x, dark = FALSE) {
  b <- x$by_line
  shown <- is.finite(b$return_on_capital)
  validate(need(any(shown), "Enter the premiums for the returns."))
  colours <- pfo_chart_colours(dark)
  chart <- netsimr_category_chart(ifelse(b$line == "total", "Total", b$line)[shown], bars = list(name = "Return on capital", values = b$return_on_capital[shown], colour = colours$accent_soft),
                                  x_title = "Line", y_title = "Return on capital", dark = dark, y_percent = TRUE)
  # (the axis goes up to the target too)
  name <- paste("Target,", netsimr_percent_typed(x$target))
  chart$ylim <- netsimr_zero_range(c(b$return_on_capital[shown], x$target))
  chart$layers <- c(chart$layers, list(netsimr_layer_hline(x$target, colours$var, lty = 2, lwd = 1.8, key = name)))
  chart$legend <- c(chart$legend, list(list(label = name, colour = colours$var, type = "line", lty = 2)))
  chart
}

# The returns with their basis, for the workbook, and the total's return for the sign-off
pfo_return_download <- function(x) {
  if (!is.null(x)) cbind(x$by_line, target = x$target, measure = if (x$measure == "tvar") "TVaR" else "VaR", level = x$level, method = capital_allocation_methods[[x$methods[1]]])
}
pfo_return_total <- function(x) if (!is.null(x) && is.finite(utils::tail(x$by_line$return_on_capital, 1))) utils::tail(x$by_line$return_on_capital, 1)
