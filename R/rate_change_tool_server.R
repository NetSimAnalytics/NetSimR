#' Server function of the rate change tool
#'
#' @description Reads the renewals and the plan, works out the rate change and the price
#'   adequacy with \code{\link{rate_change}} and the plan against actual with
#'   \code{\link{plan_against_actual}}, and shows them; paired with \code{rate_change_tool_UI} by
#'   \code{\link{run_shiny_rate_change_tool}}.
#' @param input Input for the server function.
#' @param output Output for the server function.
#' @param session Session for the server function.
#' @return Called by shiny for its side effects, the outputs and observers of a
#'   session; the value is not used.
#' @keywords internal
#' @import shiny
rate_change_tool_Server <- function(input, output, session) {

  # a single number from an input, NA when it is empty or not a number
  number <- netsimr_input_number

  # who prepared and reviewed the work (R/sign_off.R), of the settings and files the last tab gives it
  sign_off <- netsimr_sign_off_server(input, output, session)

  # the tabs, each a function of its own (below), in the order of what they use of each other
  tool <- list(number = number, sign_off = sign_off, drawn = netsimr_replaced_inputs(input))
  tool <- c(tool, rch_server_renewals(input, output, session, tool))
  tool <- c(tool, rch_server_rates(input, output, session, tool))
  tool <- c(tool, rch_server_adequacy(input, output, session, tool))
  tool <- c(tool, rch_server_plan(input, output, session, tool))
  tool <- c(tool, rch_server_settings(input, output, session, tool))
  # every reactive of the tabs under its own name here too, where tests of the server find it
  list2env(tool, environment())
  invisible(NULL)
}

# The selects of the columns of an uploaded file: `table` has their ids and names. choose(df, likely)
# fills them with the file's columns, choosing the user's own choice, else the one asked for by want() (a
# settings file's), else the one chosen before, else the likely one; chosen(df) gives the columns by name,
# "" for none, and now(name) the choice of one, in the file or not. A select's own choice is used from the
# moment the tool makes it: the browser reports it later.
rch_column_selects <- function(input, session, table) {
  picked <- reactiveVal(list())
  # `wanted`: a settings file's columns, until a file has them all. `placed`: what choose() last put in the
  # selects, of a file with the columns `names`, so that another value is known as the user's. `made`: the
  # choices of the user and of settings files, each with the columns `among` which it was made
  memory <- new.env(parent = emptyenv())
  memory$made <- list()
  lapply(table$id, function(id) {
    observeEvent(input[[id]], {
      if (!is.null(picked()[[id]])) picked(utils::modifyList(picked(), stats::setNames(list(NULL), id)))
    }, ignoreInit = TRUE)
  })
  now <- function(name) {
    id <- table$id[match(name, table$name)]
    or_default(picked()[[id]], or_default(input[[id]], ""))
  }
  chosen <- function(df) {
    vapply(table$name, function(name) if (now(name) %in% names(df)) now(name) else "", character(1))
  }
  choose <- function(df, likely) {
    current <- isolate(vapply(table$name, now, character(1)))
    by_user <- if (!is.null(memory$placed)) table$name[current != memory$placed]
    for (name in by_user) memory$made[[name]] <- list(column = current[[name]], among = memory$names)
    memory$wanted <- memory$wanted[setdiff(names(memory$wanted), by_user)]
    for (name in names(memory$wanted)) memory$made[[name]] <- list(column = memory$wanted[[name]], among = names(df))
    if (all(memory$wanted %in% c("", names(df)))) memory$wanted <- NULL
    out <- vapply(table$name, function(name) {
      made <- memory$made[[name]]
      # (None stays None, unless the file has a likely column that was not there to choose)
      stands <- if (is.null(made)) FALSE else if (nzchar(made$column)) made$column %in% names(df) else
        likely[[name]] %in% c("", made$among)
      if (stands) made$column else if (current[[name]] %in% names(df)) current[[name]] else likely[[name]]
    }, character(1))
    memory$placed <- out
    memory$names <- names(df)
    picks <- stats::setNames(as.list(unname(out)), table$id)
    picked(picks[!vapply(names(picks), function(id) identical(isolate(input[[id]]), picks[[id]]), logical(1))])
    for (id in table$id) updateSelectInput(session, id, choices = c("None" = "", names(df)), selected = picks[[id]])
    invisible(out)
  }
  # (a settings file is a new start)
  want <- function(columns) {
    memory$wanted <- columns
    memory$made <- list()
    memory$placed <- NULL
  }
  list(chosen = chosen, choose = choose, want = want, now = now)
}

# How a column's shares are written, the radio buttons `id`: guess(column, percent) sets them from a file,
# unless the user, or a settings file by hold(column, unit), has said it for that column. `column()` is the
# column chosen.
rch_unit_choice <- function(input, session, id, column) {
  memory <- new.env(parent = emptyenv())
  observeEvent(input[[id]], {
    if (!identical(input[[id]], memory$placed)) memory$held <- column()
  }, ignoreInit = TRUE, priority = 20)
  list(
    hold = function(column, unit) {
      memory$held <- column
      memory$placed <- unit
    },
    guess = function(column, percent) {
      if (!nzchar(column) || identical(memory$held, column)) return(invisible(NULL))
      memory$placed <- if (percent) "percent" else "share"
      updateRadioButtons(session, id, selected = memory$placed)
    }
  )
}

# The Renewals tab of the rate change tool: its outputs and observers. `tool` holds what the
# earlier tabs define; the tab returns what it defines, for the tabs after it.
rch_server_renewals <- function(input, output, session, tool) {
  number <- tool$number
  using_example <- reactive(identical(input$source, "example"))
  source_name <- reactive(if (using_example()) "the example, a simulated book" else input$file$name)

  renewals_data <- reactive({
    if (using_example()) return(NetSimR::renewal_book)
    netsimr_read_upload(input, input$file, list(header = "header", sep = "sep", dec = "dec"),
                        "Upload a file of renewals on the Renewals tab, or choose the example.", min_columns = 2)
  })
  dec <- function() if (using_example()) "." else or_default(input$dec, ".")
  # a file uploaded is the data, also after the example
  observeEvent(input$file, updateRadioButtons(session, "source", selected = "upload"))
  observeEvent(input$try_example, {
    updateRadioButtons(session, "source", selected = "example")
    updateRadioButtons(session, "plan_source", selected = "example")
    bslib::nav_select("rch_navbar", "rate", session = session)
  })

  selects <- rch_column_selects(input, session, rch_columns)
  units <- rch_unit_choice(input, session, "other_units", function() selects$now("other_change"))
  # (before the outputs of the same data, which use the columns chosen here)
  choose_columns <- function(df) {
    column <- selects$choose(df, rch_guess_columns(names(df)))[["other_change"]]
    units$guess(column, rch_looks_percent(df[[column]], dec()))
  }
  # what a settings file shows the figures by, until there are columns to choose from
  loaded <- new.env(parent = emptyenv())
  observeEvent(renewals_data(), choose_columns(renewals_data()), priority = 10)
  columns <- reactive(selects$chosen(renewals_data()))

  # the renewals as rate_change() reads them
  renewals <- reactive({
    df <- renewals_data()
    cols <- columns()
    validate(need(nzchar(cols[["expiring_premium"]]) && nzchar(cols[["renewing_premium"]]),
                  "Choose the columns of the expiring and the renewing premium on the Renewals tab."))
    for (what in rate_change_pairs) {
      validate(need(nzchar(cols[[paste0("expiring_", what)]]) == nzchar(cols[[paste0("renewing_", what)]]),
                    paste0("Choose the ", what, " of both years on the Renewals tab, or of neither.")))
    }
    used <- cols[rate_change_numbers][nzchar(cols[rate_change_numbers])]
    twice <- used[duplicated(used)]
    validate(need(length(twice) == 0, paste0("The column '", twice[1], "' is chosen twice on the Renewals tab.")))
    netsimr_checked(rch_renewals(df, cols, dec(), or_default(input$other_units, "share")))
  })

  # the currencies, when there are several, and what one unit of each is worth in that of the results: 1 for
  # the most frequent until another is entered (not when another has a rate, as from an earlier file: that is
  # a rate to another currency, and the two would pass for equal)
  currencies <- reactive(rch_currencies(renewals()$currency))
  loaded_exchange <- reactiveVal(numeric(0))
  exchange_value <- function(currency) {
    x <- tool$drawn$value(rch_exchange_id(currency))
    if (!is.null(x)) return(number(x))
    x <- unname(loaded_exchange()[currency])
    if (is.na(x) && identical(currency, currencies()[1]) && all(is.na(vapply(currencies()[-1], exchange_value, numeric(1))))) 1 else x
  }
  output$exchange_inputs <- renderUI({
    names <- currencies()
    if (is.null(names) || length(names) > rch_max_currencies) return(NULL)
    tagList(
      netsimr_help("What one unit of each currency is worth in the currency of the results, which has 1. Both years are converted at the same",
                   "rate, so that a move of the currencies does not pass for one of the rates."),
      div(class = "param-grid-2", isolate(lapply(names, function(x) numericInput(rch_exchange_id(x), paste("1", x, "is"), value = exchange_value(x), min = 0))))
    )
  })
  exchange_rates <- reactive({
    names <- currencies()
    if (is.null(names)) return(NULL)
    validate(need(length(names) <= rch_max_currencies, paste0("The column of the currency has ", length(names), " values, more than the ",
                                                             rch_max_currencies, " the tool takes: choose another on the Renewals tab.")))
    rates <- vapply(names, exchange_value, numeric(1))
    bad <- names[!is.finite(rates) | rates <= 0]
    validate(need(length(bad) == 0, paste0("Enter the exchange rate of ", paste(bad, collapse = ", "), " below the column of the currency, on the Renewals tab.")))
    rates
  })

  # the class of each policy as the rate change reads it, NULL without a column of them
  policy_class <- reactive({
    column <- columns()[["class"]]
    if (!nzchar(column)) return(NULL)
    x <- renewals_data()[[column]]
    rate_change_class(if (is.numeric(x)) x else trimws(as.character(x)))
  })
  classes <- reactive({
    renewals()
    if (is.null(policy_class())) return("All policies")
    names(sort(table(policy_class()), decreasing = TRUE))
  })
  has_terms <- reactive(any(c("expiring_limit", "expiring_deductible") %in% names(renewals())))

  # each class's method: its inputs, else a loaded settings file's, else the example's
  loaded_terms <- reactiveVal(list())
  term_default <- function(field, class) {
    x <- loaded_terms()[[class]][[field]]
    if (is.null(x) && using_example()) x <- rch_example_terms[[class]][[field]]
    or_default(x, rch_term_fields[[field]])
  }
  # (the inputs of the example's classes start again from its methods in another file)
  term_id <- function(field, class) paste0(rch_term_id(field, class), if (using_example()) "_ex")
  term_values <- function(class) {
    lapply(stats::setNames(nm = names(rch_term_fields)), function(field) or_default(tool$drawn$value(term_id(field, class)), term_default(field, class)))
  }
  too_many <- function() length(classes()) > rch_max_classes

  output$term_inputs <- renderUI({
    names <- classes()
    if (!has_terms()) {
      return(netsimr_help("Choose the columns of the limits or the deductibles to value their changes. Without them the rate",
                          "change allows for the exposure and the other changes only."))
    }
    if (too_many()) {
      return(netsimr_help(paste0("The column of the class has ", length(names), " values. Choose one with at most ", rch_max_classes,
                                 ", such as the line of business, to value their changes of cover.")))
    }
    cells <- isolate(lapply(names, function(class) {
      v <- term_values(class)
      id <- function(field) term_id(field, class)
      box <- function(field, label, ...) numericInput(id(field), label, value = v[[field]], width = "100%", ...)
      shown <- function(method, ...) conditionalPanel(sprintf("input['%s'] == '%s'", id("method"), method), ...)
      tagList(
        div(class = "rch-name", class),
        netsimr_hidden_label(selectInput(id("method"), paste("How the cover of", class, "is valued"), rch_methods, v$method, selectize = FALSE, width = "100%")),
        div(shown("curve", netsimr_hidden_label(selectInput(id("curve"), paste("Exposure curve of", class), rch_curves, v$curve, selectize = FALSE, width = "100%"))),
            shown("doubling", netsimr_hidden_label(box("doubling", paste("% more for each doubling of the limit in", class), min = 1, max = 99, step = 1))),
            shown("lognormal", div(class = "rch-term-params", box("meanlog", "meanlog", step = 0.1), box("sdlog", "sdlog", min = 0, step = 0.1))),
            shown("pareto", div(class = "rch-term-params", box("alpha", "alpha", min = 0, step = 0.1), box("minimum", "Smallest claim", min = 0, step = 1000))))
      )
    }))
    tagList(
      div(class = "rch-grid-wrap", div(class = "rch-term-grid", div(class = "dft-grid-head", "Class"), div(class = "dft-grid-head", "Method"),
                                       div(class = "dft-grid-head", "Curve or parameters"), cells)),
      div(class = "mt-3", netsimr_help("An exposure curve needs the sum insured as the exposure. The % per doubling is Riebesell's rule: with 20%, twice",
                                       "the limit costs 20% more. A policy whose limit or deductible changed in a class that is not valued has no",
                                       "rate change."))
    )
  })

  terms <- reactive({
    if (!has_terms() || too_many()) return(NULL)
    netsimr_checked({
      out <- lapply(stats::setNames(nm = classes()), function(class) rch_term_entry(term_values(class), class))
      Filter(Negate(is.null), out)
    })
  })

  result <- reactive({
    r <- renewals()
    entries <- terms()
    if (is.null(r$class)) entries <- if (length(entries)) entries[[1]]
    netsimr_checked(rate_change(r, terms = if (length(entries)) entries, exchange_rates = exchange_rates()))
  })

  # the columns to show the figures by, with the renewal month, and their values
  months <- reactive({
    column <- columns()[["renewal_date"]]
    if (!nzchar(column)) return(NULL)
    tryCatch(rch_months(renewals_data()[[column]], column), error = function(e) e)
  })
  segments <- reactive({
    names <- rch_segments(renewals_data(), columns())
    c(stats::setNames(names, names), if (is.factor(months()) && nlevels(months()) > 1) rch_month_choice(names))
  })
  observeEvent(segments(), {
    choices <- segments()
    if (length(choices) == 0) choices <- c("No column to show them by" = "")
    for (id in c("segment", "adequacy_segment")) {
      now <- or_default(loaded[[id]], input[[id]])
      loaded[[id]] <- NULL
      updateSelectInput(session, id, choices = choices, selected = if (isTRUE(now %in% choices)) now else choices[[1]])
    }
  })
  segment_name <- function(value) names(segments())[match(value, segments())]
  segment_table <- function(value) {
    x <- if (identical(value, "(month)")) months() else if (identical(value, columns()[["class"]])) policy_class() else renewals_data()[[value]]
    rate_change_by(result()$policies, x, segment_name(value))
  }
  chosen_segment <- function(id) {
    value <- or_default(input[[id]], "")
    choices <- segments()
    validate(need(length(choices) > 0, "The file has no column to show the figures by."))
    if (value %in% choices) value else choices[[1]]
  }

  # what to say of rows that are not a policy each
  rows_note <- reactive({
    column <- columns()[["policy"]]
    rch_rows_note(renewals(), if (nzchar(column)) renewals_data()[[column]])
  })
  factor_note <- reactive({
    column <- columns()[["other_change"]]
    if (nzchar(column)) rch_factor_note(renewals_data()[[column]], dec(), or_default(input$other_units, "share"))
  })
  output$renewals_stats <- renderUI({
    r <- result()
    t <- r$total
    left <- sum(r$policies$status == "left out")
    tagList(
      if (inherits(months(), "error")) netsimr_help(paste("The figures cannot be shown by month:", conditionMessage(months()))),
      lapply(c(rows_note(), factor_note()), netsimr_help),
      div(class = "dft-stats",
          netsimr_stat_tile("Policies", netsimr_count(nrow(r$policies)), icon_name = "file-contract",
                            note = if (left > 0) paste(netsimr_count(left), "left out, without a usable premium") else "All with a premium"),
          netsimr_stat_tile("Renewed", netsimr_count(t$renewed), icon_name = "rotate", accent = TRUE,
                            note = paste(netsimr_count(t$assessed), "with a rate change")),
          netsimr_stat_tile("New", netsimr_count(t$new), icon_name = "file-circle-plus", note = netsimr_amount(t$new_premium)),
          netsimr_stat_tile("Lapsed", netsimr_count(t$lapsed), icon_name = "arrow-right-from-bracket",
                            note = paste("Retention", netsimr_percent(t$retention))))
    )
  })
  output$problems_card <- renderUI({
    problems <- result()$problems
    if (nrow(problems) == 0) return(NULL)
    bslib::card(
      netsimr_card_header("triangle-exclamation", "Left out", "Policies without a rate change, and why."),
      bslib::card_body(netsimr_table(c("Reason", "Policies", "Expiring premium"), lapply(seq_len(nrow(problems)), function(i) {
        list(problems$problem[i], netsimr_count(problems$policies[i]), netsimr_amount(problems$expiring_premium[i]))
      }), note = "They are in none of the rate change figures. The renewed ones count for the retention and the price adequacy."))
    )
  })
  output$preview <- renderUI(netsimr_data_preview(renewals_data()))

  list(using_example = using_example, source_name = source_name, renewals_data = renewals_data, selects = selects, units = units,
       choose_columns = choose_columns, loaded = loaded, columns = columns, renewals = renewals, classes = classes,
       currencies = currencies, loaded_exchange = loaded_exchange, exchange_value = exchange_value, exchange_rates = exchange_rates,
       loaded_terms = loaded_terms, term_id = term_id, term_values = term_values, has_terms = has_terms, too_many = too_many, terms = terms,
       result = result, segments = segments, segment_name = segment_name, segment_table = segment_table, chosen_segment = chosen_segment,
       rows_note = rows_note)
}

# A table of cells whose last row can be the total, for the page.
rch_page_table <- function(cells, note = NULL) {
  netsimr_cells_table(cells, note, total = nrow(cells) > 0 && identical(cells[[1]][nrow(cells)], "Total"))
}

# The Rate change tab of the rate change tool: its outputs and observers. `tool` holds what the
# earlier tabs define; the tab returns what it defines, for the tabs after it.
rch_server_rates <- function(input, output, session, tool) {
  result <- tool$result
  segment_name <- tool$segment_name

  assessed <- reactive({
    r <- result()
    validate(need(r$total$renewed > 0, "No policy has both an expiring and a renewing premium, so there is no rate change."),
             need(r$total$assessed > 0, "No policy has a rate change: see Left out on the Renewals tab."))
    r
  })
  by_segment <- reactive({
    assessed()
    value <- tool$chosen_segment("segment")
    list(name = segment_name(value), table = tool$segment_table(value))
  })

  output$rate_stats <- renderUI({
    netsimr_figure_tiles(rch_figures(assessed()))
  })
  output$steps_plot <- netsimr_chart(function(dark) rch_steps_chart(assessed()$total, dark),
                                     alt = "The steps from the expiring to the renewing premium: exposure, limit, deductible, other terms and rate")
  output$steps_table <- renderUI(rch_page_table(rch_steps_cells(assessed()$total),
                                                note = "Of the policies renewed with a rate change. The rate change itself is the rate's amount over the premium before it."))
  output$segment_plot <- netsimr_chart(function(dark) {
    s <- by_segment()
    shown <- s$table[s$table$assessed > 0, , drop = FALSE]
    validate(need(nrow(shown) > 0, "No policy has a rate change."))
    rch_segment_chart(rch_largest_rows(shown, shown$expiring_premium, rch_chart_rows), s$name, dark)
  }, alt = "The rate change and the premium change by the chosen column")
  output$segment_table <- renderUI({
    s <- by_segment()
    rch_page_table(rch_rate_cells(s$table, assessed()$total, s$name), note = paste0(rch_rate_note, rch_drawn_note(sum(s$table$assessed > 0))))
  })
  output$spread_plot <- netsimr_chart(function(dark) rch_spread_chart(assessed()$policies, dark), alt = "The policies by their rate change")
  output$spread_note <- renderUI({
    x <- assessed()$policies$rate_change
    x <- x[!is.na(x)]
    q <- stats::quantile(x, c(0.05, 0.5, 0.95), names = FALSE)
    p(class = "dft-table-note", paste0("The median policy's rate changes by ", netsimr_signed_percent(q[2]), "; 90% are from ", netsimr_signed_percent(q[1]), " to ",
                                       netsimr_signed_percent(q[3]), ". The end bands hold the policies beyond 40%."))
  })

  # the ten largest increases and decreases of the rate, by the policy number or the row of the file
  output$largest <- renderUI({
    p <- assessed()$policies
    df <- tool$renewals_data()
    id <- tool$columns()[["policy"]]
    o <- order(p$rate_change, na.last = NA)
    down <- utils::head(o[p$rate_change[o] < -1e-9], 10)
    up <- rev(utils::tail(o[p$rate_change[o] > 1e-9], 10))
    if (length(c(up, down)) == 0) return(netsimr_help("No policy's rate changes."))
    class <- if (!is.null(p$class)) function(i) list(as.character(rate_change_class(p$class[i]))) else function(i) NULL
    netsimr_html_table(
      c(if (nzchar(id)) id else "Row", if (!is.null(p$class)) "Class", "Expiring", "At last year's rate", "Renewing", "Premium change", "Rate change"),
      lapply(c(up, rev(down)), function(i) {
        c(list(if (nzchar(id)) or_default(stats::na.omit(claims_listing_ids(df[[id]][i])), "") else netsimr_count(i)), class(i),
          list(netsimr_amount(p$expiring_premium[i]), netsimr_amount(p$as_if_premium[i]), netsimr_amount(p$renewing_premium[i]),
               netsimr_signed_percent(p$premium_change[i]), netsimr_signed_percent(p$rate_change[i])))
      }),
      note = paste("The ten largest increases of the rate, then the ten largest decreases. A very large one is often an exposure or a",
                   "premium that is wrong in the file. The download has every policy."), class = "dft-table-scroll",
      align = if (!is.null(p$class)) c("right", "left"))
  })

  output$downloads <- renderUI({
    if (is.null(tryCatch(result(), error = function(e) NULL)) && is.null(tryCatch(tool$renewals_data(), error = function(e) NULL))) return(NULL)
    div(class = "rch-downloads",
        downloadButton("download_report", "Report (HTML)", class = "btn-outline-dft"),
        netsimr_excel_button("download_excel", class = "btn-outline-dft"),
        downloadButton("download_policies", "Every policy (CSV)", class = "btn-outline-dft"))
  })
  output$download_policies <- downloadHandler(
    filename = function() "rate_change_policies.csv",
    content = function(file) netsimr_write_csv(rch_export(tool$renewals_data(), result()), file)
  )

  # the tables of the workbook and the report: the class, the columns chosen on the tabs, the month
  # and the first others
  segment_tables <- function(most = 5) {
    values <- unname(tool$segments())
    class <- tool$columns()[["class"]]
    first <- c(class, input$segment, input$adequacy_segment, "(month)")
    shown <- utils::head(unique(c(first[first %in% values], values)), most)
    stats::setNames(lapply(shown, tool$segment_table), vapply(shown, segment_name, character(1)))
  }
  list(assessed = assessed, by_segment = by_segment, segment_tables = segment_tables)
}

# The Price adequacy tab of the rate change tool: its outputs and observers. `tool` holds what the
# earlier tabs define; the tab returns what it defines, for the tabs after it.
rch_server_adequacy <- function(input, output, session, tool) {
  priced <- reactive({
    r <- tool$result()
    validate(need(nzchar(tool$columns()[["technical_premium"]]), "Choose the column of the technical premium on the Renewals tab to see the price adequacy."),
             need(is.finite(r$total$adequacy), "No policy has both a renewing premium and a technical premium."))
    r
  })
  adequacy_by <- reactive({
    priced()
    value <- tool$chosen_segment("adequacy_segment")
    table <- tool$segment_table(value)
    list(name = tool$segment_name(value), table = table[is.finite(table$adequacy), , drop = FALSE])
  })
  output$adequacy_stats <- renderUI({
    netsimr_figure_tiles(rch_adequacy_figures(priced()))
  })
  output$adequacy_plot <- netsimr_chart(function(dark) {
    s <- adequacy_by()
    rch_adequacy_chart(rch_largest_rows(s$table, s$table$priced_premium, rch_chart_rows), s$name, dark)
  }, alt = "The price adequacy by the chosen column, against the technical premium")
  output$adequacy_table <- renderUI({
    s <- adequacy_by()
    rch_page_table(rch_adequacy_cells(s$table, priced()$total, s$name), note = paste0(rch_adequacy_note, rch_drawn_note(nrow(s$table))))
  })
  output$scatter_plot <- netsimr_chart(function(dark) {
    p <- priced()$policies
    validate(need(any(!is.na(p$rate_change) & !is.na(p$adequacy)), "No renewed policy has both a rate change and a technical premium."))
    rch_scatter_chart(p, dark)
  }, alt = "The renewed policies by their rate change and their price adequacy")
  output$scatter_note <- renderUI({
    p <- priced()$policies
    p <- p[!is.na(p$rate_change) & !is.na(p$adequacy), , drop = FALSE]
    if (nrow(p) == 0) return(NULL)
    worst <- rch_worst(p)
    p(class = "dft-table-note", paste0(netsimr_count(sum(worst)), " of ", netsimr_count(nrow(p)), " renewed policies, with ",
                                       netsimr_percent(sum(p$renewing_premium[worst]) / sum(p$renewing_premium)),
                                       " of their premium, are below the technical premium and were renewed at a lower rate. The axes leave out the most extreme policies."))
  })
  list(priced = priced, adequacy_by = adequacy_by)
}

# The Plan against actual tab of the rate change tool: its outputs and observers. `tool` holds what the
# earlier tabs define; the tab returns what it defines, for the tabs after it.
rch_server_plan <- function(input, output, session, tool) {
  number <- tool$number
  plan_source <- reactive(or_default(input$plan_source, "enter"))
  observeEvent(input$plan_file, updateRadioButtons(session, "plan_source", selected = "upload"))

  # the plan typed in: the boxes are by row, and `typed` has by year, for each field, what a settings file
  # gave and what the boxes held before the first year changed, so that a value stays with its year.
  # `grid_first` is the year of the first row
  typed <- reactiveVal(list())
  grid_first <- reactiveVal(NA_real_)
  is_year <- function(x) is.finite(x) && x == round(x) && x >= 1900 && x <= 2200
  year_id <- function(field, i) paste0("plan_", field, "_", i)
  plan_value <- function(field, i) {
    x <- tool$drawn$value(year_id(field, i))
    if (is.null(x)) x <- or_default(typed()[[field]][as.character(grid_first() + i - 1)], NA_real_)
    number(x)
  }
  # the rows start at another year, and their boxes take the values of `typed`
  move_plan <- function(first, values) {
    typed(values)
    grid_first(first)
    tool$drawn$replace(outer(rch_plan_fields, seq_len(rch_max_years), year_id))
  }
  # (before the outputs, which would show the old values at the new years)
  observeEvent(input$plan_first, {
    first <- number(input$plan_first)
    from <- grid_first()
    if (!is_year(first) || identical(first, from)) return()
    if (is.na(from)) return(grid_first(first))
    rows <- seq_len(rch_max_years)
    move_plan(first, lapply(stats::setNames(nm = rch_plan_fields), function(field) {
      x <- typed()[[field]]
      x[as.character(from + rows - 1)] <- vapply(rows, function(i) plan_value(field, i), numeric(1))
      x
    }))
  }, priority = 20)
  # a settings file's plan, its values in the order of the years from `first`
  load_plan <- function(first, values) {
    if (!is_year(number(first))) first <- isolate(grid_first())
    move_plan(as.numeric(first), lapply(values, function(x) if (length(x)) stats::setNames(x, first + seq_along(x) - 1)))
  }
  plan_years <- reactive({
    first <- number(input$plan_first)
    count <- number(input$plan_years)
    validate(need(is_year(first), "Enter the first underwriting year."),
             need(is.finite(count) && count >= 2 && count <= rch_max_years, paste("Enter from 2 to", rch_max_years, "years.")))
    first + seq_len(round(count)) - 1
  })
  output$plan_inputs <- renderUI({
    years <- plan_years()
    percents <- c(plan_lr = "Planned loss ratio", actual_lr = "Actual loss ratio", plan_rate = "Planned rate change", actual_rate = "Achieved rate change")
    cells <- isolate(lapply(seq_along(years), function(i) {
      y <- years[i]
      cell <- function(control, col, kind, name) netsimr_paste_cell(netsimr_hidden_label(control), i, col, kind, name, y)
      tagList(
        div(class = "rch-name", y),
        cell(netsimr_amount_input(year_id("premium", i), paste("Premium of", y), value = plan_value("premium", i), min = 0), 1, "amount", "premiums"),
        lapply(seq_along(percents), function(j) {
          field <- names(percents)[j]
          cell(numericInput(year_id(field, i), paste0(percents[[j]], " of ", y, ", %"), value = plan_value(field, i), step = 0.5, width = "100%"),
               j + 1, "percent", paste0(tolower(percents[[j]]), "s"))
        })
      )
    }))
    head <- function(x) div(class = "dft-grid-head", x)
    tagList(
      netsimr_paste_grid(
        div(class = "rch-grid-wrap", div(class = "rch-year-grid", head("Year"), head("Premium"), lapply(paste0(unname(percents), ", %"), head), cells)),
        "year", "years", paste("To paste from Excel, copy one or more columns, click the box of the first year and press Ctrl+V.",
                               "With the years in the first column, the values go to the years they are for.")),
      netsimr_help("The actual loss ratio is the current ultimate one, such as NetReserve's. The rate changes are against the year before,",
                   "and can be left empty. A year with every box empty at the start or the end is left out.")
    )
  })

  # a file of plans and results
  plan_data <- reactive({
    netsimr_read_upload(input, input$plan_file, list(header = "plan_header", sep = "plan_sep", dec = "plan_dec"),
                        "Upload a file of plans and results, a row per underwriting year.", min_columns = 2)
  })
  plan_selects <- rch_column_selects(input, session, rch_plan_columns)
  plan_units <- rch_unit_choice(input, session, "plan_units", function() plan_selects$now("plan_loss_ratio"))
  choose_plan_columns <- function(df) {
    column <- plan_selects$choose(df, rch_guess_plan_columns(names(df)))[["plan_loss_ratio"]]
    plan_units$guess(column, rch_looks_percent(df[[column]], or_default(input$plan_dec, "."), ratio = TRUE))
  }
  observeEvent(plan_data(), choose_plan_columns(plan_data()), priority = 10)

  # the years as plan_against_actual() reads them
  plan_results <- reactive({
    if (plan_source() == "example") return(NetSimR::plan_history)
    if (plan_source() == "upload") {
      df <- plan_data()
      cols <- plan_selects$chosen(df)
      needed <- c("year", "premium", "plan_loss_ratio", "actual_loss_ratio")
      missing <- needed[!nzchar(cols[needed])]
      validate(need(length(missing) == 0, paste0("Choose the column", if (length(missing) > 1) "s", " of the ",
                                                 paste(tolower(rch_plan_columns$label[match(missing, rch_plan_columns$name)]), collapse = ", "), ".")))
      cols <- cols[nzchar(cols)]
      validate(need(!anyDuplicated(cols), paste0("The column '", cols[duplicated(cols)][1], "' is chosen twice.")))
      percent <- identical(input$plan_units, "percent")
      out <- netsimr_checked(as.data.frame(lapply(stats::setNames(nm = names(cols)), function(name) {
        x <- df[[cols[[name]]]]
        if (name == "class") trimws(as.character(x)) else {
          rch_numbers(x, cols[[name]], or_default(input$plan_dec, "."), shares = !name %in% c("year", "premium"), percent = percent)
        }
      }), stringsAsFactors = FALSE))
      return(out)
    }
    years <- plan_years()
    column <- function(field) vapply(seq_along(years), function(i) plan_value(field, i), numeric(1))
    out <- data.frame(year = years, premium = column("premium"), plan_loss_ratio = column("plan_lr") / 100, actual_loss_ratio = column("actual_lr") / 100,
                      plan_rate_change = column("plan_rate") / 100, actual_rate_change = column("actual_rate") / 100)
    # (a box that has since been given another year's value is read)
    unread <- years[vapply(seq_along(years), function(i) {
      id <- year_id("premium", i)
      netsimr_amount_unread(input, id) && !is.null(tool$drawn$value(id))
    }, logical(1))]
    validate(need(length(unread) == 0, paste("The premium of", paste(unread, collapse = ", "), "is not a number.")))
    filled <- rowSums(!is.na(out[-1])) > 0
    validate(need(any(filled), "Enter the premium and the loss ratios of each year in the By year card, or choose the example."))
    out <- out[seq(min(which(filled)), max(which(filled))), ]
    short <- out$year[!stats::complete.cases(out[c("premium", "plan_loss_ratio", "actual_loss_ratio")])]
    validate(need(length(short) == 0, paste("Enter the premium, the planned and the actual loss ratio of", paste(short, collapse = ", "))))
    out
  })
  # what to say of a file whose loss ratios and rate changes look to be in different units
  plan_note <- reactive(if (plan_source() == "upload") rch_mixed_units(plan_results(), identical(input$plan_units, "percent")))
  plan <- reactive({
    trend <- number(input$plan_trend)
    following <- number(input$plan_next)
    validate(need(is.finite(trend) && trend > -100, "Enter the claims trend a year, 0 for none."),
             need(is.finite(following) && following > -100, "Enter the planned rate change, 0 for none."))
    results <- plan_results()
    netsimr_checked(plan_against_actual(results, trend = trend / 100, next_rate_change = following / 100),
                    after = if (is.null(plan_note())) "" else paste0(" ", plan_note()))
  })

  # the years shown: those of a class, or of all of them
  output$plan_class_choice <- renderUI({
    classes <- unique(plan()$by_year$class)
    if (length(classes) < 2) return(NULL)
    now <- isolate(input$plan_class)
    div(class = "mt-2", style = "max-width: 18rem;",
        selectInput("plan_class", "Class", c("All classes" = "", classes), if (isTRUE(now %in% classes)) now else "", selectize = FALSE))
  })
  shown_years <- reactive({
    p <- plan()
    class <- or_default(input$plan_class, "")
    if (length(unique(p$by_year$class)) > 1 && class %in% p$by_year$class) p$by_year[p$by_year$class == class, ] else p$all_years
  })

  output$plan_stats <- renderUI({
    tiles <- netsimr_figure_tiles(rch_plan_figures(plan()))
    tagList(if (!is.null(plan_note())) div(class = "mb-3", netsimr_help(plan_note())), tiles)
  })
  output$plan_plot <- netsimr_chart(function(dark) rch_plan_chart(shown_years(), dark), alt = "The planned and actual loss ratios by underwriting year")
  output$plan_year_table <- renderUI(rch_page_table(rch_plan_year_cells(shown_years()), note = rch_plan_note))
  output$difference_plot <- netsimr_chart(function(dark) rch_difference_chart(shown_years(), dark),
                                          alt = "The actual less the planned loss ratio by underwriting year, and the part from the rates")
  output$difference_note <- renderUI(p(class = "dft-table-note", rch_plan_note))
  output$plan_class_table <- renderUI(rch_page_table(rch_plan_class_cells(plan()$by_class, plan()$next_year), note = rch_class_note))

  # the rate changes of the years, one after the other
  index <- reactive({
    p <- plan()
    out <- netsimr_checked(rate_index(p$by_year, trend = p$trend))
    main <- out[out$class == out$class[nrow(out)], ]
    validate(need(nrow(main) > 1 && is.finite(main$index[2]), "The index needs the achieved rate change of each year after the first."))
    out
  })
  output$index_plot <- netsimr_chart(function(dark) rch_index_chart(index(), dark), alt = "The index of the rates by underwriting year")
  output$index_table <- renderUI(rch_page_table(rch_index_cells(index()), note = rch_index_note))

  output$plan_downloads <- renderUI({
    if (is.null(tryCatch(plan(), error = function(e) NULL))) return(NULL)
    div(class = "rch-downloads", downloadButton("download_plan", "Every year (CSV)", class = "btn-outline-dft"),
        downloadButton("download_plan_report", "Report (HTML)", class = "btn-outline-dft"))
  })
  output$download_plan <- downloadHandler(
    filename = function() "plan_against_actual.csv",
    content = function(file) netsimr_write_csv(plan()$by_year, file)
  )

  plan_name <- function() switch(plan_source(), example = "The example, made-up years", upload = paste("The years of", input$plan_file$name), "The years entered")
  # whether there is a plan to report: none was given when nothing is typed in or uploaded
  has_plan <- function() plan_source() == "example" || (plan_source() == "upload" && !is.null(input$plan_file)) ||
    any(vapply(seq_len(rch_max_years), function(i) any(vapply(rch_plan_fields, function(f) is.finite(plan_value(f, i)), logical(1))), logical(1)))
  list(plan_source = plan_source, load_plan = load_plan, plan_note = plan_note, plan_units = plan_units, year_id = year_id, plan_value = plan_value,
       plan_years = plan_years, plan_data = plan_data, plan_selects = plan_selects, choose_plan_columns = choose_plan_columns,
       plan_results = plan_results, plan = plan, index = index, shown_years = shown_years, plan_name = plan_name, has_plan = has_plan)
}

# The downloads of the whole tool and its settings file: its outputs and observers. `tool` holds what
# the earlier tabs define; the tab returns what it defines, for the tabs after it.
rch_server_settings <- function(input, output, session, tool) {
  number <- tool$number
  sign_off <- tool$sign_off
  plan_value <- tool$plan_value
  all_figures <- function(x) data.frame(figure = names(x), value = as.numeric(x[1, ]), stringsAsFactors = FALSE)

  output$download_excel <- downloadHandler(
    filename = function() "rate_monitoring.xlsx",
    content = function(file) {
      r <- tool$result()
      plan <- if (tool$has_plan()) quiet(tool$plan())
      tables <- tool$segment_tables()
      # (a book can have no column to show the figures by)
      if (length(tables)) names(tables) <- paste("By", names(tables))
      netsimr_write_excel(c(
        list(Summary = all_figures(r$total), Steps = rate_change_steps(r$total)), tables,
        list(Policies = rch_export(tool$renewals_data(), r), `Left out` = if (nrow(r$problems)) r$problems, Basis = r$terms,
             `Exchange rates` = rch_exchange_table(tool$exchange_rates()),
             `Plan by year` = plan$by_year, `Plan by class` = plan$by_class, `Rate index` = if (!is.null(plan)) quiet(tool$index()))), file)
    }
  )

  write_report <- function(file) {
    # the renewals and the plan each go in when there are any; what cannot be worked out is listed
    wants_rates <- !is.null(quiet(tool$renewals_data()))
    rates <- if (wants_rates) {
      netsimr_report_part({
        cols <- tool$columns()
        cols <- cols[nzchar(cols)]
        list(result = tool$result(), source = tool$source_name(), segments = tool$segment_tables(), note = tool$rows_note(),
             exchange = rch_exchange_table(tool$exchange_rates()),
             columns = stats::setNames(cols, rch_columns$label[match(names(cols), rch_columns$name)]))
      })
    }
    plan <- if (tool$has_plan()) netsimr_report_part(list(result = tool$plan(), index = quiet(tool$index()), source = tool$plan_name(), note = tool$plan_note()))
    validate(need(!is.null(rates) || !is.null(plan), "Load the renewals or enter a plan first."))
    given <- function(x) if (!inherits(x, "error")) x
    # (a book without a rate change has its price adequacy, and why the rest is not there)
    change <- if (is.null(given(rates))) rates else netsimr_report_part(tool$assessed())
    write_rate_change_report(file, given(rates), given(plan), parts = list(`Rate change` = change, `Plan against actual` = plan),
                             sign_off = sign_off$report())
  }
  for (id in c("download_report", "download_plan_report")) {
    output[[id]] <- downloadHandler(filename = function() "rate_monitoring_report.html", content = write_report)
  }

  # what the settings file keeps
  settings_values <- function() {
    values <- collect_setting_values(input, rch_settings_inputs)
    df <- quiet(tool$renewals_data())
    if (!is.null(df)) {
      values$columns <- tool$selects$chosen(df)
      for (id in c("segment", "adequacy_segment")) if (nzchar(or_default(input[[id]], ""))) values[[id]] <- input[[id]]
      money <- quiet(tool$currencies())
      if (length(money) > 0 && length(money) <= rch_max_currencies) {
        values$exchange_currency <- sort(money)
        values$exchange_rate <- unname(vapply(sort(money), tool$exchange_value, numeric(1)))
      }
      if (isTRUE(quiet(tool$has_terms() && !tool$too_many()))) {
        classes <- sort(tool$classes())
        values$term_class <- classes
        for (field in names(rch_term_fields)) {
          x <- lapply(classes, function(class) tool$term_values(class)[[field]])
          values[[paste0("term_", field)]] <- if (is.character(rch_term_fields[[field]])) vapply(x, as.character, character(1)) else vapply(x, number, numeric(1))
        }
      }
    }
    plan_df <- if (tool$plan_source() == "upload") quiet(tool$plan_data())
    if (!is.null(plan_df)) values$plan_columns <- tool$plan_selects$chosen(plan_df)
    if (tool$plan_source() == "enter") {
      count <- length(or_default(quiet(tool$plan_years()), integer(0)))
      for (field in rch_plan_fields) values[[paste0("plan_typed_", field)]] <- vapply(seq_len(count), function(i) plan_value(field, i), numeric(1))
    }
    values
  }
  sign_off$setup(
    rch_settings_tool, rch_settings_version, "rate_change_settings.txt", settings_values,
    # (what the figures are shown by does not change them)
    # (nor does a column that is not chosen, which a file of before it could be does not have)
    compared = function(values) {
      if (is.character(values$columns)) values$columns <- values$columns[nzchar(values$columns)]
      values[setdiff(names(values), c("segment", "adequacy_segment"))]
    },
    files = function() {
      out <- list()
      if (!tool$using_example()) out["file"] <- list(input$file)
      if (tool$plan_source() == "upload") out["plan_file"] <- list(input$plan_file)
      out
    },
    results = function() {
      t <- quiet(tool$assessed()$total)
      plan <- quiet(tool$plan()$by_class)
      plan <- plan[nrow(plan), ]
      list(`Risk-adjusted rate change %` = t$rate_change, `Premium change %` = t$premium_change, `Retention %` = t$retention,
           `Price adequacy %` = quiet(tool$priced()$total$adequacy), `Actual loss ratio %` = plan$actual_loss_ratio,
           `Actual less plan %` = plan$difference, `Indicated loss ratio %` = plan$next_loss_ratio)
    },
    page = rate_change_tool_UI, items = c(term_ = "term_class", exchange_ = "exchange_currency"),
    labels = list(columns = "Column of", plan_columns = "Plan column of", term_class = "Classes", exchange_currency = "Currencies",
                  exchange_rate = "Exchange rate", term_method = "How the limit is valued",
                  term_curve = "Exposure curve", term_doubling = "Percentage for each doubling", term_meanlog = "LogNormal meanlog",
                  term_sdlog = "LogNormal sdlog", term_alpha = "Pareto alpha", term_minimum = "Pareto minimum",
                  plan_typed_premium = "Plan, premium of year", plan_typed_plan_lr = "Plan, planned loss ratio of year",
                  plan_typed_actual_lr = "Plan, actual loss ratio of year", plan_typed_plan_rate = "Plan, planned rate change of year",
                  plan_typed_actual_rate = "Plan, achieved rate change of year")
  )
  output$save_settings <- downloadHandler(filename = function() "rate_change_settings.txt", content = function(file) sign_off$save(file))

  observeEvent(input$load_settings, {
    v <- load_settings_values(input$load_settings$datapath, rch_settings_tool, rch_settings_version, input$load_settings$name)
    if (is.null(v)) return()
    sign_off$load(v)
    # the choices of the radio buttons and selects, as the page offers them
    choices <- tool_input_choices("rate_change", rate_change_tool_UI)
    for (id in names(rch_settings_inputs)) {
      if (setting_usable(v[[id]], rch_settings_inputs[[id]], choices[[id]])) update_setting_input(session, id, rch_settings_inputs[[id]], v[[id]])
    }
    named <- function(x, table) if (is.character(x) && !is.null(names(x))) x[names(x) %in% table$name & !is.na(x)]
    for (id in c("segment", "adequacy_segment")) if (is.character(v[[id]]) && length(v[[id]]) == 1) tool$loaded[[id]] <- v[[id]]
    # the columns: now when the data they are of is there, else once it is
    columns <- named(v$columns, rch_columns)
    if (length(columns)) {
      # (one the file does not name is not chosen, as in the files of before it could be)
      others <- setdiff(rch_columns$name, names(columns))
      columns <- c(columns, stats::setNames(rep("", length(others)), others))
      tool$units$hold(or_default(unname(columns[names(columns) == "other_change"]), ""), v$other_units)
      tool$selects$want(columns)
      df <- if (identical(v$source, or_default(input$source, "upload"))) quiet(tool$renewals_data())
      if (!is.null(df)) {
        tool$choose_columns(df)
        for (id in c("segment", "adequacy_segment")) {
          if (isTRUE(v[[id]] %in% quiet(tool$segments()))) updateSelectInput(session, id, selected = v[[id]])
        }
      }
    }
    columns <- named(v$plan_columns, rch_plan_columns)
    if (length(columns)) {
      tool$plan_units$hold(or_default(unname(columns[names(columns) == "plan_loss_ratio"]), ""), v$plan_units)
      tool$plan_selects$want(columns)
      df <- quiet(tool$plan_data())
      if (!is.null(df)) tool$choose_plan_columns(df)
    }
    # the exchange rates
    money <- v$exchange_currency
    if (is.character(money) && is.numeric(v$exchange_rate) && length(money) == length(v$exchange_rate) && length(money) <= rch_max_currencies) {
      tool$loaded_exchange(stats::setNames(v$exchange_rate, money))
      ids <- vapply(money, rch_exchange_id, character(1))
      tool$drawn$replace(ids)
      for (i in seq_along(money)) updateNumericInput(session, ids[[i]], value = v$exchange_rate[i])
    }
    # each class's method
    classes <- v$term_class
    if (is.character(classes) && length(classes) >= 1 && length(classes) <= rch_max_classes) {
      entries <- lapply(stats::setNames(seq_along(classes), classes), function(i) {
        fields <- lapply(stats::setNames(nm = names(rch_term_fields)), function(field) {
          x <- v[[paste0("term_", field)]]
          if (length(x) != length(classes)) return(NULL)
          x <- x[[i]]
          fits <- switch(field, method = x %in% rch_methods, curve = x %in% rch_curves, is.numeric(x))
          if (isTRUE(fits)) x
        })
        Filter(Negate(is.null), fields)
      })
      tool$loaded_terms(entries)
      example <- identical(v$source, "example")
      for (class in names(entries)) for (field in names(entries[[class]])) {
        id <- paste0(rch_term_id(field, class), if (example) "_ex")
        tool$drawn$replace(id)
        x <- entries[[class]][[field]]
        if (is.character(x)) updateSelectInput(session, id, selected = x) else updateNumericInput(session, id, value = x)
      }
    }
    # the plan typed in
    typed <- lapply(stats::setNames(nm = rch_plan_fields), function(field) {
      x <- v[[paste0("plan_typed_", field)]]
      if ((is.numeric(x) || is.logical(x)) && length(x) <= rch_max_years) as.numeric(x)
    })
    if (any(lengths(typed) > 0)) {
      tool$load_plan(v$plan_first, typed)
      for (field in names(typed)) for (i in seq_along(typed[[field]])) {
        updateNumericInput(session, tool$year_id(field, i), value = typed[[field]][i])
      }
    }
    waits <- c(if (identical(v$source, "upload") && is.null(input$file)) "the renewals",
               if (identical(v$plan_source, "upload") && is.null(input$plan_file)) "the plans and results")
    showNotification(paste0("Loaded the settings of ", input$load_settings$name,
                            if (length(waits)) paste0(". Upload ", paste(waits, collapse = " and "), " to apply their columns"), "."),
                     type = "message", duration = 6)
  })

  # the summary tiles and these parts are hidden while empty, and shiny does not render hidden
  # outputs, so they must render even when hidden or they would never appear
  for (id in c("renewals_stats", "problems_card", "rate_stats", "downloads", "adequacy_stats", "plan_stats", "plan_class_choice", "plan_downloads")) {
    outputOptions(output, id, suspendWhenHidden = FALSE)
  }

  list(settings_values = settings_values)
}
