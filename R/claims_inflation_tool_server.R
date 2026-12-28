#' Server function of the claims inflation tool
#'
#' @description Reads the claims and the figures of their periods, works out what changed the
#'   average cost and the trends with \code{\link{claims_inflation}} and the periods to come with
#'   \code{\link{project_claims}}, and shows them; paired with \code{claims_inflation_tool_UI} by
#'   \code{\link{run_shiny_claims_inflation_tool}}.
#' @param input Input for the server function.
#' @param output Output for the server function.
#' @param session Session for the server function.
#' @return Called by shiny for its side effects, the outputs and observers of a
#'   session; the value is not used.
#' @keywords internal
#' @import shiny
claims_inflation_tool_Server <- function(input, output, session) {

  # a single number from an input, NA when it is empty or not a number
  number <- netsimr_input_number

  # who prepared and reviewed the work (R/sign_off.R), of the settings and files the last tab gives it
  sign_off <- netsimr_sign_off_server(input, output, session)

  # the tabs, each a function of its own (below), in the order of what they use of each other
  tool <- list(number = number, sign_off = sign_off, drawn = netsimr_replaced_inputs(input))
  tool <- c(tool, cit_server_claims(input, output, session, tool))
  tool <- c(tool, cit_server_trends(input, output, session, tool))
  tool <- c(tool, cit_server_projection(input, output, session, tool))
  tool <- c(tool, cit_server_settings(input, output, session, tool))
  # every reactive of the tabs under its own name here too, where tests of the server find it
  list2env(tool, environment())
  invisible(NULL)
}

# The Claims tab of the claims inflation tool: its outputs and observers. `tool` holds what the
# earlier tabs define; the tab returns what it defines, for the tabs after it.
cit_server_claims <- function(input, output, session, tool) {
  number <- tool$number
  using_example <- reactive(identical(input$source, "example"))
  source_name <- reactive(if (using_example()) "the example, simulated motor claims" else input$file$name)

  claims_data <- reactive({
    if (using_example()) return(NetSimR::motor_claims_history)
    netsimr_read_upload(input, input$file, list(header = "header", sep = "sep", dec = "dec"),
                        "Upload a file of claims on the Claims tab, or choose the example.", min_columns = 2)
  })
  dec <- function() if (using_example()) "." else or_default(input$dec, ".")
  # a file uploaded is the data, also after the example, whose large loss and period left out are not for it
  observeEvent(input$file, {
    if (using_example()) {
      if (identical(number(input$large_loss), cit_example_choices$large_loss)) updateNumericInput(session, "large_loss", value = NA)
      if (identical(input$exclude, cit_example_choices$exclude)) updateTextInput(session, "exclude", value = "")
    }
    updateRadioButtons(session, "source", selected = "upload")
  })
  observeEvent(input$try_example, {
    updateRadioButtons(session, "source", selected = "example")
    updateRadioButtons(session, "period", selected = "year")
    updateNumericInput(session, "large_loss", value = cit_example_choices$large_loss)
    updateTextInput(session, "exclude", value = cit_example_choices$exclude)
    bslib::nav_select("cit_navbar", "change", session = session)
  })

  # (before the outputs of the same data, which use the columns chosen here)
  selects <- netsimr_column_selects(input, session, cit_columns)
  choose_columns <- function(df) selects$choose(df, cit_guess_columns(names(df)))
  observeEvent(claims_data(), choose_columns(claims_data()), priority = 10)
  columns <- reactive(selects$chosen(claims_data()))

  # the claims as claims_inflation() reads them, and the length of their periods
  claims <- reactive({
    df <- claims_data()
    cols <- columns()
    validate(need(nzchar(cols[["date"]]) && nzchar(cols[["amount"]]), "Choose the columns of the date and the cost of the claims on the Claims tab."))
    used <- cols[nzchar(cols)]
    validate(need(!anyDuplicated(used), paste0("The column '", used[duplicated(used)][1], "' is chosen twice on the Claims tab.")))
    netsimr_checked(cit_claims(df, cols, dec()))
  })
  period <- reactive(or_default(input$period, "year"))
  # the labels of the periods, from the first claim to the last, or between the two typed in
  labels <- reactive({
    netsimr_checked({
      typed <- vapply(c("first_period", "last_period"), function(id) trimws(or_default(input[[id]], "")), character(1), USE.NAMES = FALSE)
      index <- inflation_span(inflation_claims(claims(), 12L / inflation_periods_a_year(period()))$index, ifelse(nzchar(typed), typed, NA), period())
      if (diff(index) >= cit_max_periods) {
        stop("The claims span ", netsimr_count(diff(index) + 1), " periods, more than the ", cit_max_periods, " the tool takes: check their dates, or use longer periods.", call. = FALSE)
      }
      claims_period_labels(seq(index[1], index[2]), period())
    })
  })

  # the figures of the periods: what is in the boxes, else what a settings file of these claims gave, else the example's
  # (a year's exposure in the example is not that of a file, nor the other way round)
  loaded_periods <- reactiveVal(list(example = FALSE, values = list()))
  period_value <- function(field, label) {
    example <- using_example()
    x <- tool$drawn$value(cit_period_id(field, label, example))
    if (is.null(x) && loaded_periods()$example == example) x <- loaded_periods()$values[[field]][label]
    if (length(x) == 1 && !is.null(names(x)) && is.na(names(x))) x <- NULL
    if (is.null(x)) x <- if (example) cit_example_periods(label, period())[[field]] else NA_real_
    number(unname(x))
  }
  output$period_inputs <- renderUI({
    names <- labels()
    example <- using_example()
    one <- c(year = "year", half = "half year", quarter = "quarter")[[period()]]
    cells <- isolate(lapply(seq_along(names), function(i) {
      cell <- function(field, col) {
        id <- cit_period_id(field, names[i], example)
        value <- period_value(field, names[i])
        label <- paste(cit_fields[[field]], "of", names[i])
        control <- if (field == "exposure") netsimr_amount_input(id, label, value = value, min = 0) else numericInput(id, label, value = value, min = 0, step = 0.01, width = "100%")
        netsimr_paste_cell(netsimr_hidden_label(control), i, col, if (field == "exposure") "amount" else "ratio", paste0(tolower(cit_fields[[field]]), "s"), names[i])
      }
      tagList(div(class = "netsimr-input-name", names[i]), lapply(seq_along(cit_fields), function(j) cell(names(cit_fields)[j], j)))
    }))
    head <- function(x) div(class = "dft-grid-head", x)
    tagList(
      netsimr_paste_grid(
        div(class = "netsimr-grid-wrap", div(class = "netsimr-input-grid cit-period-grid", head("Period"), lapply(unname(cit_fields), head), cells)),
        one, paste0(one, "s"), paste0("To paste from Excel, copy one or more columns, click the box of the first ", one, " and press Ctrl+V. ",
                                     "With the periods in the first column, the values go to the periods they are for.")),
      netsimr_help("The exposure, such as vehicle years or policies, is for the frequency and the claims cost. The factors are for what is still to come: the",
                   "ultimate number of claims over the number so far, and the ultimate average cost over that so far, such as from NetReserve's",
                   "triangles. Empty is 1. Without them, the latest periods look better than they are.")
    )
  })
  periods <- reactive({
    names <- labels()
    unread <- names[vapply(names, function(label) netsimr_amount_unread(input, cit_period_id("exposure", label, using_example())), logical(1))]
    validate(need(length(unread) == 0, paste0("The exposure of ", paste(unread, collapse = ", "), " is not a number.")))
    out <- data.frame(period = names, stringsAsFactors = FALSE)
    for (field in names(cit_fields)) out[[field]] <- vapply(names, function(label) period_value(field, label), numeric(1))
    out
  })

  output$claims_stats <- renderUI({
    x <- claims()
    names <- labels()
    used <- inflation_claims(x, 12L / inflation_periods_a_year(period()))
    left <- used$left_out
    out <- left[left > 0]
    added <- attr(x, "added")
    netsimr_figure_tiles(list(
      list(label = "Claims", value = netsimr_count(nrow(x) - sum(left)), icon = "file-lines",
           note = paste0("From ", names[1], " to ", names[length(names)], if (!is.null(added)) paste0("; ", netsimr_count(added), " more rows added to their claims, as payments"))),
      list(label = "Types", value = if (is.null(x$type)) "None" else netsimr_count(length(unique(used$type))), icon = "layer-group",
           note = if (is.null(x$type)) "Choose a column of types to tell the mix from the inflation" else "The mix of claims is by these"),
      list(label = "Left out", value = netsimr_count(sum(left)), icon = "filter",
           note = if (length(out)) paste(netsimr_count(out), names(out), collapse = ", ") else "Every claim has a date and a cost above 0")))
  })
  output$preview <- renderUI(netsimr_data_preview(claims_data()))
  # (the valuations of a claim are not its payments: added up they count it several times)
  output$valuations_note <- renderUI({
    if (is.null(attr(claims(), "added"))) return(NULL)
    df <- claims_data()
    valued <- dck_guess_columns(names(df))[["valued"]]
    if (!nzchar(valued) || length(unique(stats::na.omit(df[[valued]]))) < 2) return(NULL)
    netsimr_help(paste0("The column '", valued, "' looks like the date of a valuation. The rows of a claim are added up, which is right for its payments only: ",
                        "if they are valuations of it, upload a file with the latest of each claim."))
  })

  list(using_example = using_example, source_name = source_name, claims_data = claims_data, selects = selects, choose_columns = choose_columns,
       columns = columns, claims = claims, period = period, labels = labels, loaded_periods = loaded_periods, period_value = period_value, periods = periods)
}

# The What changed and Trends tabs of the claims inflation tool: their outputs. `tool` holds what the
# earlier tabs define; it returns what it defines, for the tabs after it.
cit_server_trends <- function(input, output, session, tool) {
  number <- tool$number
  result <- reactive({
    claims <- tool$claims()
    periods <- tool$periods()
    validate(netsimr_need_amount(input, "large_loss", "the amount of the large losses"))
    large <- number(input$large_loss)
    validate(need(is.na(large) || large > 0, "The amount of the large losses must be above 0, or empty."))
    trend <- number(input$threshold_trend)
    validate(need(is.na(large) || (is.finite(trend) && trend > -100), "Enter the change a year of the amount of the large losses, 0 for none."))
    latest <- number(input$trend_periods)
    validate(need(is.na(latest) || (latest >= 2 && latest == round(latest)), "The number of the latest periods used must be a whole number of at least 2, or empty."))
    level <- number(input$level)
    validate(need(is.finite(level) && level > 0 && level < 100, "Enter the level of the trends' intervals, above 0% and below 100%."))
    exclude <- trimws(strsplit(or_default(input$exclude, ""), "[,;]")[[1]])
    exclude <- toupper(exclude[nzchar(exclude)])
    # (a period left out of another length than the periods, or of another file, is said)
    unknown <- setdiff(exclude, tool$labels())
    validate(need(length(unknown) == 0, paste0("There are no claims of ", unknown[1], ", among the periods left out on the Trends tab: the periods are written ", tool$labels()[1], ".")))
    netsimr_checked(claims_inflation(claims, periods, tool$period(), if (is.finite(large)) large, if (is.finite(large)) trend / 100 else 0,
                                     if (is.finite(latest)) latest, exclude, level / 100, span = tool$labels()[c(1, length(tool$labels()))]))
  })
  # a last period that has only begun is said where its figures are used
  for (id in c("unfinished_trends", "unfinished_projection")) output[[id]] <- renderUI({
    x <- result()
    if (!is.null(x$unfinished)) div(class = "alert alert-warning", role = "status", cit_unfinished_note(x))
  })
  published <- reactive(number(input$published) / 100)

  output$change_stats <- renderUI(netsimr_figure_tiles(cit_change_figures(result())))
  output$steps_plot <- netsimr_chart(function(dark) cit_steps_chart(result(), dark), alt = "The steps from the average cost of the first period to that of the last")
  output$steps_table <- renderUI(netsimr_cells_table(cit_steps_cells(result()), cit_steps_note))
  output$index_plot <- netsimr_chart(function(dark) cit_index_chart(result(), dark), alt = "The index of inflation and the average cost by period")
  output$index_note <- renderUI(p(class = "dft-table-note", cit_index_note))
  output$period_table <- renderUI(netsimr_cells_table(cit_period_cells(result()), cit_period_note(result())))

  output$trend_stats <- renderUI(netsimr_figure_tiles(cit_trend_figures(result(), published())))
  output$line_plot <- netsimr_chart(function(dark) {
    x <- result()
    measure <- or_default(input$measure, "Inflation")
    validate(need(any(is.finite(x$periods[[cit_measures[[measure]]$column]])), "Enter the exposure of the periods on the Claims tab for this."))
    cit_line_chart(x, measure, dark)
  }, alt = "The measure chosen by period, with its trend")
  output$trend_table <- renderUI(netsimr_cells_table(cit_trend_cells(result()), cit_trend_note(result())))
  output$type_plot <- netsimr_chart(function(dark) cit_type_chart(result(), dark), alt = "The inflation a year of each type of claim, with its interval")
  output$type_table <- renderUI(netsimr_cells_table(cit_type_cells(result()), cit_type_note(result()), stack = TRUE))
  output$size_plot <- netsimr_chart(function(dark) cit_size_chart(result(), dark), alt = "The change a year of the small and the large claims, with its interval")
  output$size_table <- renderUI(netsimr_cells_table(cit_size_cells(result()), cit_size_note))
  output$window_table <- renderUI({
    x <- result()
    validate(need(!is.null(x$windows), "There are too few periods."))
    netsimr_cells_table(cit_window_cells(x), cit_window_note)
  })
  list(result = result, published = published)
}

# The Projection tab of the claims inflation tool: its outputs and the files for the other tools. `tool`
# holds what the earlier tabs define; the tab returns what it defines, for the tabs after it.
cit_server_projection <- function(input, output, session, tool) {
  number <- tool$number
  result <- tool$result
  projection <- reactive({
    x <- result()
    ahead <- number(input$ahead)
    validate(need(is.finite(ahead) && ahead >= 1 && ahead <= 40 && ahead == round(ahead), "Enter the number of periods to project, from 1 to 40."))
    own <- function(id, what) {
      value <- number(input[[id]])
      validate(need(is.na(value) || value > -100, paste("Enter", what, "above -100%, or leave it empty.")))
      if (is.finite(value)) value / 100
    }
    inflation <- own("own_inflation", "your inflation")
    frequency <- own("own_frequency", "your frequency trend")
    growth <- own("exposure_growth", "the growth of the exposure")
    level <- number(input$projection_level)
    validate(need(is.finite(level) && level > 0 && level < 100, "Enter the level of the projection's intervals, above 0% and below 100%."))
    netsimr_checked(project_claims(x, ahead, frequency, inflation, or_default(growth, 0), isTRUE(input$mix_trend), level / 100))
  })

  output$projection_stats <- renderUI(netsimr_figure_tiles(cit_projection_figures(projection())))
  output$projection_plot <- netsimr_chart(function(dark) cit_projection_chart(result(), projection(), dark), alt = "The cost of the claims so far and projected, with its interval")
  output$projection_table <- renderUI(netsimr_cells_table(cit_projection_cells(projection()), cit_projection_note(projection())))
  output$projection_parts <- renderUI(netsimr_cells_table(cit_parts_cells(projection()), cit_projection_note(projection())))

  # the trend as a settings file of each tool that takes one
  percent <- function(x) round(100 * x, 2)
  files <- list(
    treaty = list(name = "inflation_nettreaty.txt", tool = xlp_settings_tool, version = xlp_settings_version,
                  values = function(p) list(inflation = percent(p$inflation))),
    reserve = list(name = "inflation_netreserve.txt", tool = rsv_settings_tool, version = rsv_settings_version,
                   values = function(p) list(inflation_past = percent(p$measured[["inflation"]]), inflation_future = percent(p$inflation))),
    rates = list(name = "trend_netratechange.txt", tool = rch_settings_tool, version = rch_settings_version,
                 values = function(p) list(plan_trend = percent(cit_claims_trend(p)))))
  lapply(names(files), function(id) {
    f <- files[[id]]
    output[[paste0("download_", id)]] <- downloadHandler(
      filename = function() f$name,
      content = function(file) write_settings_file(f$values(projection()), file, f$tool, f$version))
  })
  output$tool_files <- renderUI({
    p <- projection()
    button <- function(id, label) downloadButton(paste0("download_", id), label, class = "btn-outline-dft")
    tagList(
      div(class = "netsimr-downloads", button("treaty", "Inflation for NetTreaty"), button("reserve", "Inflation for NetReserve"), button("rates", "Trend for NetRateChange")),
      netsimr_help(paste0("Load each with Load settings, before or after that tool's own data. NetTreaty and NetReserve get the inflation of ", netsimr_signed_percent(p$inflation),
                          " a year, NetReserve as that of the future, with the measured ", netsimr_signed_percent(p$measured[["inflation"]]),
                          " as that of the past, for triangles by year. NetRateChange gets the claims trend, ",
                          netsimr_signed_percent(cit_claims_trend(p)), if (is.finite(p$frequency_trend)) ": the inflation and the frequency" else ": the inflation",
                          if (p$mix_trend != 0) ", with the mix",
                          if (!is.finite(p$frequency_trend)) ", as the frequency is not known without the exposure of the periods", ".")))
  })
  list(projection = projection)
}

# The downloads of the whole tool and its settings file: its outputs and observers. `tool` holds what
# the earlier tabs define; the tab returns what it defines, for the tabs after it.
cit_server_settings <- function(input, output, session, tool) {
  number <- tool$number
  sign_off <- tool$sign_off

  output$downloads <- renderUI({
    if (is.null(quiet(tool$result()))) return(NULL)
    div(class = "netsimr-downloads", if (netsimr_can_write_excel()) netsimr_excel_button("download_excel", class = "btn-outline-dft"),
        downloadButton("download_periods", "Every period (CSV)", class = "btn-outline-dft"),
        netsimr_report_button("download_report"))
  })
  output$download_periods <- downloadHandler(filename = function() "claims_inflation.csv", content = function(file) netsimr_write_csv(tool$result()$periods, file))
  output$download_excel <- downloadHandler(
    filename = function() "claims_inflation.xlsx",
    content = function(file) {
      x <- tool$result()
      netsimr_write_excel(list(Periods = x$periods, `What changed` = x$steps, Trends = x$trends, Types = x$types, Sizes = x$sizes, `Latest periods` = x$windows,
                               Projection = quiet(tool$projection()$projection)), file)
    }
  )
  output$download_report <- downloadHandler(
    filename = function() "claims_inflation_report.html",
    content = function(file) {
      x <- tool$result()
      cols <- tool$columns()
      cols <- cols[nzchar(cols)]
      projection <- netsimr_report_part(tool$projection())
      write_claims_inflation_report(file, x, if (!inherits(projection, "error")) projection, source = tool$source_name(), published = tool$published(),
                                    columns = stats::setNames(cols, cit_columns$label[match(names(cols), cit_columns$name)]),
                                    parts = list(Projection = projection), sign_off = sign_off$report())
    }
  )

  # what the settings file keeps
  settings_values <- function() {
    values <- collect_setting_values(input, cit_settings_inputs)
    df <- quiet(tool$claims_data())
    values$columns <- tool$selects$saved(df)
    labels <- quiet(tool$labels())
    if (length(labels)) {
      values$period_label <- labels
      for (field in names(cit_fields)) values[[paste0("period_", field)]] <- unname(vapply(labels, function(label) tool$period_value(field, label), numeric(1)))
    }
    values
  }
  sign_off$setup(
    cit_settings_tool, cit_settings_version, "claims_inflation_settings.txt", settings_values,
    compared = function(values) {
      if (is.character(values$columns)) values$columns <- values$columns[nzchar(values$columns)]
      values
    },
    files = function() {
      out <- list()
      if (!tool$using_example()) out["file"] <- list(input$file)
      out
    },
    results = function() {
      t <- quiet(tool$result()$trends)
      f <- quiet(tool$projection()$projection)
      of <- function(name) t$trend[t$measure == name]
      list(`Inflation a year %` = of("Inflation"), `Frequency trend %` = of("Frequency"), `Average cost trend %` = of("Average cost"),
           `Claims cost trend %` = of("Claims cost"), `Next average cost` = f$average_cost[1], `Next claims cost` = f$claims_cost[1])
    },
    page = claims_inflation_tool_UI, items = c(period_ = "period_label"),
    labels = list(columns = "Column of", period_label = "Periods", period_exposure = "Exposure of", period_count_factor = "Claims factor of",
                  period_amount_factor = "Cost factor of")
  )
  output$save_settings <- downloadHandler(filename = function() "claims_inflation_settings.txt", content = function(file) sign_off$save(file))

  observeEvent(input$load_settings, {
    v <- load_settings_values(input$load_settings$datapath, cit_settings_tool, cit_settings_version, input$load_settings$name)
    if (is.null(v)) return()
    sign_off$load(v)
    # the choices of the radio buttons, as the page offers them
    choices <- tool_input_choices("claims_inflation", claims_inflation_tool_UI)
    for (id in names(cit_settings_inputs)) {
      if (setting_usable(v[[id]], cit_settings_inputs[[id]], choices[[id]])) update_setting_input(session, id, cit_settings_inputs[[id]], v[[id]])
    }
    # the columns: now when the data they are of is there, else once it is
    netsimr_load_columns(v$columns, cit_columns, tool$selects, tool$choose_columns,
                         if (identical(v$source, or_default(input$source, "upload"))) quiet(tool$claims_data()))
    # the figures of the periods
    labels <- v$period_label
    if (is.character(labels) && length(labels) >= 1 && length(labels) <= cit_max_periods) {
      given <- lapply(stats::setNames(nm = names(cit_fields)), function(field) {
        x <- v[[paste0("period_", field)]]
        if ((is.numeric(x) || is.logical(x)) && length(x) == length(labels)) stats::setNames(as.numeric(x), labels)
      })
      given <- Filter(Negate(is.null), given)
      example <- identical(v$source, "example")
      tool$loaded_periods(list(example = example, values = given))
      for (field in names(given)) for (label in labels) {
        id <- cit_period_id(field, label, example)
        tool$drawn$replace(id)
        updateNumericInput(session, id, value = given[[field]][[label]])
      }
    }
    showNotification(paste0("Loaded the settings of ", input$load_settings$name,
                            if (identical(v$source, "upload") && is.null(input$file)) ". Upload the claims to apply their columns", "."),
                     type = "message", duration = 6)
  })

  # the summary tiles and these parts are hidden while empty, and shiny does not render hidden
  # outputs, so they must render even when hidden or they would never appear
  for (id in c("claims_stats", "valuations_note", "unfinished_trends", "unfinished_projection", "change_stats", "trend_stats", "projection_stats", "downloads", "tool_files")) outputOptions(output, id, suspendWhenHidden = FALSE)

  list(settings_values = settings_values)
}
