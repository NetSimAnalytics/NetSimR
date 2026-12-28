#' Server function of the data check tool
#'
#' @description Reads the claims, checks them with \code{\link{check_claims}}, makes the fixes chosen
#'   with \code{\link{clean_claims}}, and shows them; paired with \code{data_check_tool_UI} by
#'   \code{\link{run_shiny_data_check_tool}}.
#' @param input Input for the server function.
#' @param output Output for the server function.
#' @param session Session for the server function.
#' @return Called by shiny for its side effects, the outputs and observers of a
#'   session; the value is not used.
#' @keywords internal
#' @import shiny
data_check_tool_Server <- function(input, output, session) {

  # who prepared and reviewed the work (R/sign_off.R), of the settings and files the last tab gives it
  sign_off <- netsimr_sign_off_server(input, output, session)

  # the tabs, each a function of its own (below), in the order of what they use of each other
  tool <- list(sign_off = sign_off)
  tool <- c(tool, dck_server_data(input, output, session, tool))
  tool <- c(tool, dck_server_problems(input, output, session, tool))
  tool <- c(tool, dck_server_fixes(input, output, session, tool))
  tool <- c(tool, dck_server_clean(input, output, session, tool))
  tool <- c(tool, dck_server_settings(input, output, session, tool))
  # every reactive of the tabs under its own name here too, where tests of the server find it
  list2env(tool, environment())
  invisible(NULL)
}

# The Data tab of the data check tool: its outputs and observers. `tool` holds what the
# earlier tabs define; the tab returns what it defines, for the tabs after it.
dck_server_data <- function(input, output, session, tool) {
  using_example <- reactive(identical(input$source, "example"))
  source_name <- reactive(if (using_example()) "the example, simulated motor claims" else input$file$name)

  file_options <- list(header = "header", sep = "sep", dec = "dec")
  file_data <- reactive({
    if (using_example()) return(NetSimR::messy_claims)
    netsimr_read_upload(input, input$file, file_options,
                        "Upload a file of claims on the Data tab, or choose the example.", min_columns = 2, as_text = TRUE)
  })
  # a file uploaded is the data, also after the example
  observeEvent(input$file, updateRadioButtons(session, "source", selected = "upload"))
  observeEvent(input$try_example, {
    updateRadioButtons(session, "source", selected = "example")
    bslib::nav_select("dck_navbar", "problems", session = session)
  })

  # (before the outputs of the same data, which use the columns chosen here)
  selects <- netsimr_column_selects(input, session, dck_columns)
  choose_columns <- function(df) {
    likely <- dck_guess_columns(names(df))
    # (one date for the whole file is that of the extract, not of a row's valuation)
    if (nzchar(likely[["valued"]]) && length(unique(stats::na.omit(df[[likely[["valued"]]]]))) < 2) likely[["valued"]] <- ""
    selects$choose(df, likely)
  }
  observeEvent(file_data(), choose_columns(file_data()), priority = 10)
  columns <- reactive(selects$chosen(file_data()))
  claims_data <- file_data

  # the date of the extract: that typed in, else today, or the end of the example's last year
  as_at <- reactive({
    typed <- trimws(or_default(input$as_at, ""))
    if (!nzchar(typed)) return(if (using_example()) as.Date("2025-12-31") else Sys.Date())
    date <- claims_check_dates(typed, day_first = TRUE)$date
    validate(need(!is.na(date), "The date of the extract on the Data tab is not a date: write it as 2025-12-31."))
    date
  })

  check <- reactive({
    df <- claims_data()
    cols <- columns()
    used <- cols[nzchar(cols)]
    validate(need(length(used) > 0, "Choose what the columns of the file hold on the Data tab."))
    validate(need(!anyDuplicated(used), paste0("The column '", used[duplicated(used)][1], "' is chosen twice on the Data tab.")))
    tolerance <- netsimr_input_number(input$tolerance)
    validate(need(is.finite(tolerance) && tolerance >= 0, "Enter by how much paid and outstanding may be out on the Data tab, 0 or more."))
    rare <- netsimr_input_number(input$rare)
    validate(need(is.finite(rare) && rare >= 0, "Enter below how many rows a type is rare on the Data tab, 0 for none."))
    netsimr_checked(check_claims(df, used, identical(input$layout, "several"), as_at(), tolerance, as.numeric(or_default(input$unusual, "4.5")), rare,
                                 switch(or_default(input$day_order, "auto"), day = TRUE, month = FALSE, NA), if (using_example()) "." else or_default(input$dec, ".")))
  })

  output$data_stats <- renderUI(netsimr_figure_tiles(dck_check_figures(check())))
  output$profile <- renderUI(dck_table(dck_profile_cells(check()$profile), dck_profile_note))
  output$preview <- renderUI(netsimr_data_preview(claims_data()))

  list(using_example = using_example, source_name = source_name, claims_data = claims_data, selects = selects, choose_columns = choose_columns, columns = columns, check = check)
}

# The Problems tab of the data check tool: its outputs and observers. `tool` holds what the earlier tabs define.
dck_server_problems <- function(input, output, session, tool) {
  check <- tool$check
  output$problem_stats <- renderUI(netsimr_figure_tiles(dck_check_figures(check())))
  output$either_note <- renderUI({
    note <- dck_either_note(check())
    if (!is.null(note)) div(class = "mb-3", netsimr_help(note))
  })
  output$problem_table <- renderUI({
    issues <- check()$issues
    if (!nrow(issues)) return(p("Nothing was found with the columns chosen."))
    dck_table(dck_issue_cells(issues), dck_issue_note)
  })

  observeEvent(check(), {
    issues <- check()$issues
    choices <- if (nrow(issues)) stats::setNames(issues$id, paste0(issues$problem, " (", netsimr_count(issues$rows), ")")) else c("None" = "")
    updateSelectInput(session, "shown_problem", choices = choices, selected = if (isTRUE(input$shown_problem %in% choices)) input$shown_problem else choices[[1]])
  })
  # the rows of the problem chosen: their numbers in the file, and the columns it is about
  problem_rows <- reactive({
    x <- check()
    id <- or_default(input$shown_problem, "")
    if (!id %in% x$issues$id) return(NULL)
    fields <- x$fields[[id]]
    columns <- x$columns[if (length(fields)) names(x$columns) %in% c("claim", fields) else TRUE]
    rows <- x$rows[[id]]
    out <- x$data[rows, columns, drop = FALSE]
    if (any(nzchar(x$notes[[id]]))) out <- netsimr_add_columns(out, data.frame(What = x$notes[[id]], stringsAsFactors = FALSE))
    list(id = id, rows = rows, data = out)
  })
  output$problem_rows <- renderUI({
    shown <- problem_rows()
    if (is.null(shown)) return(NULL)
    netsimr_data_preview(shown$data, numbers = shown$rows)
  })
  output$problem_download <- renderUI(if (!is.null(problem_rows())) div(class = "netsimr-downloads", downloadButton("download_rows", "These rows (CSV)", class = "btn-outline-dft")))
  output$download_rows <- downloadHandler(
    filename = function() paste0("rows_", gsub("[^a-z0-9]", "_", problem_rows()$id), ".csv"),
    content = function(file) {
      shown <- problem_rows()
      whole <- check()$data[shown$rows, , drop = FALSE]
      netsimr_write_csv(cbind(data.frame(Row = shown$rows), whole), file, na = "")
    }
  )
  list(problem_rows = problem_rows)
}

# The Fixes tab of the data check tool: its outputs and observers. `tool` holds what the
# earlier tabs define; the tab returns what it defines, for the tabs after it.
dck_server_fixes <- function(input, output, session, tool) {
  check <- tool$check
  # the choices are in inputs that the server draws. `given` has those not from an input: of a settings file or the
  # suggested ones. Each start draws new inputs.
  given <- reactiveVal(list(fix = character(0), reason = character(0)))
  start <- reactiveVal(1L)
  give <- function(fix, reason = character(0)) {
    given(list(fix = fix, reason = reason))
    start(isolate(start()) + 1L)
  }
  # the fixes of one file are not made in another without a word, unless a settings file brought them
  memory <- new.env(parent = emptyenv())
  memory$keep <- FALSE
  observeEvent(list(tool$using_example(), input$file$datapath), {
    if (memory$keep) memory$keep <- FALSE else give(character(0))
  }, ignoreInit = TRUE, priority = 20)
  keep_for_next <- function() memory$keep <- TRUE

  # the problems shown: those found, and those that a fix brings about
  brought <- reactiveVal(character(0))
  observeEvent(check(), brought(character(0)), priority = 5)
  shown <- reactive({
    x <- check()
    unique(c(x$issues$id, intersect(brought(), names(x$fixes))))
  })
  chosen <- function(part, id, default) or_default(input[[dck_input_id(part, id, start())]], if (id %in% names(given()[[part]])) given()[[part]][[id]] else default)
  # every fix and reason chosen, also of a problem that is not found at the moment: the checks may find it again
  kept <- function(part) {
    default <- c(fix = "leave", reason = "")[[part]]
    ids <- union(names(check()$fixes), names(given()[[part]]))
    out <- vapply(ids, function(id) trimws(chosen(part, id, default)), character(1))
    out[out != default]
  }
  fixes <- reactive({
    x <- check()
    out <- vapply(shown(), function(id) {
      fix <- chosen("fix", id, "leave")
      if (fix %in% x$fixes[[id]]) fix else "leave"
    }, character(1))
    out[out != "leave"]
  })
  reasons <- reactive({
    out <- vapply(shown(), function(id) trimws(chosen("reason", id, "")), character(1))
    out[nzchar(out)]
  })
  cleaned <- reactive(netsimr_checked(clean_claims(check(), fixes())))
  observe({
    new <- setdiff(cleaned()$remaining$id, isolate(shown()))
    if (length(new)) brought(c(isolate(brought()), new))
  })

  # the suggested fix of every problem without a fix
  observeEvent(input$suggested, {
    issues <- rbind(check()$issues, cleaned()$remaining[names(check()$issues)])
    fixes <- kept("fix")
    issues <- issues[issues$suggested != "leave" & !issues$id %in% names(fixes) & !duplicated(issues$id), ]
    give(c(fixes, stats::setNames(issues$suggested, issues$id)), kept("reason"))
  })
  observeEvent(input$leave_all, give(character(0), kept("reason")))
  # the rows of a problem that a fix brought about go with the fixes: those left, or those its own fix was made to
  rows_brought <- function(id) {
    x <- cleaned()
    rows <- max(0, x$remaining$rows[x$remaining$id == id], x$log$rows[x$log$id == id])
    paste0(netsimr_count(rows), if (rows == 1) " row" else " rows")
  }

  output$fix_grid <- renderUI({
    x <- check()
    ids <- shown()
    s <- start()
    validate(need(length(ids) > 0, "Nothing was found with the columns chosen, so there is nothing to fix."))
    after <- isolate(cleaned()$remaining)
    all <- rbind(x$issues, after[!after$id %in% x$issues$id, names(x$issues)])
    head <- function(...) div(class = "dft-grid-head", ...)
    cells <- isolate(lapply(ids, function(id) {
      issue <- all[match(id, all$id), ]
      if (is.na(issue$id)) return(NULL)
      choices <- x$fixes[[id]]
      now <- chosen("fix", id, "leave")
      kind <- if (id %in% x$issues$id) dck_severities[[issue$severity]] else "Brought about by a fix"
      own <- id %in% x$issues$id
      if (!own) output[[dck_input_id("rows", id, s)]] <- renderText(rows_brought(id))
      suggested <- if (issue$suggested != "leave") paste0(netsimr_dot, "suggested: ", tolower(claims_check_fix_names[[issue$suggested]]))
      tagList(
        div(class = "netsimr-input-name", issue$problem, tags$span(class = "dck-kind", kind, suggested)),
        div(class = "dck-fix-rows", if (own) tagList(netsimr_count(issue$rows), tags$span(class = "d-md-none", if (issue$rows == 1) " row" else " rows")) else
          textOutput(dck_input_id("rows", id, s), inline = TRUE)),
        netsimr_hidden_label(selectInput(dck_input_id("fix", id, s), paste("Fix of", issue$problem), stats::setNames(choices, claims_check_fix_names[choices]),
                                         if (now %in% choices) now else "leave", selectize = FALSE, width = "100%")),
        netsimr_hidden_label(textInput(dck_input_id("reason", id, s), paste("Reason for", issue$problem), chosen("reason", id, ""), width = "100%", placeholder = "Reason (optional)")))
    }))
    div(class = "netsimr-grid-wrap", div(class = "netsimr-input-grid dck-fix-grid", head("Problem"), head("Rows"), head("Fix"), head("Reason"), cells))
  })
  output$fix_note <- renderUI({
    x <- cleaned()
    accepted <- setdiff(names(fixes())[fixes() == "accept"], names(reasons()))
    open <- sum(x$remaining$fix != "accept")
    netsimr_help(paste0(
      netsimr_count(nrow(x$removed)), if (nrow(x$removed) == 1) " row is" else " rows are", " removed and ", netsimr_count(nrow(x$changes)), if (nrow(x$changes) == 1) " cell is" else " cells are", " changed; ",
      if (open) paste(open, if (open == 1) "problem is" else "problems are", "still open") else "no problem is open", ". The Clean data tab has them.",
      if (length(accepted)) paste0(" Give a reason for what is accepted: ", length(accepted), if (length(accepted) == 1) " has" else " have", " none.")))
  })
  list(give = give, keep_for_next = keep_for_next, kept = kept, fixes = fixes, reasons = reasons, cleaned = cleaned, given = given)
}

# The Clean data tab of the data check tool: its outputs. `tool` holds what the earlier tabs
# define; the tab returns what it defines, for the tabs after it.
dck_server_clean <- function(input, output, session, tool) {
  controls <- reactive({
    names <- c(claims = "the number of claims", paid = "the paid", outstanding = "the outstanding", incurred = "the incurred")
    for (name in names(names)) validate(netsimr_need_amount(input, paste0("control_", name), names[[name]]))
    vapply(names(names), function(name) netsimr_input_number(input[[paste0("control_", name)]]), numeric(1))
  })
  clean <- reactive({
    x <- dck_with_reasons(tool$cleaned(), tool$reasons())
    tolerance <- netsimr_input_number(input$control_tolerance)
    validate(need(is.finite(tolerance) && tolerance >= 0, "Enter by how much an amount may be out of its control total, 0 or more."))
    x["reconciliation"] <- list(netsimr_checked(claims_clean_reconciliation(controls(), x$totals, tolerance)))
    x
  })

  output$clean_stats <- renderUI(netsimr_figure_tiles(dck_clean_figures(clean())))
  output$total_table <- renderUI(dck_table(dck_total_cells(clean()), dck_total_note(clean()), stack = FALSE))
  output$moved_plot <- netsimr_chart(function(dark) dck_moved_chart(clean(), dark), alt = "What each fix added to the total or took away")
  output$log_table <- renderUI({
    cells <- dck_log_cells(clean())
    validate(need(nrow(cells) > 0, "No fix is chosen yet: choose them on the Fixes tab."))
    dck_table(cells, dck_log_note)
  })
  output$change_table <- renderUI({
    changes <- clean()$changes
    validate(need(nrow(changes) > 0, "No cell is changed."))
    dck_table(dck_change_cells(changes), paste(c(dck_shown_note(nrow(changes)), dck_written_note), collapse = " "))
  })
  output$open_table <- renderUI({
    x <- clean()
    validate(need(nrow(x$remaining) > 0, "The checks find nothing in the clean claims."))
    dck_table(dck_open_cells(x), "What the checks find in the clean claims, with what a fix brought about.")
  })
  output$years_plot <- netsimr_chart(function(dark) dck_years_chart(clean(), dark), alt = "The claims by year of loss, as read and clean")
  output$years_table <- renderUI(if (!is.null(clean()$years)) netsimr_cells_table(dck_year_cells(clean())))
  output$clean_preview <- renderUI(tagList(netsimr_data_preview(clean()$data), p(class = "dft-table-note", dck_written_note)))

  output$downloads <- renderUI({
    if (is.null(quiet(clean()))) return(NULL)
    div(class = "netsimr-downloads", downloadButton("download_clean", "Clean file (CSV)", class = "btn-outline-dft"),
        downloadButton("download_changes", "Cells changed (CSV)", class = "btn-outline-dft"),
        if (netsimr_can_write_excel()) netsimr_excel_button("download_excel", "Clean file and record (Excel)", class = "btn-outline-dft"),
        netsimr_report_button("download_report"))
  })
  output$download_clean <- downloadHandler(filename = function() "claims_clean.csv", content = function(file) netsimr_write_csv(clean()$data, file, na = ""))
  output$download_changes <- downloadHandler(filename = function() "claims_changes.csv", content = function(file) netsimr_write_csv(clean()$changes, file, na = ""))
  output$download_excel <- downloadHandler(
    filename = function() "claims_clean.xlsx",
    content = function(file) {
      x <- clean()
      netsimr_write_excel(list(`Clean claims` = x$data, Totals = x$totals, `Control totals` = x$reconciliation, Fixes = x$log, `Cells changed` = x$changes, `Rows removed` = x$removed,
                               `Still open` = x$remaining, `By year` = x$years, `Problems found` = tool$check()$issues, Columns = tool$check()$profile), file)
    }
  )
  output$download_report <- downloadHandler(
    filename = function() "data_check_report.html",
    content = function(file) write_data_check_report(file, tool$check(), clean(), source = tool$source_name(), sign_off = tool$sign_off$report())
  )
  list(clean = clean)
}

# The settings file of the data check tool: its outputs and observers. `tool` holds what the
# earlier tabs define; the tab returns what it defines, for the tabs after it.
dck_server_settings <- function(input, output, session, tool) {
  sign_off <- tool$sign_off
  settings_values <- function() {
    values <- collect_setting_values(input, dck_settings_inputs)
    df <- quiet(tool$claims_data())
    values$columns <- tool$selects$saved(df)
    # (without a file, those that a settings file gave)
    fixes <- or_default(quiet(tool$kept("fix")), tool$given()$fix)
    reasons <- or_default(quiet(tool$kept("reason")), tool$given()$reason)
    if (length(fixes)) values$fix <- fixes
    if (length(reasons)) values$reason <- reasons
    values
  }
  sign_off$setup(
    dck_settings_tool, dck_settings_version, "data_check_settings.txt", settings_values,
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
      t <- quiet(tool$clean()$totals)
      list(`Clean rows` = t$rows[2], `Clean claims` = t$claims[2], `Clean paid` = t$paid[2], `Clean outstanding` = t$outstanding[2], `Clean incurred` = t$incurred[2])
    },
    page = data_check_tool_UI, labels = list(columns = "Column of", fix = "Fix of", reason = "Reason for")
  )
  output$save_settings <- downloadHandler(filename = function() "data_check_settings.txt", content = function(file) sign_off$save(file))

  observeEvent(input$load_settings, {
    v <- load_settings_values(input$load_settings$datapath, dck_settings_tool, dck_settings_version, input$load_settings$name)
    if (is.null(v)) return()
    sign_off$load(v)
    # the choices of the radio buttons, as the page offers them
    choices <- tool_input_choices("data_check", data_check_tool_UI)
    for (id in names(dck_settings_inputs)) {
      if (setting_usable(v[[id]], dck_settings_inputs[[id]], choices[[id]])) update_setting_input(session, id, dck_settings_inputs[[id]], v[[id]])
    }
    # the columns: now when the data they are of is there, else once it is
    same_source <- identical(v$source, or_default(input$source, "upload"))
    waiting <- identical(v$source, "upload") && is.null(input$file)
    netsimr_load_columns(v$columns, dck_columns, tool$selects, tool$choose_columns, if (same_source) quiet(tool$claims_data()))
    # the fixes, also for a file still to come
    text <- function(x) if (is.character(x) && !is.null(names(x))) x[!is.na(x) & nzchar(names(x))] else character(0)
    if (!same_source || waiting) tool$keep_for_next()
    tool$give(text(v$fix), text(v$reason))
    showNotification(paste0("Loaded the settings of ", input$load_settings$name, if (waiting) ". Upload the claims to apply their columns and fixes", "."),
                     type = "message", duration = 6)
    # (the settings are often those of the last extract)
    dated <- c(if (is.character(v$as_at) && isTRUE(nzchar(trimws(v$as_at)))) paste("the date of the extract,", v$as_at),
               if (any(is.finite(suppressWarnings(as.numeric(unlist(v[paste0("control_", claims_clean_figures)])))))) "the control totals")
    if (length(dated)) showNotification(paste0("The settings brought ", paste(dated, collapse = ", and "), ". Change them if these claims are of a newer extract."), type = "warning", duration = 15)
  })

  # the summary tiles and these parts are hidden while empty, and shiny does not render hidden
  # outputs, so they must render even when hidden or they would never appear
  for (id in c("data_stats", "problem_stats", "either_note", "problem_download", "clean_stats", "downloads")) outputOptions(output, id, suspendWhenHidden = FALSE)

  list(settings_values = settings_values)
}
