#' Server function of the portfolio capital tool
#'
#' @description Reads the lines (a frequency and a severity for each, or uploaded
#'   simulated losses) and their dependence, runs \code{\link{simulate_portfolio}}
#'   and shows the capital of the portfolio and of each line; paired with
#'   \code{portfolio_tool_UI} by \code{\link{run_shiny_portfolio_tool}}.
#' @param input Input for the server function.
#' @param output Output for the server function.
#' @param session Session for the server function.
#' @return Called by shiny for its side effects, the outputs and observers of a
#'   session; the value is not used.
#' @keywords internal
#' @import shiny
portfolio_tool_Server <- function(input, output, session) {

  # a single number from an input, NA when it is empty or not a number
  number <- netsimr_input_number


  # the columns of an uploaded file that a loaded settings file chose, set once the file is read
  loaded <- new.env(parent = emptyenv())
  loaded$columns <- NULL

  # who prepared and reviewed the work (R/sign_off.R), of the settings and files the last tab gives it
  sign_off <- netsimr_sign_off_server(input, output, session)

  # the tabs, each a function of its own (below), in the order of what they use of each other
  tool <- list(number = number, loaded = loaded, sign_off = sign_off, drawn = netsimr_replaced_inputs(input))
  tool <- c(tool, pfo_server_lines(input, output, session, tool))
  tool <- c(tool, pfo_server_dependence(input, output, session, tool))
  tool <- c(tool, pfo_server_capital(input, output, session, tool))
  tool <- c(tool, pfo_server_return(input, output, session, tool))
  tool <- c(tool, pfo_server_standard_formula(input, output, session, tool))
  tool <- c(tool, pfo_server_settings(input, output, session, tool))
  # every reactive of the tabs under its own name here too, where tests of the server find it
  list2env(tool, environment())
  invisible(NULL)
}

# The Lines tab of the portfolio tool: its outputs and observers. `tool` holds what the
# earlier tabs define; the tab returns what it defines, for the tabs after it.
pfo_server_lines <- function(input, output, session, tool) {
  loaded <- tool$loaded
  number <- tool$number

  # (one line and a catastrophe line are a portfolio too)
  least_lines <- reactive(if (or_default(input$cat_source, "none") %in% c("example", "upload")) 1L else 2L)
  n_lines <- reactive({
    k <- number(input$n_lines)
    if (!is.finite(k)) 3L else as.integer(min(max(round(k), least_lines()), pfo_max_lines))
  })
  # a number typed outside 2 to 8 (or with decimals) is set to the number of lines used, so that
  # the field shows what the tool does
  observeEvent(list(input$n_lines, least_lines()), {
    k <- number(input$n_lines)
    if (is.finite(k) && k != n_lines()) {
      updateNumericInput(session, "n_lines", value = n_lines())
      showNotification(paste0("The portfolio has ", least_lines(), " to ", pfo_max_lines, " lines",
                              if (least_lines() == 1) " beside the catastrophe line" else ", or 1 beside a catastrophe line",
                              ": ", n_lines(), if (n_lines() == 1) " is" else " are", " used."), type = "warning")
    }
  }, ignoreInit = TRUE)

  line_id <- function(field, i) paste0("line_", field, "_", i)
  # each line's values from a loaded settings file, a data frame like pfo_default_lines, its attribute
  # "blank" the parameters the file has as blank
  loaded_lines <- reactiveVal(NULL)
  line_default <- function(i, field) {
    saved <- loaded_lines()
    if (line_id(field, i) %in% attr(saved, "blank")) return(NA_real_)
    if (!is.null(saved) && i <= nrow(saved) && !is.na(saved[[field]][i])) return(saved[[field]][i])
    pfo_default_lines[[field]][i]
  }
  line_value <- function(i, field) {
    or_default(tool$drawn$value(line_id(field, i)), line_default(i, field))
  }

  output$line_inputs <- renderUI({
    k <- n_lines()
    rows <- isolate(lapply(seq_len(k), function(i) {
      frequency <- line_value(i, "frequency")
      severity <- line_value(i, "severity")
      f <- or_default(pfo_frequencies[[frequency]], pfo_frequencies$Poisson)
      s <- or_default(pfo_severities[[severity]], pfo_severities$LogNormal)
      # a second parameter shows only for a distribution that has one; its cell stays, so
      # the grid keeps its columns
      second <- function(id, label, value, shown) {
        div(conditionalPanel(condition = shown, numericInput(id, label, value = value, step = 0.1, width = "100%")))
      }
      tagList(
        textInput(line_id("name", i), paste("Line", i), value = line_value(i, "name"), width = "100%"),
        selectInput(line_id("frequency", i), "Claim count", names(pfo_frequencies), selected = frequency, selectize = FALSE,
                    width = "100%"),
        numericInput(line_id("f1", i), f$params[1], value = line_value(i, "f1"), min = 0, step = 0.5, width = "100%"),
        second(line_id("f2", i), if (length(f$params) > 1) f$params[2] else "beta (scale)", line_value(i, "f2"),
               paste0("input.", line_id("frequency", i), " == 'Negative Binomial'")),
        selectInput(line_id("severity", i), "Claim size", names(pfo_severities), selected = severity, selectize = FALSE,
                    width = "100%"),
        numericInput(line_id("s1", i), s$params[1], value = line_value(i, "s1"), step = 0.1, width = "100%"),
        second(line_id("s2", i), if (length(s$params) > 1) s$params[2] else "Second parameter", line_value(i, "s2"),
               paste0("input.", line_id("severity", i), " != 'Exponential'"))
      )
    }))
    tagList(
      div(class = "pfo-grid-wrap", div(class = "pfo-line-grid", rows)),
      netsimr_help("The Negative Binomial count is a Poisson whose mean is Gamma with shape r and scale beta: its mean is",
               "r times beta. The Pareto's x_m is its smallest claim.")
    )
  })

  # a new distribution gives its parameters their labels and defaults (the distribution a
  # line had is remembered, so a line shown again, or set by a settings file, keeps its own)
  shown_distribution <- new.env()
  for (i in seq_len(pfo_max_lines)) local({
    line <- i
    watch <- function(field, choices, first, second) {
      observeEvent(input[[line_id(field, line)]], {
        value <- input[[line_id(field, line)]]
        key <- paste(field, line)
        previous <- shown_distribution[[key]]
        assign(key, value, envir = shown_distribution)
        d <- choices[[value]]
        if (is.null(d) || is.null(previous) || identical(previous, value)) return()
        updateNumericInput(session, line_id(first, line), label = d$params[1], value = d$defaults[1])
        if (length(d$params) > 1) updateNumericInput(session, line_id(second, line), label = d$params[2], value = d$defaults[2])
      })
    }
    watch("frequency", pfo_frequencies, "f1", "f2")
    watch("severity", pfo_severities, "s1", "s2")
  })

  # the lines of simulate_portfolio() from the By line card
  model_lines <- reactive({
    k <- n_lines()
    lines <- lapply(seq_len(k), function(i) {
      name <- trimws(as.character(line_value(i, "name")))
      frequency <- as.character(line_value(i, "frequency"))
      severity <- as.character(line_value(i, "severity"))
      f <- pfo_frequencies[[frequency]]
      s <- pfo_severities[[severity]]
      validate(need(nzchar(name), paste("Give line", i, "a name.")),
               need(!is.null(f) && !is.null(s), paste0("Choose the distributions of ", name, ".")))
      fp <- c(number(line_value(i, "f1")), if (length(f$params) > 1) number(line_value(i, "f2")))
      sp <- c(number(line_value(i, "s1")), if (length(s$params) > 1) number(line_value(i, "s2")))
      validate(need(all(is.finite(fp)) && all(fp > 0), paste0("Enter the claim count parameters of ", name, ", above 0.")),
               need(all(is.finite(sp)), paste0("Enter the claim size parameters of ", name, ".")),
               need(prod(fp) <= pfo_max_claims, paste0(name, " has a mean of ", netsimr_amount(prod(fp)), " claims a year, and the most that can be simulated is ",
                                                       netsimr_amount(pfo_max_claims), ". Use a smaller claim count, or upload the line's simulated losses.")))
      # (those a distribution cannot have, named as on the page: they would give an expected loss that is
      # negative or looks right)
      size <- sev_dist_options[[severity]]
      size@param_labels <- s$params
      problems <- distribution_param_problems(size, sp)
      validate(need(length(problems) == 0, paste0("Claim size of ", name, ": ", paste(problems, collapse = "; "), ".")))
      list(name = name, frequency = frequency, frequency_params = fp, severity = severity, severity_params = sp)
    })
    names <- vapply(lines, function(l) l$name, character(1))
    validate(need(!anyDuplicated(names), "Give each line its own name."),
             need(!any(tolower(names) == "total"), "A line cannot be called Total: the portfolio's total has that name."))
    stats::setNames(lines, names)
  })

  # the expected claims, claim size and losses of a line
  line_means <- function(l) {
    count <- if (l$frequency == "Poisson") l$frequency_params[1] else prod(l$frequency_params)
    p <- l$severity_params
    size <- switch(l$severity,
                   LogNormal = exp(p[1] + p[2]^2 / 2),
                   Gamma = p[1] * p[2],
                   Pareto = if (p[1] > 1) p[1] * p[2] / (p[1] - 1) else Inf,
                   Exponential = 1 / p[1])
    c(count = count, size = size, loss = count * size)
  }

  # an uploaded file of simulated losses, a column per line
  upload_data <- reactive({
    # (one column is enough beside a catastrophe line)
    files <- input$upload_file
    ids <- list(header = "upload_header", sep = "upload_sep", dec = "upload_dec")
    if (length(files$name) > 1) {
      validate(need(length(files$name) <= pfo_max_lines, paste("Choose at most", pfo_max_lines, "files, one for each line.")))
      tables <- lapply(seq_along(files$name), function(i) {
        tryCatch(netsimr_read_upload(input, list(name = files$name[i], datapath = files$datapath[i]), ids, "", min_columns = 1, check_separator = TRUE),
                 validation = function(e) validate(paste0(files$name[i], ": ", conditionMessage(e))))
      })
      return(netsimr_checked(pfo_join_files(tables, files$name, or_default(input$upload_dec, "."))))
    }
    df <- netsimr_read_upload(input, files, ids,
                              "Upload a file of simulated losses, a column per line.", min_columns = least_lines(), check_separator = TRUE)
    validate(need(ncol(df) > 1 || length(netsimr_numeric_columns(df, or_default(input$upload_dec, "."))) == 1,
                  "The file has one column, and it is not of numbers: check the separator and the decimal mark."))
    df
  })
  observeEvent(upload_data(), {
    df <- upload_data()
    numbers <- netsimr_numeric_columns(df, or_default(input$upload_dec, "."))
    # (the columns chosen before are kept for another file with all of them, such as the next run of the
    # same lines: in a file with only some of them its other lines would be left out unsaid)
    wanted <- if (!is.null(loaded$columns)) intersect(loaded$columns, names(df)) else if (all(input$upload_columns %in% names(df))) input$upload_columns
    absent <- setdiff(loaded$columns, names(df))
    if (length(absent) > 0) {
      showNotification(paste0("The file has no column ", paste0("'", absent, "'", collapse = ", "), ", which the settings file uses."), type = "warning", duration = 8)
    }
    loaded$columns <- NULL
    guess <- attr(df, "lines")
    if (length(guess) > pfo_max_lines) {
      showNotification(paste0("The files have ", length(guess), " columns of losses, and a portfolio at most ", pfo_max_lines, " lines: the first ", pfo_max_lines, " are chosen."),
                       type = "warning", duration = 10)
    }
    selected <- if (length(wanted) > 0) wanted else if (!is.null(guess)) utils::head(guess, pfo_max_lines) else pfo_guess_columns(numbers)
    updateSelectizeInput(session, "upload_columns", choices = names(df), selected = selected)
  })
  upload_lines <- reactive({
    df <- upload_data()
    validate(need(length(input$upload_columns) <= pfo_max_lines, paste("Choose at most", pfo_max_lines, "columns.")))
    netsimr_checked(pfo_upload_lines(df, input$upload_columns, or_default(input$upload_dec, "."), least_lines()))
  })

  uploading <- reactive(identical(input$line_source, "upload"))
  # whether the uploaded years stay in their own order, without a copula
  as_uploaded <- reactive(uploading() && identical(input$upload_order, "file"))
  file_dependence <- reactive(pfo_file_dependence_note(upload_lines(), length(input$upload_file$name)))
  # (each file's name, or the names of several in one text)
  upload_name <- reactive(paste(input$upload_file$name, collapse = ", "))

  # the catastrophe line: its name, and its losses for n simulated years, net of its layer if it has one
  cat_table <- cat_table_server(input, output, session, function(id) loaded$cat_columns[[id]], scale = 0.05)
  cat_name <- reactive({
    if (!cat_table$used()) return(NULL)
    name <- trimws(or_default(input$cat_name, "Catastrophe"))
    others <- if (uploading()) names(upload_lines()) else names(model_lines())
    validate(need(nzchar(name) && !(tolower(name) %in% c("total", tolower(others))), "Give the catastrophe line a name of its own."))
    name
  })
  cat_years <- reactive({
    n <- if (uploading()) length(upload_lines()[[1]]) else number(input$n_sims)
    if (is.finite(n) && n >= 1000 && n <= 1e6) round(n) else 20000
  })
  cat_losses <- reactive({
    req(cat_table$used())
    ylt <- netsimr_checked(cat_table$table(cat_years()))
    # (one that cannot be read is not an empty one, which leaves the line gross)
    validate(netsimr_need_amount(input, "cat_retention", "the retention of the catastrophe reinsurance"))
    retention <- number(input$cat_retention)
    limit <- number(input$cat_limit)
    reinstatements <- number(input$cat_reinstatements)
    validate(need(is.na(retention) || (retention >= 0 && is.finite(limit) && limit > 0), "Enter the limit of the catastrophe reinsurance, above 0, or clear its retention."),
             need(is.na(reinstatements) || (reinstatements >= 0 && reinstatements == round(reinstatements)), "The reinstatements of the catastrophe reinsurance must be a whole number of at least 0."))
    annual <- if (is.na(retention)) ylt$annual else {
      cat_layer(ylt, retention, limit, if (is.na(reinstatements)) Inf else reinstatements)$annual$net
    }
    losses <- cat_years_spread(annual, cat_years())
    # (a table of another number of years comes in order of size, which only a copula mixes)
    if (as_uploaded() && length(annual) != length(losses)) losses <- pfo_mix_years(losses, or_default(netsimr_input_seed(input$cat_seed), 1))
    list(losses = losses, seed = if (!identical(input$cat_type, "ylt") || !cat_table$uploading()) netsimr_input_seed(input$cat_seed), gross_mean = mean(ylt$annual), years = ylt$years, source = cat_table$source(),
         layer = if (!is.na(retention)) paste0("net of ", netsimr_amount(limit), " xs ", netsimr_amount(retention),
                                               if (is.na(reinstatements)) ", unlimited reinstatements" else paste0(", ", reinstatements, " reinstatement", if (reinstatements != 1) "s")))
  })

  # an uploaded column's inputs go by its name, each name with a number of its own: a column left out, added or
  # moved doesn't give its values to another one
  column_numbers <- new.env(parent = emptyenv())
  column_number <- function(name) {
    if (is.null(column_numbers[[name]])) assign(name, length(column_numbers) + 1, envir = column_numbers)
    column_numbers[[name]]
  }
  # what each line's inputs of the other tabs go by, named by the lines: its place, its column's number or "cat". Also
  # for lines that cannot be run yet, and for the columns of a settings file whose losses are not uploaded again
  line_keys <- function() {
    columns <- if (uploading()) if (is.null(input$upload_file)) loaded$columns else input$upload_columns
    c(if (uploading()) vapply(columns, function(name) paste0("u", column_number(name)), "") else
        stats::setNames(as.character(seq_len(n_lines())), vapply(seq_len(n_lines()), function(i) trimws(as.character(line_value(i, "name"))), "")),
      if (cat_table$used()) stats::setNames("cat", trimws(or_default(input$cat_name, "Catastrophe"))))
  }

  # the lines' names, and their number
  line_names <- reactive(c(if (uploading()) names(upload_lines()) else names(model_lines()), cat_name()))
  # (known without their names and parameters, one of which may be blank)
  line_count <- reactive(if (uploading()) length(line_names()) else n_lines() + cat_table$used())
  # (slowed, so the correlation grid is not drawn again at each letter of a name)
  line_names_slow <- debounce(line_names, 700)

  output$lines_stats <- renderUI({
    if (uploading()) {
      l <- c(upload_lines(), if (cat_table$used()) stats::setNames(list(cat_losses()$losses), cat_name()))
      means <- vapply(l, mean, numeric(1))
      return(div(class = "dft-stats",
                 netsimr_stat_tile("Lines", length(l), icon_name = "layer-group", note = "Uploaded simulated losses"),
                 netsimr_stat_tile("Simulations", format(length(l[[1]]), big.mark = ",", scientific = FALSE), icon_name = "hashtag",
                               note = upload_name()),
                 netsimr_stat_tile("Mean total loss", netsimr_amount(sum(means)), icon_name = "coins", accent = TRUE)))
    }
    l <- model_lines()
    means <- c(vapply(l, function(x) line_means(x)[["loss"]], numeric(1)), if (cat_table$used()) mean(cat_losses()$losses))
    claims <- sum(vapply(l, function(x) line_means(x)[["count"]], numeric(1)))
    # (a Pareto without a mean, or parameters that give claims beyond the largest number)
    no_mean <- any(vapply(l, function(x) x$severity == "Pareto" && x$severity_params[1] <= 1, logical(1)))
    div(class = "dft-stats",
        netsimr_stat_tile("Lines", length(means), icon_name = "layer-group", note = if (cat_table$used()) "Frequency and severity, and a catastrophe table" else "Frequency and severity"),
        netsimr_stat_tile("Expected claims", if (claims >= 10) netsimr_count(claims) else netsimr_fmt(claims, 3),
                      icon_name = "hashtag", note = if (cat_table$used()) "A year, without the catastrophes" else "A year"),
        netsimr_stat_tile("Expected total loss", if (all(is.finite(means))) netsimr_amount(sum(means)) else "Infinite", icon_name = "coins",
                      accent = TRUE, note = if (!all(is.finite(means))) { if (no_mean) "A Pareto with alpha of 1 or less has no mean" else
                        "Check the claim sizes: the meanlog of a LogNormal is the logarithm of an amount" }))
  })

  output$lines_table <- renderUI({
    if (uploading()) {
      l <- c(upload_lines(), if (cat_table$used()) stats::setNames(list(cat_losses()$losses), cat_name()))
      rows <- lapply(names(l), function(name) {
        x <- l[[name]]
        list(name, netsimr_amount(mean(x)), netsimr_amount(stats::sd(x)), netsimr_amount(stats::quantile(x, 0.995, names = FALSE)))
      })
      below <- names(l)[vapply(l, mean, numeric(1)) < 0]
      return(netsimr_table(c("Line", "Mean", "Standard deviation", "99.5th percentile"), rows,
                       note = c(if (as_uploaded()) "Each column's simulated losses, in the order they were uploaded in." else
                                  "Each column's simulated losses, as uploaded: the copula only reorders them.", if (!as_uploaded()) file_dependence(),
                                if (length(below) > 0) paste0("The mean of ", paste0("'", below, "'", collapse = ", "), " is below 0. The tool takes a loss as a positive ",
                                                              "amount: if the file has losses as negative ones, change the sign, or the capital is that of the best years."))))
    }
    l <- model_lines()
    m <- lapply(l, line_means)
    cat_line <- if (cat_table$used()) cat_losses()
    total <- sum(vapply(m, function(x) x[["loss"]], numeric(1)), if (!is.null(cat_line)) mean(cat_line$losses))
    rows <- lapply(seq_along(l), function(i) {
      x <- l[[i]]
      list(x$name, paste0(x$frequency, ", mean ", netsimr_fmt(m[[i]][["count"]], 4)),
           paste0(x$severity, ", mean ", if (is.finite(m[[i]][["size"]])) netsimr_amount(m[[i]][["size"]]) else "infinite"),
           if (is.finite(m[[i]][["loss"]])) netsimr_amount(m[[i]][["loss"]]) else "Infinite",
           if (is.finite(total)) netsimr_percent(m[[i]][["loss"]] / total) else netsimr_dash)
    })
    if (!is.null(cat_line)) {
      mean <- mean(cat_line$losses)
      rows <- c(rows, list(list(cat_name(), paste0(cat_line$source, ", ", netsimr_count(cat_line$years), " years"), or_default(cat_line$layer, "Gross"), netsimr_amount(mean),
                                if (is.finite(total)) netsimr_percent(mean / total) else netsimr_dash)))
    }
    netsimr_table(c("Line", "Claim count", "Claim size", "Expected loss", "Share"), rows,
              total = list("Total", "", "", if (is.finite(total)) netsimr_amount(total) else "Infinite", if (is.finite(total)) "100.0%" else netsimr_dash),
              note = "The expected loss of a line is its expected number of claims times its expected claim size.")
  })

  list(n_lines = n_lines, line_id = line_id, loaded_lines = loaded_lines, line_default = line_default,
       line_value = line_value, shown_distribution = shown_distribution, model_lines = model_lines,
       line_means = line_means, upload_data = upload_data, upload_lines = upload_lines,
       uploading = uploading, line_names = line_names, line_count = line_count, line_names_slow = line_names_slow, cat_table = cat_table,
       cat_name = cat_name, cat_losses = cat_losses, column_number = column_number, line_keys = line_keys,
       as_uploaded = as_uploaded, file_dependence = file_dependence, upload_name = upload_name)
}

# The Dependence tab of the portfolio tool: its outputs and observers. `tool` holds what the
# earlier tabs define; the tab returns what it defines, for the tabs after it.
pfo_server_dependence <- function(input, output, session, tool) {
  line_names <- tool$line_names
  line_names_slow <- tool$line_names_slow
  number <- tool$number

  # the correlation of lines i and j. The catastrophe line is always the last one, whatever the number
  # of the others, so its boxes have a name of their own: a line added before it doesn't take them. An
  # uploaded column's boxes go by the number of its name (`columns`, those of the lines)
  corr_id <- function(i, j, cat = FALSE, columns = if (tool$uploading()) line_names()) {
    if (is.null(columns)) return(paste0("corr_", i, "_", if (cat) "cat" else j))
    at <- vapply(columns[c(i, if (!cat) j)], tool$column_number, numeric(1))
    paste0("corr_u", min(at), "_", if (cat) "cat" else max(at))
  }
  is_cat <- function(j) tool$cat_table$used() && j == tool$line_count()
  # a loaded settings file's matrix, whether its last line is the catastrophe one, and its uploaded columns
  loaded_corr <- reactiveVal(NULL)
  corr_value <- function(i, j, columns = if (tool$uploading()) line_names()) {
    cat <- is_cat(j)
    x <- tool$drawn$value(corr_id(i, j, cat, columns))
    if (!is.null(x)) return(x)
    saved <- loaded_corr()
    if (!is.null(saved) && is.null(saved$columns) == is.null(columns)) {
      k <- ncol(saved$matrix)
      own <- seq_len(k - saved$cat)
      if (!is.null(columns)) {
        i <- match(columns[i], saved$columns)
        j <- match(columns[j], saved$columns)
      }
      if (cat && saved$cat && i %in% own) return(saved$matrix[i, k])
      if (!cat && i %in% own && j %in% own) return(saved$matrix[i, j])
    }
    or_default(number(input$corr_all), 0.25)
  }

  output$corr_inputs <- renderUI({
    names <- line_names_slow()
    k <- length(names)
    columns <- if (tool$uploading()) names
    cells <- isolate(unlist(lapply(seq_len(k), function(i) {
      c(list(div(class = "pfo-corr-name", names[i])),
        lapply(seq_len(k), function(j) {
          if (j < i) div() else if (j == i) div(class = "pfo-corr-one", "1") else {
            netsimr_paste_cell(
              netsimr_hidden_label(numericInput(corr_id(i, j, is_cat(j), columns), paste("Correlation of", names[i], "and", names[j]),
                                                value = corr_value(i, j, columns), min = -0.99, max = 0.99, step = 0.05, width = "100%")),
              i, j, "ratio", names[j], names[i])
          }
        }))
    }), recursive = FALSE))
    tagList(
      netsimr_paste_grid(
        div(class = "pfo-grid-wrap",
            div(class = "pfo-corr-grid", style = paste0("grid-template-columns: minmax(6rem, auto) repeat(", k, ", minmax(5rem, 1fr));",
                                                        " min-width: ", 130 + 90 * k, "px;"),
                div(), lapply(names, function(n) div(class = "dft-grid-head", n)), cells)),
        "line", "lines", "To paste from Excel, copy the whole matrix, click any box and press Ctrl+V.", matrix = TRUE),
      netsimr_help("The matrix must be positive definite: the correlations must be consistent with one another (A and B",
               "close, B and C close, but A and C far apart is not possible).")
    )
  })

  correlation <- reactive({
    # (nothing to enter, and what is in the boxes is not used)
    if (tool$as_uploaded()) return(0)
    names <- line_names()
    k <- length(names)
    if (!identical(input$corr_mode, "matrix")) {
      r <- number(input$corr_all)
      validate(need(is.finite(r) && r > -1 && r < 1, "Enter a correlation between -1 and 1."))
      return(r)
    }
    upper <- unlist(lapply(seq_len(k - 1), function(i) vapply((i + 1):k, function(j) number(corr_value(i, j)), numeric(1))))
    validate(need(all(is.finite(upper)) && all(abs(upper) < 1), "Every correlation must be between -1 and 1."))
    R <- pfo_correlation_matrix(k, upper)
    dimnames(R) <- list(names, names)
    R
  })

  copula_settings <- reactive({
    if (tool$as_uploaded()) return(list(copula = "as given", df = 4))
    copula <- or_default(input$copula, "gaussian")
    df <- number(input$copula_df)
    validate(need(copula != "t" || (is.finite(df) && df > 0), "Enter the degrees of freedom of the t copula, above 0."))
    if (copula %in% c("gumbel", "survival clayton")) {
      R <- correlation()
      pairs <- if (length(R) == 1) R else R[upper.tri(R)]
      validate(need(diff(range(pairs)) < 1e-9 && pairs[1] >= 0,
                    paste("The", pfo_copula_label(copula), "copula has one strength for every pair of lines: choose one correlation for every pair, of at least 0.")))
    }
    list(copula = copula, df = if (copula == "t") df else 4)
  })

  output$dependence_stats <- renderUI({
    if (tool$as_uploaded()) {
      lines <- c(tool$upload_lines(), if (tool$cat_table$used()) stats::setNames(list(tool$cat_losses()$losses), tool$cat_name()))
      R <- portfolio_rank_correlation(lines)
      pairs <- R[upper.tri(R)]
      name <- function(at) paste(names(lines)[arrayInd(which(upper.tri(R))[at], dim(R))], collapse = " and ")
      return(div(class = "dft-stats",
                 netsimr_stat_tile("Order of the years", "As uploaded", icon_name = "link", note = "No copula is used"),
                 netsimr_stat_tile("Mean correlation", netsimr_fmt(mean(pairs), 3), icon_name = "arrows-left-right", note = if (length(pairs) > 1) "Measured from the ranks of the years" else name(1)),
                 if (length(pairs) > 1) netsimr_stat_tile("Lowest", netsimr_fmt(min(pairs), 3), icon_name = "arrow-down", note = name(which.min(pairs))),
                 if (length(pairs) > 1) netsimr_stat_tile("Highest", netsimr_fmt(max(pairs), 3), icon_name = "arrow-up", note = name(which.max(pairs)))))
    }
    names <- line_names()
    R <- correlation()
    k <- length(names)
    pairs <- if (length(R) == 1) rep(R, k * (k - 1) / 2) else R[upper.tri(R)]
    valid <- tryCatch({
      portfolio_correlation(R, names)
      TRUE
    }, error = function(e) FALSE)
    cs <- copula_settings()
    tagList(if (tool$uploading()) lapply(tool$file_dependence(), netsimr_help), div(class = "dft-stats",
        netsimr_stat_tile("Copula", if (cs$copula == "t") paste0("t, ", format(cs$df), " df") else pfo_copula_label(cs$copula), icon_name = "link"),
        netsimr_stat_tile("Mean correlation", netsimr_fmt(mean(pairs), 3), icon_name = "arrows-left-right",
                      # Kendall's tau of every copula here is 2 / pi * asin(r); Spearman's rho 6 / pi * asin(r / 2)
                      # is the Gaussian copula's only
                      note = paste0("Kendall's tau ", netsimr_fmt(mean(2 / pi * asin(pairs)), 3),
                                    if (cs$copula == "gaussian") paste0(", Spearman's rho ", netsimr_fmt(mean(6 / pi * asin(pairs / 2)), 3)))),
        netsimr_stat_tile("Tail dependence", netsimr_percent(mean(copula_tail_dependence(cs$copula, pairs, cs$df)$tail_dependence)), icon_name = "people-arrows",
                      note = "The chance that a line's extreme year is another's too, in the limit"),
        netsimr_stat_tile("Matrix", if (valid) "Valid" else "Not valid", icon_name = if (valid) "circle-check" else "triangle-exclamation",
                      accent = !valid, note = if (valid) paste(k, "lines") else "Not positive definite: change a correlation")))
  })

  list(corr_id = corr_id, loaded_corr = loaded_corr, corr_value = corr_value, correlation = correlation,
       copula_settings = copula_settings)
}

# The Capital tab of the portfolio tool: its outputs and observers. `tool` holds what the
# earlier tabs define; the tab returns what it defines, for the tabs after it.
pfo_server_capital <- function(input, output, session, tool) {
  copula_settings <- tool$copula_settings
  correlation <- tool$correlation
  line_names <- tool$line_names
  model_lines <- tool$model_lines
  number <- tool$number
  upload_lines <- tool$upload_lines
  uploading <- tool$uploading

  # what a run needs, from the three tabs
  run_spec <- reactive({
    names <- line_names()
    level <- suppressWarnings(as.numeric(or_default(input$level, "0.995")))
    lines <- if (uploading()) upload_lines() else lapply(model_lines(), function(l) l[c("frequency", "frequency_params", "severity",
                                                                                         "severity_params")])
    if (tool$cat_table$used()) lines <- c(lines, stats::setNames(list(tool$cat_losses()$losses), tool$cat_name()))
    n <- if (uploading()) length(lines[[1]]) else number(input$n_sims)
    validate(need(!uploading() || n >= 1000, paste0("The uploaded file has ", format(n, big.mark = ","),
                                                   " rows: the capital needs at least 1,000 simulations, one per row.")),
             need(is.finite(n) && n >= 1000 && n <= 1e6 && n == round(n), "The number of simulations must be a whole number from 1,000 to 1,000,000."))
    cs <- copula_settings()
    list(lines = lines, correlation = correlation(), copula = cs$copula, df = cs$df, n = n, level = level,
         seed = netsimr_input_seed(input$seed), source = if (uploading()) tool$upload_name() else "Frequency and severity",
         files = if (uploading()) attr(tool$upload_data(), "files"),
         described = if (uploading()) NULL else model_lines(), keys = tool$line_keys()[names],
         catastrophe = if (tool$cat_table$used()) c(list(name = tool$cat_name()), tool$cat_losses()[c("source", "layer", "gross_mean", "years", "seed")]))
  })

  result <- eventReactive(input$run, {
    spec <- run_spec()
    out <- withProgress(message = "Simulating the portfolio", value = 0.2, {
      netsimr_checked(pfo_simulate(spec))
    })
    unusable <- names(out$losses)[!vapply(out$losses, function(x) all(is.finite(x)), logical(1))]
    validate(need(length(unusable) == 0, paste0("The simulated losses of ", unusable[1], " are too large to be numbers: check its claim size parameters ",
                                                "(the meanlog of a LogNormal is the logarithm of an amount).")))
    out$table_years <- spec$catastrophe$years
    # (the settings and data of the run, for the report's sign-off)
    list(portfolio = out, spec = spec, made_with = tool$sign_off$now())
  })

  current <- reactive({
    validate(need(isTruthy(input$run), "Click Run to simulate the portfolio."))
    result()
  })

  # whether the settings changed since the run shown
  stale <- reactive({
    r <- current()
    spec <- tryCatch(run_spec(), error = function(e) NULL)
    !identical(spec[c("lines", "correlation", "copula", "df", "n", "level", "seed")],
               r$spec[c("lines", "correlation", "copula", "df", "n", "level", "seed")])
  })

  observeEvent(current(), {
    names <- names(current()$portfolio$losses)
    names <- names[names != "total"]
    # (the two lines chosen stay chosen when the portfolio is run again)
    chosen <- c(input$rank_x, input$rank_y)
    if (length(chosen) != 2 || !all(chosen %in% names)) chosen <- names[1:2]
    updateSelectInput(session, "rank_x", choices = names, selected = chosen[1])
    updateSelectInput(session, "rank_y", choices = names, selected = chosen[2])
  })

  output$capital_stats <- renderUI({
    r <- current()
    p <- r$portfolio
    s <- p$summary
    total <- s[s$line == "total", ]
    d <- p$diversification
    label <- paste0(format(100 * p$level), "%")
    tagList(
      if (stale()) netsimr_changed_note("run", "Run"),
      if (!is.null(pfo_tail_note(p))) netsimr_help(pfo_tail_note(p)),
      div(class = "dft-stats",
          netsimr_stat_tile(paste("VaR", label), netsimr_amount(total$var), icon_name = "triangle-exclamation", accent = TRUE,
                        note = paste("Of the total; mean", netsimr_amount(total$mean))),
          netsimr_stat_tile(paste("TVaR", label), netsimr_amount(total$tvar), icon_name = "chart-area", note = "The mean beyond the VaR"),
          netsimr_stat_tile("Diversification", netsimr_amount(d[["benefit"]]), icon_name = "scale-balanced",
                        note = paste0(netsimr_percent(d[["benefit_share"]]), " of the lines' VaR of ", netsimr_amount(d[["stand_alone_var"]]))),
          netsimr_stat_tile("Simulations", format(p$n, big.mark = ",", scientific = FALSE), icon_name = "hashtag",
                        note = if (p$copula == "as given") "In the order uploaded" else if (p$copula == "t") paste0("t copula, ", format(p$df), " df") else paste(pfo_copula_label(p$copula), "copula")))
    )
  })

  output$capital_table <- renderUI({
    p <- current()$portfolio
    s <- p$summary
    lines <- s[s$line != "total", ]
    total <- s[s$line == "total", ]
    row <- function(x, name = x$line) {
      list(name, netsimr_amount(x$mean), netsimr_amount(x$sd), netsimr_amount(x$var), netsimr_amount(x$tvar), netsimr_amount(x$capital),
           netsimr_percent(x$capital_share))
    }
    label <- paste0(format(100 * p$level), "%")
    netsimr_table(c("Line", "Mean", "Standard deviation", paste("VaR", label), paste("TVaR", label), "Allocated TVaR", "Share"),
              lapply(seq_len(nrow(lines)), function(i) row(lines[i, ])), row(total, "Total"), stack = TRUE,
              note = c(paste0("Each line's VaR and TVaR are its own; its allocated TVaR is its mean loss in the years when the total is at ",
                              "or beyond its VaR (co-TVaR), so they add up to the total's TVaR. It includes the line's expected loss: the ",
                              "Standard formula tab's simulated capital is the VaR less the mean. The diversification benefit is the sum ",
                              "of the lines' VaR less the total's VaR."), pfo_tail_note(p)))
  })

  output$capital_plot <- netsimr_chart(function(dark) {
    p <- current()$portfolio
    pfo_capital_chart(p$summary, p$level, dark)
  }, alt = "Each line's tail value at risk on its own and its allocated TVaR")

  output$total_plot <- netsimr_chart(function(dark) {
    p <- current()$portfolio
    total <- p$summary[p$summary$line == "total", ]
    pfo_total_chart(p$losses$total, total$var, total$tvar, dark)
  }, alt = "Distribution of the portfolio's total losses, with its mean, VaR and TVaR")

  output$rank_plot <- netsimr_chart(function(dark) {
    p <- current()$portfolio
    x <- input$rank_x
    y <- input$rank_y
    validate(need(!is.null(x) && x %in% names(p$losses) && !is.null(y) && y %in% names(p$losses), "Choose two lines."))
    pfo_rank_chart(p$losses[[x]], p$losses[[y]], x, y, dark)
  }, alt = "The ranks of two lines' simulated losses, one point per simulated year")

  # the same capital shared by each method
  allocation <- reactive({
    measure <- if (identical(input$allocation_measure, "var")) "var" else "tvar"
    pfo_allocation(current()$portfolio, measure)
  })
  output$allocation_table <- renderUI(do.call(netsimr_table, pfo_allocation_table(allocation())))

  output$return_table <- renderUI(do.call(netsimr_table, pfo_return_table(current()$portfolio)))
  output$dependence_table <- renderUI(do.call(netsimr_table, pfo_dependence_table(current()$portfolio)))

  # the lines of the run joined by each copula: of the run it was made from only
  comparison <- reactiveVal(NULL)
  observeEvent(input$compare_copulas, {
    r <- current()
    df <- number(input$copula_df)
    df <- if (identical(r$spec$copula, "t")) r$spec$df else if (is.finite(df) && df > 0) df else 4
    x <- withProgress(message = "Joining the lines with each copula", value = 0.3, {
      given <- identical(r$spec$copula, "as given")
      tryCatch(copula_comparison(r$portfolio, if (given) r$portfolio$correlation else r$spec$correlation, c(if (given) "as given", unname(pfo_copulas)), df = df, seed = r$spec$seed), error = function(e) e)
    })
    if (inherits(x, "error")) return(showNotification(paste("The copulas could not be compared:", conditionMessage(x)), type = "error", duration = 8))
    # (with the t copula's degrees of freedom, which the tables name)
    x$df <- df
    x$summary$df <- ifelse(x$summary$copula == "t", df, NA)
    comparison(list(of = r, result = x))
  })
  copulas_compared <- reactive({
    x <- comparison()
    validate(need(!is.null(x) && identical(x$of, current()), "Click Compare the copulas to join the lines of this run with each of them."))
    x$result
  })
  output$copula_table <- renderUI(do.call(netsimr_table, pfo_copula_table(copulas_compared())))

  output$download_summary <- downloadHandler(
    filename = function() "portfolio_capital.csv",
    content = function(file) {
      r <- current()
      out <- r$portfolio$summary
      out <- cbind(out, pfo_run_settings(r))
      netsimr_write_csv(out, file)
    }
  )
  output$download_losses <- downloadHandler(
    filename = function() "portfolio_losses.csv",
    content = function(file) {
      p <- current()$portfolio
      netsimr_write_csv(data.frame(simulation = seq_len(nrow(p$losses)), p$losses, check.names = FALSE), file)
    }
  )
  list(run_spec = run_spec, result = result, current = current, stale = stale, allocation = allocation, copulas_compared = copulas_compared)
}

# The Standard formula tab of the portfolio tool: its outputs and observers. `tool` holds what the
# earlier tabs define; the tab returns what it defines, for the tabs after it.
pfo_server_standard_formula <- function(input, output, session, tool) {
  current <- tool$current
  number <- tool$number

  # the inputs of each segment; by default the example's: a motor and property insurer
  sf_defaults <- data.frame(segment = 1:12, premium = c(40e6, 25e6, 0, 30e6, 10e6, rep(0, 7)),
                            reserve = c(60e6, 10e6, 0, 20e6, 15e6, rep(0, 7)))
  sf_id <- function(kind, s) paste0("sf_", kind, "_", s)
  loaded_sf <- reactiveVal(NULL)
  sf_value <- function(kind, s) {
    x <- input[[sf_id(kind, s)]]
    if (!is.null(x)) return(x)
    saved <- loaded_sf()
    if (!is.null(saved) && !is.null(saved[[kind]])) return(saved[[kind]][s])
    switch(kind, premium = sf_defaults$premium[s], reserve = sf_defaults$reserve[s], np = FALSE, div = 1)
  }

  output$sf_inputs <- renderUI({
    head <- function(x) div(class = "dft-grid-head", x)
    cells <- isolate(lapply(1:12, function(s) {
      name <- paste0(s, ". ", sii_nonlife_segments$name[s])
      tagList(
        div(class = "pfo-corr-name", name),
        netsimr_hidden_label(netsimr_amount_input(sf_id("premium", s), paste("Premium volume of", name), value = sf_value("premium", s), min = 0)),
        netsimr_hidden_label(netsimr_amount_input(sf_id("reserve", s), paste("Reserve volume of", name), value = sf_value("reserve", s), min = 0)),
        # (segments 6, 10, 11 and 12 have no geographical diversification, Annex III)
        if (s %in% c(6, 10, 11, 12)) {
          div(class = "pfo-corr-one", title = "No geographical diversification for this segment (Annex III)", "1")
        } else {
          netsimr_hidden_label(numericInput(sf_id("div", s), paste("Geographical diversification of", name), value = sf_value("div", s),
                                            min = round(1 / 18, 4), max = 1, step = 0.05, width = "100%"))
        },
        if (s %in% c(1, 4, 5)) {
          checkboxInput(sf_id("np", s), span(class = "visually-hidden", paste("Non-proportional reinsurance adjustment for", name)),
                        value = isTRUE(sf_value("np", s)))
        } else div()
      )
    }))
    tagList(
      div(class = "pfo-grid-wrap",
          div(class = "pfo-corr-grid", style = "grid-template-columns: minmax(14rem, 2fr) repeat(2, minmax(8rem, 1fr)) minmax(6rem, 0.7fr) minmax(4rem, auto); min-width: 760px;",
              head("Segment"), head("Premium volume"), head("Reserve volume"), head("Diversification"), head("NP 80%"), cells)),
      netsimr_help("Leave a segment's volumes at 0 if it is not written.")
    )
  })

  # The formula as a part of the report, the workbook and the sign-off: not while the volumes are still those the tab
  # starts with, which are an example and not the portfolio's
  sf_own <- reactive(any(vapply(1:12, function(s) !identical(as.numeric(sf_value("premium", s)), sf_defaults$premium[s]) || !identical(as.numeric(sf_value("reserve", s)), sf_defaults$reserve[s]) ||
                                  isTRUE(sf_value("np", s)) || !isTRUE(all.equal(as.numeric(sf_value("div", s)), 1)), logical(1))))
  sf_part <- reactive({
    validate(need(sf_own(), "The volumes on the Standard formula tab are still those of its example: enter the portfolio's own to have its standard formula here."))
    sf_result()
  })

  sf_result <- reactive({
    rows <- lapply(1:12, function(s) {
      data.frame(segment = s, premium = number(sf_value("premium", s)), reserve = number(sf_value("reserve", s)),
                 diversification = if (s %in% c(6, 10, 11, 12)) 1 else number(sf_value("div", s)), np = isTRUE(sf_value("np", s)))
    })
    v <- do.call(rbind, rows)
    # (a volume the tool cannot read, such as "40m" or "40.000.000", is not taken for 0)
    unread <- !is.finite(v$premium) | !is.finite(v$reserve)
    validate(need(!any(unread), paste0("Enter the volumes as numbers, such as 40,000,000, and 0 for a segment not written: ",
                                       "the tool cannot read those of segment ", paste(v$segment[unread], collapse = ", "), ".")),
             need(all(is.finite(v$diversification)), paste0("Enter the geographical diversification of segment ",
                                                             paste(v$segment[!is.finite(v$diversification)], collapse = ", "), ", from 0.0556 to 1.")),
             need(any(unread) || all(v$premium >= 0 & v$reserve >= 0), "The volumes must be at least 0."),
             need(!all(is.finite(v$diversification)) || all(v$diversification >= 1 / 18 - 1e-9 & v$diversification <= 1),
                  "The geographical diversification must be from 1/18 (0.0556) to 1."))
    used <- v[v$premium + v$reserve > 0, ]
    validate(need(nrow(used) > 0, "Enter the premium or reserve volume of at least one segment."))
    np <- used$segment[used$np]
    netsimr_checked(sii_premium_reserve_risk(used[c("segment", "premium", "reserve", "diversification")],
                                     np_adjustment = if (length(np)) np))
  })

  output$sf_stats <- renderUI({
    s <- sf_result()
    t <- s$total
    simulated <- tryCatch({
      p <- current()$portfolio
      total <- p$summary[p$summary$line == "total", ]
      list(value = total$var - total$mean, level = p$level, stale = tool$stale())
    }, error = function(e) NULL)
    div(class = "dft-stats",
        netsimr_stat_tile("Capital requirement", netsimr_amount(t[["capital"]]), icon_name = "building-columns", accent = TRUE,
                      note = paste0("3 ", intToUtf8(215), " ", netsimr_percent(t[["sd"]], 2), " ", intToUtf8(215), " ", netsimr_amount(t[["volume"]]))),
        netsimr_stat_tile("Premium risk alone", netsimr_amount(s$premium_risk), icon_name = "file-invoice-dollar"),
        netsimr_stat_tile("Reserve risk alone", netsimr_amount(s$reserve_risk), icon_name = "hourglass-half"),
        netsimr_stat_tile("Diversification", netsimr_amount(t[["diversification"]]), icon_name = "scale-balanced",
                      note = paste("Of", netsimr_amount(t[["standalone"]]), "for the segments on their own")),
        netsimr_stat_tile("Simulated capital", if (is.null(simulated)) netsimr_dash else netsimr_amount(simulated$value), icon_name = "cubes",
                      note = if (is.null(simulated)) "Run the Capital tab to compare" else
                        paste0("VaR ", format(100 * simulated$level), "% less the mean, from the Capital tab",
                               if (simulated$stale) ", run before the settings changed")),
        div(class = "w-100", netsimr_help(
          "The two measure different things. The formula is of the premium and reserve risk of the volumes above; the simulated capital is of the claims of the lines on the Portfolio tab, ",
          "with no reserve risk or expenses, less their mean.",
          if (!is.null(simulated) && abs(simulated$level - 0.995) > 1e-9) paste0(" The formula is meant as a 99.5% VaR, and the simulated capital is at ", format(100 * simulated$level), "%: choose 99.5% there to compare."))))
  })

  output$sf_table <- renderUI({
    s <- sf_result()
    b <- s$by_segment
    rows <- lapply(seq_len(nrow(b)), function(i) {
      list(paste0(b$segment[i], ". ", b$name[i]), netsimr_amount(b$premium[i], scale = b$premium), netsimr_amount(b$reserve[i], scale = b$reserve), netsimr_percent(b$premium_sd[i], 1),
           netsimr_percent(b$reserve_sd[i], 1), netsimr_percent(b$sd[i], 2), netsimr_amount(b$capital[i], scale = b$capital))
    })
    t <- s$total
    netsimr_table(c("Segment", "Premium volume", "Reserve volume", "Premium SD", "Reserve SD", "Combined SD", "Capital alone"), rows,
              list("Total", netsimr_amount(sum(b$premium)), netsimr_amount(sum(b$reserve)), "", "", netsimr_percent(t[["sd"]], 2),
                   netsimr_amount(t[["capital"]])),
              note = paste("Capital alone: three times the segment's combined standard deviation times its volume. The total",
                           "joins the segments with the correlations of Annex IV."))
  })

  output$sf_plot <- netsimr_chart(function(dark) {
    s <- sf_result()
    b <- s$by_segment
    labels <- c(paste0(b$segment, ". ", netsimr_short_label(b$name, 22)), "Total")
    netsimr_category_chart(labels, bars = list(name = "Capital", values = c(b$capital, s$total[["capital"]]),
                                           colour = pfo_chart_colours(dark)$accent_soft),
                       lines = list(list(name = "Sum of the segments", values = c(rep(NA, nrow(b)), s$total[["standalone"]]),
                                         colour = netsimr_palette[1])),
                       x_title = "Segment", y_title = "Capital", dark = dark)
  }, alt = "The standard formula's capital of each segment on its own and of the total")

  output$download_sf <- downloadHandler(
    filename = function() "standard_formula.csv",
    content = function(file) {
      netsimr_write_csv(pfo_sf_download(sf_result()), file)
    }
  )

  # every table of the tool in one workbook, and the report: the capital and, when its volumes
  # can be read, the standard formula, with the settings of the run
  output$download_excel <- downloadHandler(
    filename = function() "portfolio_capital.xlsx",
    content = function(file) {
      r <- current()
      p <- r$portfolio
      summary <- cbind(p$summary, pfo_run_settings(r))
      R <- p$correlation
      # (volumes that cannot be read are said to be, as in the report)
      sf <- netsimr_report_part(sf_part())
      no_sf <- inherits(sf, "error")
      netsimr_write_excel(list(
        Summary = summary,
        Lines = pfo_line_rows(r$spec, setdiff(p$summary$line, "total")),
        Diversification = data.frame(measure = names(p$diversification), value = unname(p$diversification)),
        `Allocation methods` = local({
          a <- tool$allocation()
          cbind(a$amounts, measure = if (a$measure == "tvar") "TVaR" else "VaR", level = a$level)
        }),
        `Return on capital` = pfo_return_download(tool$return_part()),
        `Return by method` = tool$return_part()$returns,
        `Return periods` = pfo_return_periods(p),
        Correlation = data.frame(line = rownames(R), R, check.names = FALSE),
        Dependence = p$dependence,
        `Copulas compared` = quiet(tool$copulas_compared()$summary),
        `Allocation by copula` = quiet(tool$copulas_compared()$allocation),
        `Standard formula` = if (no_sf) data.frame(`Not in this workbook` = trimws(conditionMessage(sf)), check.names = FALSE) else pfo_sf_download(sf),
        `Standard formula total` = if (!no_sf) pfo_sf_totals(sf),
        `Simulated losses` = data.frame(simulation = seq_len(nrow(p$losses)), p$losses, check.names = FALSE)
      ), file)
    }
  )
  output$download_report <- downloadHandler(
    filename = function() "portfolio_report.html",
    content = function(file) {
      r <- current()
      # (the report is of the run, with the standard formula, the premiums and the measure of the allocation as they are now)
      with <- r$made_with
      current_values <- tool$sign_off$now()$settings
      now <- "^sf_|^roc_|^allocation_measure$"
      with$settings <- c(with$settings[!grepl(now, names(with$settings))], current_values[grepl(now, names(current_values))])
      write_portfolio_report(file, r$portfolio, r$spec, sf = netsimr_report_part(sf_part()), sign_off = tool$sign_off$report(with),
                             copulas = quiet(tool$copulas_compared()), allocation = quiet(tool$allocation()), returns = tool$return_part())
    }
  )

  list(sf_defaults = sf_defaults, sf_id = sf_id, loaded_sf = loaded_sf, sf_value = sf_value,
       sf_result = sf_result, sf_part = sf_part)
}

# The Settings file tab of the portfolio tool: its outputs and observers. `tool` holds what the
# earlier tabs define; the tab returns what it defines, for the tabs after it.
pfo_server_settings <- function(input, output, session, tool) {
  corr_id <- tool$corr_id
  corr_value <- tool$corr_value
  line_id <- tool$line_id
  line_value <- tool$line_value
  loaded <- tool$loaded
  loaded_corr <- tool$loaded_corr
  loaded_lines <- tool$loaded_lines
  loaded_sf <- tool$loaded_sf
  n_lines <- tool$n_lines
  number <- tool$number
  sf_id <- tool$sf_id
  sf_value <- tool$sf_value
  shown_distribution <- tool$shown_distribution
  upload_data <- tool$upload_data
  sign_off <- tool$sign_off

  # what the settings file keeps
  settings_values <- function() {
    values <- collect_setting_values(input, pfo_settings_inputs)
    k <- n_lines()
    for (field in names(pfo_default_lines)) {
      values[[paste0("line_", field)]] <- if (field %in% c("name", "frequency", "severity")) {
        vapply(seq_len(k), function(i) as.character(line_value(i, field)), character(1))
      } else {
        vapply(seq_len(k), function(i) number(line_value(i, field)), numeric(1))
      }
    }
    # (a line without a name or with a blank parameter does not lose the correlations)
    k <- tryCatch(tool$line_count(), error = function(e) 0)
    if (k >= 2) {
      values$corr_matrix <- unlist(lapply(seq_len(k - 1), function(i) vapply((i + 1):k, function(j) number(corr_value(i, j)), numeric(1))))
    }
    if (length(input$upload_columns) > 0) values$upload_columns <- input$upload_columns
    # (a loaded file's columns and their correlations, while their losses are not uploaded again)
    saved <- loaded_corr()
    if (is.null(input$upload_file) && isTRUE(tool$uploading()) && length(loaded$columns) > 0) {
      values$upload_columns <- loaded$columns
      if (!is.null(saved$columns) && saved$cat == tool$cat_table$used()) values$corr_matrix <- saved$matrix[lower.tri(saved$matrix)]
    }
    values$cat_years <- NULL
    values <- c(values, tool$return_settings())
    # the standard formula's volumes of the 12 segments
    values$sf_premium <- vapply(1:12, function(s) number(sf_value("premium", s)), numeric(1))
    values$sf_reserve <- vapply(1:12, function(s) number(sf_value("reserve", s)), numeric(1))
    values$sf_div <- vapply(1:12, function(s) number(sf_value("div", s)), numeric(1))
    values$sf_np <- vapply(1:12, function(s) isTRUE(sf_value("np", s)), logical(1))
    values
  }
  sign_off$setup(
    pfo_settings_tool, pfo_settings_version, "portfolio_settings.txt", settings_values,
    # (a work without a catastrophe line is the work it was before the tool had one)
    compared = function(values) {
      # (nor does the measure of the methods of allocation count while it is the TVaR they start with)
      values <- settings_without_part(values, "allocation_", !identical(or_default(values$allocation_measure, "tvar"), "tvar"))
      # (nor does the return on capital without a premium)
      values <- settings_without_part(values, "roc_", any(is.finite(suppressWarnings(as.numeric(values$roc_premium)))))
      # (nor the order of the uploaded years while a copula gives it, as it did before there was a choice)
      values <- settings_without_part(values, "upload_order", identical(values$line_source, "upload") && identical(values$upload_order, "file"))
      settings_without_part(values, "cat_", !identical(or_default(values$cat_source, "none"), "none"))
    },
    files = function() c(if (identical(input$line_source, "upload")) pfo_sign_files(input$upload_file),
                         if (identical(input$cat_source, "upload")) list(cat_file = input$cat_file)),
    results = function() {
      r <- if (!isTRUE(quiet(tool$stale()))) quiet(tool$current()$portfolio)
      total <- r$summary[r$summary$line == "total", ]
      at <- paste0(format(100 * or_default(r$level, 0)), "%")
      c(if (!is.null(r)) c(list(`Mean total loss` = total$mean), stats::setNames(list(total$var, total$tvar), paste(c("VaR", "TVaR"), at)),
                           list(Diversification = r$diversification[["benefit"]], `Return on capital %` = pfo_return_total(tool$return_part()))),
        list(`Standard formula capital` = quiet(tool$sf_part()$total[["capital"]])))
    },
    page = portfolio_tool_UI, items = c(line_ = "line_name", roc_ = "roc_lines"),
    labels = list(line_name = "Lines", line_frequency = "Claim count distribution", line_severity = "Claim size distribution",
                  line_f1 = "Claim count, first parameter", line_f2 = "Claim count, second parameter", line_s1 = "Claim size, first parameter",
                  line_s2 = "Claim size, second parameter", corr_matrix = "Correlation of pair", upload_columns = "Columns of the lines",
                  roc_lines = "Lines of the return on capital", roc_premium = "Premium", roc_expenses = "Expenses, % of premium",
                  sf_premium = "Standard formula premium, segment", sf_reserve = "Standard formula reserve, segment",
                  sf_div = "Geographical diversification, segment", sf_np = "Non-proportional factor, segment")
  )
  output$save_settings <- downloadHandler(filename = function() "portfolio_settings.txt", content = function(file) sign_off$save(file))

  observeEvent(input$load_settings, {
    v <- load_settings_values(input$load_settings$datapath, pfo_settings_tool, pfo_settings_version, input$load_settings$name)
    if (is.null(v)) return()
    sign_off$load(v)
    # (a file saved before the tool had a catastrophe line has none)
    v$cat_source <- or_default(v$cat_source, "none")
    v$upload_order <- or_default(v$upload_order, "copula")
    loaded$cat_columns <- v[intersect(names(v), names(cat_settings_inputs)[cat_settings_inputs == "column"])]
    # the choices of the radio buttons and selects, as the page offers them
    choices <- tool_input_choices("portfolio", portfolio_tool_UI)
    usable <- function(id) setting_usable(v[[id]], pfo_settings_inputs[[id]], choices[[id]])
    # the lines: the distributions first, so their parameters are not reset to the defaults
    labels <- v$line_name
    if (is.character(labels) && length(labels) >= 1 && length(labels) <= pfo_max_lines) {
      k <- length(labels)
      take <- function(x, numeric = TRUE) {
        if (length(x) != k) return(rep(NA, k))
        if (numeric) suppressWarnings(as.numeric(x)) else as.character(x)
      }
      lines <- data.frame(name = labels, frequency = take(v$line_frequency, FALSE), f1 = take(v$line_f1), f2 = take(v$line_f2),
                          severity = take(v$line_severity, FALSE), s1 = take(v$line_s1), s2 = take(v$line_s2),
                          stringsAsFactors = FALSE)
      lines$frequency[!lines$frequency %in% names(pfo_frequencies)] <- NA
      lines$severity[!lines$severity %in% names(pfo_severities)] <- NA
      given <- expand.grid(field = names(lines), i = seq_len(k), stringsAsFactors = FALSE)
      missing <- is.na(mapply(function(field, i) lines[[field]][i], given$field, given$i))
      # (a parameter of the line's distribution that the file has as blank is blank again: the tool's own
      # value for it would give losses that nobody entered)
      blank <- missing & mapply(function(field, i) {
        d <- if (startsWith(field, "f")) pfo_frequencies[[lines$frequency[i]]] else pfo_severities[[lines$severity[i]]]
        field %in% c("f1", "f2", "s1", "s2") && length(v[[paste0("line_", field)]]) == k && length(d$params) >= as.numeric(substr(field, 2, 2))
      }, given$field, given$i)
      attr(lines, "blank") <- line_id(given$field, given$i)[blank]
      loaded_lines(lines)
      tool$drawn$replace(line_id(given$field, given$i)[!missing | blank])
      for (i in seq_len(k)) {
        for (field in c("frequency", "severity")) {
          if (!is.na(lines[[field]][i])) {
            assign(paste(field, i), lines[[field]][i], envir = shown_distribution)
            updateSelectInput(session, line_id(field, i), selected = lines[[field]][i])
            # the labels of its parameters (the observer that sets them on a change of the
            # distribution leaves alone a line whose distribution is remembered as the file's)
            d <- if (field == "frequency") pfo_frequencies[[lines[[field]][i]]] else pfo_severities[[lines[[field]][i]]]
            params <- if (field == "frequency") c("f1", "f2") else c("s1", "s2")
            updateNumericInput(session, line_id(params[1], i), label = d$params[1])
            if (length(d$params) > 1) updateNumericInput(session, line_id(params[2], i), label = d$params[2])
          }
        }
        updateTextInput(session, line_id("name", i), value = lines$name[i])
        for (field in c("f1", "f2", "s1", "s2")) {
          if (!is.na(lines[[field]][i]) || line_id(field, i) %in% attr(lines, "blank")) updateNumericInput(session, line_id(field, i), value = lines[[field]][i])
        }
      }
      updateNumericInput(session, "n_lines", value = k)
    }
    for (id in names(pfo_settings_inputs)) {
      if (usable(id) && id != "n_lines") update_setting_input(session, id, pfo_settings_inputs[[id]], v[[id]])
    }
    tool$load_return(v)
    upper <- suppressWarnings(as.numeric(v$corr_matrix))
    k <- (1 + sqrt(1 + 8 * length(upper))) / 2
    # (a box left blank is blank again: it does not lose the others)
    if (length(upper) > 0 && !all(is.na(upper)) && k == round(k)) {
      R <- pfo_correlation_matrix(k, upper)
      cat <- !identical(v$cat_source, "none")
      columns <- if (identical(v$line_source, "upload") && length(v$upload_columns) == k - cat) v$upload_columns
      loaded_corr(list(matrix = R, cat = cat, columns = columns))
      for (i in seq_len(k - 1)) for (j in (i + 1):k) {
        id <- corr_id(i, j, cat && j == k, columns)
        tool$drawn$replace(id)
        updateNumericInput(session, id, value = R[i, j])
      }
    }
    if (is.character(v$upload_columns)) {
      loaded$columns <- v$upload_columns
      if (!is.null(input$upload_file)) {
        df <- tryCatch(upload_data(), error = function(e) NULL)
        # (another file than the settings': its columns wait for their own)
        if (!is.null(df) && all(v$upload_columns %in% names(df))) {
          updateSelectizeInput(session, "upload_columns", selected = v$upload_columns)
          loaded$columns <- NULL
        }
      }
    }
    take12 <- function(x, logical = FALSE) {
      if (length(x) != 12) return(NULL)
      if (logical) as.logical(x) %in% TRUE else suppressWarnings(as.numeric(x))
    }
    sf <- list(premium = take12(v$sf_premium), reserve = take12(v$sf_reserve), div = take12(v$sf_div),
               np = take12(v$sf_np, logical = TRUE))
    sf <- sf[!vapply(sf, is.null, logical(1))]
    if (length(sf) > 0) {
      loaded_sf(sf)
      for (s in 1:12) {
        for (kind in intersect(c("premium", "reserve", "div"), names(sf))) updateNumericInput(session, sf_id(kind, s), value = sf[[kind]][s])
        if (!is.null(sf$np) && s %in% c(1, 4, 5)) updateCheckboxInput(session, sf_id("np", s), value = sf$np[s])
      }
    }
    showNotification(paste0("Loaded the settings of ", input$load_settings$name,
                            if (identical(v$line_source, "upload") && !is.null(loaded$columns)) ". Upload the losses to apply their columns." else ".",
                            if (identical(v$cat_source, "upload")) " Upload the catastrophe table again."),
                     type = "message", duration = 6)
  })

  # the summary tiles are hidden while empty, and shiny does not render hidden outputs,
  # so they must render even when hidden or they would never appear
  for (id in c("lines_stats", "dependence_stats", "capital_stats", "sf_stats")) {
    outputOptions(output, id, suspendWhenHidden = FALSE)
  }

  list()
}
