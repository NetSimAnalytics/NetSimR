#' Server function for the Distribution Fitting tool application
#'
#' @description Reads the uploaded file, fits the frequency, severity, sliced
#'   and piecewise Pareto models the user asks for and renders their tables and
#'   charts; paired with \code{distribution_fitting_tool_UI} by
#'   \code{\link{run_shiny_distribution_fitting_tool}}.
#' @param input Input for the server function.
#' @param output Output for the server function.
#' @param session Session for the server function.
#' @return Called by shiny for its side effects, the outputs and observers of a
#'   session; the value is not used.
#' @keywords internal
#' @import shiny

distribution_fitting_tool_Server <- function(input, output, session) {


  # reports a failed fit to the user (instead of the console) and returns NULL,
  # so that the dependent outputs show a dash rather than an error
  failed_fit <- function(what, e) {
    showNotification(paste0(what, " failed: ", conditionMessage(e)), type = "error", duration = 10)
    NULL
  }

  # whether the tool has data: an example, or an uploaded file
  using_example <- reactive(identical(input$data_source, "example"))
  has_data <- function() using_example() || isTruthy(input$file1)

  # the data an analysis was run on: the report and the Export tab leave out (and say so) an
  # analysis run on data that has since been replaced, whose fits the new data did not give
  data_key <- function() {
    list(using_example(), input$example, input$file1$datapath, input$data_includes_header, input$sep, input$dec, input$quote)
  }
  # the policy limits chosen on the Severity tab, which the tabs of the Pareto tails take when they run
  limits_key <- function() {
    source <- or_default(input$sev_limit_source, "none")
    list(source, switch(source, value = input$sev_limit, column = input$sev_limit_col))
  }
  # the columns and options an analysis takes when it runs, and nothing until then
  choices_key <- function(button) {
    ids <- switch(button,
      execute_freq_analysis = c("counts_var", "counts_weighted_var", if (isTRUE(input$counts_weighted_var)) "counts_weights_var"),
      execute_sev_analysis = c("severity_var", "sev_threshold"),
      execute_sliced_sev_analysis = "sliced_sev_var", execute_piecewise_sev_analysis = "piecewise_pareto_var",
      execute_exposure_analysis = c("ec_loss_var", "ec_si_var", "ec_deductible_var", "ec_limit_var", "ec_boot"))
    # (a box not drawn yet is an empty one)
    lapply(stats::setNames(nm = ids), function(id) if (is.null(input[[id]]) || is.na(input[[id]][1])) "" else input[[id]])
  }
  run_keys <- reactiveValues()
  run_choices <- reactiveValues()
  run_limits <- reactiveValues()
  for (button in c("execute_freq_analysis", "execute_sev_analysis", "execute_sliced_sev_analysis",
                   "execute_piecewise_sev_analysis", "execute_exposure_analysis")) local({
    id <- button
    observeEvent(input[[id]], {
      run_keys[[id]] <- data_key()
      run_choices[[id]] <- choices_key(id)
      if (id %in% c("execute_sev_analysis", "execute_sliced_sev_analysis", "execute_piecewise_sev_analysis")) run_limits[[id]] <- limits_key()
    }, priority = 10)
  })
  # what has changed since an analysis was run, in words; NULL when it is as it was. Its figures are then not those of the page's
  # choices, which the report and the settings file in it give
  changed_since <- function(button) {
    if (!identical(run_keys[[button]], data_key())) return("The data has changed")
    limits <- run_limits[[button]]
    if (!is.null(limits) && !identical(limits, limits_key())) return("The policy limits on the Severity tab have changed")
    if (!identical(run_choices[[button]], choices_key(button))) "The columns or options have changed"
  }
  current_run <- function(button) isTruthy(input[[button]]) && is.null(changed_since(button))

  # message shown in place of an output until its analysis has run, and again once the data has changed
  # (or the policy limits it took)
  need_run <- function(button, what) {
    # (one at a time: validate() shows every message that fails)
    validate(need(has_data(), "Upload a data file on the Data tab first, or choose an example."))
    validate(need(isTruthy(input[[button]]), paste0("Choose the ", what, " column and click Run analysis.")))
    validate(need(current_run(button), paste(changed_since(button), "since the analysis was run: run it again.")))
  }

  # the claim sizes of a column: positive numbers only, with the number of rows left out
  claim_sizes <- function(column) {
    df <- data()
    validate(need(!is.null(column) && column %in% names(df), "Choose the claim size column."))
    values <- netsimr_as_numeric(df[[column]], or_default(input$dec, "."))
    keep <- is.finite(values) & values > 0
    claims <- values[keep]
    # one message at a time: with no sizes at all, "all the same" would not be true
    validate(need(any(is.finite(values)), paste0("The column ", column, " has no numbers: choose a numeric column (or check the ",
                                                 "separator, the decimal mark and any currency symbols).")))
    validate(need(length(claims) >= 2, "The column needs at least two positive claim sizes."))
    validate(need(length(unique(claims)) >= 2, "All the claim sizes are the same, so no distribution can be fitted."))
    list(claims = claims, dropped = sum(!keep), rows = keep, column = column)
  }

  rows_left_out_note <- function(dropped) {
    if (dropped > 0) paste(format(dropped, big.mark = ",", scientific = FALSE), if (dropped == 1) "row left out" else "rows left out")
  }

  # the charts of the analyses, each drawn for a theme (netsimr_chart()): on the page once its
  # analysis has run, and in the report
  chart_set <- netsimr_chart_set(output)
  charts <- chart_set$charts
  add_chart <- function(id, button, what, draw, alt) {
    chart_set$add(id, draw, alt, page_draw = function(dark) {
      if (!is.null(button)) need_run(button, what)
      draw(dark)
    })
  }

  # the fitted cdfs of claim size models that have one, named, with the colour of each model
  model_cdfs <- function(models) {
    has_cdf <- !vapply(models, function(m) is.null(m$cdf), logical(1))
    list(cdfs = stats::setNames(lapply(models[has_cdf], function(m) m$cdf), vapply(models[has_cdf], function(m) m$name, "")),
         colours = netsimr_palette[which(has_cdf)])
  }

  # who prepared and reviewed the work (R/sign_off.R), of the settings and files the last tab gives it
  sign_off <- netsimr_sign_off_server(input, output, session)

  # the tabs, each a function of its own (below), in the order of what they use of each other
  tool <- list(using_example = using_example, has_data = has_data, failed_fit = failed_fit, current_run = current_run,
               changed_since = changed_since, need_run = need_run, claim_sizes = claim_sizes,
               rows_left_out_note = rows_left_out_note, charts = charts, add_chart = add_chart,
               model_cdfs = model_cdfs, sign_off = sign_off)
  tool <- c(tool, dft_server_data(input, output, session, tool))
  tool <- c(tool, dft_server_frequency(input, output, session, tool))
  tool <- c(tool, dft_server_severity(input, output, session, tool))
  tool <- c(tool, dft_server_severity_results(input, output, session, tool))
  tool <- c(tool, dft_server_sliced(input, output, session, tool))
  tool <- c(tool, dft_server_piecewise(input, output, session, tool))
  tool <- c(tool, dft_server_exposure(input, output, session, tool))
  tool <- c(tool, dft_server_export(input, output, session, tool))
  tool <- c(tool, dft_server_limits(input, output, session, tool))
  tool <- c(tool, dft_server_settings(input, output, session, tool))
  tool <- c(tool, dft_server_report(input, output, session, tool))
  # every reactive of the tabs under its own name here too, where tests of the server find it
  list2env(tool, environment())
  invisible(NULL)
}

# The Data input tab of the distribution fitting tool: its outputs and observers. `tool` holds what the
# earlier tabs define; the tab returns what it defines, for the tabs after it.
dft_server_data <- function(input, output, session, tool) {
  has_data <- tool$has_data
  using_example <- tool$using_example

  # the name of the data: the example's, or the uploaded file's
  data_name <- reactive({
    if (using_example()) names(dft_examples)[match(or_default(input$example, "motor"), dft_examples)] else input$file1$name
  })

  data <- reactive({
    if (using_example()) {
      return(switch(or_default(input$example, "motor"), liability = NetSimR::liability_claims,
                    property = NetSimR::xl_property_losses, NetSimR::motor_policies))
    }
    netsimr_read_upload(input, input$file1, list(header = "data_includes_header", sep = "sep", dec = "dec", quote = "quote"),
                        "Upload a data file to see a preview here, or choose an example.")
  })

  numeric_columns <- reactive(netsimr_numeric_columns(data(), or_default(input$dec, ".")))

  # the columns of the last read (names and which are numeric), the guess made for each
  # select and the column each select was given
  column_choices <- reactiveVal(list(layout = NULL, guesses = list(), selected = list()))

  # what a loaded settings file holds for later: its columns, until data that has them is
  # read, and its slicing points and thresholds, until their analysis runs (the tool sets
  # the columns when data is read, and the points and thresholds when an analysis runs)
  pending <- new.env()
  pending$columns <- list()
  pending$slicing <- NULL
  pending$thresholds <- NULL

  # offer the columns of the file in every analysis tab, guessing from the column names, then
  # from the values. A column the user chose is kept while the file still has it; a guess is
  # made again when the columns or their types change (a file first read with the wrong
  # separator or decimal mark gives other columns, or other numeric columns, once corrected)
  observeEvent(data(), {
    df <- data()
    columns <- names(df)
    numbers <- numeric_columns()
    # (a loss year, a claim number and a policy's reference are neither numbers nor sizes of claims)
    label <- "(^|[^a-z])(year|date|month|id|ref|reference|code)([^a-z]|$)|(year|date|id|ref)$|(claim|loss|policy|risk)s?[^a-z]*(no|num|number)$"
    figures <- numbers[!grepl(label, numbers, ignore.case = TRUE) | grepl("paid$|number_of", numbers, ignore.case = TRUE)]
    by_name <- function(pattern) {
      matched <- figures[grepl(pattern, figures, ignore.case = TRUE)]
      if (length(matched) > 0) matched[1] else NULL
    }
    means <- vapply(numbers, function(column) mean(netsimr_as_numeric(df[[column]], or_default(input$dec, ".")), na.rm = TRUE), numeric(1))
    first <- if (length(numbers) > 0) numbers[1] else columns[1]
    counts_default <- or_default(by_name("count|freq|number|claims?_n|n_claims"), first)
    severity_default <- or_default(by_name("amount|sever|size|loss|cost|paid|incurred|value"),
                                   if (length(figures) > 0) figures[which.max(means[figures])] else first)
    # weights count rows, so they are whole numbers: a fractional exposure column is not guessed
    whole <- numbers[vapply(numbers, function(column) {
      v <- netsimr_as_numeric(df[[column]], or_default(input$dec, "."))
      v <- v[is.finite(v)]
      length(v) > 0 && all(v == round(v))
    }, logical(1))]
    whole_by_name <- function(pattern) {
      matched <- whole[grepl(pattern, whole, ignore.case = TRUE)]
      if (length(matched) > 0) matched[1] else NULL
    }
    weights_default <- or_default(whole_by_name("weight|exposure"), or_default(setdiff(whole, counts_default)[1],
                                                                             setdiff(c(numbers, first), counts_default)[1]))
    defaults <- list(counts_var = counts_default, counts_weights_var = weights_default, severity_var = severity_default,
                     sliced_sev_var = severity_default, piecewise_pareto_var = severity_default)
    previous <- column_choices()
    layout <- list(columns = columns, numbers = numbers)
    changed <- !identical(layout, previous$layout)
    guesses <- previous$guesses
    selected <- list()
    for (id in names(defaults)) {
      current <- input[[id]]
      loaded <- pending$columns[[id]]
      # still the guess (the user has not chosen another column), made from other columns
      stale_guess <- changed && identical(current, guesses[[id]])
      if (!is.null(loaded) && loaded %in% columns) {
        # the column of a loaded settings file, now that the data has it
        selected[[id]] <- loaded
        pending$columns[[id]] <- NULL
      } else if (is.null(current) || !(current %in% columns) || stale_guess) {
        selected[[id]] <- defaults[[id]]
        guesses[[id]] <- defaults[[id]]
      } else {
        selected[[id]] <- current
      }
      updateSelectizeInput(session, id, choices = columns, selected = selected[[id]])
    }
    # the policy limit column: the one chosen while the file has it, else one named like a limit. Without
    # one none is chosen, and the limits are switched off (the example of the Welcome tab switches them on):
    # any other column, such as a claim number, would be taken for limits
    limit <- input$sev_limit_col
    loaded <- pending$columns$sev_limit_col
    if (!is.null(loaded) && loaded %in% columns) {
      limit <- loaded
      pending$columns$sev_limit_col <- NULL
    } else if (is.null(limit) || !(limit %in% columns)) {
      # (a column of limits before one of sums insured, wherever it stands in the file)
      limit <- or_default(or_default(by_name("limit"), by_name("cap|maximum|max_|sum_insured")), "")
      # (the column of a loaded settings file is still waited for)
      if (!nzchar(limit) && is.null(loaded) && identical(input$sev_limit_source, "column")) {
        updateRadioButtons(session, "sev_limit_source", selected = "none")
        showNotification("No column of the data is named like a policy limit, so the Severity tab's policy limits are set to None.",
                         type = "warning", duration = 10)
      }
    }
    updateSelectizeInput(session, "sev_limit_col", choices = c("Choose a column" = "", columns), selected = limit)
    # the exposure curve tab: the loss, and the optional sum insured, deductible and limit
    # columns, each the one chosen while the file has it, else one named like it (a guess is made again, as those above are)
    optional <- list(ec_loss_var = list(pattern = "loss|amount|paid|incurred|damage", default = severity_default),
                     ec_si_var = list(pattern = "sum_?insured|insured|tsi|mpl|pml|^si$|value", default = "none"),
                     ec_deductible_var = list(pattern = "deductible|excess|retention|threshold", default = "none"),
                     ec_limit_var = list(pattern = "limit", default = "none"))
    for (id in names(optional)) {
      current <- input[[id]]
      loaded <- pending$columns[[id]]
      choices <- if (id == "ec_loss_var") columns else c("None" = "none", columns)
      chosen <- if (!is.null(loaded) && loaded %in% choices) {
        pending$columns[[id]] <- NULL
        loaded
      } else if (!is.null(current) && current %in% choices && !(changed && current %in% c(guesses[[id]], if (id != "ec_loss_var") "none"))) {
        current
      } else {
        guesses[[id]] <- or_default(by_name(optional[[id]]$pattern), optional[[id]]$default)
        guesses[[id]]
      }
      updateSelectizeInput(session, id, choices = choices, selected = chosen)
    }
    column_choices(list(layout = layout, guesses = guesses, selected = selected))
  })

  # the preview shows the first rows; the analyses use every row
  preview_rows <- 100

  output$data_overview <- renderUI({
    req(has_data())
    df <- data()
    truncated <- nrow(df) > preview_rows
    # a file without a header read with one: its first row became the column names
    numeric_names <- isTRUE(input$data_includes_header) && !anyNA(netsimr_as_numeric(names(df), or_default(input$dec, ".")))
    columns_note <- if (numeric_names) {
      "The column names look like numbers: is the first row a header?"
    } else if (ncol(df) == 1) {
      "Only one column: check the separator"
    } else {
      # a column named as amounts or counts that is not numbers: the separator, the decimal mark
      # or a symbol in its values may be wrong
      named <- names(df)[grepl("amount|sever|size|loss|cost|paid|incurred|count|claims", names(df), ignore.case = TRUE)]
      text <- setdiff(named, numeric_columns())
      if (length(text)) {
        paste0(length(numeric_columns()), " numeric; ", paste(text, collapse = ", "), " is not: check the separator, the ",
               "decimal mark and the symbols in it")
      } else {
        paste(length(numeric_columns()), "numeric")
      }
    }
    div(
      class = "dft-stats",
      netsimr_stat_tile(if (using_example()) "Example" else "File", div(class = "dft-file-name", data_name()), icon_name = "file-lines"),
      netsimr_stat_tile("Rows", format(nrow(df), big.mark = ",", scientific = FALSE), icon_name = "bars",
                    note = if (truncated) paste("The preview shows the first", format(preview_rows, big.mark = ",", scientific = FALSE))),
      netsimr_stat_tile("Columns", format(ncol(df), big.mark = ",", scientific = FALSE), icon_name = "table-columns", note = columns_note)
    )
  })

  output$data_table <- renderUI(netsimr_data_preview(data(), preview_rows))

  # a file uploaded is the data, also after an example
  observeEvent(input$file1, updateRadioButtons(session, "data_source", selected = "upload"))

  # the example: the liability claims, fitted with their policy limits on the Severity tab
  observeEvent(input$try_example, {
    updateRadioButtons(session, "data_source", selected = "example")
    updateSelectInput(session, "example", selected = "liability")
    updateRadioButtons(session, "sev_limit_source", selected = "column")
    updateNumericInput(session, "sev_threshold", value = NA)
    bslib::nav_select("dft_navbar", "severity", session = session)
    showNotification(paste("The example liability claims are loaded, with their policy limits: click Run analysis to fit them.",
                           "The motor policies example, on the Data tab, has claim counts for the Frequency tab."),
                     type = "message", duration = 10)
  })

  list(data_name = data_name, data = data,
       numeric_columns = numeric_columns, column_choices = column_choices, pending = pending,
       preview_rows = preview_rows)
}

# The Frequency analysis tab of the distribution fitting tool: its outputs and observers. `tool` holds what the
# earlier tabs define; the tab returns what it defines, for the tabs after it.
dft_server_frequency <- function(input, output, session, tool) {
  add_chart <- tool$add_chart
  current_run <- tool$current_run
  data <- tool$data
  failed_fit <- tool$failed_fit
  need_run <- tool$need_run
  rows_left_out_note <- tool$rows_left_out_note

  # counts and weights are cleaned together, so that each count keeps the weight of its own row
  freq_input <- eventReactive(input$execute_freq_analysis, {
    df <- data()
    validate(need(!is.null(input$counts_var) && input$counts_var %in% names(df), "Choose the claim counts column."))
    dec <- or_default(input$dec, ".")
    counts <- netsimr_as_numeric(df[[input$counts_var]], dec)
    weighted <- isTRUE(input$counts_weighted_var)
    if (weighted) {
      validate(need(!is.null(input$counts_weights_var) && input$counts_weights_var %in% names(df), "Choose the weights column."))
      weights <- netsimr_as_numeric(df[[input$counts_weights_var]], dec)
    } else {
      weights <- rep(1, length(counts))
    }
    keep <- is.finite(counts) & counts >= 0 & is.finite(weights) & weights > 0
    counts <- counts[keep]
    weights <- weights[keep]
    validate(need(any(is.finite(netsimr_as_numeric(df[[input$counts_var]], dec))),
                  paste0("The column ", input$counts_var, " has no numbers: choose a numeric column (or check the separator ",
                         "and the decimal mark).")))
    validate(need(length(counts) >= 2, "The column needs at least two valid claim counts."))
    validate(
      # the Poisson mean would be 0 and there is no Negative Binomial to fit
      need(any(counts > 0), "All the claim counts are zero, so no distribution can be fitted."),
      need(all(counts == round(counts)),
           "Claim counts must be whole numbers. For claim amounts, use the Severity tab."),
      need(!weighted || all(weights == round(weights)),
           paste("Weights must be whole numbers: each row counts as that many observations. An exposure (a share of a year)",
                 "is not such a weight: fit the counts without weights, or a GLM with the exposure as an offset in the GLM tool."))
    )
    list(counts = counts, weights = if (weighted) weights else NULL, weighted = weighted, dropped = sum(!keep),
         column = input$counts_var, weights_column = if (weighted) input$counts_weights_var)
  })

  counts_data <- reactive(freq_input()$counts)
  weights_data <- reactive(freq_input()$weights)

  fit_counts <- function(fit, label) {
    x <- freq_input()
    tryCatch(fit(x$counts, x$weights), error = function(e) failed_fit(label, e))
  }
  freq_po_fit <- reactive(fit_counts(fit_poisson_mle, "Poisson fit"))
  freq_nb_fit <- reactive(fit_counts(fit_nbinom_mle, "Negative Binomial fit"))
  freq_zip_fit <- reactive(fit_counts(fit_zip_mle, "Zero-inflated Poisson fit"))
  freq_zinb_fit <- reactive(fit_counts(fit_zinb_mle, "Zero-inflated Negative Binomial fit"))
  # the four fits, by the name of their model; NULL for one that failed
  freq_fits <- reactive(stats::setNames(list(freq_po_fit(), freq_nb_fit(), freq_zip_fit(), freq_zinb_fit()),
                                        unname(dft_count_model_names)))

  # the fitted cdfs for the charts, named, with the colour of each model; a model that failed is left
  # out, and so is a zero-inflated one without extra zeros, which would draw over its base distribution
  count_cdfs <- reactive({
    fits <- freq_fits()
    shown <- !vapply(fits, is.null, logical(1)) & !vapply(fits, function(f) identical(f$inflated, FALSE), logical(1))
    list(cdfs = lapply(fits[shown], dft_count_fit_cdf), colours = netsimr_palette[which(shown)])
  })

  # weighted moments; without weights they are the usual mean and sample variance
  freq_moments <- reactive({
    x <- freq_input()
    w <- if (is.null(x$weights)) rep(1, length(x$counts)) else x$weights
    total <- sum(w)
    mean <- sum(w * x$counts) / total
    list(n = total, mean = mean, variance = sum(w * (x$counts - mean)^2) / (total - 1))
  })

  fit_value <- function(fit, name) if (is.null(fit)) NA_real_ else unname(fit$estimate[[name]])
  fit_stat <- function(fit, name) if (is.null(fit)) NA_real_ else fit[[name]]

  # the suggested model follows the fits: the lowest AIC of the models that are models of their own
  # (a Negative Binomial with a size, a zero-inflated model with extra zeros), the Poisson otherwise
  freq_suggested <- function() {
    m <- freq_moments()
    fits <- freq_fits()
    aic <- vapply(fits, function(f) if (dft_count_fit_distinct(f)) f$aic else NA_real_, numeric(1))
    aic[1] <- fit_stat(fits[[1]], "aic")
    suggested <- if (any(is.finite(aic))) names(fits)[which.min(aic)] else "Poisson"
    note <- if (startsWith(suggested, "Zero-inflated")) {
      "Lowest AIC: more periods without a claim than the other models give"
    } else if (suggested == "Negative Binomial") {
      "Lowest AIC: the counts are overdispersed"
    } else if (isTRUE(m$variance > m$mean)) {
      "Too little overdispersion for the other models"
    } else {
      "The variance is not above the mean"
    }
    list(model = suggested, note = note)
  }

  output$freq_stats <- renderUI({
    req(current_run("execute_freq_analysis"))
    m <- freq_moments()
    x <- freq_input()
    suggested <- freq_suggested()
    div(
      class = "dft-stats",
      netsimr_stat_tile(if (x$weighted) "Weighted observations" else "Observations", netsimr_fmt_count(m$n),
                    note = rows_left_out_note(x$dropped), icon_name = "hashtag"),
      netsimr_stat_tile("Mean", netsimr_fmt(m$mean), icon_name = "bullseye"),
      netsimr_stat_tile("Variance", netsimr_fmt(m$variance), icon_name = "arrows-left-right",
                    note = if (m$mean > 0) paste("Variance / mean:", netsimr_fmt(m$variance / m$mean, 3))),
      netsimr_stat_tile("Suggested model", suggested$model, note = suggested$note,
                    icon_name = "lightbulb", accent = TRUE)
    )
  })

  # the tables of the fits are built as the arguments of netsimr_html_table(), for the page and the report
  freq_table <- function() {
    po <- freq_po_fit()
    nb <- freq_nb_fit()
    zip <- freq_zip_fit()
    zinb <- freq_zinb_fit()
    size <- fit_value(nb, "size")
    zinb_size <- fit_value(zinb, "size")
    blank <- dft_param_cell("", NA)
    stats <- function(fit) list(dft_fmt_aic(fit_stat(fit, "loglik")), dft_fmt_aic(fit_stat(fit, "aic")))
    rows <- list(
      c(list("Poisson", dft_param_cell("Mean", fit_value(po, "lambda")), blank, blank), stats(po)),
      # Beta = mu / size, as the simulator's Negative Binomial: mean r * Beta, variance r * Beta * (1 + Beta)
      c(list("Negative Binomial", dft_param_cell("r", size), dft_param_cell("Beta", fit_value(nb, "mu") / size), blank),
        stats(nb)),
      c(list("Zero-inflated Poisson", dft_param_cell("Mean", fit_value(zip, "lambda")),
             dft_param_cell("Extra zeros", fit_value(zip, "zero")), blank), stats(zip)),
      c(list("Zero-inflated Negative Binomial", dft_param_cell("r", zinb_size),
             dft_param_cell("Beta", fit_value(zinb, "mu") / zinb_size),
             dft_param_cell("Extra zeros", fit_value(zinb, "zero"))), stats(zinb))
    )
    aic <- vapply(list(po, nb, zip, zinb), fit_stat, numeric(1), name = "aic")
    no_extra_zeros <- c(if (identical(zip$inflated, FALSE)) "Poisson", if (identical(zinb$inflated, FALSE)) "Negative Binomial")
    list(
      header = c("Distribution", "Parameter 1", "Parameter 2", "Parameter 3", "Log-likelihood", "AIC"), rows = rows,
      best = if (any(is.finite(aic))) which.min(aic), best_label = "Lowest AIC", stack = TRUE,
      note = paste0(
        "Negative Binomial with mean r x Beta and variance r x Beta x (1 + Beta), as in the NetSimR simulator. ",
        "A zero-inflated count is zero with the probability of its extra zeros, and otherwise a count of its Poisson ",
        "or Negative Binomial.",
        if (isTRUE(nb$capped)) paste0(" The variance is not above the mean, so the Negative Binomial tends to the Poisson: ",
                                      "r is set to ", netsimr_fmt_count(dft_nbinom_max_size), "."),
        if (length(no_extra_zeros)) paste0(" The data has no more zeros than the ", paste(no_extra_zeros, collapse = " or the "),
                                           " gives, so its zero-inflated fit has no extra zeros.")
      )
    )
  }

  output$selected_freq_params <- renderUI({
    need_run("execute_freq_analysis", "claim counts")
    do.call(netsimr_html_table, freq_table())
  })

  output$freq_summary <- renderPrint({
    need_run("execute_freq_analysis", "claim counts")
    x <- freq_input()
    print(if (x$weighted) dft_weighted_summary(x$counts, x$weights) else summary(x$counts))
    if (x$weighted) cat("\nTotal weight:", netsimr_fmt_count(sum(x$weights)), "\n")
  })

  output$selected_distribution_summary <- renderPrint({
    need_run("execute_freq_analysis", "claim counts")
    fit <- switch(or_default(input$FreqDistri, "Poisson"), NegativeBinomial = freq_nb_fit(), ZIPoisson = freq_zip_fit(),
                  ZINegativeBinomial = freq_zinb_fit(), freq_po_fit())
    validate(need(!is.null(fit), "This distribution could not be fitted to the data."))
    dft_print_count_fit(fit)
  })

  # observed share of observations in each bin of counts, against the probability of each fitted model
  add_chart("count_hist", "execute_freq_analysis", "claim counts", function(in_dark) {
    x <- freq_input()
    models <- count_cdfs()
    d <- dft_count_hist_data(x$counts, x$weights, or_default(input$count_hist_bins, 20), models$cdfs)
    netsimr_category_chart(
      d$labels,
      bars = list(name = "Observed", values = d$observed, colour = "bar", border = "bar_border"),
      lines = unname(Map(function(name, y, colour) list(name = name, values = y, colour = colour), names(d$fitted), d$fitted, models$colours)),
      x_title = "Number of claims", y_title = "Share of observations", dark = in_dark, y_percent = TRUE
    )
  }, alt = "Histogram of the claim counts, with the probabilities of the fitted distributions")

  add_chart("freq_fit_plot", "execute_freq_analysis", "claim counts", function(in_dark) {
    x <- freq_input()
    models <- count_cdfs()
    d <- dft_count_cdf_data(x$counts, x$weights, models$cdfs)
    netsimr_line_chart(dft_cdf_series(d, models$colours, step = TRUE), "Number of claims", "Cumulative probability",
                   in_dark, ylim = c(0, 1.02), y_percent = TRUE)
  }, alt = "Empirical and fitted cumulative distributions of the claim counts")

  list(freq_input = freq_input, counts_data = counts_data, weights_data = weights_data,
       fit_counts = fit_counts, freq_po_fit = freq_po_fit, freq_nb_fit = freq_nb_fit,
       freq_zip_fit = freq_zip_fit, freq_zinb_fit = freq_zinb_fit, freq_fits = freq_fits,
       count_cdfs = count_cdfs, freq_moments = freq_moments, fit_value = fit_value, fit_stat = fit_stat,
       freq_suggested = freq_suggested, freq_table = freq_table)
}

# The Severity analysis tab of the distribution fitting tool: its outputs and observers. `tool` holds what the
# earlier tabs define; the tab returns what it defines, for the tabs after it.
dft_server_severity <- function(input, output, session, tool) {
  claim_sizes <- tool$claim_sizes
  data <- tool$data
  failed_fit <- tool$failed_fit

  # the policy limit of each claim of the rows kept of a column of claim sizes: one for all, a
  # column (a row without a positive limit has none), or none (Inf). `where` tells the other
  # tabs' messages where the limits are chosen
  severity_limits <- function(rows, sizes_column, where) {
    source <- or_default(input$sev_limit_source, "none")
    if (identical(source, "value")) {
      limit <- input$sev_limit
      validate(need(is.numeric(limit) && length(limit) == 1 && is.finite(limit) && limit > 0,
                    paste0("Enter the policy limit", where, ", a positive amount.")))
      return(rep(limit, sum(rows)))
    }
    if (identical(source, "column")) {
      df <- data()
      column <- input$sev_limit_col
      validate(need(!is.null(column) && column %in% names(df), paste0("Choose the policy limit column", where, ".")),
               need(!identical(column, sizes_column), paste0("Choose a policy limit column other than the claim sizes", where, ".")))
      limits <- netsimr_as_numeric(df[[column]], or_default(input$dec, "."))[rows]
      return(ifelse(is.finite(limits) & limits > 0, limits, Inf))
    }
    rep(Inf, sum(rows))
  }

  # the reporting threshold typed on this tab, 0 for none, which the notes of the tabs of the Pareto
  # tails name: their fits do not use it, so it is the one now on the page
  typed_threshold <- function() {
    d <- input$sev_threshold
    if (is_number(d) && is.finite(d) && d > 0) d else 0
  }

  # the claim sizes of a column (claim_sizes()) with this tab's policy limits, for the tabs of the
  # Pareto tails too: which claims are censored, at or above their limit (the loss was at least
  # that), and the limits in words
  limited_claims <- function(column, where = "") {
    sizes <- claim_sizes(column)
    c(sizes, list(
      censored = sizes$claims >= severity_limits(sizes$rows, column, where),
      limits = switch(or_default(input$sev_limit_source, "none"),
                      value = paste(netsimr_amount(input$sev_limit), "for every claim"),
                      column = paste("The column", input$sev_limit_col), "None")
    ))
  }

  # the claims fitted: with a reporting threshold, only those above it
  sev_input <- eventReactive(input$execute_sev_analysis, {
    sizes <- limited_claims(input$severity_var)
    censored <- sizes$censored
    d <- input$sev_threshold
    validate(netsimr_need_amount(input, "sev_threshold", "the reporting threshold"))
    if (is.null(d) || length(d) != 1 || is.na(d) || d == 0) {
      d <- 0
    } else {
      validate(need(is.finite(d) && d > 0, "The reporting threshold must be a positive amount, or empty."))
    }
    above <- sizes$claims > d
    validate(need(length(unique(sizes$claims[above & !censored])) >= 2,
                  if (d > 0) "At least two different claim sizes below their limits must lie above the reporting threshold." else
                    "At least two different claim sizes must be below their policy limits."))
    list(claims = sizes$claims[above], censored = censored[above], dropped = sizes$dropped, threshold = d, below = sum(!above),
         column = sizes$column, limits = sizes$limits)
  })
  severity_data <- reactive(sev_input()$claims)
  sev_threshold <- reactive(sev_input()$threshold)
  sev_censored <- reactive(sev_input()$censored)
  sev_has_censoring <- reactive(any(sev_censored()))
  # the empirical cdf of the claims: with censoring, the Kaplan-Meier estimate
  sev_km <- reactive(dft_kaplan_meier(severity_data(), sev_censored()))

  # maximum likelihood fits
  sev_norm_fit <- reactive({
    x <- severity_data()
    list(estimate = c(mean = mean(x), sd = sqrt(mean((x - mean(x))^2))))
  })
  sev_lnorm_fit <- reactive(dft_fit_lnorm(severity_data()))
  sev_gamma_fit <- reactive({
    tryCatch(fit_gamma_mle(severity_data()), error = function(e) failed_fit("Gamma fit", e))
  })
  sev_weibull_fit <- reactive({
    tryCatch(dft_fit_weibull(severity_data()), error = function(e) failed_fit("Weibull fit", e))
  })
  sev_pareto_xm <- reactive(min(severity_data()))
  sev_pareto_alpha <- reactive(length(severity_data()) / sum(log(severity_data() / sev_pareto_xm())))

  # the fits to claims above a reporting threshold (a fit that fails is explained under the table)
  sev_truncated_models <- reactive(dft_truncated_severity_models(severity_data(), sev_threshold(), sev_censored()))

  # the fitted models, each with its parameters, mean, cdf and log-likelihood; above a reporting
  # threshold, the mean and cdf are of the claims above it
  sev_models <- reactive({
    if (sev_threshold() > 0 || sev_has_censoring()) return(sev_truncated_models())
    x <- severity_data()
    norm <- unname(sev_norm_fit()$estimate)
    lnorm <- unname(sev_lnorm_fit()$estimate)
    gamma <- if (is.null(sev_gamma_fit())) c(NA_real_, NA_real_) else unname(sev_gamma_fit()$estimate)
    weibull <- if (is.null(sev_weibull_fit())) c(shape = NA_real_, scale = NA_real_) else sev_weibull_fit()$estimate
    xm <- sev_pareto_xm()
    alpha <- sev_pareto_alpha()
    rate <- 1 / mean(x)
    pareto_cdf <- function(q) ifelse(q < xm, 0, 1 - (xm / q)^alpha)
    # the Burr, and the generalised Pareto from zero (a fit that fails is explained under the table)
    heavy <- dft_heavy_tail_models(x)
    models <- list(
      list(name = "Normal", params = c(Mean = norm[1], `Std. dev.` = norm[2]), mean = norm[1],
           cdf = function(q) pnorm(q, norm[1], norm[2]), loglik = sum(dnorm(x, norm[1], norm[2], log = TRUE)), k = 2),
      list(name = "LogNormal", params = c(mu = lnorm[1], sigma = lnorm[2]), mean = exp(lnorm[1] + lnorm[2]^2 / 2),
           cdf = function(q) plnorm(q, lnorm[1], lnorm[2]), loglik = sum(dlnorm(x, lnorm[1], lnorm[2], log = TRUE)), k = 2),
      list(name = "Exponential", params = c(Mean = mean(x)), mean = mean(x),
           cdf = function(q) pexp(q, rate), loglik = sum(dexp(x, rate, log = TRUE)), k = 1),
      list(name = "Gamma", params = c(Scale = gamma[1], Shape = gamma[2]), mean = gamma[1] * gamma[2],
           cdf = if (anyNA(gamma)) NULL else function(q) pgamma(q, scale = gamma[1], shape = gamma[2]),
           loglik = sum(dgamma(x, scale = gamma[1], shape = gamma[2], log = TRUE)), k = 2),
      list(name = "Pareto", params = c(xm = xm, alpha = alpha), mean = if (alpha > 1) alpha * xm / (alpha - 1) else Inf,
           cdf = pareto_cdf, loglik = length(x) * (log(alpha) + alpha * log(xm)) - (alpha + 1) * sum(log(x)), k = 2),
      list(name = "Weibull", params = c(Scale = weibull[["scale"]], Shape = weibull[["shape"]]),
           mean = weibull[["scale"]] * gamma(1 + 1 / weibull[["shape"]]),
           cdf = if (anyNA(weibull)) NULL else function(q) pweibull(q, shape = weibull[["shape"]], scale = weibull[["scale"]]),
           loglik = sum(dweibull(x, shape = weibull[["shape"]], scale = weibull[["scale"]], log = TRUE)), k = 2)
    )
    structure(c(models, heavy), failed = attr(heavy, "failed"))
  })

  list(severity_limits = severity_limits, limited_claims = limited_claims, typed_threshold = typed_threshold,
       sev_input = sev_input, severity_data = severity_data, sev_threshold = sev_threshold,
       sev_censored = sev_censored, sev_has_censoring = sev_has_censoring, sev_km = sev_km,
       sev_norm_fit = sev_norm_fit, sev_lnorm_fit = sev_lnorm_fit, sev_gamma_fit = sev_gamma_fit,
       sev_weibull_fit = sev_weibull_fit, sev_pareto_xm = sev_pareto_xm, sev_pareto_alpha = sev_pareto_alpha,
       sev_truncated_models = sev_truncated_models, sev_models = sev_models)
}

# What the Severity tab shows of the fits: the statistics, the parameters, the charts and the conditional tail expectations.
dft_server_severity_results <- function(input, output, session, tool) {
  add_chart <- tool$add_chart
  current_run <- tool$current_run
  model_cdfs <- tool$model_cdfs
  need_run <- tool$need_run
  rows_left_out_note <- tool$rows_left_out_note
  sev_censored <- tool$sev_censored
  sev_has_censoring <- tool$sev_has_censoring
  sev_input <- tool$sev_input
  sev_km <- tool$sev_km
  sev_models <- tool$sev_models
  sev_threshold <- tool$sev_threshold
  severity_data <- tool$severity_data

  output$sev_stats <- renderUI({
    req(current_run("execute_sev_analysis"))
    x <- severity_data()
    div(
      class = "dft-stats",
      netsimr_stat_tile("Claims", format(length(x), big.mark = ",", scientific = FALSE), icon_name = "hashtag",
                    note = paste(c(rows_left_out_note(sev_input()$dropped),
                                   if (sev_input()$below > 0) paste(format(sev_input()$below, big.mark = ",", scientific = FALSE), "at or below",
                                                                    netsimr_amount(sev_threshold()), "left out"),
                                   if (sev_has_censoring()) paste(format(sum(sev_censored()), big.mark = ",", scientific = FALSE),
                                                                  "at their policy limits")),
                                 collapse = "; ")),
      netsimr_stat_tile("Mean", netsimr_amount(mean(x), scale = dft_mean_scale(x)), icon_name = "bullseye"),
      netsimr_stat_tile("Median", netsimr_amount(median(x), scale = dft_mean_scale(x)), icon_name = "arrows-left-right"),
      netsimr_stat_tile("Coefficient of variation", netsimr_fmt(sd(x) / mean(x), 3), icon_name = "wave-square"),
      netsimr_stat_tile("Largest claim", netsimr_amount(max(x), scale = x), icon_name = "arrow-up-right-dots")
    )
  })

  sev_table <- function() {
    x <- severity_data()
    models <- sev_models()
    sorted <- sort(x)
    scale <- dft_mean_scale(x)
    censoring <- sev_has_censoring()
    # with censoring, the distances are to the Kaplan-Meier estimate, and there is no A-D statistic
    ks <- vapply(models, function(m) {
      if (is.null(m$cdf)) NA_real_ else if (censoring) dft_km_distance(sev_km(), m$cdf) else ks_distance(sorted, m$cdf, sorted = TRUE)
    }, numeric(1))
    ad <- vapply(models, function(m) if (is.null(m$cdf) || censoring) NA_real_ else ad_statistic(sorted, m$cdf, sorted = TRUE),
                 numeric(1))
    # (the model marked has the lowest AIC: of samples from a known distribution it finds the right one far more often
    # than the smallest distance does)
    aic <- vapply(models, function(m) 2 * m$k - 2 * m$loglik, numeric(1))
    rows <- lapply(seq_along(models), function(i) {
      m <- models[[i]]
      params <- names(m$params)
      list(
        m$name,
        dft_param_cell(params[1], m$params[[1]], amounts = x),
        if (length(params) > 1) dft_param_cell(params[2], m$params[[2]], amounts = x) else dft_param_cell("", NA),
        if (length(params) > 2) dft_param_cell(params[3], m$params[[3]], amounts = x) else dft_param_cell("", NA),
        if (is.infinite(m$mean)) "Infinite" else netsimr_amount(m$mean, scale = scale),
        dft_fmt_aic(aic[i]),
        netsimr_fmt(ks[i], 3),
        netsimr_fmt(ad[i], 4)
      )
    })
    doubtful <- dft_doubtful_fits_note(models)
    d <- sev_threshold()
    list(
      header = c("Distribution", "Parameter 1", "Parameter 2", "Parameter 3", if (d > 0) "Mean above\nthreshold" else "Mean",
                 "AIC", "K-S distance", "A-D statistic"), rows = rows,
      best = if (any(is.finite(aic))) which.min(ifelse(is.finite(aic), aic, NA)), best_label = "Lowest AIC", stack = TRUE,
      note = paste0("The lower the AIC, the better the fit for its number of parameters; compare the models near the lowest by the charts, the tail above all. ", if (censoring) {
        paste0(dft_censored_note(sum(sev_censored())), ": each counts as the probability of exceeding it (censored), not as a claim of ",
               "that size. ", if (d > 0) paste0("Fitted to the claims above the reporting threshold of ", netsimr_amount(d),
                                                 " as claims from zero; the means are of the claims above the threshold. ") else "",
               "The parameters are of all claims, before the limits. The K-S distance is to the Kaplan-Meier estimate of the ",
               "claim sizes, which allows for the limits; the A-D statistic needs every claim's size, so it is not given. ",
               if (d > 0) "The Pareto and the generalised Pareto start at the threshold." else
                 "The Pareto starts at the smallest claim, the generalised Pareto at zero.",
               dft_failed_fits_note(attr(models, "failed")))
      } else if (d > 0) {
        paste0("Fitted to the claims above the reporting threshold of ", netsimr_amount(d), " as claims from zero: the parameters ",
               "are of all claims, the means and the K-S distances of the claims above the threshold. Empirical mean ",
               netsimr_amount(mean(x), scale = dft_mean_scale(x)), ". The Pareto and the generalised Pareto start at the threshold: they are of the claims ",
               "above it only.", dft_failed_fits_note(attr(models, "failed")))
      } else {
        paste0("Empirical mean ", netsimr_amount(mean(x), scale = dft_mean_scale(x)), ". The Pareto starts at the smallest claim, the generalised Pareto ",
               "at zero. The Anderson-Darling statistic weighs the tails more than the K-S distance; for both, lower is closer.",
               dft_failed_fits_note(attr(models, "failed")))
      }, doubtful)
    )
  }

  output$sev_param_summary <- renderUI({
    need_run("execute_sev_analysis", "claim size")
    do.call(netsimr_html_table, sev_table())
  })

  add_chart("sev_hist", "execute_sev_analysis", "claim size", function(in_dark) {
    d <- dft_severity_hist_data(severity_data(), or_default(input$severity_hist_bins, 20))
    netsimr_histogram_chart(d$breaks, d$counts, "Claim size", "Number of claims", in_dark)
  }, alt = "Histogram of the claim sizes")

  output$sev_summary <- renderPrint({
    need_run("execute_sev_analysis", "claim size")
    x <- severity_data()
    print(summary(x))
    cat("\nPercentiles\n")
    print(quantile(x, c(0.75, 0.9, 0.95, 0.99, 0.995)))
  })

  # the quantiles of each fitted distribution against those of the claims
  add_chart("sev_qq_plot", "execute_sev_analysis", "claim size", function(in_dark) {
    log_scale <- isTRUE(input$sev_fit_log_scale)
    models <- model_cdfs(sev_models())
    q <- dft_qq_data(severity_data(), models$cdfs)
    if (sev_has_censoring()) {
      # the quantiles of the Kaplan-Meier estimate, as far as it reaches below the limits
      km <- sev_km()
      q$empirical <- dft_km_quantiles(km, q$p)
      known <- is.finite(q$empirical)
      validate(need(sum(known) >= 2, "Too few claims below their limits for a Q-Q plot."))
      q$p <- q$p[known]
      q$empirical <- q$empirical[known]
      q$fitted <- lapply(q$fitted, function(f) f[known])
    }
    axis <- if (log_scale) function(v) log10(pmax(v, .Machine$double.xmin)) else identity
    keep <- if (log_scale) q$empirical > 0 else rep(TRUE, length(q$empirical))
    x <- axis(q$empirical[keep])
    series <- c(
      list(list(x = range(x), y = range(x), name = "Perfect fit", colour = "muted", lwd = 1.4)),
      lapply(seq_along(q$fitted), function(i) {
        list(x = x, y = axis(q$fitted[[i]][keep]), name = names(q$fitted)[i], colour = models$colours[i])
      })
    )
    # the axes follow the claims: a model whose quantiles run far beyond them would hide the rest;
    # claim sizes start at zero, but for their logarithms
    span <- diff(range(x))
    low <- if (log_scale) min(x) - 0.1 * span else min(0, min(x))
    netsimr_line_chart(series, if (log_scale) "Claim size quantile (log10)" else "Claim size quantile",
                   if (log_scale) "Fitted quantile (log10)" else "Fitted quantile", in_dark,
                   ylim = c(low, max(x) + 0.25 * span))
  }, alt = "Q-Q plot: the quantiles of each fitted distribution against those of the claim sizes")

  # the probabilities of each fitted distribution against those of the claims: where the Q-Q
  # plot shows the tail, the P-P plot shows the body of the distribution
  add_chart("sev_pp_plot", "execute_sev_analysis", "claim size", function(in_dark) {
    models <- model_cdfs(sev_models())
    pp <- dft_pp_data(severity_data(), models$cdfs, if (sev_has_censoring()) sev_km())
    series <- c(
      list(list(x = c(0, 1), y = c(0, 1), name = "Perfect fit", colour = "muted", lwd = 1.4)),
      lapply(seq_along(pp$fitted), function(i) {
        list(x = pp$empirical, y = pp$fitted[[i]], name = names(pp$fitted)[i], colour = models$colours[i])
      })
    )
    netsimr_line_chart(series, if (sev_has_censoring()) "Kaplan-Meier probability" else "Empirical probability",
                   "Fitted probability", in_dark, ylim = c(0, 1.02), x_percent = TRUE, y_percent = TRUE)
  }, alt = "P-P plot: the cumulative probabilities of each fitted distribution against those of the claim sizes")

  # the conditional tail expectations: the mean claim above each percentile, of the claims and
  # of each fit
  sev_cte <- function() {
    x <- severity_data()
    levels <- dft_cte_levels
    censoring <- sev_has_censoring()
    scale <- dft_mean_scale(x)
    cells <- function(v) lapply(v, function(value) if (is.infinite(value)) "Infinite" else netsimr_amount(value, scale = scale))
    empirical <- if (censoring) rep(NA_real_, length(levels)) else dft_empirical_cte(x, levels)
    rows <- c(list(c(list("Claims"), cells(empirical))),
              lapply(sev_models(), function(m) c(list(m$name), cells(dft_model_cte(m, levels, x)))))
    largest <- round(length(x) * (1 - max(levels)), 9)
    d <- sev_threshold()
    percent <- function(v) paste0(formatC(100 * v, format = "fg"), "%")
    shares <- percent(1 - levels)
    list(
      header = c("Distribution", paste("CTE", percent(levels))), rows = rows,
      note = paste0(
        "The conditional tail expectation (CTE, also TVaR or expected shortfall) at a level is the mean claim above ",
        "that percentile", if (d > 0) paste0(", of the claims above the reporting threshold of ", netsimr_amount(d)), ". ",
        if (censoring) paste0("The claims at their policy limits hide the sizes of the largest losses, so the claims give ",
                              "no CTE: the fits estimate it, from the limits as well as the claims.") else
          paste0("For the claims it is the mean of the largest ", paste(shares[-length(shares)], collapse = ", "), " and ",
                 shares[length(shares)], " of them; at ", percent(max(levels)), " it rests on ",
                 if (largest < 1) "less than one claim, so it is the largest claim" else
                   paste(netsimr_fmt(largest, 3), if (largest == 1) "claim" else "claims"),
                 if (largest < 20) ", too few for a reliable estimate, where the fits help." else ".")
      )
    )
  }

  output$sev_cte_table <- renderUI({
    need_run("execute_sev_analysis", "claim size")
    do.call(netsimr_html_table, sev_cte())
  })

  # the Hill plot: the tail index of the largest claims, by how many of them are used
  add_chart("sev_hill_plot", "execute_sev_analysis", "claim size", function(in_dark) {
    validate(need(!sev_has_censoring(),
                  "The Hill plot needs the sizes of the largest claims, which the policy limits hide."))
    h <- tryCatch(dft_hill_data(severity_data()), error = function(e) NULL)
    validate(need(!is.null(h), "Too few claims of different sizes for a Hill plot."))
    series <- list(
      list(x = h$k, y = h$lower, name = "95% band", colour = "muted", lwd = 1.2),
      list(x = h$k, y = h$upper, name = "95% band", colour = "muted", lwd = 1.2),
      list(x = h$k, y = h$alpha, name = "Tail index (alpha)", colour = netsimr_palette[1])
    )
    # (the band of the first few claims is far wider than the rest of the chart)
    settled <- h$k >= min(max(h$k), 15)
    netsimr_line_chart(series, "Number of largest claims used", "Tail index (alpha)", in_dark,
                   ylim = c(0, 1.05 * max(h$upper[settled])))
  }, alt = "Hill plot: the tail index of the largest claims against the number of claims used")

  # what the Hill plot shows, with its estimates from three shares of the claims; NULL without a plot
  sev_hill_text <- function() {
    if (sev_has_censoring()) return(NULL)
    h <- tryCatch(dft_hill_data(severity_data()), error = function(e) NULL)
    if (is.null(h)) return(NULL)
    at <- function(share) {
      i <- which.min(abs(h$k - share * length(severity_data())))
      paste0(netsimr_fmt(h$alpha[i], 3), " from the largest ", format(h$k[i], big.mark = ",", scientific = FALSE),
             " claims (above ", netsimr_amount(h$threshold[i], scale = h$threshold), ")")
    }
    paste0("The Hill estimate of the tail index is the alpha of a Pareto fitted to the largest claims: ", at(0.05), ", ",
           at(0.1), " and ", at(0.25), ". Where the line is level, the claims above that point follow a Pareto with that ",
           "alpha, and the point is a threshold for the Sliced severity and Piecewise Pareto tabs; a line that keeps ",
           "falling to the right is a tail lighter than a Pareto. An alpha of 1 or less is a tail without a mean.")
  }

  output$sev_hill_note <- renderUI({
    req(current_run("execute_sev_analysis"))
    p(class = "dft-table-note", req(sev_hill_text()))
  })

  add_chart("sev_fit_plot", "execute_sev_analysis", "claim size", function(in_dark) {
    log_scale <- isTRUE(input$sev_fit_log_scale)
    models <- model_cdfs(sev_models())
    d <- dft_severity_cdf_data(severity_data(), models$cdfs, log_scale, km = if (sev_has_censoring()) sev_km())
    netsimr_line_chart(dft_cdf_series(d, models$colours), "Claim size", "Cumulative probability", in_dark,
                   x_log = log_scale, ylim = c(0, 1.02), y_percent = TRUE)
  }, alt = "Empirical and fitted cumulative distributions of the claim sizes")

  list(sev_table = sev_table, sev_cte = sev_cte, sev_hill_text = sev_hill_text)
}

# The Sliced Sev analysis tab of the distribution fitting tool: its outputs and observers. `tool` holds what the
# earlier tabs define; the tab returns what it defines, for the tabs after it.
dft_server_sliced <- function(input, output, session, tool) {
  add_chart <- tool$add_chart
  failed_fit <- tool$failed_fit
  limited_claims <- tool$limited_claims
  need_run <- tool$need_run
  pending <- tool$pending

  sliced_input <- eventReactive(input$execute_sliced_sev_analysis, limited_claims(input$sliced_sev_var, " on the Severity tab"))
  sliced_sev_data <- reactive(sliced_input()$claims)
  sliced_censored <- reactive(sliced_input()$censored)
  # with claims at their policy limits, the Kaplan-Meier estimate; NULL without
  sliced_km <- reactive(if (any(sliced_censored())) dft_kaplan_meier(sliced_sev_data(), sliced_censored()))

  # the range of the sliders: from the smallest claim to the 99.5th percentile (dft_slider_top()),
  # widened to hold a typed point beyond it
  slicing_range <- reactiveVal(NULL)

  # the sliders cover the claims up to the 99.5th percentile, not the largest claim, which on a
  # heavy tail left the body of the distribution in less than a pixel of the bar; they start at
  # the 75th and 95th percentiles. Run again on the same claims (with other policy limits, say), the
  # points stay as the user put them
  sliced_before <- NULL
  observeEvent(sliced_input(), {
    x <- sliced_sev_data()
    again <- identical(x, sliced_before) && is.null(pending$slicing)
    sliced_before <<- x
    if (again) return()
    lowest <- dft_nice_bound(min(x))
    highest <- dft_slider_top(x)
    # (nearly every claim the smallest: the percentile is the smallest claim too)
    if (highest <= lowest) highest <- dft_nice_bound(max(x), up = TRUE)
    left <- signif(quantile(x, 0.75, names = FALSE), 3)
    right <- signif(quantile(x, 0.95, names = FALSE), 3)
    if (right <= left) right <- signif((left + highest) / 2, 3)
    # the points of a loaded settings file, when they lie among these claims
    loaded <- pending$slicing
    pending$slicing <- NULL
    if (!is.null(loaded) && loaded[1] > min(x) && loaded[2] < max(x)) {
      left <- loaded[1]
      right <- loaded[2]
      lowest <- min(lowest, dft_nice_bound(left))
      highest <- max(highest, dft_nice_bound(right, up = TRUE))
    }
    # a fine step, so that claims below 1 can still be sliced precisely
    step <- signif((highest - lowest) / 1000, 1)
    slicing_range(c(lowest, highest))
    updateSliderInput(session, "slicing_point_left", min = lowest, max = highest, value = left, step = step)
    updateSliderInput(session, "slicing_point_right", min = lowest, max = highest, value = right, step = step)
  })

  # a slicing point can also be typed, in the box beside its slider: the slider follows the
  # typed value, and the range of both sliders grows to hold a value beyond it, so that the
  # point is fitted wherever it lies (a slider clamps a value beyond its range); the box
  # follows the slider. The page reports each value set here back, perhaps after the user has moved on
  # to another: taken for a choice, it undid the user's, and the two could swap their values for ever.
  # So the values sent to each are kept until it reports them (or another, which is the user's)
  sent <- list()
  send <- function(id, value) if (!isTRUE(input[[id]] == value)) sent[[id]] <<- c(sent[[id]], as.character(value))
  reported <- function(id) {
    at <- match(as.character(input[[id]]), sent[[id]])
    sent[[id]] <<- if (!is.na(at)) sent[[id]][-seq_len(at)]
    !is.na(at)
  }
  for (id in c("slicing_point_left", "slicing_point_right")) local({
    slider <- id
    typed <- paste0(id, "_typed")
    observeEvent(input[[slider]], {
      if (reported(slider)) return()
      send(typed, input[[slider]])
      updateNumericInput(session, typed, value = input[[slider]])
    })
    observeEvent(input[[typed]], {
      value <- input[[typed]]
      if (reported(typed) || !isTRUE(is.finite(value)) || isTRUE(value == input[[slider]])) return()
      range <- slicing_range()
      if (!is.null(range) && (value < range[1] || value > range[2])) {
        range <- c(min(range[1], dft_nice_bound(value)), max(range[2], dft_nice_bound(value, up = TRUE)))
        slicing_range(range)
        for (other in setdiff(c("slicing_point_left", "slicing_point_right"), slider)) {
          updateSliderInput(session, other, min = range[1], max = range[2])
        }
      }
      send(slider, value)
      updateSliderInput(session, slider, value = value, min = range[1], max = range[2])
    })
  })

  # moving the first point past the second moves the second above it; with the first at the top
  # of the sliders (or typed beyond it), their range grows, so that there is room above it
  observeEvent(input$slicing_point_left, {
    range <- req(slicing_range())
    left <- input$slicing_point_left
    if (isTRUE(input$slicing_point_right <= left)) {
      target <- signif((left + range[2]) / 2, 3)
      if (!isTRUE(target > left)) {
        range <- c(range[1], max(range[2], dft_nice_bound(1.5 * left, up = TRUE)))
        slicing_range(range)
        updateSliderInput(session, "slicing_point_left", min = range[1], max = range[2])
        target <- signif((left + range[2]) / 2, 3)
      }
      updateSliderInput(session, "slicing_point_right", value = target, min = range[1], max = range[2])
    }
  }, ignoreInit = TRUE)

  slicing_points <- reactive({
    x <- sliced_sev_data()
    x1 <- req(input$slicing_point_left)
    x2 <- req(input$slicing_point_right)
    # (the fits below and between the points are to the claims below their policy limits)
    known <- x[!sliced_censored()]
    limits <- any(sliced_censored())
    # (one message at a time: the later ones follow from the first)
    validate(need(x2 > x1, "The second slicing point must be above the first."))
    validate(need(length(unique(known[known <= x1])) >= 2, paste0("Move the first slicing point up: at least two different claims ",
                                                           if (limits) "below their policy limits ", "must lie below it.")))
    validate(need(sum(known > x1 & known <= x2) >= 3, paste0("Move the slicing points apart: at least three claims ",
                                                      if (limits) "below their policy limits ", "must lie between them.")))
    validate(need(any(x > x2), "Move the second slicing point down: some claims must lie above it."))
    validate(need(any(x > x2 & !sliced_censored()), "Move the second slicing point down: some claims below their policy limits must lie above it."))
    c(x1, x2)
  })

  slc_sev_lnorm_fit <- reactive({
    tryCatch(dft_fit_lnorm(sliced_sev_data(), sliced_censored()), error = function(e) {
      failed_fit("LogNormal fit", e)
      list(estimate = c(meanlog = NA_real_, sdlog = NA_real_))
    })
  })

  # least squares fit of the lognormal body to the empirical cdf below the first slicing point
  slc_sev_censored_lnorm_fit <- reactive({
    x1 <- slicing_points()[1]
    tryCatch(list(par = dft_fit_sliced_body(sliced_sev_data(), x1, sliced_censored())), error = function(e) {
      failed_fit("Sliced LogNormal fit", e)
      list(par = rep(NA_real_, 2))
    })
  })

  # the tails above each point allow for the claims at their policy limits
  paretoX1Alpha <- reactive(dft_pareto_tail_alpha(sliced_sev_data(), slicing_points()[1], sliced_censored()))
  paretoX2AlphaMod <- reactive({
    # (the points are checked first: a message about them is not a failed fit)
    points <- slicing_points()
    tryCatch(
      dft_fit_sliced_layer(sliced_sev_data(), points[1], points[2], sliced_censored()),
      error = function(e) {
        failed_fit("Sliced Pareto fit", e)
        NA_real_
      }
    )
  })
  paretoX2Alpha <- reactive(dft_pareto_tail_alpha(sliced_sev_data(), slicing_points()[2], sliced_censored()))

  # cdfs of the LogNormal - Pareto and LogNormal - Pareto - Pareto models
  sliced_cdfs <- reactive({
    x1 <- slicing_points()[1]
    x2 <- slicing_points()[2]
    body <- slc_sev_censored_lnorm_fit()$par
    a1 <- paretoX1Alpha()
    a2_lower <- paretoX2AlphaMod()
    a2_upper <- paretoX2Alpha()
    p1 <- plnorm(x1, meanlog = body[1], sdlog = body[2])
    p2 <- (1 - (x1 / x2)^a2_lower) * (1 - p1) + p1
    list(
      one = function(q) {
        ifelse(q <= x1, plnorm(q, meanlog = body[1], sdlog = body[2]), (1 - (x1 / q)^a1) * (1 - p1) + p1)
      },
      two = function(q) {
        ifelse(q <= x2,
               ifelse(q <= x1, plnorm(q, meanlog = body[1], sdlog = body[2]), (1 - (x1 / q)^a2_lower) * (1 - p1) + p1),
               (1 - (x2 / q)^a2_upper) * (1 - p2) + p2)
      }
    )
  })

  sliced_table <- function() {
    x <- sliced_sev_data()
    points <- slicing_points()
    whole <- unname(slc_sev_lnorm_fit()$estimate)
    body <- slc_sev_censored_lnorm_fit()$par
    cdfs <- sliced_cdfs()
    ks <- vapply(list(function(q) plnorm(q, whole[1], whole[2]), cdfs$one, cdfs$two),
                 function(cdf) dft_claims_distance(x, cdf, sliced_km()), numeric(1))
    xm <- function(i) dft_param_cell("xm", points[i], amounts = x)
    at_limits <- sum(sliced_censored())
    threshold <- tool$typed_threshold()
    blank <- ""
    rows <- list(
      list("LogNormal", "Whole distribution", dft_param_cell("mu", whole[1]), dft_param_cell("sigma", whole[2]), netsimr_fmt(ks[1], 3)),
      list("LogNormal - Pareto", "Body below the first point", dft_param_cell("mu", body[1]), dft_param_cell("sigma", body[2]), netsimr_fmt(ks[2], 3)),
      list(blank, "Tail above the first point", xm(1), dft_param_cell("alpha", paretoX1Alpha()), blank),
      list("LogNormal - Pareto - Pareto", "Body below the first point", dft_param_cell("mu", body[1]), dft_param_cell("sigma", body[2]), netsimr_fmt(ks[3], 3)),
      list(blank, "Layer between the points", xm(1), dft_param_cell("alpha", paretoX2AlphaMod()), blank),
      list(blank, "Tail above the second point", xm(2), dft_param_cell("alpha", paretoX2Alpha()), blank)
    )
    list(
      header = c("Model", "Part", "Parameter 1", "Parameter 2", "K-S distance"), rows = rows,
      best = if (any(is.finite(ks))) c(1, 2, 4)[which.min(ks)], best_label = "Closest",
      note = paste(c(
                   "The body and the alpha of the layer between the points are fitted to the empirical cdf by least squares;",
                   "the alphas of the tails above each point are maximum likelihood estimates.",
                   if (at_limits > 0) {
                     paste0(dft_censored_note(at_limits), ". The fits allow for that (censored); the mean excess chart does not: it ",
                            "takes such a claim as the loss. The K-S distances are to the Kaplan-Meier estimate of the claim ",
                            "sizes, which allows for the limits.")
                   },
                   if (threshold > 0) {
                     paste0("These fits do not allow for the reporting threshold of ", netsimr_amount(threshold), " on the Severity ",
                            "tab: they are of the claims in the data, not of all claims from zero.")
                   }), collapse = " ")
    )
  }

  output$slc_sev_fitted_param_summary <- renderUI({
    need_run("execute_sliced_sev_analysis", "claim size")
    do.call(netsimr_html_table, sliced_table())
  })

  add_chart("sliced_sev_cdf_plot", "execute_sliced_sev_analysis", "claim size", function(in_dark) {
    points <- slicing_points()
    log_scale <- isTRUE(input$sev_cens_fit_log_scale)
    whole <- unname(slc_sev_lnorm_fit()$estimate)
    cdfs <- sliced_cdfs()
    models <- list(LogNormal = function(q) plnorm(q, whole[1], whole[2]),
                   "LogNormal - Pareto" = cdfs$one, "LogNormal - Pareto - Pareto" = cdfs$two)
    d <- dft_severity_cdf_data(sliced_sev_data(), models, log_scale, extra_points = points, km = sliced_km())
    netsimr_line_chart(dft_cdf_series(d), "Claim size", "Cumulative probability", in_dark,
                   x_log = log_scale, ylim = c(0, 1.02), vlines = points, y_percent = TRUE)
  }, alt = "Empirical and fitted cumulative distributions of the claim sizes, with the slicing points")

  add_chart("mean_excess_func_plot", "execute_sliced_sev_analysis", "claim size", function(in_dark) {
    d <- dft_mean_excess_data(sliced_sev_data())
    # the largest claim has no mean excess, so two different claims leave a single point
    validate(need(length(d$x) >= 2, "The mean excess chart needs at least three different claim sizes."))
    points_ok <- tryCatch(slicing_points(), error = function(e) NULL)
    netsimr_line_chart(list(list(name = "Mean excess", x = d$x, y = d$y, colour = "bar")), "Threshold",
                   "Mean excess over the threshold", in_dark, x_log = isTRUE(input$sev_cens_fit_log_scale), vlines = points_ok)
  }, alt = "Empirical mean excess function of the claim sizes, with the slicing points")

  list(sliced_input = sliced_input, sliced_sev_data = sliced_sev_data, slicing_range = slicing_range,
       slicing_points = slicing_points, slc_sev_lnorm_fit = slc_sev_lnorm_fit,
       slc_sev_censored_lnorm_fit = slc_sev_censored_lnorm_fit, sliced_censored = sliced_censored,
       sliced_km = sliced_km, paretoX1Alpha = paretoX1Alpha, paretoX2AlphaMod = paretoX2AlphaMod,
       paretoX2Alpha = paretoX2Alpha, sliced_cdfs = sliced_cdfs, sliced_table = sliced_table)
}

# The piecewise pareto tab of the distribution fitting tool: its outputs and observers. `tool` holds what the
# earlier tabs define; the tab returns what it defines, for the tabs after it.
dft_server_piecewise <- function(input, output, session, tool) {
  add_chart <- tool$add_chart
  limited_claims <- tool$limited_claims
  need_run <- tool$need_run
  pending <- tool$pending
  rows_left_out_note <- tool$rows_left_out_note

  piecewise_input <- eventReactive(input$execute_piecewise_sev_analysis, limited_claims(input$piecewise_pareto_var, " on the Severity tab"))
  piecewise_sev_data <- reactive(sort(piecewise_input()$claims))
  # which of the sorted claims are at their policy limits and, with any, the Kaplan-Meier estimate
  piecewise_censored <- reactive(piecewise_input()$censored[order(piecewise_input()$claims)])
  piecewise_km <- reactive(if (any(piecewise_censored())) dft_kaplan_meier(piecewise_sev_data(), piecewise_censored()))

  # one slider per threshold, from the second smallest distinct claim to the 99.5th percentile
  # (dft_slider_top(); at least the third distinct claim, and at most the second largest); a
  # threshold already set is kept when it is still in range
  dynamic_sliders <- eventReactive(list(input$num_pareto_slices, input$execute_piecewise_sev_analysis), {
    sorted_claims <- piecewise_sev_data()
    distinct <- unique(sorted_claims)
    validate(need(length(distinct) >= 4, "The thresholds need at least four different claim sizes."))
    min_val <- distinct[2]
    max_val <- min(distinct[length(distinct) - 1], max(dft_slider_top(sorted_claims), distinct[3]))
    num_sliders <- or_default(input$num_pareto_slices, 1)
    step <- signif((max_val - min_val) / 1000, 1)
    # the thresholds of a loaded settings file, until an analysis run after the load has shown them
    loaded <- pending$thresholds
    if (!is.null(loaded) && !identical(input$execute_piecewise_sev_analysis, loaded$run)) pending$thresholds <- NULL
    tagList(lapply(seq_len(num_sliders), function(i) {
      id <- paste0("slider_", i)
      current <- isolate(input[[id]])
      if (!is.null(loaded) && i <= length(loaded$values)) current <- loaded$values[i]
      # the 50th, 75th, 87.5th, ... percentiles: thresholds get closer together towards the tail
      default <- quantile(sorted_claims, 1 - 0.5^i, names = FALSE)
      value <- if (!is.null(current) && current >= min_val && current <= max_val) current else min(max(signif(default, 4), min_val), max_val)
      # without tick labels: at the width of the settings card, the labels of a range from a
      # small claim to a large one overlap
      sliderInput(id, label = paste("Threshold", i), min = min_val, max = max_val, value = value,
                  step = if (step > 0) step else NULL, ticks = FALSE)
    }))
  })

  output$pareto_slider_inputs <- renderUI({
    dynamic_sliders()
  })

  piecwise_pareto_mu <- reactive({
    # nothing to do until the analysis has been executed
    lowest_claim <- min(piecewise_sev_data())
    num_sliders <- req(input$num_pareto_slices)
    # sliders that are not rendered yet are NULL and are dropped by unlist()
    slider_values <- unlist(lapply(seq_len(num_sliders), function(i) input[[paste0("slider_", i)]]))
    sort(c(lowest_claim, slider_values))
  })

  piecwise_pareto_alpha <- reactive({
    piecewise_pareto_alpha(piecewise_sev_data(), piecwise_pareto_mu(), piecewise_censored())
  })

  # the thresholds must be usable before the fit is shown
  piecewise_ready <- reactive({
    x <- piecewise_sev_data()
    mu <- piecwise_pareto_mu()
    validate(need(length(mu) == or_default(input$num_pareto_slices, 1) + 1, "Setting up the thresholds..."))
    validate(need(!anyDuplicated(mu), "The thresholds must all be different and above the smallest claim."))
    validate(need(max(mu) < max(x), "The largest threshold must be below the largest claim."))
    validate(need(any(x > max(mu) & !piecewise_censored()), "Some claims below their policy limits must lie above the largest threshold."))
    TRUE
  })
  piecewise_distance <- reactive({
    mu <- piecwise_pareto_mu()
    alpha <- piecwise_pareto_alpha()
    dft_claims_distance(piecewise_sev_data(), function(q) piecewise_pareto_cdf(q, mu, alpha), piecewise_km())
  })

  empirical_piecwise_cdf <- reactive(seq_along(piecewise_sev_data()) / length(piecewise_sev_data()))
  predicted_piecwise_cdf <- reactive(piecewise_pareto_cdf(piecewise_sev_data(), piecwise_pareto_mu(), piecwise_pareto_alpha()))

  piecewise_table <- function() {
    piecewise_ready()
    x <- piecewise_sev_data()
    mu <- piecwise_pareto_mu()
    alpha <- piecwise_pareto_alpha()
    upper <- c(mu[-1], Inf)
    at_limits <- sum(piecewise_censored())
    threshold <- tool$typed_threshold()
    rows <- lapply(seq_along(mu), function(i) {
      list(paste("Layer", i), netsimr_amount(mu[i], scale = mu), if (is.finite(upper[i])) netsimr_amount(upper[i], scale = upper) else "and above",
           format(sum(x >= mu[i] & x < upper[i]), big.mark = ",", scientific = FALSE), netsimr_fmt(alpha[i]))
    })
    list(header = c("Layer", "From", "To", "Claims", "Alpha"), rows = rows,
         note = paste(c("Each layer holds the claims from its threshold up to the next one; layer 1 starts at,",
                      "and includes, the smallest claim. Each alpha is the maximum likelihood estimate for the claims in its layer.",
                      if (at_limits > 0) {
                        paste0(dft_censored_note(at_limits), ". Each alpha allows for that (censored): such a claim counts as reaching ",
                               "its size, not as a claim that ends there. The K-S distance is to the Kaplan-Meier estimate of ",
                               "the claim sizes, which allows for the limits.")
                      },
                      if (threshold > 0) {
                        paste0("The fit does not allow for the reporting threshold of ", netsimr_amount(threshold), " on the Severity ",
                               "tab: it is of the claims in the data, from the smallest up.")
                      }), collapse = " "))
  }

  output$fitted_sliced_pareto <- renderUI({
    need_run("execute_piecewise_sev_analysis", "claim size")
    do.call(netsimr_html_table, piecewise_table())
  })

  output$piecewise_pareto_ks_test <- renderUI({
    need_run("execute_piecewise_sev_analysis", "claim size")
    piecewise_ready()
    x <- piecewise_sev_data()
    mu <- piecwise_pareto_mu()
    div(
      class = "dft-stats",
      netsimr_stat_tile("Claims", format(length(x), big.mark = ",", scientific = FALSE), note = rows_left_out_note(piecewise_input()$dropped), icon_name = "hashtag"),
      netsimr_stat_tile("Layers", length(mu), icon_name = "layer-group"),
      netsimr_stat_tile("K-S distance", netsimr_fmt(piecewise_distance(), 3),
                    note = "Largest gap between the empirical and fitted cdf", icon_name = "ruler", accent = TRUE)
    )
  })

  # the summary tiles are hidden while empty, and shiny does not render hidden outputs,
  # so they must render even when hidden or they would never appear
  for (id in c("data_overview", "freq_stats", "sev_stats", "piecewise_pareto_ks_test")) {
    outputOptions(output, id, suspendWhenHidden = FALSE)
  }

  add_chart("piecewise_pareto_cdf_plot", "execute_piecewise_sev_analysis", "claim size", function(in_dark) {
    piecewise_ready()
    mu <- piecwise_pareto_mu()
    alpha <- piecwise_pareto_alpha()
    log_scale <- isTRUE(input$piecewise_pareto_fit_log_scale)
    d <- dft_severity_cdf_data(piecewise_sev_data(), list("Piecewise Pareto" = function(q) piecewise_pareto_cdf(q, mu, alpha)),
                               log_scale, extra_points = mu, km = piecewise_km())
    netsimr_line_chart(dft_cdf_series(d), "Claim size", "Cumulative probability", in_dark,
                   x_log = log_scale, ylim = c(0, 1.02), vlines = mu, y_percent = TRUE)
  }, alt = "Empirical and fitted piecewise Pareto cumulative distributions of the claim sizes, with the thresholds")

  list(piecewise_input = piecewise_input, piecewise_sev_data = piecewise_sev_data,
       dynamic_sliders = dynamic_sliders, piecwise_pareto_mu = piecwise_pareto_mu,
       piecwise_pareto_alpha = piecwise_pareto_alpha, piecewise_ready = piecewise_ready,
       empirical_piecwise_cdf = empirical_piecwise_cdf, predicted_piecwise_cdf = predicted_piecwise_cdf,
       piecewise_table = piecewise_table, piecewise_censored = piecewise_censored, piecewise_distance = piecewise_distance)
}

# The exposure curve tab of the distribution fitting tool: an MBBEFD curve fitted to the
# destruction rates of property losses (fit_mbbefd()), against the Swiss Re curves, and a
# settings file that sets the curve in NetTreaty. `tool` holds what the earlier tabs define.
dft_server_exposure <- function(input, output, session, tool) {
  add_chart <- tool$add_chart
  current_run <- tool$current_run
  data <- tool$data
  failed_fit <- tool$failed_fit
  need_run <- tool$need_run
  rows_left_out_note <- tool$rows_left_out_note

  exposure_input <- eventReactive(input$execute_exposure_analysis, {
    df <- data()
    validate(need(!is.null(input$ec_loss_var) && input$ec_loss_var %in% names(df), "Choose the loss column."))
    # (a column of text is not one of no deductibles or no limits)
    for (id in c("ec_deductible_var", "ec_limit_var")) {
      column <- input[[id]]
      if (is.null(column) || !column %in% names(df) || all(is.na(df[[column]]) | !nzchar(trimws(as.character(df[[column]]))))) next
      validate(need(any(is.finite(netsimr_as_numeric(df[[column]], or_default(input$dec, ".")))),
                    paste0("The column ", column, " has no numbers: choose None or a numeric column (or check the decimal mark).")))
    }
    rates <- dft_destruction_rates(df, input$ec_loss_var, input$ec_si_var, input$ec_deductible_var, input$ec_limit_var,
                                   or_default(input$dec, "."))
    validate(need(rates$has_sum_insured || !rates$above_one,
                  "Without a sum insured column the loss column must hold destruction rates, from 0 to 1: choose the sum insured column."))
    validate(need(length(rates$x) >= 3, "The tab needs at least three losses above 0 (and above their deductibles)."))
    # (the columns of this run, for the report: another may be chosen since)
    c(rates, list(columns = list(loss = input$ec_loss_var, sum_insured = input$ec_si_var, deductible = input$ec_deductible_var,
                                 limit = input$ec_limit_var)))
  })
  exposure_fit <- reactive({
    rates <- exposure_input()
    boot <- input$ec_boot
    boot <- if (is.numeric(boot) && length(boot) == 1 && is.finite(boot)) min(max(round(boot), 0), 1000) else 200
    netsimr_checked(suppressWarnings(fit_mbbefd(rates$x, truncation = rates$truncation, censored = rates$censored, boot = boot, seed = 1,
                                                parallel = netsimr_tool_parallel())),
                    "The curve cannot be fitted: ")
  })
  # the log likelihood of each reference curve at the data
  reference_fits <- reactive({
    fit <- exposure_fit()
    rates <- exposure_input()
    x <- pmin(rates$x, 1)
    total <- x >= 1 - 1e-9
    censored <- rates$censored & !total
    do.call(rbind, lapply(names(dft_reference_curves), function(name) {
      p <- swiss_re_parameters(dft_reference_curves[[name]])
      ll <- mbbefd_loglik(p$b, p$g, x, total, censored, rates$truncation)
      data.frame(curve = name, c = p$c, b = p$b, g = p$g, loglik = ll, aic = -2 * ll, stringsAsFactors = FALSE)
    }))
  })

  output$exposure_stats <- renderUI({
    need_run("execute_exposure_analysis", "loss")
    fit <- exposure_fit()
    rates <- exposure_input()
    se <- function(v) if (is.finite(v)) paste("se", netsimr_fmt(v, 3))
    div(
      class = "dft-stats",
      netsimr_stat_tile("Losses", netsimr_fmt_count(fit$n),
                        note = paste(c(paste0(netsimr_fmt_count(fit$total_losses), " total (", netsimr_percent(fit$total_losses / fit$n),
                                              "), ", netsimr_fmt_count(fit$censored), " censored"),
                                       rows_left_out_note(rates$dropped)), collapse = "; "),
                        icon_name = "hashtag"),
      netsimr_stat_tile("b", netsimr_fmt(fit$b, 4), note = se(fit$se[["b"]]), icon_name = "sliders"),
      netsimr_stat_tile("g", netsimr_fmt(fit$g, 4), note = paste0(se(fit$se[["g"]]), "; total loss ", netsimr_percent(fit$total_loss_probability, 2)),
                        icon_name = "sliders"),
      netsimr_stat_tile("Nearest Swiss Re c", netsimr_fmt(fit$swiss_re$c, 3), note = "The c of the best Swiss Re curve",
                        icon_name = "ruler", accent = TRUE)
    )
  })
  outputOptions(output, "exposure_stats", suspendWhenHidden = FALSE)

  exposure_table <- function() {
    fit <- exposure_fit()
    refs <- reference_fits()
    d <- c(0.1, 0.2, 0.5)
    row <- function(name, b, g, c, aic, curve) {
      c(list(name, netsimr_fmt(b, 4), netsimr_fmt(g, 4), if (is.na(c)) netsimr_dash else netsimr_fmt(c, 3),
             dft_fmt_aic(aic)),
        as.list(rsv_ratio(curve(d), 3)))
    }
    rows <- c(
      list(row("Fitted MBBEFD", fit$b, fit$g, NA, fit$aic, fit$curve),
           row("Best Swiss Re curve", fit$swiss_re$b, fit$swiss_re$g, fit$swiss_re$c, fit$swiss_re$aic,
               function(v) mbbefd_curve(v, fit$swiss_re$b, fit$swiss_re$g))),
      lapply(seq_len(nrow(refs)), function(k) row(refs$curve[k], refs$b[k], refs$g[k], refs$c[k], refs$aic[k],
                                                function(v) mbbefd_curve(v, refs$b[k], refs$g[k]))),
      if (fit$truncated == 0 && fit$censored == 0) list(c(list("Empirical", netsimr_dash, netsimr_dash, netsimr_dash, netsimr_dash),
                                                       as.list(rsv_ratio(fit$empirical(d), 3))))
    )
    list(header = c("Curve", "b", "g", "c", "AIC", paste0("G(", d, ")")), rows = rows,
                  note = paste(c(mbbefd_unsettled(fit), paste("The lower the AIC, the better the curve fits the losses (the fitted MBBEFD has two parameters, a",
                               "Swiss Re curve of the best c one, the named curves none). G(d): the share of a risk's expected",
                               "loss below a deductible of d times its sum insured.",
                               if (fit$truncated > 0 || fit$censored > 0) paste("The empirical curve is left out: with deductibles",
                                                                                "or limits the losses alone would bias it."))), collapse = " "))
  }
  output$exposure_table <- renderUI({
    need_run("execute_exposure_analysis", "loss")
    do.call(netsimr_table, exposure_table())
  })

  output$download_treaty_curve <- downloadHandler(
    filename = function() "exposure_curve_nettreaty.txt",
    content = function(file) {
      fit <- exposure_fit()
      write_settings_file(list(profile_type = "property", curve = "bg", curve_b = signif(fit$b, 6), curve_g = signif(fit$g, 6)),
                          file, xlp_settings_tool, xlp_settings_version)
    }
  )
  output$exposure_download <- renderUI({
    if (!current_run("execute_exposure_analysis") || inherits(try(exposure_fit(), silent = TRUE), "try-error")) return(NULL)
    div(class = "netsimr-downloads", downloadButton("download_treaty_curve", "Curve for NetTreaty", class = "btn-outline-dft"))
  })

  add_chart("exposure_curve_plot", "execute_exposure_analysis", "loss", function(in_dark) {
    fit <- exposure_fit()
    d <- seq(0, 1, by = 0.01)
    series <- list()
    if (!is.null(fit$boot) && nrow(fit$boot) > 0) {
      band <- fit$band(d)
      series <- c(series, list(list(name = "90% bootstrap band", x = d, y = band$low, colour = "muted", lwd = 1),
                               list(name = "90% bootstrap band", x = d, y = band$high, colour = "muted", lwd = 1)))
    }
    series <- c(list(list(name = "Fitted MBBEFD", x = d, y = fit$curve(d), colour = netsimr_palette[1], lwd = 2.5)), series,
                list(list(name = paste0("Swiss Re c = ", netsimr_fmt(fit$swiss_re$c, 3)), x = d,
                          y = mbbefd_curve(d, fit$swiss_re$b, fit$swiss_re$g), colour = netsimr_palette[2])))
    if (fit$truncated == 0 && fit$censored == 0) {
      series <- c(series, list(list(name = "Empirical", x = d, y = fit$empirical(d), colour = "empirical", lwd = 2)))
    }
    netsimr_line_chart(series, "Deductible as a share of the sum insured", "Share of the expected loss", in_dark,
                       ylim = c(0, 1.02), x_percent = TRUE, y_percent = TRUE)
  }, alt = "The fitted MBBEFD exposure curve with its bootstrap band and the nearest Swiss Re curve")

  # how the chart of the destruction rates draws the losses paid at a limit; NULL without any
  destruction_note <- function() {
    fit <- exposure_fit()
    if (fit$censored == 0) return(NULL)
    if (fit$truncated == 0) {
      "The line of the losses is their Kaplan-Meier estimate, which allows for those paid at a limit: each was at least that large."
    } else {
      paste("The losses paid at a limit are drawn as losses of that size, although each was at least that large, so the line of",
            "the losses may lie above the fitted one from the lowest limit up.")
    }
  }
  output$destruction_note <- renderUI({
    req(current_run("execute_exposure_analysis"))
    p(class = "dft-table-note", req(destruction_note()))
  })

  add_chart("destruction_cdf_plot", "execute_exposure_analysis", "loss", function(in_dark) {
    fit <- exposure_fit()
    rates <- exposure_input()
    x <- pmin(rates$x, 1)
    # the fitted distribution of the losses as reported: each loss's given that it is above
    # its deductible, averaged over the losses (with no deductibles, the fitted distribution).
    # At q it is the sum of 1 - S(q) / S(d) over the deductibles d below q, over their number,
    # from running sums: loss by loss it took minutes with many losses
    survival <- function(q) exp(mbbefd_log_survival(q, fit$b, fit$g))
    deductibles <- sort(rates$truncation)
    inverse_sums <- c(0, cumsum(1 / survival(deductibles)))
    fitted_cdf <- function(q) {
      below <- findInterval(q, deductibles, left.open = TRUE)
      (below - survival(q) * inverse_sums[below + 1]) / length(deductibles)
    }
    truncated <- any(rates$truncation > 0)
    # the losses paid at a limit were at least that large, which the Kaplan-Meier estimate allows for;
    # it does not allow for deductibles, with which destruction_note() says how the losses are drawn
    losses <- if (fit$censored > 0 && !truncated) dft_kaplan_meier(x, rates$censored & x < 1 - 1e-9) else
      list(x = sort(x), cdf = seq_along(x) / length(x))
    losses <- dft_thin_steps(losses)
    grid <- sort(unique(c(seq(0, 0.999, length.out = 200), losses$x[losses$x < 1])))
    series <- list(list(name = "Losses", x = losses$x, y = losses$cdf, colour = "empirical", step = TRUE, lwd = 2.5),
                   list(name = if (truncated) "Fitted MBBEFD, above the deductibles" else "Fitted MBBEFD",
                        x = c(grid, 1), y = c(fitted_cdf(grid), 1), colour = netsimr_palette[1]))
    netsimr_line_chart(series, "Destruction rate (loss over sum insured)", "Cumulative probability", in_dark,
                       ylim = c(0, 1.02), x_percent = TRUE, y_percent = TRUE)
  }, alt = "Cumulative distribution of the destruction rates: the losses and the fitted MBBEFD, as reported above their deductibles")

  list(exposure_input = exposure_input, exposure_fit = exposure_fit, reference_fits = reference_fits,
       exposure_table = exposure_table, destruction_note = destruction_note)
}

# The to the simulator tab of the distribution fitting tool: its outputs and observers. `tool` holds what the
# earlier tabs define; the tab returns what it defines, for the tabs after it.
dft_server_export <- function(input, output, session, tool) {
  current_run <- tool$current_run
  fit_value <- tool$fit_value
  freq_fits <- tool$freq_fits
  has_data <- tool$has_data
  paretoX1Alpha <- tool$paretoX1Alpha
  paretoX2Alpha <- tool$paretoX2Alpha
  paretoX2AlphaMod <- tool$paretoX2AlphaMod
  piecewise_ready <- tool$piecewise_ready
  piecwise_pareto_alpha <- tool$piecwise_pareto_alpha
  piecwise_pareto_mu <- tool$piecwise_pareto_mu
  sev_models <- tool$sev_models
  sev_threshold <- tool$sev_threshold
  slc_sev_censored_lnorm_fit <- tool$slc_sev_censored_lnorm_fit
  slicing_points <- tool$slicing_points

  # the run of a model's tab, with a message naming the tab when it has not been run
  need_tab_run <- function(button, tab, model, use = "send") {
    # (one at a time: validate() shows every message that fails)
    validate(need(has_data(), "Upload a data file on the Data tab first, or choose an example."))
    validate(need(isTruthy(input[[button]]), paste0("Run the analysis on the ", tab, " tab to ", use, " its ", model, " fit.")))
    validate(need(current_run(button), paste0(tool$changed_since(button), " since the ", tab, " tab was run: run it again to ", use, " its ",
                                              model, " fit.")))
  }

  # the frequency chosen on the tab, as dft_simulator_settings() takes it; NULL to leave the simulator's
  export_frequency <- reactive({
    model <- or_default(input$export_frequency, "none")
    if (identical(model, "none")) return(NULL)
    need_tab_run("execute_freq_analysis", "Frequency", model)
    fit <- freq_fits()[[model]]
    validate(need(!is.null(fit), paste("The", model, "fit failed on the Frequency tab.")))
    poisson <- model %in% c("Poisson", "Zero-inflated Poisson")
    if (startsWith(model, "Zero-inflated")) {
      validate(need(!identical(fit$inflated, FALSE),
                    paste("The counts have no extra zeros: send the", if (poisson) "Poisson" else "Negative Binomial", "instead.")))
    }
    if (poisson) return(c(list(model = model, lambda = fit_value(fit, "lambda")),
                          if (model != "Poisson") list(zero = fit_value(fit, "zero"))))
    validate(
      # (its size is at the cap, a Poisson in all but name)
      need(!isTRUE(fit$capped), paste("The counts are not overdispersed, so the Negative Binomial has no finite size:",
                                      "send the", if (model == "Negative Binomial") "Poisson" else "zero-inflated Poisson", "instead."))
    )
    c(list(model = model, size = fit_value(fit, "size"), mu = fit_value(fit, "mu")),
      if (model != "Negative Binomial") list(zero = fit_value(fit, "zero")))
  })

  # the severity chosen on the tab, with its slices; NULL to leave the simulator's
  export_severity <- reactive({
    model <- or_default(input$export_severity, "none")
    if (!identical(model, "none")) fitted_severity(model, "send")
  })
  # the fit of a model of the claim sizes, with its slices; `use` says in its messages what it is for
  fitted_severity <- function(model, use) {
    tab <- dft_export_severity_models[[model]]
    if (tab == "severity") {
      need_tab_run("execute_sev_analysis", "Severity", model, use)
      fit <- sev_models()[[match(model, c("Normal", "LogNormal", "Exponential", "Gamma", "Pareto", "Weibull", "Burr",
                                          "Generalised Pareto"))]]
      p <- fit$params
      validate(need(!anyNA(p), paste("The", model, "fit failed on the Severity tab.")))
      # above a reporting threshold, the share of all claims that exceed it
      threshold <- list(threshold = sev_threshold(),
                        share = if (sev_threshold() > 0) fit$survival_at_threshold else 1)
      return(c(threshold, switch(model,
        "Normal" = list(model = model, mean = p[["Mean"]], sd = p[["Std. dev."]]),
        "LogNormal" = list(model = model, mu = p[["mu"]], sigma = p[["sigma"]]),
        "Exponential" = list(model = model, mean = p[["Mean"]]),
        "Gamma" = list(model = model, shape = p[["Shape"]], scale = p[["Scale"]]),
        "Pareto" = list(model = model, xm = p[["xm"]], alpha = p[["alpha"]]),
        "Weibull" = list(model = model, shape = p[["Shape"]], scale = p[["Scale"]]),
        "Burr" = list(model = model, alpha = p[["alpha"]], gamma = p[["gamma"]], scale = p[["Scale"]]),
        "Generalised Pareto" = list(model = model, location = p[["Location"]], scale = p[["Scale"]], shape = p[["Shape"]])
      )))
    }
    if (tab == "sliced") {
      need_tab_run("execute_sliced_sev_analysis", "Sliced severity", model, use)
      points <- slicing_points()
      body <- slc_sev_censored_lnorm_fit()$par
      validate(need(!anyNA(body), "The LogNormal body failed to fit on the Sliced severity tab."))
      slices <- if (model == "LogNormal - Pareto") {
        data.frame(x_m = points[1], alpha = paretoX1Alpha())
      } else {
        data.frame(x_m = points, alpha = c(paretoX2AlphaMod(), paretoX2Alpha()))
      }
      return(list(model = "LogNormal", mu = body[1], sigma = body[2], slices = slices))
    }
    need_tab_run("execute_piecewise_sev_analysis", "Piecewise Pareto", model, use)
    piecewise_ready()
    dft_piecewise_severity(piecwise_pareto_mu(), piecwise_pareto_alpha())
  }

  # whether the counts are of the claims above the threshold: as the switch says, or a settings file loaded
  # since. The page has the switch only with a severity fitted above a threshold, so the file's waits for it
  drawn <- netsimr_replaced_inputs(input)
  loaded_counts_above <- reactiveVal(TRUE)
  counts_above <- function() !isFALSE(or_default(drawn$value("export_counts_above_threshold"), loaded_counts_above()))
  load_counts_above <- function(value) {
    loaded_counts_above(value)
    drawn$replace("export_counts_above_threshold")
    bslib::update_switch("export_counts_above_threshold", value = value, session = session)
  }

  # the share of all claims that the counts count: below 1 for a severity fitted above a reporting
  # threshold, with counts of the claims above it (the simulator draws claims from zero)
  export_share <- reactive({
    severity <- export_severity()
    if (is.null(severity) || is.null(severity$share) || severity$share >= 1) return(1)
    if (counts_above()) severity$share else 1
  })

  # the settings the file holds
  export_values <- reactive({
    frequency <- export_frequency()
    severity <- export_severity()
    validate(need(!is.null(frequency) || !is.null(severity), "Choose a frequency or a severity to send."))
    values <- tryCatch(dft_simulator_settings(frequency, severity, frequency_share = if (is.null(frequency)) 1 else export_share()),
                       error = function(e) conditionMessage(e))
    validate(need(is.list(values), values))
    values
  })

  # with a severity fitted above a reporting threshold: whether the counts are of those claims
  output$export_threshold_option <- renderUI({
    severity <- tryCatch(export_severity(), error = function(e) NULL)
    if (is.null(severity) || is.null(severity$share) || severity$share >= 1) return(NULL)
    tagList(
      bslib::input_switch("export_counts_above_threshold", "The claim counts are of the claims above the threshold",
                          value = isolate(counts_above())),
      netsimr_help(paste0("The severity is fitted as claims from zero, of which ", netsimr_fmt(100 * severity$share, 3),
                      "% exceed the reporting threshold of ", netsimr_amount(severity$threshold), ". The simulator draws claims ",
                      "from zero, so counts of the claims above the threshold are scaled up to all claims."))
    )
  })

  output$export_summary <- renderUI({
    values <- export_values()
    severity <- export_severity()
    share <- export_share()
    scaled <- !is.null(export_frequency()) && share < 1
    # (a Pareto from the threshold has every claim above it)
    all_above <- !is.null(severity) && isTRUE(severity$threshold > 0) && isTRUE(severity$share >= 1)
    unscaled_note <- !is.null(severity) && !is.null(severity$share) && severity$share < 1 && !scaled
    netsimr_html_table(c("Setting", "Value"), dft_simulator_settings_rows(values), align = c("left", "right"),
                   note = paste(c(
                     "Parameters are sent in full; the table rounds them to six significant figures.",
                     if (scaled) paste0("The frequency is of all claims from zero: the fitted counts of the claims above ",
                                        "the threshold divided by ", netsimr_fmt(share, 4), ", the share of claims above it."),
                     if (unscaled_note) paste0("The severity is of claims from zero, of which ", netsimr_fmt(100 * severity$share, 3),
                                               "% exceed the threshold: the simulator's frequency must count all of them."),
                     if (all_above) paste0("Every claim of this severity is above the threshold of ", netsimr_amount(severity$threshold),
                                           ": the frequency must count only the claims above it, not all claims."),
                     if (!is.null(severity) && isTRUE(severity$share < 1e-3)) {
                       paste("So few of its claims are above the threshold that its smaller claims, and the number of all claims, are a guess far below the data:",
                             "the generalised Pareto or the Pareto, which start at the threshold, are safer.")
                     },
                     if (!is.null(severity) && is.null(severity$share) && tool$typed_threshold() > 0) {
                       paste0("The sliced and piecewise models do not allow for the reporting threshold of ", netsimr_amount(tool$typed_threshold()),
                              " on the Severity tab: they are of the claims in the data, and the frequency must count those only.")
                     }
                   ), collapse = " "))
  })

  # the save button, shown once there is something to save
  output$export_download <- renderUI({
    ready <- tryCatch(is.list(export_values()), error = function(e) FALSE)
    if (!ready) return(NULL)
    downloadButton("export_settings", "Save simulator settings", icon = icon("download"), class = "btn-run")
  })

  output$export_settings <- downloadHandler(
    filename = function() "fitted_claims_simulator_settings.txt",
    content = function(file) {
      write_settings_file(export_values(), file, tool = sim_settings_tool, version = sim_settings_version)
    }
  )

  list(need_tab_run = need_tab_run, fitted_severity = fitted_severity, export_frequency = export_frequency, export_severity = export_severity,
       export_share = export_share, export_values = export_values, counts_above = counts_above,
       load_counts_above = load_counts_above)
}

# The Limits factors tab of the distribution fitting tool: the limited expected values and increased limits
# factors of a fitted severity, beside those of the claims. `tool` holds what the earlier tabs define.
dft_server_limits <- function(input, output, session, tool) {
  # the claims the model was fitted to; those above a reporting threshold say nothing of the smaller
  # ones, which a fit from zero has, so they have no figures of their own beside it
  ilf_claims <- function(model) {
    s <- switch(dft_export_severity_models[[model]], severity = tool$sev_input(), sliced = tool$sliced_input(), piecewise = tool$piecewise_input())
    above_only <- model %in% c("Pareto", "Generalised Pareto")
    list(claims = s$claims, censored = s$censored, column = s$column, threshold = or_default(s$threshold, 0),
         comparable = or_default(s$threshold, 0) == 0 || above_only,
         # (the sliced and piecewise models take the claims as they are, whatever the threshold)
         ignored = if (is.null(s$threshold)) tool$typed_threshold() else 0)
  }
  ilf <- reactive({
    model <- or_default(input$ilf_model, "LogNormal")
    validate(need(model %in% dft_limits_models, "Choose a model of the claim sizes."))
    severity <- tool$fitted_severity(model, "use")
    data <- ilf_claims(model)
    typed <- netsimr_amount_list(input$ilf_limits)
    validate(need(length(typed$bad) == 0, paste0("Enter the limits as amounts above 0, with a semicolon between them: '", typed$bad[1], "' is not one.")),
             netsimr_need_amount(input, "ilf_basic", "the basic limit"), netsimr_need_amount(input, "ilf_expense", "the expense per claim"))
    limits <- if (length(typed$values)) typed$values else dft_round_limits(data$claims)
    validate(need(length(limits) <= 50, "Enter at most 50 limits."))
    basic <- netsimr_input_number(input$ilf_basic)
    if (is.na(basic)) basic <- limits[1]
    expense <- netsimr_input_number(input$ilf_expense)
    if (is.na(expense)) expense <- 0
    validate(need(basic > 0, "The basic limit must be above 0."), need(expense >= 0, "The expense per claim must be 0 or above."))
    given <- dft_severity_arguments(severity)
    factors <- function(at) do.call(increased_limits_factors, c(list(at, basic, claim_expense = expense), given))
    table <- netsimr_checked(factors(union(limits, basic)))
    of_claims <- function(at) {
      if (!data$comparable) return(rep(NA_real_, length(at)))
      (dft_empirical_lev(at, data$claims, data$censored) + expense) / (dft_empirical_lev(basic, data$claims, data$censored) + expense)
    }
    table$claims_limited_expected_value <- if (data$comparable) dft_empirical_lev(table$limit, data$claims, data$censored) else NA_real_
    table$claims_share_above <- if (data$comparable) dft_empirical_above(table$limit, data$claims, data$censored) else NA_real_
    table$claims_factor <- of_claims(table$limit)
    list(table = table, basic = basic, expense = expense, model = model, data = data, factors = factors, of_claims = of_claims,
         mean = netsimr_checked(do.call(limited_expected_value, c(list(Inf), given))))
  })
  ilf_table <- function() {
    r <- ilf()
    t <- r$table
    amounts <- t$limited_expected_value
    dash <- function(x, text) ifelse(is.finite(x), text, netsimr_dash)
    rows <- lapply(seq_len(nrow(t)), function(i) {
      list(netsimr_amount(t$limit[i], scale = t$limit), netsimr_amount(amounts[i], scale = amounts),
           dash(t$claims_limited_expected_value[i], netsimr_amount(t$claims_limited_expected_value[i], scale = amounts)),
           netsimr_percent(t$share_above[i], 2), dash(t$claims_share_above[i], netsimr_percent(t$claims_share_above[i], 2)),
           netsimr_fmt_fixed(t$factor[i]), dash(t$claims_factor[i], netsimr_fmt_fixed(t$claims_factor[i])), netsimr_fmt_fixed(t$layer_factor[i]))
    })
    beyond <- sum(t$limit > max(r$data$claims))
    list(
      header = c("Limit", "Mean claim\nup to it", "Of the claims\nthemselves", "Share of\nclaims above", "Share above,\nof the claims", "Factor",
                 "Factor, of\nthe claims", "Of the layer from\nthe limit before"),
      rows = rows, best = match(r$basic, t$limit), best_label = "Basic",
      note = paste(c(
        paste0("The ", r$model, " fitted to ", r$data$column, ". A limit's factor is the mean claim up to it, its limited expected value,",
               if (r$expense > 0) paste0(" plus ", netsimr_amount(r$expense), " of expenses a claim,"), " over that of the basic limit of ", netsimr_amount(r$basic), "."),
        if (is.finite(r$mean)) paste0("Without a limit the mean claim is ", netsimr_amount(r$mean, scale = amounts), ", a factor of ",
                                      netsimr_fmt_fixed((r$mean + r$expense) / (amounts[match(r$basic, t$limit)] + r$expense)), ".") else
                                        "Without a limit the mean claim is infinite, so there is no factor for unlimited cover.",
        if (r$data$threshold > 0 && !r$data$comparable) paste0("The claims are only known above ", netsimr_amount(r$data$threshold), ", so they have no figures of their own beside a fit from zero."),
        if (r$data$threshold > 0 && r$data$comparable) paste0("Of the claims above ", netsimr_amount(r$data$threshold), " only: price the cover in excess of it, not the whole."),
        if (r$data$ignored > 0) paste0("The model does not allow for the reporting threshold of ", netsimr_amount(r$data$ignored),
                                       " on the Severity tab: the factors are of the claims in the data, not of all claims from zero."),
        if (any(r$data$censored) && r$data$comparable) "The claims' figures allow for those at their policy limits (Kaplan-Meier), and stop at the largest.",
        if (beyond > 0) paste0(if (beyond == 1) "One limit is" else paste(beyond, "limits are"), " above the largest claim: there the factor rests on the fitted tail alone.")
      ), collapse = " "))
  }
  output$ilf_table <- renderUI(do.call(netsimr_html_table, ilf_table()))
  tool$add_chart("ilf_plot", NULL, NULL, function(dark) {
    r <- ilf()
    at <- exp(seq(log(min(r$table$limit)), log(max(r$table$limit)), length.out = 200))
    at <- sort(unique(c(at, r$table$limit)))
    claims <- r$of_claims(at)
    known <- is.finite(claims)
    netsimr_line_chart(c(
      if (sum(known) > 1) list(list(x = at[known], y = claims[known], name = "Claims", colour = "empirical")),
      list(list(x = at, y = r$factors(at)$factor, name = r$model, colour = netsimr_palette[1]))
    ), "Policy limit", "Increased limits factor", dark, x_log = isTRUE(input$ilf_log_scale), vlines = r$basic)
  }, alt = "The increased limits factors by policy limit, of the fitted severity and of the claims")
  output$download_ilf <- downloadHandler(
    filename = function() "increased_limits_factors.csv",
    content = function(file) netsimr_write_csv(ilf()$table, file, na = "")
  )
  list(ilf = ilf, ilf_table = ilf_table)
}

# The settings file tab of the distribution fitting tool: its outputs and observers. `tool` holds what the
# earlier tabs define; the tab returns what it defines, for the tabs after it.
dft_server_settings <- function(input, output, session, tool) {
  current_run <- tool$current_run
  data <- tool$data
  pending <- tool$pending
  slicing_range <- tool$slicing_range
  sign_off <- tool$sign_off

  # the choices of the session: the data options, each tab's columns and options, the slicing
  # points and thresholds, and the models chosen on the Export tab (not the data file itself)
  # (those a loaded file sets when their data shows or their analysis runs, until then)
  settings_values <- function() {
    values <- collect_setting_values(input, dft_settings_inputs)
    for (id in names(pending$columns)) if (is.null(values[[id]])) values[[id]] <- pending$columns[[id]]
    points <- c(input$slicing_point_left, input$slicing_point_right)
    if (!is.null(pending$slicing)) values$slicing_points <- pending$slicing else
      if (!is.null(quiet(slicing_range())) && length(points) == 2) values$slicing_points <- points
    n <- or_default(input$num_pareto_slices, 0)
    thresholds <- unlist(lapply(seq_len(n), function(i) input[[paste0("slider_", i)]]))
    if (!is.null(pending$thresholds)) values$piecewise_thresholds <- pending$thresholds$values else
      if (n > 0 && length(thresholds) == n) values$piecewise_thresholds <- thresholds
    # (only when off: a file without it is of counts above the threshold, as those of earlier versions are)
    if (!tool$counts_above()) values$export_counts_above_threshold <- FALSE
    values
  }
  sign_off$setup(
    dft_settings_tool, dft_settings_version, "distribution_fitting_settings.txt", settings_values,
    files = function() if (!identical(input$data_source, "example")) list(file1 = input$file1) else list(),
    # (the Limits factors tab counts once limits are asked for: its report section is then written)
    compared = function(values) {
      settings_without_part(values, "ilf_", nzchar(trimws(or_default(values$ilf_limits, ""))) || length(values$ilf_basic) == 1 && !is.na(values$ilf_basic))
    },
    # (an analysis run on data replaced since has no results of this work)
    results = function() {
      counts <- if (current_run("execute_freq_analysis")) quiet(tool$freq_moments())
      list(`Mean claim count` = counts$mean, `Variance of the claim count` = counts$variance,
           `Mean claim size` = if (current_run("execute_sev_analysis")) quiet(mean(tool$sev_input()$claims)))
    },
    page = distribution_fitting_tool_UI,
    labels = list(slicing_points = "Slicing points", piecewise_thresholds = "Piecewise thresholds",
                  export_counts_above_threshold = "Claim counts of the claims above the threshold")
  )
  output$save_settings <- downloadHandler(filename = function() "distribution_fitting_settings.txt",
                                          content = function(file) sign_off$save(file))

  observeEvent(input$load_settings, {
    v <- load_settings_values(input$load_settings$datapath, dft_settings_tool, dft_settings_version, input$load_settings$name)
    if (is.null(v)) return()
    sign_off$load(v)
    # the choices of the radio buttons and selects, as the page offers them
    choices <- tool_input_choices("distribution", distribution_fitting_tool_UI)
    ok <- Filter(function(id) setting_usable(v[[id]], dft_settings_inputs[[id]], choices[[id]]), names(dft_settings_inputs))
    for (id in ok) update_setting_input(session, id, dft_settings_inputs[[id]], v[[id]])

    # the data the settings read: a change of example, or of the options a file is read with,
    # reads the data again, and its columns are chosen then
    now <- function(id) if (id %in% ok) v[[id]] else input[[id]]
    source <- or_default(now("data_source"), "upload")
    data_changes <- if (identical(source, "example")) {
      !identical(source, input$data_source) || !identical(now("example"), input$example)
    } else {
      !identical(source, input$data_source) || is.null(input$file1) ||
        !all(vapply(c("data_includes_header", "sep", "dec", "quote"), function(id) identical(now(id), input[[id]]), logical(1)))
    }
    columns <- v[intersect(ok, names(dft_settings_inputs)[dft_settings_inputs == "column"])]
    present <- if (!data_changes) tryCatch(names(data()), error = function(e) NULL)
    if (!data_changes && !is.null(present)) {
      # (the optional columns of the exposure curve tab may be "none")
      for (id in names(columns)) if (columns[[id]] %in% c(present, "none")) updateSelectizeInput(session, id, selected = columns[[id]])
      pending$columns <- list()
    } else {
      pending$columns <- columns
    }

    tool$load_counts_above(!isFALSE(v$export_counts_above_threshold))

    # the slicing points and thresholds are set when their analysis runs next
    points <- v$slicing_points
    pending$slicing <- if (is.numeric(points) && length(points) == 2 && all(is.finite(points)) && points[1] < points[2]) points
    thresholds <- v$piecewise_thresholds
    pending$thresholds <- if (is.numeric(thresholds) && length(thresholds) > 0 && all(is.finite(thresholds))) {
      list(values = thresholds, run = isolate(input$execute_piecewise_sev_analysis))
    }

    showNotification(paste0("Loaded the settings of ", input$load_settings$name, ".",
                            if (identical(source, "upload") && is.null(input$file1)) " Upload the data file to apply its columns.",
                            " Click Run analysis on each tab to fit with them."),
                     type = "message", duration = 8)
  })

  list()
}

# The report tab of the distribution fitting tool: its outputs and observers. `tool` holds what the
# earlier tabs define; the tab returns what it defines, for the tabs after it.
dft_server_report <- function(input, output, session, tool) {
  current_run <- tool$current_run
  charts <- tool$charts
  data <- tool$data
  data_name <- tool$data_name
  freq_input <- tool$freq_input
  freq_moments <- tool$freq_moments
  freq_suggested <- tool$freq_suggested
  freq_table <- tool$freq_table
  has_data <- tool$has_data
  piecewise_input <- tool$piecewise_input
  piecewise_ready <- tool$piecewise_ready
  piecewise_sev_data <- tool$piecewise_sev_data
  piecewise_table <- tool$piecewise_table
  piecewise_distance <- tool$piecewise_distance
  piecwise_pareto_mu <- tool$piecwise_pareto_mu
  sev_cte <- tool$sev_cte
  sev_hill_text <- tool$sev_hill_text
  sev_input <- tool$sev_input
  sev_table <- tool$sev_table
  sliced_input <- tool$sliced_input
  sliced_table <- tool$sliced_table
  slicing_points <- tool$slicing_points
  exposure_fit <- tool$exposure_fit
  exposure_input <- tool$exposure_input
  exposure_table <- tool$exposure_table
  destruction_note <- tool$destruction_note

  analyses <- c(frequency = "execute_freq_analysis", severity = "execute_sev_analysis",
                sliced = "execute_sliced_sev_analysis", piecewise = "execute_piecewise_sev_analysis",
                exposure = "execute_exposure_analysis")
  ran <- function(analysis) has_data() && current_run(analyses[[analysis]])
  # (an analysis run on data, or with policy limits, replaced since is left out of the report)
  stale <- function() has_data() && any(vapply(analyses, function(b) isTruthy(input[[b]]) && !current_run(b), logical(1)))

  # (the data comes first: with it changed, every analysis has to run again)
  what_changed <- function() {
    changes <- unlist(lapply(analyses, function(b) if (isTruthy(input[[b]])) tool$changed_since(b)))
    if ("The data has changed" %in% changes) "data has" else if (any(grepl("^The policy limits", changes))) "policy limits have" else "columns or options have"
  }

  output$report_download <- renderUI({
    if (!any(vapply(names(analyses), ran, logical(1)))) {
      return(netsimr_help(if (stale()) paste("The", what_changed(), "changed since the analyses were run: run them again for a report.") else
        "Run an analysis on its tab, and its fits can be saved here as a report."))
    }
    tagList(
      div(class = "netsimr-downloads", netsimr_report_button("download_report")),
      if (stale()) netsimr_help(paste("Analyses run before the", sub(" ha(s|ve)$", "", what_changed()), "changed are left out: run them again to include them."))
    )
  })

  # what the report shows: each analysis run, as on its tab; one that cannot be shown (its fit failed, or its points are not
  # usable) is the error that says why, which the report lists
  report_data <- function() {
    figure <- function(id, title, note = NULL) c(charts[[id]], list(title = title, note = note))
    count <- function(n) format(n, big.mark = ",", scientific = FALSE)
    left_out <- function(n) if (n > 0) count(n)
    df <- quiet(data())
    r <- list(source = quiet(data_name()), rows = if (!is.null(df)) nrow(df), columns = if (!is.null(df)) ncol(df))

    if (ran("frequency")) r$frequency <- netsimr_report_part({
      x <- freq_input()
      m <- freq_moments()
      suggested <- freq_suggested()
      list(
        settings = list(`Claim counts` = x$column, Weights = if (x$weighted) x$weights_column else "None",
                        `Rows left out` = left_out(x$dropped)),
        headline = list(label = "Suggested frequency", value = suggested$model, note = suggested$note),
        tiles = c(stats::setNames(list(netsimr_fmt_count(m$n)), if (x$weighted) "Weighted observations" else "Observations"),
                  list(Mean = netsimr_fmt(m$mean), Variance = netsimr_fmt(m$variance),
                       `Variance over mean` = if (m$mean > 0) netsimr_fmt(m$variance / m$mean, 3) else netsimr_dash)),
        table = freq_table(),
        charts = list(figure("freq_fit_plot", "Cumulative distribution"), figure("count_hist", "Histogram of the counts"))
      )
    })

    if (ran("severity")) r$severity <- netsimr_report_part({
      s <- sev_input()
      x <- s$claims
      table <- sev_table()
      hill <- quiet(sev_hill_text())
      list(
        settings = list(`Claim sizes` = s$column, `Reporting threshold` = if (s$threshold > 0) netsimr_amount(s$threshold) else "None",
                        `Policy limits` = s$limits, `Claims at their limits` = if (any(s$censored)) count(sum(s$censored)),
                        `Rows left out` = left_out(s$dropped)),
        headline = if (!is.null(table$best)) list(label = "Suggested severity", value = table$rows[[table$best]][[1]],
                                                  note = "Lowest AIC"),
        tiles = list(Claims = count(length(x)), Mean = netsimr_amount(mean(x), scale = dft_mean_scale(x)), Median = netsimr_amount(median(x), scale = dft_mean_scale(x)),
                     `Coefficient of variation` = netsimr_fmt(sd(x) / mean(x), 3), `Largest claim` = netsimr_amount(max(x), scale = x)),
        table = table,
        # (the cumulative distributions across the page: their legend names eight models)
        charts = list(c(figure("sev_fit_plot", "Cumulative distribution"), wide = TRUE),
                      figure("sev_hist", "Histogram of the claim sizes"), figure("sev_qq_plot", "Q-Q plot"),
                      figure("sev_pp_plot", "P-P plot")),
        cte = sev_cte(),
        hill = if (!is.null(hill)) figure("sev_hill_plot", "Hill plot", hill)
      )
    })

    if (ran("sliced")) r$sliced <- netsimr_report_part({
      s <- sliced_input()
      x <- s$claims
      points <- slicing_points()
      table <- sliced_table()
      list(
        settings = list(`Claim sizes` = s$column, `First slicing point` = netsimr_amount(points[1]),
                        `Second slicing point` = netsimr_amount(points[2]), `Policy limits` = if (any(s$censored)) s$limits,
                        `Claims at their limits` = left_out(sum(s$censored)), `Rows left out` = left_out(s$dropped)),
        headline = if (!is.null(table$best)) list(label = "Closest sliced model", value = table$rows[[table$best]][[1]],
                                                  note = "Smallest K-S distance"),
        tiles = list(Claims = count(length(x)), `Above the first point` = count(sum(x > points[1])),
                     `Above the second point` = count(sum(x > points[2]))),
        table = table, text_cols = 1:2,
        charts = list(figure("sliced_sev_cdf_plot", "Cumulative distribution"), figure("mean_excess_func_plot", "Mean excess function"))
      )
    })

    if (ran("piecewise")) r$piecewise <- netsimr_report_part({
      piecewise_ready()
      s <- piecewise_input()
      x <- piecewise_sev_data()
      mu <- piecwise_pareto_mu()
      ks <- netsimr_fmt(piecewise_distance(), 3)
      list(
        settings = list(`Claim sizes` = s$column, Thresholds = paste(netsimr_amount(mu[-1]), collapse = "; "),
                        `Policy limits` = if (any(s$censored)) s$limits, `Claims at their limits` = left_out(sum(s$censored)),
                        `Rows left out` = left_out(s$dropped)),
        headline = list(label = "Piecewise Pareto", value = ks, note = "K-S distance"),
        tiles = list(Claims = count(length(x)), Layers = as.character(length(mu)), `K-S distance` = ks),
        table = piecewise_table(),
        charts = list(figure("piecewise_pareto_cdf_plot", "Cumulative distribution"))
      )
    })

    if (ran("exposure")) r$exposure <- netsimr_report_part({
      fit <- exposure_fit()
      rates <- exposure_input()
      column <- function(id) if (is.null(rates$columns[[id]]) || identical(rates$columns[[id]], "none")) "None" else rates$columns[[id]]
      list(
        settings = list(Losses = column("loss"), `Sum insured` = column("sum_insured"), Deductible = column("deductible"),
                        Limit = column("limit"), `Bootstrap samples` = if (!is.null(fit$boot)) count(nrow(fit$boot)) else "None",
                        `Rows left out` = left_out(rates$dropped)),
        headline = list(label = "Exposure curve", value = paste0("b ", netsimr_fmt(fit$b, 4), ", g ", netsimr_fmt(fit$g, 4)),
                        note = paste("Nearest Swiss Re c", netsimr_fmt(fit$swiss_re$c, 3))),
        tiles = list(Losses = count(fit$n), `Total losses` = count(fit$total_losses), Censored = count(fit$censored),
                     `Probability of a total loss` = netsimr_percent(fit$total_loss_probability, 2),
                     `Nearest Swiss Re c` = netsimr_fmt(fit$swiss_re$c, 3)),
        table = exposure_table(),
        charts = list(figure("exposure_curve_plot", "Exposure curve"), figure("destruction_cdf_plot", "Destruction rates", destruction_note()))
      )
    })

    # (the factors of the limits asked for; those the tab starts with are only an example)
    if (length(netsimr_amount_list(input$ilf_limits)$values) || is.finite(netsimr_input_number(input$ilf_basic))) r$limits <- netsimr_report_part({
      f <- tool$ilf()
      top <- f$table[nrow(f$table), ]
      list(
        settings = list(Model = f$model, `Claim sizes` = f$data$column, `Basic limit` = netsimr_amount(f$basic),
                        `Expense per claim` = if (f$expense > 0) netsimr_amount(f$expense) else "None"),
        headline = list(label = "Largest limit's factor", value = netsimr_fmt_fixed(top$factor), note = paste(netsimr_amount(top$limit), "against", netsimr_amount(f$basic))),
        table = tool$ilf_table(),
        charts = list(c(figure("ilf_plot", "Factors by limit"), wide = TRUE))
      )
    })
    r
  }

  output$download_report <- downloadHandler(
    filename = function() "distribution_fitting_report.html",
    content = function(file) write_distribution_report(file, report_data(), sign_off = tool$sign_off$report())
  )

  list(analyses = analyses, ran = ran, report_data = report_data)
}
