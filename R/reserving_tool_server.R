#' Server function of the reserving tool
#'
#' @description Builds the triangle from the example or the uploaded file, fits
#'   the chain ladder with the user's development settings, computes the
#'   ultimates of each method with the premiums and loss ratios of each origin,
#'   and runs the bootstrap; paired with \code{reserving_tool_UI} by
#'   \code{\link{run_shiny_reserving_tool}}.
#' @param input Input for the server function.
#' @param output Output for the server function.
#' @param session Session for the server function.
#' @return Called by shiny for its side effects, the outputs and observers of a
#'   session; the value is not used.
#' @keywords internal
#' @import shiny
reserving_tool_Server <- function(input, output, session) {


  # the value of an expression, or a message in place of the outputs that use it (the methods'
  # warnings about a thin triangle are left out: the tool says what it can do with one)
  checked <- function(expr) netsimr_checked(suppressWarnings(expr))

  # what a loaded settings file sets once its triangle shows: the columns of an uploaded file
  # (loaded$columns), and the periods used, the tail curve's first factor and the link ratios
  # left out (loaded$pending)
  loaded <- new.env(parent = emptyenv())
  loaded$columns <- list()
  loaded$pending <- NULL
  # whether the length of a development period was chosen, by the user or a settings file, and so
  # does not follow the data
  loaded$period_chosen <- FALSE
  # each origin's premium, a priori loss ratio and method from a loaded settings file, by label:
  # for the first triangle after the load, whose data (`data`) it then holds
  loaded_origins <- reactiveVal(NULL)
  # the loss ratio and method for all origins that a loaded file sets, which must then
  # not overwrite the file's values of each origin
  own_updates <- netsimr_own_updates()
  # the valuations of the settings files loaded, the latest file's first
  recorded <- reactiveVal(list())

  # who prepared and reviewed the work (R/sign_off.R), of the settings and files the last tab gives it
  sign_off <- netsimr_sign_off_server(input, output, session)

  # the tabs, each a function of its own (below), in the order of what they use of each other
  tool <- list(checked = checked, loaded = loaded, loaded_origins = loaded_origins,
               own_updates = own_updates, recorded = recorded, sign_off = sign_off)
  tool <- c(tool, rsv_server_data(input, output, session, tool))
  tool <- c(tool, rsv_server_development(input, output, session, tool))
  tool <- c(tool, rsv_server_development_results(input, output, session, tool))
  tool <- c(tool, rsv_server_ultimates(input, output, session, tool))
  tool <- c(tool, rsv_server_roll_forward(input, output, session, tool))
  tool <- c(tool, rsv_server_more_methods(input, output, session, tool))
  tool <- c(tool, rsv_server_average_cost(input, output, session, tool))
  tool <- c(tool, rsv_server_large(input, output, session, tool))
  tool <- c(tool, rsv_server_one_year(input, output, session, tool))
  tool <- c(tool, rsv_server_uncertainty(input, output, session, tool))
  tool <- c(tool, rsv_server_ifrs17(input, output, session, tool))
  tool <- c(tool, rsv_server_paid_incurred(input, output, session, tool))
  tool <- c(tool, rsv_server_report(input, output, session, tool))
  tool <- c(tool, rsv_server_settings(input, output, session, tool))
  # every reactive of the tabs under its own name here too, where tests of the server find it
  list2env(tool, environment())
  invisible(NULL)
}

# The Data tab of the reserving tool: its outputs and observers. `tool` holds what the
# earlier tabs define; the tab returns what it defines, for the tabs after it.
rsv_server_data <- function(input, output, session, tool) {
  checked <- tool$checked
  loaded <- tool$loaded
  own_updates <- tool$own_updates

  # the columns a loaded settings file names, sent to the page and not yet reported by it: until they
  # are, the triangle is of other columns, and what the file has for its own must wait
  coming <- netsimr_replaced_inputs(input)
  column_ids <- names(rsv_settings_inputs)[rsv_settings_inputs == "column"]
  columns_settled <- reactive(all(vapply(column_ids, function(id) is.null(input[[id]]) || !is.null(coming$value(id)), logical(1))))

  file_options <- list(header = "data_includes_header", sep = "sep", dec = "dec", quote = "quote")
  upload_data <- reactive({
    netsimr_read_upload(input, input$file1, file_options,
                        "Upload a data file, or choose an example.", min_columns = 2)
  })

  # the columns of the file whose layout was last guessed
  laid_out <- reactiveVal(NULL)

  # offer the file's columns, guessing each from the names (a column the user chose is kept
  # while the file has it)
  observeEvent(upload_data(), {
    df <- upload_data()
    columns <- names(df)
    # (a column of loss ratios is not the amounts, which "loss" would take it for)
    loss_ratio_guess <- or_default(netsimr_guess_column(columns, rsv_loss_ratio_pattern), "none")
    numbers <- setdiff(netsimr_numeric_columns(df, or_default(input$dec, ".")), loss_ratio_guess)
    # (nor is the number of claims, which is looked at after the other columns)
    count_pattern <- "count|number.?of|claims?_?(no|num)|^n_|_n$"
    numbers <- numbers[order(grepl(count_pattern, numbers, ignore.case = TRUE))]
    # a column named in a loaded settings file, then the one the user chose, then a guess
    wanted <- loaded$columns
    keep <- function(id, guess) {
      if (!is.null(wanted[[id]]) && wanted[[id]] %in% c("none", columns)) return(wanted[[id]])
      current <- input[[id]]
      if (!is.null(current) && current %in% columns) current else guess
    }
    sent <- setdiff(names(wanted), "listing_filter_value")
    coming$replace(sent[vapply(sent, function(id) wanted[[id]] %in% c("none", columns) && !identical(wanted[[id]], input[[id]]), logical(1))])
    guess <- rsv_guess_columns(columns, numbers)
    origin <- keep("origin_col", guess[["origin"]])
    # columns without a telling name before the incurred claims and the premium, which are guessed below: a premium
    # taken for the development period or the amounts would be read as a period of a table with a row per origin
    premium_pattern <- rsv_premium_pattern
    incurred_pattern <- "incurred|reported"
    plain_first <- function(x) x[order(grepl(premium_pattern, x, ignore.case = TRUE), grepl(incurred_pattern, x, ignore.case = TRUE))]
    # the amount is guessed before a development column without a telling name, which then is
    # not the amounts (in a claims listing, which has no development column, it was "paid")
    amount_pattern <- "paid|incurred|amount|claim|loss|value|cost"
    amount_guess <- netsimr_guess_column(numbers, amount_pattern, c(origin, if (!is.na(guess[["development"]])) guess[["development"]]))
    others <- plain_first(setdiff(numbers, c(origin, amount_guess)))
    development <- keep("development_col", or_default(
      if (!is.na(guess[["development"]]) && !identical(guess[["development"]], origin)) guess[["development"]],
      if (length(others)) others[1] else setdiff(numbers, origin)[1]
    ))
    # a column other than the origin and development, or else the amount guessed (a claims
    # listing, which has no development column)
    rest <- plain_first(setdiff(numbers, c(origin, development)))
    value <- keep("value_col", or_default(netsimr_guess_column(numbers, amount_pattern, c(origin, development)),
                                          if (length(rest)) rest[1] else amount_guess))
    # (a development column without a telling name was only what was left, as in a claims listing, which has none:
    # it can still be the premium or the incurred claims)
    named_development <- if (!is.na(guess[["development"]])) development
    premium_guess <- or_default(netsimr_guess_column(numbers, premium_pattern, c(origin, named_development, value)), "none")
    premium <- keep("premium_col", premium_guess)
    incurred <- keep("incurred_col", or_default(netsimr_guess_column(numbers, incurred_pattern, c(origin, named_development, value, premium)),
                                                "none"))
    updateSelectizeInput(session, "origin_col", choices = columns, selected = origin)
    updateSelectizeInput(session, "development_col", choices = columns, selected = development)
    updateSelectizeInput(session, "value_col", choices = columns, selected = value)
    updateSelectizeInput(session, "premium_col", choices = c("None" = "none", columns), selected = premium)
    updateSelectizeInput(session, "loss_ratio_col", choices = c("None" = "none", columns),
                         selected = keep("loss_ratio_col", loss_ratio_guess))
    updateSelectizeInput(session, "incurred_col", choices = c("None" = "none", columns), selected = incurred)
    counts_guess <- or_default(netsimr_guess_column(numbers, count_pattern, c(origin, development, value, premium, incurred)), "none")
    updateSelectizeInput(session, "counts_col", choices = c("None" = "none", columns), selected = keep("counts_col", counts_guess))
    # a claims listing: its date columns, the claim column and a column to keep rows by
    dates <- netsimr_date_columns(df)
    # a file with two of them and no development period can only be a listing (the user can still choose another
    # layout, which the same file read again leaves alone)
    if (length(wanted) == 0 && !identical(columns, laid_out()) && length(dates) >= 2 && is.na(guess[["development"]]) &&
        identical(input$layout, "long")) {
      updateRadioButtons(session, "layout", selected = "listing")
      showNotification("The file has two columns of dates and no development period: it is read as a claims listing, a row per payment.",
                       type = "message", duration = 10)
    }
    laid_out(columns)
    date_guess <- function(pattern, avoid = NULL) or_default(netsimr_guess_column(dates, pattern, avoid), setdiff(dates, avoid)[1])
    listing_origin <- keep("listing_origin_col", or_default(or_default(netsimr_guess_column(dates, "loss|accident|occur|incep|underwrit"), date_guess("report|notif")),
                                                            columns[1]))
    # (a report date is not the transaction's, and comes before it in a listing with both, as the claims simulator's)
    listing_date <- keep("listing_date_col", or_default(or_default(netsimr_guess_column(dates, "pay|trans|valu|movement|booked", listing_origin),
                                                                   date_guess("date", listing_origin)),
                                                        setdiff(columns, listing_origin)[1]))
    claim_guess <- or_default(netsimr_guess_column(columns, "claim.?(id|no|num|ref)|^claim$|^id$"), "none")
    updateSelectizeInput(session, "listing_origin_col", choices = columns, selected = listing_origin)
    updateSelectizeInput(session, "listing_date_col", choices = columns, selected = listing_date)
    updateSelectizeInput(session, "listing_claim_col", choices = c("None" = "none", columns), selected = keep("listing_claim_col", claim_guess))
    updateSelectizeInput(session, "listing_filter_col", choices = c("None" = "none", columns), selected = keep("listing_filter_col", "none"))
  }, priority = 20)
  # the values of the column rows are kept by (a loaded settings file's value, while the column has it)
  observeEvent(list(upload_data(), input$listing_filter_col), {
    df <- upload_data()
    column <- input$listing_filter_col
    if (is.null(column) || !(column %in% names(df))) {
      updateSelectizeInput(session, "listing_filter_value", choices = character(0))
      return()
    }
    choices <- sort(unique(as.character(df[[column]][!is.na(df[[column]])])))
    wanted <- loaded$columns$listing_filter_value
    current <- input$listing_filter_value
    selected <- if (!is.null(wanted) && wanted %in% choices) wanted else if (!is.null(current) && current %in% choices) current else choices[1]
    if (identical(selected, wanted) && !identical(selected, current)) coming$replace("listing_filter_value")
    updateSelectizeInput(session, "listing_filter_value", choices = utils::head(choices, 1000), selected = selected)
  }, priority = 20)

  # the triangle and premiums, and the data they come from
  data_input <- reactive({
    if (identical(input$data_source, "upload")) {
      df <- upload_data()
      if (identical(input$layout, "listing")) {
        validate(netsimr_need_amount(input, "listing_large_loss", "the large loss"))
        df <- netsimr_claims_as_written(df, input$listing_claim_col, input, input$file1, file_options)
      }
      premium <- input$premium_col
      incurred <- input$incurred_col
      loss_ratio <- input$loss_ratio_col
      result <- checked(rsv_upload_input(
        df, or_default(input$layout, "long"), input$origin_col, input$development_col, input$value_col,
        premium = if (!identical(premium, "none")) premium, loss_ratio = if (!identical(loss_ratio, "none")) loss_ratio,
        cumulative = !identical(input$cumulative, "incremental"),
        dec = or_default(input$dec, "."), incurred = if (!identical(incurred, "none")) incurred,
        listing = list(origin = input$listing_origin_col, date = input$listing_date_col,
                       origin_period = input$listing_origin_period, development_period = input$listing_development_period,
                       valuation = input$listing_valuation, values = input$listing_values, claim = input$listing_claim_col,
                       large_loss = input$listing_large_loss, large_losses = input$listing_large_losses,
                       filter = input$listing_filter_col, filter_value = input$listing_filter_value),
        counts = if (!identical(input$counts_col, "none")) input$counts_col
      ))
      checked(reserving_check_triangle(result$triangle))
      c(result[setdiff(names(result), "description")], list(data = df, description = result$description, source = input$file1$name))
    } else {
      example <- or_default(input$example, "raa")
      c(rsv_example_input(example), list(source = names(rsv_examples)[match(example, rsv_examples)]))
    }
  })
  observeEvent(data_input()$unnamed, {
    unnamed <- data_input()$unnamed
    showNotification(paste0(if (length(unnamed) == 1) "The column " else "The columns ", paste(utils::head(unnamed, 5), collapse = ", "), if (length(unnamed) == 1) " is" else " are",
                            " read as claims of a development period, though the name has no number as the others' have. If it is the premium or the loss ratio, choose it as that."),
                     type = "warning", duration = 15)
  })
  triangle <- reactive(data_input()$triangle)
  data_premium <- reactive({
    p <- data_input()$premium
    if (is.null(p)) rep(NA_real_, nrow(triangle())) else p
  })
  # each origin's a priori loss ratio in the data, in percent
  data_prior <- reactive({
    p <- data_input()$prior
    if (is.null(p)) rep(NA_real_, nrow(triangle())) else p
  })

  # the length of a development period in years: what the data says it is (a claims listing's, or that
  # of origins named as months or quarters; NULL when it does not say), which a new triangle sets
  # unless a length was chosen, and the one in use
  data_period <- reactive(or_default(data_input()$development_period, reserving_label_period(triangle())))
  period_default <- reactive(rsv_period_choice(or_default(data_period(), 1)))
  observeEvent(input$period_length, {
    if (!own_updates$is_echo("period_length", input$period_length)) loaded$period_chosen <- TRUE
  }, ignoreInit = TRUE)
  observeEvent(period_default(), {
    if (loaded$period_chosen || identical(period_default(), or_default(input$period_length, "1"))) return()
    own_updates$expect("period_length", period_default())
    updateSelectInput(session, "period_length", selected = period_default())
  })
  period_length <- reactive(or_default(suppressWarnings(as.numeric(or_default(input$period_length, period_default()))), 1))

  output$data_overview <- renderUI({
    tri <- triangle()
    checked <- reserving_check_triangle(tri)
    latest <- tri[cbind(seq_len(nrow(tri)), checked$latest)]
    premium <- data_premium()
    div(
      class = "dft-stats",
      netsimr_stat_tile("Source", div(class = "dft-file-name", data_input()$source), icon_name = "file-lines",
                    note = if (!is.null(data_input()$incurred)) "With incurred claims" else
                      if (!is.null(data_input()$incurred_problem)) "Incurred column left out: see the Paid & incurred tab"),
      netsimr_stat_tile("Origins", format(nrow(tri), big.mark = ",", scientific = FALSE), icon_name = "calendar",
                    note = paste(rownames(tri)[1], "to", rownames(tri)[nrow(tri)])),
      netsimr_stat_tile("Development periods", format(ncol(tri), big.mark = ",", scientific = FALSE), icon_name = "arrow-right"),
      netsimr_stat_tile("Latest diagonal", netsimr_amount(sum(latest)), icon_name = "layer-group"),
      netsimr_stat_tile("Premium", if (all(is.na(premium))) "None" else netsimr_amount(sum(premium, na.rm = TRUE)), icon_name = "coins",
                    note = if (anyNA(premium) && !all(is.na(premium))) "Some origins have none")
    )
  })

  output$triangle_table <- renderUI(rsv_triangle_table(triangle(), note = data_input()$description))
  output$incremental_table <- renderUI(rsv_triangle_table(rsv_increments(triangle()),
                                                          note = "Each period's claims: the change in the cumulative claims."))
  output$data_table <- renderUI(netsimr_data_preview(data_input()$data, 100))

  list(upload_data = upload_data, data_input = data_input, triangle = triangle, data_premium = data_premium,
       data_prior = data_prior, columns_settled = columns_settled, data_period = data_period, period_length = period_length)
}

# The Development factors tab of the reserving tool: its outputs and observers. `tool` holds what the
# earlier tabs define; the tab returns what it defines, for the tabs after it.
rsv_server_development <- function(input, output, session, tool) {
  checked <- tool$checked
  loaded <- tool$loaded
  triangle <- tool$triangle

  # each new triangle starts with every link ratio included (or those of a loaded settings
  # file left out), with the period choices it allows, and with new inputs for its origins;
  # the same triangle read again (another premium column) keeps them, unless a settings file
  # loaded meanwhile has choices for it
  excluded <- reactiveVal(NULL)
  # the factors entered by judgement and their reasons, by factor, as a settings file or a new
  # triangle sets them. Their inputs get new ids (`id`) each time, so that what was typed for
  # other factors is never read for these
  entered_start <- reactiveVal(list(id = 0, factors = numeric(0), reasons = character(0)))
  set_entered <- function(factors = NULL, reasons = NULL) {
    start <- rsv_entered_settings(factors, reasons)
    entered_start(c(list(id = isolate(entered_start())$id + 1), start))
  }
  factor_id <- function(kind, j) paste0("entered_", kind, "_", entered_start()$id, "_", j)
  last_triangle <- NULL
  # the same claims with another cap on the large ones or another valuation date are the work in hand, whose choices stay with
  # their origins and factors, as those of a settings file do. Other columns, periods or rows give other claims
  claims_key <- function() {
    if (!identical(input$data_source, "upload") || !identical(input$layout, "listing")) return(NULL)
    ids <- setdiff(names(rsv_settings_inputs)[grepl("^listing_", names(rsv_settings_inputs))], c("listing_valuation", "listing_large_loss", "listing_large_losses"))
    lapply(stats::setNames(nm = c(ids, "value_col", "incurred_col", "data_includes_header", "sep", "dec", "quote", "file1")),
           function(id) if (id == "file1") input$file1$datapath else input[[id]])
  }
  last_claims <- NULL
  # the choices of the triangle showing, kept as they are made: when another comes, its own are in their place
  loaded$showing <- list()
  observe({
    ex <- excluded()
    ratios <- reserving_link_ratios(triangle())
    req(identical(dim(ex), dim(ratios)))
    typed <- entered()
    loaded$showing$development <- list(
      periods = input$periods, tail_from = input$tail_from, exclusions = rsv_exclusion_labels(`dimnames<-`(ex, dimnames(ratios))),
      entered = typed$factors[!is.na(typed$factors)], reasons = typed$reasons[nzchar(typed$reasons)])
  }, priority = -10)
  generation <- reactiveVal(0)
  observeEvent(list(triangle(), tool$columns_settled()), {
    tri <- triangle()
    wanted <- if (tool$columns_settled()) loaded$pending
    if (identical(tri, last_triangle) && is.null(wanted)) return()
    claims <- claims_key()
    same_claims <- FALSE
    if (is.null(wanted) && !is.null(claims) && !is.null(last_triangle)) {
      if (identical(claims, last_claims)) {
        wanted <- loaded$showing$development
        tool$loaded_origins(loaded$showing$origins)
        same_claims <- TRUE
      } else if (identical(claims$file1, last_claims$file1) && rsv_has_choices(loaded$showing)) {
        showNotification("These are other claims of the file: the factors, link ratios, premiums, loss ratios and methods chosen before start again.",
                         type = "warning", duration = 12)
      }
    }
    # (what was entered for origins of other claims is not theirs)
    if (!same_claims) loaded$showing$origins <- NULL
    last_claims <<- claims
    last_triangle <<- tri
    generation(isolate(generation()) + 1)
    ratios <- reserving_link_ratios(tri)
    diagonals <- reserving_ratio_diagonals(ratios, rowSums(!is.na(tri)))
    recent <- seq_len(max(diagonals - 1, 0))
    # (none when the link ratios are of one diagonal, as in a triangle of two origins)
    period_choices <- c("All" = "all", if (length(recent)) stats::setNames(recent, paste("Latest", recent)))
    tail_choices <- stats::setNames(seq_len(ncol(ratios)), colnames(ratios))
    if (!is.null(wanted)) loaded$pending <- NULL
    choose <- function(value, choices, default) if (!is.null(value) && as.character(value) %in% choices) as.character(value) else default
    excluded(rsv_exclusion_matrix(if (is.null(wanted)) character(0) else wanted$exclusions, ratios))
    set_entered(wanted$entered, wanted$reasons)
    updateSelectInput(session, "periods", choices = period_choices, selected = choose(wanted$periods, period_choices, "all"))
    updateSelectInput(session, "tail_from", choices = tail_choices, selected = choose(wanted$tail_from, tail_choices, "1"))
  }, priority = 10)

  observeEvent(input$ratio_toggle, {
    position <- input$ratio_toggle
    ex <- excluded()
    i <- as.integer(position$row)
    j <- as.integer(position$col)
    if (is.null(ex) || length(i) != 1 || length(j) != 1 || is.na(i) || is.na(j) || i > nrow(ex) || j > ncol(ex)) return()
    ex[i, j] <- !ex[i, j]
    # a factor needs a ratio: leaving out its last one would stop the chain ladder, and with
    # it the table whose ratios are clicked back in
    ratios <- tryCatch(reserving_link_ratios(triangle()), error = function(e) NULL)
    if (ex[i, j] && identical(dim(ratios), dim(ex)) && !any(!is.na(ratios[, j]) & ratios[, j] > 0 & !ex[, j])) {
      showNotification(paste0("The factor ", colnames(ratios)[j], " needs at least one link ratio: this is its last."),
                       type = "warning", duration = 6)
      return()
    }
    excluded(ex)
  })
  observeEvent(input$include_all, {
    ex <- excluded()
    if (!is.null(ex)) excluded(ex & FALSE)
  })

  periods_used <- reactive(if (is.null(input$periods) || identical(input$periods, "all")) NULL else as.integer(input$periods))

  tail_setting <- reactive({
    method <- or_default(input$tail_method, "none")
    if (method == "none") return(1)
    if (method == "factor") {
      validate(need(is.numeric(input$tail_factor) && isTRUE(input$tail_factor > 0), "Enter a tail factor above 0."))
      return(input$tail_factor)
    }
    method
  })

  # what is typed for each development factor, or what the inputs start with before they show
  entered <- reactive({
    labels <- colnames(reserving_link_ratios(triangle()))
    start <- entered_start()
    factors <- vapply(seq_along(labels), function(j) {
      x <- input[[factor_id("factor", j)]]
      if (is.null(x)) x <- unname(start$factors[labels[j]])
      if (length(x) == 1 && is.numeric(x)) as.numeric(x) else NA_real_
    }, numeric(1))
    reasons <- vapply(seq_along(labels), function(j) {
      x <- input[[factor_id("reason", j)]]
      if (is.null(x)) x <- unname(start$reasons[labels[j]])
      if (length(x) == 1 && !is.na(x)) trimws(as.character(x)) else ""
    }, character(1))
    list(factors = stats::setNames(factors, labels), reasons = stats::setNames(reasons, labels))
  })

  # the averages the factors are made with, and the whole choice of factors and tail: the
  # arguments of chain_ladder()
  average_settings <- reactive({
    ex <- excluded()
    if (!identical(dim(ex), dim(reserving_link_ratios(triangle())))) ex <- NULL
    list(average = or_default(input$average, "volume"), periods = periods_used(), exclude = ex,
         sigma = or_default(input$sigma, "log-linear"))
  })
  development_settings <- reactive({
    from <- suppressWarnings(as.integer(or_default(input$tail_from, 1)))
    typed <- entered()
    reasons <- typed$reasons[!is.na(typed$factors) & nzchar(typed$reasons)]
    tail_reason <- trimws(or_default(input$tail_reason, ""))
    if (nzchar(tail_reason) && !identical(or_default(input$tail_method, "none"), "none")) reasons <- c(reasons, tail = tail_reason)
    c(average_settings(), list(tail = tail_setting(), tail_from = if (is.na(from)) 1 else from, tail_periods = tail_periods(),
                               factors = if (!all(is.na(typed$factors))) typed$factors,
                               reasons = if (length(reasons)) reasons))
  })
  cl <- reactive(checked(do.call(chain_ladder, c(list(triangle()), development_settings()))))

  # the averages, whatever is entered in their place: the card of the inputs is drawn again
  # when these change, not when a factor is typed
  averages <- reactive(checked(do.call(chain_ladder, c(list(triangle()), average_settings())))$factors)
  # the chain ladder's IBNR with the averages alone, to show what the entered factors change
  averages_ibnr <- reactive({
    settings <- development_settings()
    if (is.null(settings$factors)) return(NULL)
    settings$factors <- settings$reasons <- NULL
    tryCatch(suppressWarnings(do.call(chain_ladder, c(list(triangle()), settings)))$total[["ibnr"]], error = function(e) NULL)
  })

  output$factor_inputs <- renderUI({
    f <- averages()
    entered_start()
    typed <- isolate(entered())
    head <- function(x, class = NULL) div(class = paste(c("dft-grid-head", class), collapse = " "), x)
    cell <- function(input, ...) netsimr_paste_cell(netsimr_hidden_label(input), ...)
    cells <- lapply(seq_along(f), function(j) {
      name <- names(f)[j]
      tagList(
        div(class = "rsv-origin-name", name),
        div(class = "rsv-origin-latest", rsv_ratio(f[[j]], 4)),
        cell(numericInput(factor_id("factor", j), paste("Factor entered for", name), value = typed$factors[[j]], min = 0, step = 0.001,
                          width = "100%"), j, 1, "ratio", "factors", name),
        cell(textInput(factor_id("reason", j), paste("Reason for the factor of", name), value = typed$reasons[[j]], width = "100%"),
             j, 2, "text", "reasons", name)
      )
    })
    netsimr_paste_grid(
      div(class = "rsv-origin-wrap rsv-factor-wrap",
          div(class = "rsv-origin-grid rsv-factor-grid",
              head("Factor"), head("Average", "rsv-origin-latest"), head("Your factor"), head("Reason"), cells)),
      "period", "periods", "To paste from Excel, copy a row or a column of factors, click the first box and press Ctrl+V.")
  })
  output$factor_note <- renderUI({
    s <- cl()$selections
    s <- s[s$entered & s$factor != "tail", ]
    if (!nrow(s)) return(p(class = "dft-table-note", "Every factor is the average of its link ratios."))
    without <- s$factor[!nzchar(s$reason)]
    other <- averages_ibnr()
    p(class = "dft-table-note", paste(c(
      paste0(nrow(s), " factor", if (nrow(s) > 1) "s", " entered: the chain ladder's IBNR is ", netsimr_amount(cl()$total[["ibnr"]]),
             if (!is.null(other)) paste0(", against ", netsimr_amount(other), " with the averages"), "."),
      if (length(without)) paste0("No reason is given for ", paste(without, collapse = ", "), ".")
    ), collapse = " "))
  })
  observeEvent(input$factors_clear, set_entered())

  # the periods a tail curve is extrapolated over
  tail_periods <- reactive({
    periods <- input$tail_periods
    if (!is.numeric(periods) || length(periods) != 1 || !is.finite(periods)) return(100)
    min(max(round(periods), 1), 1000)
  })

  # when the tail is paid, for the methods that need it: NULL for as its curve falls while the payments fall
  # with inflation, "curve" for always, or a number of periods
  tail_payments <- reactive({
    if (identical(or_default(input$tail_method, "none"), "none")) return(NULL)
    if (identical(input$tail_payment, "always")) return("curve")
    if (!identical(input$tail_payment, "even")) return(NULL)
    periods <- input$tail_payment_periods
    validate(need(is_number(periods) && isTRUE(periods >= 1 && periods <= 1000 && periods == round(periods)),
                  "Enter the periods the tail is paid over on the Development tab: a whole number from 1 to 1,000."))
    periods
  })

  list(excluded = excluded, last_triangle = last_triangle, generation = generation, periods_used = periods_used,
       tail_setting = tail_setting, cl = cl, tail_periods = tail_periods, tail_payments = tail_payments,
       entered = entered, set_entered = set_entered, factor_id = factor_id,
       development_settings = development_settings, averages_ibnr = averages_ibnr)
}

# What the Development tab shows of the factors chosen: the tails compared, the link ratios, Mack's tests, the back-test and the projection.
rsv_server_development_results <- function(input, output, session, tool) {
  checked <- tool$checked
  cl <- tool$cl
  development_settings <- tool$development_settings
  excluded <- tool$excluded
  periods_used <- tool$periods_used
  set_entered <- tool$set_entered
  tail_periods <- tool$tail_periods
  triangle <- tool$triangle

  # the tail factor of each curve, fitted to the factors of the Development tab, and of Clark's
  # growth curves (LDF method, with the truncation of the More methods tab), with the IBNR each
  # gives the chain ladder: so the choice of a tail can be weighed against the others
  tail_options <- reactive({
    fit <- cl()
    from <- suppressWarnings(as.integer(or_default(input$tail_from, 1)))
    if (is.na(from)) from <- 1
    n <- ncol(fit$triangle)
    truncation <- input$clark_truncation
    truncation <- if (is.numeric(truncation) && length(truncation) == 1 && is.finite(truncation)) truncation else Inf
    untailed <- fit$by_origin$ultimate / fit$tail
    option <- function(name, expr) {
      value <- tryCatch(expr, error = function(e) e)
      if (inherits(value, "error")) return(data.frame(method = name, tail = NA_real_, ibnr = NA_real_, note = conditionMessage(value)))
      data.frame(method = name, tail = value, ibnr = sum(untailed * value) - fit$total[["latest"]], note = "")
    }
    rbind(
      option("No tail", 1),
      option(paste0("Exponential curve, from factor ", from), reserving_tail_curve(fit$factors, "exponential", from, tail_periods())$tail),
      option(paste0("Inverse power curve, from factor ", from),
             reserving_tail_curve(fit$factors, "inverse power", from, tail_periods())$tail),
      option(paste0("Bondy curve, from factor ", from), reserving_tail_curve(fit$factors, "bondy", from, tail_periods())$tail),
      option(paste0("Clark log-logistic", if (is.finite(truncation)) paste0(", truncated at ", truncation)),
             1 / clark_growth(triangle(), "loglogistic", truncation = truncation, origins = or_default(input$clark_origins, "accident"))$growth(n)),
      option(paste0("Clark Weibull", if (is.finite(truncation)) paste0(", truncated at ", truncation)),
             1 / clark_growth(triangle(), "weibull", truncation = truncation, origins = or_default(input$clark_origins, "accident"))$growth(n))
    )
  })

  output$tail_comparison <- renderUI({
    o <- tail_options()
    fit <- cl()
    rows <- lapply(seq_len(nrow(o)), function(i) {
      list(o$method[i], if (is.finite(o$tail[i])) rsv_ratio(o$tail[i], 4) else netsimr_dash,
           if (is.finite(o$ibnr[i])) netsimr_amount(o$ibnr[i], scale = o$ibnr) else netsimr_dash, o$note[i])
    })
    netsimr_table(c("Tail", "Tail factor", "Chain ladder IBNR", "Note"), rows,
              note = paste0("Each curve's tail beyond the last development period, the curves extrapolated over ",
                            tail_periods(), " periods; Clark's is the growth curve's share still to develop at the end ",
                            "of the triangle. The tail used now is ", rsv_ratio(fit$tail, 4), "."))
  })

  output$development_stats <- renderUI({
    fit <- cl()
    left_out <- sum(!is.na(fit$link_ratios) & !fit$used)
    tail_note <- if (!is.null(fit$tail_curve)) {
      paste(rsv_curve_label(fit$tail_curve$curve), "curve",
            if (isTRUE(fit$tail_curve$stopped)) "(the development has stopped)")
    } else if (fit$tail == 1) "No tail" else "Entered"
    div(
      class = "dft-stats",
      netsimr_stat_tile("Latest", netsimr_amount(fit$total[["latest"]]), icon_name = "layer-group"),
      netsimr_stat_tile("Ultimate", netsimr_amount(fit$total[["ultimate"]]), icon_name = "flag-checkered"),
      netsimr_stat_tile("IBNR", netsimr_amount(fit$total[["ibnr"]]), icon_name = "hourglass-half", accent = TRUE,
                    note = paste(netsimr_percent(fit$total[["developed"]]), "developed")),
      netsimr_stat_tile("Tail factor", rsv_ratio(fit$tail, 4), icon_name = "arrow-right-long", note = tail_note),
      netsimr_stat_tile("Ratios left out", format(left_out), icon_name = "filter",
                    note = paste("of", sum(!is.na(fit$link_ratios))))
    )
  })

  output$link_ratio_table <- renderUI({
    fit <- cl()
    ex <- excluded()
    if (!identical(dim(ex), dim(fit$link_ratios))) ex <- matrix(FALSE, nrow(fit$link_ratios), ncol(fit$link_ratios))
    periods <- periods_used()
    outside <- if (is.null(periods)) matrix(FALSE, nrow(ex), ncol(ex)) else
      !reserving_recent_ratios(fit$link_ratios, fit$latest_period, periods)
    rsv_link_ratio_table(fit, ex, outside)
  })

  output$development_notes <- renderUI({
    fit <- cl()
    periods <- periods_used()
    text <- paste0("Selected factors: ", rsv_average_words[[fit$average]], " of the link ratios",
                   if (!is.null(periods)) paste0(" of the latest ", periods, " calendar periods (the others are muted)"),
                   ", leaving out those struck through. Link ratios from claims of zero or less are left out.")
    p(class = "dft-table-note", paste(c(text, fit$notes), collapse = " "))
  })

  output$development_plot <- netsimr_chart(function(dark) rsv_development_chart(cl(), dark),
                                   alt = "Cumulative claims of each origin by development period, observed and projected")
  output$link_ratio_plot <- netsimr_chart(function(dark) rsv_link_ratio_chart(cl(), dark),
                                  alt = "Link ratios of each development period, with the selected factors")
  output$tail_plot <- netsimr_chart(function(dark) {
    fit <- cl()
    validate(need(!is.null(fit$tail_curve), "Choose a tail curve (exponential, inverse power or Bondy) to see it here."))
    rsv_tail_chart(fit, dark)
  }, alt = "Development factors and the fitted tail curve")

  # Mack's tests of the chain ladder's assumptions, on every link ratio of the triangle
  mack <- reactive(checked(mack_tests(cl()$triangle)))
  output$mack_tests_table <- renderUI({
    t <- mack()
    cal <- t$calendar$table
    cor <- t$correlation$table
    cor <- cor[cor$pairs >= 2, ]
    tagList(
      netsimr_table(c("Test", "Statistic", "Range", "Result"), rsv_mack_test_rows(t),
                    note = paste("Mack's (1994) tests, on every link ratio whatever the factors leave out. Calendar periods: in",
                                 "each column a link ratio is small or large against the column's median, and Z, the sum over",
                                 "the diagonals of the fewer of the two, is low when diagonals are mostly one or the other, as",
                                 "inflation or a change in case reserving makes them. Correlation: Spearman's rank correlation of",
                                 "neighbouring factors, averaged; the chain ladder assumes none.")),
      bslib::layout_columns(
          col_widths = bslib::breakpoints(sm = 12, lg = c(6, 6)), class = "mt-3",
          netsimr_table(c("Diagonal", "Small", "Large", "Z", "E[Z]"),
                        lapply(seq_len(nrow(cal)), function(i) list(format(cal$diagonal[i]), format(cal$small[i]), format(cal$large[i]),
                                                                    format(cal$z[i]), formatC(cal$mean[i], format = "f", digits = 2))),
                        note = "Each diagonal of link ratios, numbered by the calendar period it ends on."),
          netsimr_table(c("Factors", "Origins", "Rank correlation"),
                        lapply(seq_len(nrow(cor)), function(i) list(cor$factors[i], format(cor$pairs[i]),
                                                                    formatC(cor$t[i], format = "f", digits = 3))),
                        note = "Each pair of neighbouring factors, weighted by its origins less one."))
    )
  })

  # the back-test of factor choices on the latest diagonals, with the choice in use
  backtest <- reactive({
    fit <- cl()
    ex <- excluded()
    if (!identical(dim(ex), dim(fit$link_ratios))) ex <- NULL
    diagonals <- suppressWarnings(as.integer(or_default(input$backtest_diagonals, 3)))
    if (is.na(diagonals)) diagonals <- 3
    # (the latest 3 and 5 years of the origins, also when these are developed by quarter)
    step <- reserving_origin_step(rowSums(!is.na(fit$triangle)), ncol(fit$triangle))
    checked(backtest_development(fit$triangle, diagonals = diagonals, periods = c(NA, 3, 5) * step,
                                 selected = list(average = fit$average, periods = periods_used(), exclude = ex,
                                                 factors = development_settings()$factors, label = "Your selection")))
  })
  output$backtest_table <- renderUI({
    bt <- backtest()
    t <- bt$table
    rows <- lapply(seq_len(nrow(t)), function(i) {
      label <- if (t$selected[i]) tags$strong(t$choice[i]) else t$choice[i]
      list(if (is.na(t$rank[i])) netsimr_dash else format(t$rank[i]), label,
           if (is.finite(t$actual_to_expected[i])) rsv_ratio(t$actual_to_expected[i], 3) else netsimr_dash,
           if (is.finite(t$rmse[i])) netsimr_amount(t$rmse[i], scale = t$rmse) else netsimr_dash,
           if (is.finite(t$error[i])) netsimr_percent(t$error[i]) else netsimr_dash,
           if (is.finite(t$cdr[i])) netsimr_amount(t$cdr[i], scale = t$cdr) else netsimr_dash,
           if (is.finite(t$ibnr[i])) netsimr_amount(t$ibnr[i], scale = t$ibnr) else netsimr_dash)
    })
    problems <- unique(t$note[nzchar(t$note)])
    netsimr_table(c("Rank", "Choice", "Actual / expected", "RMSE", "Error", "CDR", "IBNR"), rows,
                  note = paste0(
                    "Each choice is fitted to the triangle without its latest ", bt$diagonals, " diagonal", if (bt$diagonals > 1) "s in turn",
                    " and predicts the next one; ranked by the root mean square of the cells' actual less expected ",
                    "development. Error: the absolute differences over the expected. CDR: the mean absolute change in the ",
                    "projected claims when the next diagonal comes in. IBNR: from the whole triangle, without a tail. The IBNR of ",
                    "the best ", min(bt$top, sum(!is.na(t$rank))), " runs from ", netsimr_amount(bt$ibnr_range[1]), " to ",
                    netsimr_amount(bt$ibnr_range[2]), ". The tail is not tested: no diagonal of the triangle reaches it.",
                    if (length(problems)) paste0(" Some choices cannot be fitted: ", paste(problems, collapse = " "))))
  })
  observeEvent(input$backtest_apply, {
    bt <- tryCatch(backtest(), error = function(e) NULL)
    if (is.null(bt)) return()
    if (any(bt$table$selected & bt$table$rank %in% min(bt$table$rank, na.rm = TRUE))) {
      return(showNotification("Your selection is already the top choice.", type = "message", duration = 5))
    }
    best <- bt$table[!is.na(bt$table$rank) & !bt$table$selected, , drop = FALSE][1, ]
    if (is.na(best$rank)) return()
    tri <- cl()$triangle
    periods <- if (is.na(best$periods)) NULL else best$periods
    updateRadioButtons(session, "average", selected = best$average)
    updateSelectInput(session, "periods", selected = if (is.null(periods)) "all" else as.character(periods))
    ratios <- reserving_link_ratios(tri)
    excluded(if (best$high_low) reserving_high_low(tri, periods) else
      matrix(FALSE, nrow(ratios), ncol(ratios), dimnames = dimnames(ratios)))
    set_entered()
    showNotification(paste0("Factors set to the top choice: ", best$choice, "."), type = "message", duration = 5)
  })

  output$projected_table <- renderUI({
    fit <- cl()
    full <- fit$full_triangle
    projected <- cbind(is.na(fit$triangle), TRUE)
    rsv_triangle_table(full, projected, note = paste("Projected values in italics; the ultimate includes the tail factor of",
                                                     rsv_ratio(fit$tail, 4), "."))
  })

  list(tail_options = tail_options, mack = mack, backtest = backtest)
}

# The Ultimates tab of the reserving tool: its outputs and observers. `tool` holds what the
# earlier tabs define; the tab returns what it defines, for the tabs after it.
rsv_server_ultimates <- function(input, output, session, tool) {
  checked <- tool$checked
  cl <- tool$cl
  data_premium <- tool$data_premium
  data_prior <- tool$data_prior
  generation <- tool$generation
  loaded_origins <- tool$loaded_origins
  own_updates <- tool$own_updates
  triangle <- tool$triangle

  # the inputs of each origin get new ids with each triangle, so values typed for another
  # triangle are never read for this one
  origin_id <- function(kind, i) paste0(kind, "_", generation(), "_", i)

  # whether the loss ratio for all origins was set after the data's own loss ratios, and so
  # takes their place
  prior_for_all <- reactiveVal(FALSE)
  observeEvent(data_prior(), prior_for_all(FALSE), priority = 5)

  # the defaults of each origin's inputs: those of a loaded settings file for an origin it
  # names, otherwise the data's premium and loss ratio, or the loss ratio for all origins,
  # and the method for all origins
  origin_defaults <- function(tri, premium, prior, method) {
    defaults <- list(premium = premium, prior = rep(if (is.null(prior)) NA_real_ else as.numeric(prior), nrow(tri)),
                     method = rep(method, nrow(tri)))
    in_data <- data_prior()
    if (!prior_for_all()) defaults$prior[is.finite(in_data)] <- in_data[is.finite(in_data)]
    saved <- loaded_origins()
    if (!is.null(saved$data)) {
      at <- match(rownames(tri), saved$label)
      known <- !is.na(at)
      defaults$premium[known] <- saved$premium[at[known]]
      defaults$prior[known] <- saved$prior[at[known]]
      defaults$method[known] <- ifelse(saved$method[at[known]] %in% rsv_methods, saved$method[at[known]], defaults$method[known])
    }
    defaults
  }

  origin_data <- function() list(triangle = triangle(), premium = data_premium(), prior = data_prior())
  # whether the data showing is what the loaded settings were saved with: the same example or file
  same_data <- function(saved) {
    if (isTRUE(saved$showing)) return(TRUE)
    if (!identical(input$data_source, "upload")) return(!identical(saved$source, "upload") && identical(saved$example, or_default(input$example, "raa")))
    isTRUE(unname(saved$fingerprint) == unname(tool$sign_off$data()$fingerprints["file1"]))
  }
  # gives the loaded values to the triangle showing. A premium or loss ratio that differs from the
  # data's own was typed over it when the data is the one the settings were saved with. Otherwise it
  # is an earlier one (last year's settings with this year's file), and the data's is used
  use_loaded_origins <- function() {
    saved <- loaded_origins()
    if (is.null(saved) || !is.null(saved$data)) return()
    now <- origin_data()
    if (!same_data(saved)) {
      at <- match(saved$label, rownames(now$triangle))
      for (kind in c("premium", "prior")) {
        own <- now[[kind]][at]
        other <- is.finite(own) & !(is.finite(saved[[kind]]) & abs(own - saved[[kind]]) <= 1e-9 * abs(own))
        told <- saved$label[other & is.finite(saved[[kind]])]
        saved[[kind]][other] <- own[other]
        if (length(told)) {
          showNotification(paste0("The data has ", if (kind == "premium") "premiums" else "loss ratios", " of its own that differ from those of the settings file, for ",
                                  if (length(told) > 5) paste(length(told), "origins") else paste(told, collapse = ", "), ": the data's are used."),
                           type = "warning", duration = 12)
        }
      }
    }
    saved$data <- now
    loaded_origins(saved)
  }
  # (once the choices that wait for the triangle were taken for it, just before). Another triangle has
  # none of the loaded values, as it has none of those typed, and another premium or loss ratio column
  # takes the place of what was loaded
  observeEvent(list(triangle(), data_premium(), data_prior(), tool$columns_settled()), {
    saved <- loaded_origins()
    if (is.null(saved)) return()
    if (is.null(saved$data)) {
      if (is.null(tool$loaded$pending)) use_loaded_origins()
      return()
    }
    now <- origin_data()
    if (identical(now, saved$data)) return()
    if (!identical(now$triangle, saved$data$triangle)) {
      loaded_origins(NULL)
      return()
    }
    at <- match(saved$label, rownames(now$triangle))
    for (kind in c("premium", "prior")) {
      changed <- !mapply(identical, now[[kind]], saved$data[[kind]])[at] %in% c(TRUE, NA)
      value <- now[[kind]][at]
      if (kind == "prior") value[!is.finite(value)] <- netsimr_input_number(input$prior_loss_ratio)
      saved[[kind]][changed] <- value[changed]
    }
    saved$data <- now
    loaded_origins(saved)
  }, priority = 9)

  # the defaults the inputs showing were drawn with (or were since set to), so that drawing
  # them again keeps what was typed or pasted: a value is only replaced when its default is new
  shown_origins <- new.env(parent = emptyenv())
  shown_origins$generation <- -1
  shown_origins$defaults <- NULL
  typed_or_default <- function(defaults) {
    values <- defaults
    if (identical(shown_origins$generation, generation())) {
      for (kind in names(defaults)) for (i in seq_along(defaults[[kind]])) {
        x <- input[[origin_id(kind, i)]]
        if (length(x) == 1 && identical(defaults[[kind]][i], shown_origins$defaults[[kind]][i])) values[[kind]][i] <- x
      }
    }
    shown_origins$generation <- generation()
    shown_origins$defaults <- defaults
    values
  }

  # sets a value of every origin (its loss ratio or method), in the defaults too: those of a
  # loaded settings file keep the rest of what the file has
  set_for_all <- function(kind, value) {
    saved <- loaded_origins()
    if (!is.null(saved)) {
      saved[[kind]][] <- value
      loaded_origins(saved)
    }
    if (!is.null(shown_origins$defaults)) shown_origins$defaults[[kind]][] <- value
  }

  output$origin_inputs <- renderUI({
    # (from the triangle, not the chain ladder: a factor changes nothing here)
    known <- checked(reserving_check_triangle(triangle()))
    tri <- known$triangle
    latest <- tri[cbind(seq_len(nrow(tri)), known$latest)]
    generation()
    defaults <- isolate(typed_or_default(origin_defaults(tri, data_premium(), input$prior_loss_ratio, or_default(input$method_all, "cl"))))
    head <- function(x) div(class = "dft-grid-head", x)
    cell <- function(input, ...) netsimr_paste_cell(netsimr_hidden_label(input), ...)
    cells <- lapply(seq_len(nrow(tri)), function(i) {
      o <- rownames(tri)[i]
      tagList(
        div(class = "rsv-origin-name", o),
        div(class = "rsv-origin-latest", netsimr_amount(latest[i], scale = latest)),
        cell(netsimr_amount_input(origin_id("premium", i), paste("Premium of", o), value = defaults$premium[i], min = 0),
             i, 1, "amount", "premiums", o),
        cell(numericInput(origin_id("prior", i), paste("A priori loss ratio of", o, "(%)"), value = defaults$prior[i], min = 0, step = 0.5,
                          width = "100%"), i, 2, "percent", "loss ratios", o),
        cell(selectInput(origin_id("method", i), paste("Method of", o), rsv_methods, selected = defaults$method[i], selectize = FALSE,
                         width = "100%"), i, 3, "choice", "methods", o)
      )
    })
    netsimr_paste_grid(
      div(class = "rsv-origin-wrap",
          div(class = "rsv-origin-grid",
              head("Origin"), div(class = "dft-grid-head rsv-origin-latest", "Latest"), head("Premium"), head("A priori LR (%)"),
              head("Method"), cells)),
      "origin", "origins", paste("To paste from Excel, copy one or more columns, click the box of the first origin and press Ctrl+V.",
                                 "With the origins in the first column, the values go to the origins they are for."))
  })

  observeEvent(input$prior_loss_ratio, {
    if (own_updates$is_echo("prior_loss_ratio", input$prior_loss_ratio)) return()
    prior_for_all(TRUE)
    set_for_all("prior", as.numeric(input$prior_loss_ratio))
    for (i in seq_len(nrow(triangle()))) updateNumericInput(session, origin_id("prior", i), value = input$prior_loss_ratio)
  }, ignoreInit = TRUE)
  observeEvent(input$method_all, {
    if (own_updates$is_echo("method_all", input$method_all)) return()
    set_for_all("method", input$method_all)
    for (i in seq_len(nrow(triangle()))) updateSelectInput(session, origin_id("method", i), selected = input$method_all)
  }, ignoreInit = TRUE)

  # each origin's inputs, or their defaults before the By origin card has been shown
  origin_values <- reactive({
    tri <- triangle()
    m <- nrow(tri)
    defaults <- origin_defaults(tri, data_premium(), input$prior_loss_ratio, or_default(input$method_all, "cl"))
    value <- function(kind, i) {
      x <- input[[origin_id(kind, i)]]
      if (is.null(x)) defaults[[kind]][i] else x
    }
    list(
      premium = vapply(seq_len(m), function(i) {
        x <- value("premium", i)
        if (length(x) == 1 && is.numeric(x)) x else NA_real_
      }, numeric(1)),
      prior = vapply(seq_len(m), function(i) {
        x <- value("prior", i)
        if (length(x) == 1 && is.numeric(x)) x / 100 else NA_real_
      }, numeric(1)),
      method = vapply(seq_len(m), function(i) as.character(value("method", i)), character(1))
    )
  })

  # (the origins' choices as they are made, for the same claims with another cap or valuation date)
  observe({
    v <- origin_values()
    defaults <- origin_defaults(triangle(), data_premium(), input$prior_loss_ratio, or_default(input$method_all, "cl"))
    prior <- 100 * v$prior
    now <- list(label = rownames(triangle()), premium = v$premium, prior = prior, method = v$method, showing = TRUE)
    # (an earlier valuation date has fewer origins: those it has not keep theirs for when they are back)
    before <- tool$loaded$showing$origins
    away <- !(before$label %in% now$label)
    for (field in c("label", "premium", "prior", "method")) now[[field]] <- c(now[[field]], before[[field]][away])
    tool$loaded$showing$origins <- now
    tool$loaded$showing$typed <- !is.null(loaded_origins()) || !isTRUE(all.equal(list(v$premium, prior, v$method), unname(defaults[c("premium", "prior", "method")])))
  }, priority = -10)

  results <- reactive({
    v <- origin_values()
    decay <- or_default(input$decay, 1)
    rsv_method_results(cl(), v$premium, v$prior, decay, v$method, to_date_share())
  })
  # the part of the last origin that has passed, when it has only begun and only its claims so far are wanted
  to_date_share <- reactive({
    begun <- rsv_begun_origin(triangle())
    if (isTRUE(input$claims_to_date) && !is.null(begun)) begun$run / begun$of else 1
  })
  # (beside every figure of the reserves)
  part_notes <- reactive(rsv_part_notes(triangle(), to_date_share() < 1, tool$data_input()$valued))
  for (id in c("part_ultimates", "part_uncertainty", "part_ifrs17")) local({
    # (Mack's errors and the bootstrap are of the chain ladder, whose last origin is a whole one)
    whole <- identical(id, "part_uncertainty")
    output[[id]] <- renderUI({
      notes <- if (whole) rsv_part_notes(triangle(), valued = tool$data_input()$valued) else part_notes()
      if (length(notes)) div(class = "alert alert-warning", role = "status", icon("triangle-exclamation"), " ", paste(notes, collapse = " "))
    })
  })

  output$ultimate_stats <- renderUI({
    r <- results()
    complete <- all(is.finite(r$ultimate))
    premium_known <- all(is.finite(r$premium))
    counts <- table(factor(r$method, levels = names(rsv_methods)))
    counts <- counts[counts > 0]
    methods_note <- if (length(counts) == 1) paste("for all", nrow(r), "origins") else
      paste(paste(counts, names(counts)), collapse = ", ")
    div(
      class = "dft-stats",
      netsimr_stat_tile("Latest", netsimr_amount(sum(r$latest)), icon_name = "layer-group"),
      netsimr_stat_tile("Ultimate", if (complete) netsimr_amount(sum(r$ultimate)) else netsimr_dash, icon_name = "flag-checkered",
                    note = if (!complete) "Some origins have no ultimate"),
      netsimr_stat_tile("IBNR", if (complete) netsimr_amount(sum(r$ibnr)) else netsimr_dash, icon_name = "hourglass-half", accent = TRUE),
      netsimr_stat_tile("Ultimate loss ratio", if (complete && premium_known) netsimr_percent(sum(r$ultimate) / sum(r$premium)) else netsimr_dash,
                    icon_name = "percent", note = if (!premium_known) "Needs every origin's premium"),
      netsimr_stat_tile("Method", if (length(counts) == 1) names(counts) else "Mixed", icon_name = "list-check", note = methods_note)
    )
  })

  output$ultimate_table <- renderUI({
    r <- results()
    rows <- lapply(seq_len(nrow(r)), function(i) {
      list(r$origin[i], netsimr_amount(r$latest[i], scale = r$latest), netsimr_percent(r$developed[i]), netsimr_amount(r$chain_ladder[i], scale = r$chain_ladder),
           netsimr_amount(r$bornhuetter_ferguson[i], scale = r$bornhuetter_ferguson), netsimr_amount(r$benktander[i], scale = r$benktander), netsimr_amount(r$cape_cod[i], scale = r$cape_cod),
           r$method[i], netsimr_amount(r$ultimate[i], scale = r$ultimate), netsimr_amount(r$ibnr[i], scale = r$ibnr), netsimr_percent(r$ultimate_loss_ratio[i]))
    })
    total_of <- function(x) if (all(is.finite(x))) netsimr_amount(sum(x)) else netsimr_dash
    total <- list("Total", total_of(r$latest), netsimr_percent(sum(r$latest) / sum(r$chain_ladder)), total_of(r$chain_ladder),
                  total_of(r$bornhuetter_ferguson), total_of(r$benktander), total_of(r$cape_cod), "",
                  total_of(r$ultimate), total_of(r$ibnr),
                  if (all(is.finite(c(r$ultimate, r$premium)))) netsimr_percent(sum(r$ultimate) / sum(r$premium)) else netsimr_dash)
    missing <- r$origin[!is.finite(r$ultimate)]
    cape_cod_ratio <- attr(r, "cape_cod_loss_ratio")
    notes <- c(
      if (is.finite(cape_cod_ratio)) paste0("The Cape Cod loss ratio is ", netsimr_percent(cape_cod_ratio),
                                            if (or_default(input$decay, 1) < 1) " over all origins (each origin has its own)", "."),
      if (!all(is.finite(r$premium))) "Bornhuetter-Ferguson and Benktander need the origin's premium, and Cape Cod every origin's.",
      if (!is.null(attr(r, "cape_cod_note"))) attr(r, "cape_cod_note"),
      if (length(missing) > 0) rsv_missing_ultimate_note(r)
    )
    netsimr_table(c("Origin", "Latest", "Developed", "Chain ladder", "BF", "Benktander", "Cape Cod",
                "Selected", "Ultimate", "IBNR", "Loss ratio"), rows, total,
              c("BF: Bornhuetter-Ferguson.", notes))
  })

  method_ultimates <- function(r) {
    all_methods <- list(`Chain ladder` = r$chain_ladder, `Bornhuetter-Ferguson` = r$bornhuetter_ferguson,
                        Benktander = r$benktander, `Cape Cod` = r$cape_cod)
    all_methods[vapply(all_methods, function(x) any(is.finite(x)), logical(1))]
  }

  output$ultimate_plot <- netsimr_chart(function(dark) {
    r <- results()
    rsv_ultimate_chart(r$origin, r$latest, r$ibnr, method_ultimates(r), dark)
  }, alt = "Latest claims and IBNR of each origin, with the ultimate of each method")

  output$loss_ratio_plot <- netsimr_chart(function(dark) {
    r <- results()
    validate(need(any(is.finite(r$premium)), "Enter premiums, in the By origin card or the data, to see the loss ratios."))
    ratios <- lapply(method_ultimates(r), function(u) u / r$premium)
    ratios[["A priori"]] <- r$prior_loss_ratio
    lines <- unname(Map(function(name, values) list(name = name, values = values, colour = rsv_method_colours[[name]]),
                        names(ratios), ratios))
    netsimr_category_chart(r$origin, lines = lines, x_title = "Origin", y_title = "Ultimate loss ratio", dark = dark, y_percent = TRUE)
  }, alt = "Ultimate loss ratio of each origin by method, with the a priori loss ratio")

  output$download_results <- downloadHandler(
    filename = function() "reserving_results.csv",
    content = function(file) {
      r <- results()
      r$cdf <- 1 / r$developed
      netsimr_write_csv(r, file)
    }
  )
  output$download_triangle <- downloadHandler(
    filename = function() "projected_triangle.csv",
    content = function(file) {
      full <- cl()$full_triangle
      netsimr_write_csv(data.frame(origin = rownames(full), full, check.names = FALSE, stringsAsFactors = FALSE), file)
    }
  )

  list(use_loaded_origins = use_loaded_origins, origin_id = origin_id, shown_origins = shown_origins, origin_defaults = origin_defaults, origin_values = origin_values,
       results = results, method_ultimates = method_ultimates, to_date_share = to_date_share, part_notes = part_notes)
}

# The Roll-forward tab of the reserving tool: its outputs and observers. `tool` holds what the
# earlier tabs define; the tab returns what it defines, for the tabs after it.
rsv_server_roll_forward <- function(input, output, session, tool) {
  checked <- tool$checked
  development_settings <- tool$development_settings
  origin_values <- tool$origin_values
  recorded <- tool$recorded
  results <- tool$results
  triangle <- tool$triangle

  # this valuation, with the choices of the Development and Ultimates tabs
  valuation <- reactive({
    r <- results()
    validate(need(tool$to_date_share() == 1, "The roll-forward compares whole origins: turn off Only the claims so far on the Ultimates tab."))
    validate(need(all(is.finite(r$ultimate)), paste(c("The roll-forward needs an ultimate for every origin.", rsv_missing_ultimate_note(r)),
                                                    collapse = " ")))
    v <- origin_values()
    method <- unname(rsv_method_names[v$method])
    method[is.na(method)] <- "chain ladder"
    checked(do.call(reserving_valuation, c(
      list(triangle(), method = method, premium = v$premium, loss_ratio = v$prior, decay = or_default(input$decay, 1)),
      development_settings())))
  })

  # the first valuation of the settings files that can be the previous one of the triangle
  # showing (a file saved during this valuation has it second), or why none can
  from_file <- reactive({
    candidates <- recorded()
    if (!length(candidates)) return(NULL)
    now <- reserving_check_triangle(triangle())
    now <- list(by_origin = data.frame(origin = rownames(now$triangle), periods = now$latest, ultimate = 0, stringsAsFactors = FALSE),
                periods = colnames(now$triangle))
    problems <- lapply(candidates, reserving_roll_problem, now)
    usable <- which(vapply(problems, is.null, logical(1)))
    if (length(usable)) list(valuation = candidates[[usable[1]]]) else list(problem = problems[[1]])
  })

  # a file whose valuation can be compared with is, once the triangle after it shows
  compared <- NULL
  observe({
    v <- quiet(from_file())$valuation
    if (is.null(v) || identical(v, compared)) return()
    compared <<- v
    updateRadioButtons(session, "roll_source", selected = "file")
    showNotification(paste0("The Roll-forward tab compares this triangle with the valuation of the settings file: ", rsv_valuation_label(v), "."),
                     type = "message", duration = 8)
  })
  observeEvent(input$roll_file, {
    v <- load_settings_values(input$roll_file$datapath, rsv_settings_tool, rsv_settings_version, input$roll_file$name)
    if (is.null(v)) return()
    found <- rsv_recorded_valuations(v)
    if (!length(found)) {
      showNotification(paste0("'", input$roll_file$name, "' has no estimates to compare with. They are saved from NetSimR 0.4.1 on, once every ",
                              "origin has an ultimate: load the file and its triangle on the Data tab, and save the settings again."),
                       type = "error", duration = 12)
      return()
    }
    recorded(utils::head(c(found, recorded()), 6))
  })

  rolled <- reactive({
    if (identical(input$roll_source, "file")) {
      found <- from_file()
      validate(need(!is.null(found), "Load the settings file saved at the previous valuation, to compare this one with it."),
               need(is.null(found$problem), found$problem))
      return(checked(roll_forward(valuation(), found$valuation)))
    }
    back <- or_default(input$roll_back, 1)
    validate(need(is.numeric(back) && isTRUE(back >= 1 && back == round(back)), "Enter how many development periods to go back, at least 1."))
    checked(roll_forward(valuation(), back))
  })

  output$roll_previous <- renderUI({
    r <- rolled()
    netsimr_help(if (r$rebuilt) {
      paste("Rebuilt: this triangle without its latest claims, with the choices of now. It is not what was estimated at the time.")
    } else paste0("Compared with ", rsv_valuation_label(r$previous), "."))
  })

  output$roll_stats <- renderUI({
    r <- rolled()
    t <- r$total
    signed <- function(x) paste0(if (x > 0) "+", netsimr_amount(x, scale = c(t[["ultimate"]], x)))
    yours <- sum(t[c("changed_factors", "changed_premiums", "changed_methods")])
    div(
      class = "dft-stats",
      netsimr_stat_tile("IBNR then", netsimr_amount(r$previous$total[["ibnr"]]), icon_name = "clock-rotate-left"),
      netsimr_stat_tile("Expected since", netsimr_amount(t[["expected"]]), icon_name = "bullseye"),
      netsimr_stat_tile("Actual since", netsimr_amount(t[["actual"]]), icon_name = "layer-group", accent = TRUE,
                    note = paste0(netsimr_percent(t[["actual_to_expected"]], 0), " of the expected",
                                  if (is.finite(t[["z"]])) paste0(", ", netsimr_fmt(abs(t[["z"]]), 2), " standard errors ", if (t[["z"]] < 0) "below" else "above",
                                                                  if (abs(t[["z"]]) > 2) ": worth a look"))),
      netsimr_stat_tile("Change in ultimates", signed(t[["change"]]), icon_name = "arrows-up-down",
                    note = paste0(netsimr_percent(t[["change_ratio"]]), " on the origins of both",
                                  if (!r$rebuilt) paste0("; ", signed(yours), " from your changes"))),
      netsimr_stat_tile("IBNR now", netsimr_amount(r$current$total[["ibnr"]]), icon_name = "hourglass-half",
                    note = if (length(r$new_origins)) paste("With", paste(r$new_origins, collapse = ", ")))
    )
  })

  output$roll_walk_table <- renderUI({
    r <- rolled()
    cells <- rsv_roll_walk_cells(r)
    netsimr_cells_table(cells, total = TRUE,
                  note = paste(c("Claims and IBNR make the ultimate on every line, and the lines add up to this valuation. The steps are taken in",
                                 "this order: another order would split the change differently.", r$notes), collapse = " "))
  })
  output$roll_origin_table <- renderUI({
    r <- rolled()
    cells <- rsv_roll_origin_cells(r)
    far <- c(abs(r$by_origin$z), abs(r$total[["z"]])) > 2
    rows <- lapply(seq_len(nrow(cells)), function(i) {
      row <- as.list(unname(unlist(cells[i, ])))
      if (isTRUE(far[i])) row[[match("z", names(cells))]] <- tags$strong(cells$z[i])
      row
    })
    # (the notes on the valuations are under the table of steps; a z beyond 2 is in bold)
    netsimr_table(names(cells), rows[-length(rows)], rows[[length(rows)]],
                  note = paste(setdiff(rsv_roll_origin_note(r), r$notes), collapse = " "))
  })
  output$roll_walk_plot <- netsimr_chart(function(dark) rsv_roll_walk_chart(rolled(), dark),
                                         alt = "The IBNR from the previous valuation to this one, step by step")
  output$roll_development_plot <- netsimr_chart(function(dark) rsv_roll_development_chart(rolled(), dark),
                                                alt = "Expected and actual development of each origin since the previous valuation")
  output$roll_ultimate_plot <- netsimr_chart(function(dark) rsv_roll_ultimate_chart(rolled(), dark),
                                             alt = "Ultimate of each origin at the previous valuation and at this one")
  output$download_roll <- downloadHandler(
    filename = function() "roll_forward.csv",
    content = function(file) netsimr_write_csv(rolled()$by_origin, file, na = "")
  )

  list(valuation = valuation, from_file = from_file, rolled = rolled)
}

# The More methods tab of the reserving tool: its outputs and observers. `tool` holds what the
# earlier tabs define; the tab returns what it defines, for the tabs after it.
rsv_server_more_methods <- function(input, output, session, tool) {
  checked <- tool$checked
  cl <- tool$cl
  excluded <- tool$excluded
  origin_values <- tool$origin_values
  periods_used <- tool$periods_used
  triangle <- tool$triangle

  # the link ratios left out on the Development tab, when they belong to the triangle showing
  excluded_now <- reactive({
    ex <- excluded()
    if (identical(dim(ex), dim(reserving_link_ratios(triangle())))) ex
  })

  # the latest calendar period against the chain ladder of the triangle before it, with the
  # averaging and periods of the Development tab
  # and the link ratios left out there
  # (and the factors entered there, for the development periods the triangle before had)
  ave <- reactive(checked(actual_vs_expected(triangle(), average = or_default(input$average, "volume"),
                                             periods = periods_used(), exclude = excluded_now(),
                                             factors = tool$development_settings()$factors)))

  clark <- reactive({
    method <- or_default(input$clark_method, "ldf")
    premium <- origin_values()$premium
    has_premium <- all(is.finite(premium)) && all(premium > 0)
    validate(need(method == "ldf" || has_premium,
                  "The Cape Cod method needs every origin's premium: enter them on the Ultimates tab, or use the LDF method."))
    truncation <- input$clark_truncation
    truncation <- if (is.numeric(truncation) && length(truncation) == 1 && is.finite(truncation)) truncation else Inf
    checked(clark_growth(triangle(), curve = or_default(input$clark_curve, "loglogistic"),
                         premium = if (has_premium) premium, method = method, truncation = truncation,
                         origins = or_default(input$clark_origins, "accident")))
  })

  inflation <- reactive({
    rate <- function(x) if (is.numeric(x) && length(x) == 1 && is.finite(x)) x / 100 else 0
    past <- rate(input$inflation_past)
    # a tail curve is fitted again to the factors in today's money: the one of nominal claims holds the past's
    # inflation, which the future inflation would then count twice
    s <- tool$development_settings()
    tail <- if (past != 0) s$tail else cl()$tail
    checked(inflation_adjusted_chain_ladder(triangle(), past = past, future = rate(input$inflation_future),
                                            average = or_default(input$average, "volume"), periods = periods_used(), tail = tail,
                                            tail_from = s$tail_from, tail_periods = s$tail_periods, exclude = excluded_now(),
                                            # (without past inflation the tail is the Development tab's, given as a factor)
                                            tail_payments = if (past != 0) tool$tail_payments() else reserving_tail_shares(cl(), tool$tail_payments())))
  })

  output$more_stats <- renderUI({
    a <- tryCatch(ave(), error = function(e) NULL)
    k <- tryCatch(clark(), error = function(e) NULL)
    f <- tryCatch(inflation(), error = function(e) NULL)
    chain <- cl()$total[["ibnr"]]
    div(
      class = "dft-stats",
      netsimr_stat_tile("Actual vs expected", if (is.null(a)) netsimr_dash else netsimr_percent(a$total[["actual_to_expected"]], 0),
                    icon_name = "scale-balanced",
                    note = if (!is.null(a) && is.finite(a$total[["z"]])) {
                      paste0(netsimr_fmt(a$total[["z"]], 2), " standard errors from the expected",
                             if (abs(a$total[["z"]]) > 2) ": worth a look" else "")
                    }),
      netsimr_stat_tile("Clark IBNR", if (is.null(k)) netsimr_dash else netsimr_amount(k$total[["ibnr"]]), icon_name = "chart-line",
                    accent = TRUE, note = if (!is.null(k)) paste0("Standard error ", netsimr_amount(k$total[["se"]]),
                                                                  "; chain ladder ", netsimr_amount(chain))),
      netsimr_stat_tile("IBNR with inflation", if (is.null(f)) netsimr_dash else netsimr_amount(f$total[["ibnr"]]), icon_name = "arrow-trend-up",
                    note = if (!is.null(f)) paste0(netsimr_amount(f$total[["future_inflation"]]), " of future inflation",
                                                   if (length(f$notes)) {
                                                     if (rsv_growing_tail(f)) "; depends mostly on the tail's length, see Claims inflation" else
                                                       "; may be too low for the tail, see Claims inflation"
                                                   }))
    )
  })

  output$ave_table <- renderUI({
    a <- ave()
    b <- a$by_origin
    rows <- lapply(seq_len(nrow(b)), function(i) {
      list(b$origin[i], netsimr_amount(b$previous[i], scale = b$previous), netsimr_amount(b$expected[i], scale = b$expected), netsimr_amount(b$actual[i], scale = b$actual),
           netsimr_amount(b$difference[i], scale = b$difference), netsimr_percent(b$actual_to_expected[i], 0), netsimr_amount(b$se[i], scale = b$se), netsimr_fmt(b$z[i], 2))
    })
    none <- b$origin[!is.finite(b$expected)]
    t <- a$total
    total <- list("Total", netsimr_amount(t[["previous"]]), netsimr_amount(t[["expected"]]), netsimr_amount(t[["actual"]]),
                  netsimr_amount(t[["difference"]]), netsimr_percent(t[["actual_to_expected"]], 0), netsimr_amount(t[["se"]]),
                  netsimr_fmt(t[["z"]], 2))
    netsimr_table(c("Origin", "Previous", "Expected", "Actual", "Difference", "Actual / expected", "Std. error", "z"),
              rows, total,
              c("The chain ladder of the triangle without its latest diagonal predicts each origin's development in the latest period.",
                "z is the difference over its standard error (Mack's process and parameter error): beyond about 2 either way is worth a look.",
                if (length(none)) paste0("Without an expected development, and not in the total: ", paste(none, collapse = ", "),
                                         " (no factor or no value in the triangle before, or nothing new since).")))
  })

  output$ave_plot <- netsimr_chart(function(dark) {
    b <- ave()$by_origin
    netsimr_category_chart(b$origin, lines = list(list(name = "Expected", values = b$expected, colour = rsv_method_colours[["Chain ladder"]]),
                                              list(name = "Actual", values = b$actual, colour = "empirical")),
                       x_title = "Origin", y_title = "Development in the latest period", dark = dark)
  }, alt = "Expected and actual development of each origin in the latest calendar period")

  output$clark_table <- renderUI({
    k <- clark()
    b <- k$by_origin
    rows <- lapply(seq_len(nrow(b)), function(i) {
      list(b$origin[i], netsimr_amount(b$latest[i], scale = b$latest), netsimr_percent(b$developed[i]), netsimr_amount(b$ultimate[i], scale = b$ultimate), netsimr_amount(b$ibnr[i], scale = b$ibnr),
           netsimr_amount(b$se[i], scale = b$se), netsimr_percent(b$cv[i]))
    })
    t <- k$total
    total <- list("Total", netsimr_amount(t[["latest"]]), netsimr_percent(t[["developed"]]), netsimr_amount(t[["ultimate"]]),
                  netsimr_amount(t[["ibnr"]]), netsimr_amount(t[["se"]]), netsimr_percent(t[["cv"]]))
    p <- k$parameters
    netsimr_table(c("Origin", "Latest", "Developed", "Ultimate", "IBNR", "Std. error", "CV"), rows, total,
              c(paste0(k$method, ": omega ", netsimr_fmt(p[["omega"]], 4), ", theta ", netsimr_fmt(p[["theta"]], 4),
                       if ("loss_ratio" %in% names(p)) paste0(", loss ratio ", netsimr_percent(p[["loss_ratio"]])),
                       ", scale sigma^2 ", netsimr_fmt(p[["sigma2"]], 4), "."),
                "The standard error has a process part (over-dispersed Poisson) and a parameter part (the curve and the ultimates).",
                rsv_clark_notes(k)))
  })

  output$clark_plot <- netsimr_chart(function(dark) {
    k <- clark()
    chain <- cl()
    n <- ncol(chain$triangle)
    ages <- seq(0.5, n + 5, by = 0.25)
    netsimr_line_chart(
      list(list(x = ages, y = k$growth(ages), name = "Clark growth curve", colour = rsv_method_colours[["Cape Cod"]]),
           list(x = seq_len(n), y = unname(1 / chain$cdf), name = "Chain ladder (1 / CDF)", colour = rsv_method_colours[["Chain ladder"]])),
      x_title = "Development period", y_title = "Share developed", dark = dark, ylim = c(0, 1.02), vlines = n,
      y_percent = TRUE
    )
  }, alt = "Share of the ultimate developed by age: Clark's growth curve and the chain ladder")

  output$inflation_table <- renderUI({
    f <- inflation()
    chain <- cl()$by_origin
    b <- f$by_origin
    rows <- lapply(seq_len(nrow(b)), function(i) {
      list(b$origin[i], netsimr_amount(b$latest[i], scale = b$latest), netsimr_amount(chain$ibnr[i], scale = chain$ibnr), netsimr_amount(b$ibnr_today[i], scale = b$ibnr_today),
           netsimr_amount(b$future_inflation[i], scale = b$future_inflation), netsimr_amount(b$ibnr[i], scale = b$ibnr), netsimr_amount(b$ultimate[i], scale = b$ultimate))
    })
    t <- f$total
    total <- list("Total", netsimr_amount(t[["latest"]]), netsimr_amount(sum(chain$ibnr)), netsimr_amount(t[["ibnr_today"]]),
                  netsimr_amount(t[["future_inflation"]]), netsimr_amount(t[["ibnr"]]), netsimr_amount(t[["ultimate"]]))
    tagList(rsv_tail_warning(f$notes), netsimr_table(
              c("Origin", "Latest", "Chain ladder IBNR", "IBNR in today's money", "Future inflation", "IBNR", "Ultimate"),
              rows, total,
              c("The chain ladder of nominal claims carries the past's average inflation into the future;",
                "here the past is restated in today's money and the future inflated at the rate you expect.",
                if (!rsv_growing_tail(f)) "With the same rate for both, the result is close to the chain ladder's.",
                rsv_inflation_tail_note(f),
                rsv_inflation_factor_note(cl()))))
  })

  list(ave = ave, clark = clark, inflation = inflation)
}

# The One-year view tab of the reserving tool: its outputs and observers. `tool` holds what the
# earlier tabs define; the tab returns what it defines, for the tabs after it.
rsv_server_one_year <- function(input, output, session, tool) {
  checked <- tool$checked
  triangle <- tool$triangle

  one_year <- reactive(checked(merz_wuthrich(triangle(), sigma = or_default(input$sigma, "log-linear"))))
  # what the formulas call a year: it is a shorter period in years developed by quarter, or months by month
  next_period <- reactive(next_period_name(one_year(), list(period = tool$period_length())))

  output$one_year_table <- renderUI({
    mw <- one_year()
    b <- mw$by_origin
    rows <- lapply(seq_len(nrow(b)), function(i) {
      list(b$origin[i], netsimr_amount(b$ibnr[i], scale = b$ibnr), netsimr_amount(b$one_year_se[i], scale = b$one_year_se), netsimr_amount(b$mack_se[i], scale = b$mack_se),
           netsimr_percent(if (isTRUE(b$mack_se[i] > 0)) b$one_year_se[i] / b$mack_se[i] else NA_real_))
    })
    t <- mw$total
    total <- list("Total", netsimr_amount(t[["ibnr"]]), netsimr_amount(t[["one_year_se"]]), netsimr_amount(t[["mack_se"]]),
                  netsimr_percent(t[["one_year_se"]] / t[["mack_se"]]))
    period <- next_period()
    netsimr_table(c("Origin", "IBNR", next_period_label(period, "standard error"), "Until ultimate", next_period_label(period, "share")), rows, total,
              paste("How much the ultimate can move over the", if (period == "One year") "next year," else paste0(tolower(period), ","),
                    "as its claims emerge and the factors are estimated again:",
                    if (period == "One year") "the reserve risk over one year that Solvency II measures, against" else
                      "less than over the year that Solvency II measures. Beside it is",
                    "Mack's standard error until the claims are all paid. Merz and W\u00fcthrich's formulas use the volume-weighted chain",
                    "ladder of every link ratio without a tail, whatever the Development tab's choices.",
                    if (period != "One year") "This triangle's development periods are shorter than a year: for the risk over a year, use a yearly triangle."))
  })

  list(one_year = one_year, next_period = next_period)
}

# The Uncertainty tab of the reserving tool: its outputs and observers. `tool` holds what the
# earlier tabs define; the tab returns what it defines, for the tabs after it.
rsv_server_uncertainty <- function(input, output, session, tool) {
  checked <- tool$checked
  cl <- tool$cl
  one_year <- tool$one_year
  triangle <- tool$triangle

  output$mack_table <- renderUI({
    fit <- cl()
    b <- fit$by_origin
    rows <- lapply(seq_len(nrow(b)), function(i) {
      list(b$origin[i], netsimr_amount(b$latest[i], scale = b$latest), netsimr_amount(b$ultimate[i], scale = b$ultimate), netsimr_amount(b$ibnr[i], scale = b$ibnr), netsimr_amount(b$se[i], scale = b$se),
           netsimr_percent(b$cv[i]), netsimr_amount(b$process_se[i], scale = b$process_se), netsimr_amount(b$parameter_se[i], scale = b$parameter_se))
    })
    t <- fit$total
    total <- list("Total", netsimr_amount(t[["latest"]]), netsimr_amount(t[["ultimate"]]), netsimr_amount(t[["ibnr"]]), netsimr_amount(t[["se"]]),
                  netsimr_percent(t[["cv"]]), netsimr_amount(t[["process_se"]]), netsimr_amount(t[["parameter_se"]]))
    netsimr_table(c("Origin", "Latest", "Ultimate", "IBNR", "Standard error", "CV", "Process", "Parameter"), rows, total,
              "The process error is the randomness of the future claims, the parameter error that of the estimated factors; the total's parameter error counts the origins' shared factors.")
  })

  boot <- eventReactive(input$run_bootstrap, {
    n <- input$boot_n
    validate(need(is.numeric(n) && isTRUE(n >= 100 && n <= 1e5 && n == round(n)),
                  "The number of simulations must be a whole number from 100 to 100,000."))
    seed <- netsimr_input_seed(input$boot_seed)
    tri <- triangle()
    tail <- if (isTRUE(input$boot_tail)) cl()$tail else 1
    process <- or_default(input$boot_process, "gamma")
    result <- checked(bootstrap_chain_ladder(tri, n = n, process = process, tail = tail, seed = seed,
                                             factors = if (isTRUE(input$boot_factors)) cl()$factors))
    # (what the run was, for the report)
    attr(result, "run") <- list(n = n, process = process, seed = seed)
    result
  })

  # the bootstrap of the triangle showing, run
  current_boot <- reactive({
    validate(need(isTruthy(input$run_bootstrap), "Click Run bootstrap to simulate the reserves."))
    b <- boot()
    validate(need(identical(unname(b$triangle), unname(triangle())), "The triangle has changed: run the bootstrap again."))
    tail <- if (isTRUE(input$boot_tail)) tryCatch(cl()$tail, error = function(e) NA_real_) else 1
    validate(need(isTRUE(all.equal(b$tail, tail)), "The tail has changed: run the bootstrap again."))
    factors <- if (isTRUE(input$boot_factors)) tryCatch(cl()$factors, error = function(e) NA_real_) else b$factors
    validate(need(isTRUE(all.equal(unname(b$selected_factors), unname(factors))),
                  "The development factors have changed: run the bootstrap again."))
    b
  })

  output$uncertainty_stats <- renderUI({
    fit <- cl()
    b <- tryCatch(current_boot(), error = function(e) NULL)
    percentile <- function(name) if (!is.null(b)) netsimr_amount(b$total[[name]]) else netsimr_dash
    div(
      class = "dft-stats",
      netsimr_stat_tile("Chain ladder IBNR", netsimr_amount(fit$total[["ibnr"]]), icon_name = "hourglass-half"),
      netsimr_stat_tile("Mack standard error", netsimr_amount(fit$total[["se"]]), icon_name = "arrows-left-right",
                    note = paste("CV", netsimr_percent(fit$total[["cv"]]))),
      netsimr_stat_tile(next_period_label(or_default(quiet(tool$next_period()), "One year"), "standard error"),
                    tryCatch(netsimr_amount(one_year()$total[["one_year_se"]]), error = function(e) netsimr_dash),
                    icon_name = "calendar-check", note = "Merz-W\u00fcthrich, plain chain ladder"),
      netsimr_stat_tile("Bootstrap mean", percentile("ibnr"), icon_name = "bullseye",
                    note = if (!is.null(b)) paste("Standard deviation", netsimr_amount(b$total[["se"]])) else
                      if (isTruthy(input$run_bootstrap)) "Of other choices: run it again" else "Not run yet"),
      netsimr_stat_tile("75th percentile", percentile("p75"), icon_name = "chart-simple"),
      netsimr_stat_tile("99.5th percentile", percentile("p99.5"), icon_name = "triangle-exclamation", accent = TRUE,
                    note = "1 in 200")
    )
  })

  output$bootstrap_table <- renderUI({
    b <- current_boot()
    o <- b$by_origin
    shares <- paste0("p", formatC(100 * b$probs, format = "fg"))
    rows <- lapply(seq_len(nrow(o)), function(i) {
      c(list(o$origin[i], netsimr_amount(o$ibnr[i], scale = o$ibnr), netsimr_amount(o$se[i], scale = o$se), netsimr_percent(o$cv[i])),
        as.list(netsimr_amount(unlist(o[i, shares]))))
    })
    t <- b$total
    total <- c(list("Total", netsimr_amount(t[["ibnr"]]), netsimr_amount(t[["se"]]), netsimr_percent(t[["cv"]])), as.list(netsimr_amount(t[shares])))
    netsimr_table(c("Origin", "Mean IBNR", "Standard deviation", "CV", paste0(formatC(100 * b$probs, format = "fg"), "%")), rows, total,
              paste0(b$method, ", with a scale parameter of ", netsimr_fmt(b$scale, 4),
                     if (b$tail != 1) paste0(" and the tail factor of ", rsv_ratio(b$tail, 4)),
                     if (rsv_boot_centred(b)) ", centred on the factors of the Development tab", "."))
  })

  output$bootstrap_download <- renderUI({
    current_boot()
    downloadButton("download_bootstrap", "Simulated IBNR (CSV)", class = "btn-outline-dft")
  })
  output$download_bootstrap <- downloadHandler(
    filename = function() "bootstrap_ibnr.csv",
    content = function(file) {
      b <- current_boot()
      out <- data.frame(simulation = seq_along(b$total_reserves), b$reserves, total = b$total_reserves, check.names = FALSE)
      netsimr_write_csv(out, file)
    }
  )

  output$bootstrap_plot <- netsimr_chart(function(dark) {
    b <- current_boot()
    rsv_bootstrap_chart(b$total_reserves, b$total[["ibnr"]],
                        c(`75th percentile` = b$total[["p75"]], `99.5th percentile` = b$total[["p99.5"]]), dark)
  }, alt = "Distribution of the simulated total IBNR, with its mean and percentiles")

  list(boot = boot, current_boot = current_boot)
}

# The IFRS 17 and Solvency II tab of the reserving tool: its outputs and observers. `tool` holds what the
# earlier tabs define; the tab returns what it defines, for the tabs after it.
rsv_server_ifrs17 <- function(input, output, session, tool) {
  checked <- tool$checked
  development_settings <- tool$development_settings
  origin_values <- tool$origin_values
  triangle <- tool$triangle
  cl <- tool$cl
  results <- tool$results
  current_boot <- tool$current_boot

  # the spot rates typed, as shares
  yield_curve <- reactive({
    # every entry is a rate, in its place: one that is not a number (or is left empty between
    # commas) would move the later rates to the wrong terms, so it is refused; a % sign is fine
    entered <- netsimr_number_list(or_default(input$yield_curve, "0"))
    validate(netsimr_need_clear(entered, "The spot rates"))
    rates <- entered$values
    bad <- entered$parts[is.na(rates)]
    validate(need(length(bad) == 0, paste0("Spot rate ", which(is.na(rates))[1], " (", if (length(bad) && nzchar(bad[1])) dQuote(bad[1], FALSE) else "empty",
                                           ") is not a number: enter the spot rates in %, separated by commas, such as 3.0, 3.2, 3.4.")),
             need(length(rates) > 0 && all(is.finite(rates)) && all(rates > -100),
                  "Enter the spot rates in %, separated by commas, such as 3.0, 3.2, 3.4."))
    rates / 100
  })

  discounted <- reactive({
    period <- tool$period_length()
    timing <- suppressWarnings(as.numeric(or_default(input$payment_timing, "0.5")))
    # the selected reserves of the Ultimates tab, paid as the chain ladder pays them (the
    # chain ladder's own when an origin has no selected ultimate)
    selected <- tryCatch(results()$ibnr, error = function(e) NULL)
    use_selected <- length(selected) == nrow(cl()$triangle) && all(is.finite(selected))
    d <- checked(discount_reserves(cl(), yield_curve = yield_curve(), period = period, timing = timing,
                                   tail_periods = tool$tail_payments(), reserves = if (use_selected) selected))
    d$basis <- if (use_selected) "selected" else "chain ladder"
    d$notes <- c(tool$part_notes(), rsv_period_note(triangle(), period, tool$data_period()), if (cl()$tail != 1) rsv_tail_payments_note(d$tail_payments))
    d
  })

  # the standard formula's reserve risk of the reserves, on their own in the chosen segment
  sii_reserve <- reactive({
    segment <- as.integer(or_default(input$sii_segment, "1"))
    be <- discounted()$total[["discounted"]]
    sii <- sii_premium_reserve_risk(data.frame(segment = segment, premium = 0, reserve = max(be, 0)))
    list(capital = sii$total[["capital"]], sd = sii$by_segment$reserve_sd, segment = segment)
  })

  ra <- reactive({
    method <- or_default(input$ra_method, "percentile")
    b <- tryCatch(current_boot(), error = function(e) NULL)
    if (method == "percentile") {
      validate(need(!is.null(b), "The percentile risk adjustment needs the bootstrap: run it on the Uncertainty tab."))
      level <- input$ra_level
      validate(need(is.numeric(level) && isTRUE(level > 0 && level < 100), "Enter a confidence level between 0% and 100%."))
      return(checked(risk_adjustment("percentile", boot = b, level = level / 100, discounted = discounted())))
    }
    # (a session without the regime, as from a settings file of before it, uses the rate as given)
    regime <- or_default(input$coc_regime, "custom")
    terms <- if (identical(regime, "custom")) {
      rate <- input$coc_rate
      taper <- or_default(input$coc_taper, 1)
      floor <- or_default(input$coc_taper_floor, 0)
      validate(need(is.numeric(rate) && isTRUE(rate >= 0), "Enter the cost of capital, at least 0%."),
               need(is.numeric(taper) && isTRUE(taper > 0 && taper <= 1), "Enter a taper above 0 and at most 1 (1 for none)."),
               need(is.numeric(floor) && isTRUE(floor >= 0 && floor <= 100), "Enter a floor of the taper from 0% to 100%."))
      list(coc_rate = rate / 100, taper = taper, taper_floor = floor / 100)
    } else {
      list(regime = regime)
    }
    capital <- if (identical(input$ra_capital, "bootstrap")) {
      validate(need(!is.null(b), "Capital at the bootstrap's 99.5% needs the bootstrap: run it on the Uncertainty tab."))
      (b$total[["p99.5"]] - b$total[["ibnr"]]) * discounted()$total[["discounted"]] / discounted()$total[["reserve"]]
    } else {
      sii_reserve()$capital
    }
    r <- checked(do.call(risk_adjustment, c(list("cost of capital", boot = b, discounted = discounted(), capital = capital), terms)))
    r$regime_label <- if (identical(regime, "custom")) "Custom" else names(rsv_coc_regime_choices)[rsv_coc_regime_choices == regime]
    r
  })

  output$ifrs_stats <- renderUI({
    d <- discounted()
    t <- d$total
    r <- tryCatch(ra(), error = function(e) NULL)
    s <- sii_reserve()
    div(
      class = "dft-stats",
      netsimr_stat_tile("Reserve", netsimr_amount(t[["reserve"]]), icon_name = "hourglass-half",
                    note = if (identical(d$basis, "selected")) "Selected IBNR, undiscounted" else
                      "Chain ladder IBNR (not every origin has a selected ultimate)"),
      netsimr_stat_tile("Best estimate", netsimr_amount(t[["discounted"]]), icon_name = "percent", accent = TRUE,
                    note = paste0("Discounted; mean term ", netsimr_fmt(t[["mean_term"]], 3), " years")),
      netsimr_stat_tile("Risk adjustment", if (is.null(r)) netsimr_dash else netsimr_amount(r$risk_adjustment), icon_name = "scale-balanced",
                    note = if (is.null(r)) "See the Risk adjustment tab" else if (is.finite(r$confidence_level)) {
                      paste0(r$method, "; confidence level ", netsimr_percent(r$confidence_level))
                    } else r$method),
      netsimr_stat_tile("Liability for incurred claims", if (is.null(r)) netsimr_dash else netsimr_amount(t[["discounted"]] + r$risk_adjustment),
                    icon_name = "building-columns", note = "Best estimate plus risk adjustment"),
      netsimr_stat_tile("Reserve risk (SII)", netsimr_amount(s$capital), icon_name = "shield-halved",
                    note = paste0("Segment ", s$segment, ", standard deviation ", netsimr_percent(s$sd)))
    )
  })

  output$ifrs_table <- renderUI({
    d <- discounted()
    b <- d$by_origin
    rows <- lapply(seq_len(nrow(b)), function(i) {
      list(b$origin[i], netsimr_amount(b$reserve[i], scale = b$reserve), netsimr_amount(b$discounted[i], scale = b$discounted), netsimr_amount(b$discount[i], scale = b$discount), netsimr_fmt(b$mean_term[i], 3))
    })
    t <- d$total
    netsimr_table(c("Origin", "Reserve", "Discounted", "Discount", "Mean term (years)"), rows,
              list("Total", netsimr_amount(t[["reserve"]]), netsimr_amount(t[["discounted"]]), netsimr_amount(t[["discount"]]),
                   netsimr_fmt(t[["mean_term"]], 3)),
              note = paste(c(d$notes, "The chain ladder's future payments of each origin, with the tail of the Development tab, discounted",
                             "with the spot rate of the term of each payment."), collapse = " "))
  })

  output$cash_flow_plot <- netsimr_chart(function(dark) {
    cf <- discounted()$cash_flows
    netsimr_category_chart(as.character(cf$period),
                       bars = list(name = "Payments", values = cf$payments, colour = rsv_method_colours[["Chain ladder"]]),
                       lines = list(list(name = "Present value", values = cf$present_value, colour = rsv_method_colours[["Cape Cod"]])),
                       x_title = "Future calendar period", y_title = "Amount", dark = dark)
  }, alt = "The chain ladder's future payments by calendar period, and their present value")

  output$cash_flow_table <- renderUI({
    cf <- rsv_first_periods(discounted()$cash_flows, c("payments", "present_value"))
    rows <- lapply(seq_len(nrow(cf)), function(i) {
      list(format(cf$period[i]), netsimr_amount(cf$payments[i], scale = cf$payments), netsimr_fmt(cf$term[i], 3), netsimr_percent(cf$spot_rate[i], 2),
           rsv_ratio(cf$discount_factor[i], 4), netsimr_amount(cf$present_value[i], scale = cf$present_value))
    })
    netsimr_table(c("Period", "Payments", "Term (years)", "Spot rate", "Discount factor", "Present value"), rows)
  })

  output$ra_table <- renderUI({
    r <- ra()
    if (identical(r$method, "Percentile")) {
      return(netsimr_table(c("Measure", "Value"),
                       list(list("Method", "Percentile of the bootstrap's total reserves"),
                            list("Confidence level", netsimr_percent(r$confidence_level)),
                            list("Risk adjustment", netsimr_amount(r$risk_adjustment)),
                            list("Scaled for discounting by", rsv_ratio(r$scale, 4))),
                       note = "The bootstrap's quantile at the level less its mean, scaled by the discounted over the undiscounted reserve."))
    }
    ro <- rsv_first_periods(r$run_off, "cost")
    rows <- lapply(seq_len(nrow(ro)), function(i) {
      list(format(ro$period[i]), netsimr_amount(ro$capital[i], scale = ro$capital), rsv_ratio(ro$taper[i], 4),
           rsv_ratio(ro$discount_factor[i], 4), netsimr_amount(ro$cost[i], scale = ro$cost))
    })
    tapered <- r$taper < 1
    netsimr_table(c(if (r$years) "Year" else "Period", "Capital", "Taper", "Discount factor", "Cost of capital"), rows,
              list("Total", "", "", "", netsimr_amount(r$risk_adjustment)),
              note = paste0(r$regime_label, ": the capital of ", netsimr_amount(r$capital), " now runs off with the reserve still to ",
                            "pay; the capital at the start of each ", if (r$years) "year" else "period", " costs ", netsimr_percent(r$coc_rate, if (rsv_whole_percent(r$coc_rate)) 0 else 2), " a year",
                            if (tapered) paste0(", reduced by a taper of ", format(r$taper), " a year to no less than ",
                                                netsimr_percent(r$taper_floor, 0)),
                            ", discounted.",
                            if (is.finite(r$confidence_level)) paste0(" The bootstrap's mean plus this risk adjustment is its ", netsimr_percent(r$confidence_level),
                                                                       " quantile: the confidence level, if the reserves selected vary as the bootstrap's do.")))
  })

  # the confidence level of the risk adjustment over one year and until ultimate
  horizons <- reactive({
    one_year <- tool$one_year()
    validate(need(isTRUE(one_year$total[["ibnr"]] > 0), "The confidence level by horizon needs a chain ladder reserve above 0."))
    checked(risk_adjustment_horizons(ra(), one_year, boot = tryCatch(current_boot(), error = function(e) NULL), discounted = discounted()))
  })
  output$ra_horizons_table <- renderUI({
    ra()
    h <- horizons()
    tagList(div(class = "sim-section-label mt-3", "Its confidence level by horizon"),
            netsimr_cells_table(rsv_horizon_cells(h), paste(rsv_horizon_note(h), collapse = " ")))
  })

  # the claims development table: the methods of the Ultimates tab applied to the triangle as it
  # stood at each earlier year-end, with the reserves discounted above
  claims_dev <- reactive({
    years <- input$cd_years
    validate(need(is.numeric(years) && isTRUE(years >= 1 && years == round(years)), "Enter how many origin periods to show, at least 1."))
    d <- discounted()
    v <- origin_values()
    # (when an origin has no selected ultimate, the reserves discounted are the chain ladder's)
    method <- if (identical(d$basis, "selected")) unname(rsv_method_names[v$method]) else "chain ladder"
    adjustment <- tryCatch(ra(), error = function(e) NULL)
    unit <- rsv_period_name(tool$period_length())
    cd <- checked(do.call(claims_development, c(
      list(triangle(), years = years, method = method, premium = v$premium, loss_ratio = v$prior, decay = or_default(input$decay, 1),
           discounted = d, risk_adjustment = adjustment, unit = unit),
      development_settings())))
    if (is.null(adjustment)) cd$notes <- c(cd$notes, "The risk adjustment is not included: see the Risk adjustment tab.")
    cd
  })
  output$claims_dev_table <- renderUI({
    cd <- claims_dev()
    text <- rsv_claims_development_cells(cd)
    reconciliation <- rsv_claims_reconciliation_cells(cd)
    tagList(
      netsimr_cells_table(text, paste(c(rsv_claims_development_note, cd$notes), collapse = " "), total = TRUE,
                          header = c("Estimate of the ultimate", colnames(text)[-1])),
      if (nrow(reconciliation) > 1) netsimr_cells_table(reconciliation, total = TRUE, header = c("Reconciliation", "Amount")),
      div(class = "netsimr-downloads", downloadButton("download_claims_dev", "Claims development (CSV)", class = "btn-outline-dft"))
    )
  })
  output$download_claims_dev <- downloadHandler(
    filename = function() "claims_development.csv",
    content = function(file) netsimr_write_csv(claims_dev()$table, file, na = "")
  )

  list(yield_curve = yield_curve, discounted = discounted, sii_reserve = sii_reserve, ra = ra, horizons = horizons, claims_dev = claims_dev)
}

# The Paid and incurred tab of the reserving tool: its outputs and observers. `tool` holds what the
# earlier tabs define; the tab returns what it defines, for the tabs after it.
rsv_server_paid_incurred <- function(input, output, session, tool) {
  checked <- tool$checked
  data_input <- tool$data_input
  triangle <- tool$triangle

  periods_used <- tool$periods_used
  incurred_triangle <- function(method) {
    incurred <- data_input()$incurred
    validate(need(is.null(data_input()$incurred_problem), data_input()$incurred_problem))
    validate(need(!is.null(incurred), paste(
      "The", method, "needs incurred claims: choose an incurred column on the Data tab (with a row per cell or a claims",
      "listing), or load the simulated motor or the Quarg and Mack example.")))
    incurred
  }
  munich <- reactive({
    incurred <- incurred_triangle("Munich chain ladder")
    checked(munich_chain_ladder(triangle(), incurred, sigma = or_default(input$sigma, "log-linear")))
  })
  # the case outstanding method, with the averages and calendar periods of the Development tab
  # (volume-weighted for the regression)
  case_os <- reactive({
    incurred <- incurred_triangle("case outstanding method")
    checked(case_outstanding(triangle(), incurred, average = if (identical(input$average, "simple")) "simple" else "volume",
                             periods = periods_used()))
  })
  output$case_outstanding_table <- renderUI({
    co <- case_os()
    b <- co$by_origin
    t <- co$total
    cell <- function(x, all) netsimr_amount(x, scale = all)
    rows <- lapply(seq_len(nrow(b)), function(i) {
      list(b$origin[i], cell(b$latest_paid[i], b$latest_paid), cell(b$latest_case[i], b$latest_case),
           cell(b$future_payments[i], b$future_payments), cell(b$ultimate[i], b$ultimate), cell(b$ibnr[i], b$ibnr),
           cell(b$unpaid[i], b$unpaid))
    })
    total <- list("Total", netsimr_amount(t[["latest_paid"]]), netsimr_amount(t[["latest_case"]]), netsimr_amount(t[["future_payments"]]),
                  netsimr_amount(t[["ultimate"]]), netsimr_amount(t[["ibnr"]]), netsimr_amount(t[["unpaid"]]))
    netsimr_table(c("Origin", "Paid", "Case reserve", "Future payments", "Ultimate", "IBNR", "Unpaid"), rows, total,
                  paste0("Each period's payments and case reserves as ", if (co$average == "simple") "simple averages" else
                    "volume-weighted ratios", " to the case reserves before them",
                    if (!is.null(periods_used())) paste0(" of the latest ", periods_used(), " calendar periods"),
                    "; the case reserve left at the last period is paid as it stands. IBNR: the ultimate less incurred.",
                    " For claims that are all reported, as in report-year triangles."))
  })

  output$munich_stats <- renderUI({
    mcl <- munich()
    t <- mcl$total
    # (in the decimals of the ultimates)
    gap <- function(paid, incurred) paste0(if (paid >= incurred) "+" else "", netsimr_amount(paid - incurred, scale = c(paid, incurred)))
    div(
      class = "dft-stats",
      netsimr_stat_tile("Paid ultimate", netsimr_amount(t[["ultimate_paid"]]), icon_name = "money-bill",
                    note = paste("Chain ladder", netsimr_amount(t[["chain_ladder_paid"]]))),
      netsimr_stat_tile("Incurred ultimate", netsimr_amount(t[["ultimate_incurred"]]), icon_name = "file-invoice",
                    note = paste("Chain ladder", netsimr_amount(t[["chain_ladder_incurred"]]))),
      netsimr_stat_tile("Paid less incurred", gap(t[["ultimate_paid"]], t[["ultimate_incurred"]]), icon_name = "scale-balanced",
                    accent = TRUE, note = paste("Chain ladders", gap(t[["chain_ladder_paid"]], t[["chain_ladder_incurred"]]))),
      netsimr_stat_tile("Lambda", paste(rsv_ratio(mcl$lambda[["paid"]], 2), "/", rsv_ratio(mcl$lambda[["incurred"]], 2)),
                    icon_name = "arrows-left-right", note = "Paid / incurred correction")
    )
  })

  output$munich_table <- renderUI({
    mcl <- munich()
    b <- mcl$by_origin
    rows <- lapply(seq_len(nrow(b)), function(i) {
      list(b$origin[i], netsimr_amount(b$latest_paid[i], scale = b$latest_paid), netsimr_amount(b$latest_incurred[i], scale = b$latest_incurred), netsimr_percent(b$latest_ratio[i]),
           netsimr_amount(b$chain_ladder_paid[i], scale = b$chain_ladder_paid), netsimr_amount(b$chain_ladder_incurred[i], scale = b$chain_ladder_incurred), netsimr_amount(b$ultimate_paid[i], scale = b$ultimate_paid),
           netsimr_amount(b$ultimate_incurred[i], scale = b$ultimate_incurred), netsimr_percent(b$ultimate_ratio[i]))
    })
    t <- mcl$total
    total <- list("Total", netsimr_amount(t[["latest_paid"]]), netsimr_amount(t[["latest_incurred"]]), netsimr_percent(t[["latest_ratio"]]),
                  netsimr_amount(t[["chain_ladder_paid"]]), netsimr_amount(t[["chain_ladder_incurred"]]), netsimr_amount(t[["ultimate_paid"]]),
                  netsimr_amount(t[["ultimate_incurred"]]), netsimr_percent(t[["ultimate_ratio"]]))
    netsimr_table(c("Origin", "Paid", "Incurred", "Paid / incurred", "CL paid", "CL incurred", "Munich paid", "Munich incurred",
                "Munich paid / incurred"), rows, total,
              "CL: the chain ladder of each triangle on its own. The Munich ultimates of paid and incurred claims are close where the chain ladders are not.")
  })

  munich_colours <- c(`Chain ladder, paid` = "#3b82f6", `Chain ladder, incurred` = "#8b5cf6",
                      `Munich, paid` = "#10b981", `Munich, incurred` = "#ec4899")
  output$munich_plot <- netsimr_chart(function(dark) {
    b <- munich()$by_origin
    values <- list(`Chain ladder, paid` = b$chain_ladder_paid, `Chain ladder, incurred` = b$chain_ladder_incurred,
                   `Munich, paid` = b$ultimate_paid, `Munich, incurred` = b$ultimate_incurred)
    lines <- unname(Map(function(name, y) list(name = name, values = y, colour = munich_colours[[name]]), names(values), values))
    netsimr_category_chart(b$origin, lines = lines, x_title = "Origin", y_title = "Ultimate claims", dark = dark)
  }, alt = "Paid and incurred ultimates of each origin by the chain ladders and the Munich chain ladder")
  output$munich_ratio_plot <- netsimr_chart(function(dark) {
    b <- munich()$by_origin
    lines <- list(list(name = "Latest", values = b$latest_ratio, colour = "empirical"),
                  list(name = "Munich ultimate", values = b$ultimate_ratio, colour = munich_colours[["Munich, paid"]]),
                  list(name = "Chain ladder ultimates", values = b$chain_ladder_paid / b$chain_ladder_incurred,
                       colour = munich_colours[["Chain ladder, paid"]]))
    netsimr_category_chart(b$origin, lines = lines, x_title = "Origin", y_title = "Paid / incurred", dark = dark, y_percent = TRUE)
  }, alt = "Paid to incurred ratio of each origin: latest, and at ultimate by the Munich chain ladder and the chain ladders")
  # the CSV's button only when there is a Paid & incurred result to download
  output$munich_download <- renderUI({
    if (inherits(try(munich(), silent = TRUE), "try-error")) return(NULL)
    div(class = "netsimr-downloads", downloadButton("download_munich", "Paid & incurred (CSV)", class = "btn-outline-dft"))
  })
  output$download_munich <- downloadHandler(
    filename = function() "paid_incurred.csv",
    content = function(file) netsimr_write_csv(munich()$by_origin, file)
  )

  list(munich = munich, munich_colours = munich_colours, case_os = case_os)
}

# The Report tab of the reserving tool: its outputs and observers. `tool` holds what the
# earlier tabs define; the tab returns what it defines, for the tabs after it.
rsv_server_report <- function(input, output, session, tool) {
  ave <- tool$ave
  cl <- tool$cl
  clark <- tool$clark
  current_boot <- tool$current_boot
  data_input <- tool$data_input
  discounted <- tool$discounted
  inflation <- tool$inflation
  munich <- tool$munich
  case_os <- tool$case_os
  mack <- tool$mack
  backtest <- tool$backtest
  one_year <- tool$one_year
  periods_used <- tool$periods_used
  ra <- tool$ra
  results <- tool$results
  sii_reserve <- tool$sii_reserve
  tail_options <- tool$tail_options
  claims_dev <- tool$claims_dev
  averages_ibnr <- tool$averages_ibnr
  rolled <- tool$rolled
  # the roll-forward of the report and the workbook: from a valuation on record only
  recorded_roll <- function() {
    r <- quiet(rolled())
    if (!is.null(r) && !r$rebuilt) r
  }

  # the choices behind the figures, for the report
  report_settings <- function() {
    fit <- cl()
    tri <- fit$triangle
    r <- results()
    periods <- periods_used()
    tail_text <- if (!is.null(fit$tail_curve)) {
      paste0(rsv_curve_label(fit$tail_curve$curve), " curve from factor ",
             fit$tail_curve$from, ", ", rsv_ratio(fit$tail, 4))
    } else if (fit$tail == 1) "None" else paste("Entered,", rsv_ratio(fit$tail, 4))
    if (fit$tail != 1) {
      paid <- quiet(tool$tail_payments())
      tail_text <- paste0(tail_text, if (is.null(paid)) "; paid as its curve falls" else if (identical(paid, "curve")) {
        "; paid as its curve falls, whatever the inflation"
      } else paste("; paid evenly over", paid, if (paid == 1) "period" else "periods"))
    }
    counts <- table(factor(r$method, levels = names(rsv_methods)))
    counts <- counts[counts > 0]
    list(
      # (which rows and claims of a listing are used, as at which date)
      Data = list(Source = data_input()$source, Claims = if (identical(input$data_source, "upload") && identical(input$layout, "listing")) data_input()$description,
                  `Part of a period` = if (length(tool$part_notes())) paste(tool$part_notes(), collapse = " "), Origins = paste(rownames(tri)[1], "to", rownames(tri)[nrow(tri)]),
                  `Development periods` = format(ncol(tri)),
                  Premiums = if (all(is.na(r$premium))) "None" else netsimr_amount(sum(r$premium, na.rm = TRUE)),
                  `Incurred claims` = if (is.null(data_input()$incurred)) "No" else "Yes"),
      Development = list(Average = c(volume = "Volume-weighted", simple = "Simple", regression = "Regression")[[fit$average]],
                         `Calendar periods` = if (is.null(periods)) "All" else paste("Latest", periods),
                         `Link ratios left out` = format(sum(!is.na(fit$link_ratios) & !fit$used)),
                         `Factors entered` = {
                           s <- fit$selections
                           by_hand <- s$factor[s$entered & s$factor != "tail"]
                           if (length(by_hand)) paste(by_hand, collapse = ", ") else "None"
                         },
                         Tail = tail_text,
                         `Single link ratio sigma` = if (identical(input$sigma, "Mack")) "Mack's rule" else "Log-linear"),
      Ultimates = list(Methods = paste(paste(counts, names(counts)), collapse = ", "),
                       `Cape Cod decay` = format(or_default(input$decay, 1)),
                       `Cape Cod loss ratio` = netsimr_percent(attr(r, "cape_cod_loss_ratio"))),
      # the choices behind the More methods, Uncertainty and IFRS figures
      `More methods` = list(`Clark curve` = c(loglogistic = "Log-logistic", weibull = "Weibull")[[or_default(input$clark_curve, "loglogistic")]],
                            `Clark origins` = if (identical(input$clark_origins, "underwriting")) "Underwriting years" else "Accident years",
                            `Clark truncation` = if (is_number(input$clark_truncation)) format(input$clark_truncation) else "None",
                            `Past claims inflation` = percent_input(input$inflation_past),
                            `Future claims inflation` = percent_input(input$inflation_future),
                            `Average cost` = quiet(tool$average_cost()$method)),
      `Large losses` = quiet({
        n <- tool$net()
        list(Threshold = netsimr_amount(n$threshold), `Capped claims by` = n$capped_method,
             `Pareto alpha` = if (is.finite(n$alpha)) paste0(netsimr_fmt(n$alpha, 3), if (n$alpha_fitted) ", fitted" else ", entered") else "None",
             `Largest possible claim` = if (is.finite(n$severity_cap)) netsimr_amount(n$severity_cap) else "No limit", Layers = rsv_layer_text(n$layers))
      }),
      Bootstrap = {
        b <- tryCatch(current_boot(), error = function(e) NULL)
        run <- attr(b, "run")
        if (is.null(b)) list(Bootstrap = "Not run") else {
          list(Simulations = netsimr_amount(run$n), Process = run$process,
               Tail = if (b$tail == 1) "None" else rsv_ratio(b$tail, 4),
               Factors = if (rsv_boot_centred(b)) "Centred on the selected factors" else "Volume-weighted",
               Seed = if (is.null(run$seed)) "None" else format(run$seed))
        }
      },
      `IFRS 17` = {
        method <- or_default(input$ra_method, "percentile")
        c(list(`Spot rates` = paste0(sub("\\s*%\\s*$", "", or_default(input$yield_curve, "0")), "%"),
               `Risk adjustment` = if (method == "percentile") "Percentile" else "Cost of capital"),
          if (method == "percentile") list(`Confidence level` = percent_input(input$ra_level)) else {
            regime <- or_default(input$coc_regime, "custom")
            c(if (!identical(regime, "custom")) list(Regime = names(rsv_coc_regime_choices)[rsv_coc_regime_choices == regime]),
              if (identical(regime, "custom")) list(`Cost of capital rate` = percent_input(input$coc_rate),
                                                    Taper = if (is_number(input$coc_taper)) format(input$coc_taper) else "1",
                                                    `Floor of the taper` = percent_input(or_default(input$coc_taper_floor, 0))),
              list(Capital = if (identical(input$ra_capital, "bootstrap")) "Bootstrap 99.5%" else "Standard formula"))
          })
      }
    )
  }
  is_number <- function(x) is.numeric(x) && length(x) == 1 && is.finite(x)
  percent_input <- function(x) if (is_number(x)) paste0(format(x), "%") else "Not set"

  output$download_report <- downloadHandler(
    filename = function() "reserving_report.html",
    content = function(file) {
      write_reserving_report(file, list(
        source = data_input()$source, settings = report_settings(), cl = cl(), results = results(),
        one_year = netsimr_report_part(one_year()), next_period = quiet(tool$next_period()), ave = netsimr_report_part(ave()), clark = netsimr_report_part(clark()),
        inflation = netsimr_report_part(inflation()), munich = netsimr_report_part(munich()),
        case_outstanding = netsimr_report_part(case_os()), mack = netsimr_report_part(mack()),
        backtest = netsimr_report_part(backtest()),
        boot = netsimr_report_part(current_boot()), tails = netsimr_report_part(tail_options()),
        discounted = netsimr_report_part(discounted()), risk_adjustment = netsimr_report_part(ra()),
        sii = netsimr_report_part(sii_reserve()), claims_development = netsimr_report_part(claims_dev()),
        averages_ibnr = averages_ibnr(), roll_forward = recorded_roll(),
        average_cost = if (!is.null(data_input()$counts)) netsimr_report_part(tool$average_cost()),
        net = if (!is.null(data_input()$listing)) netsimr_report_part(tool$net()), horizons = netsimr_report_part(tool$horizons()),
        exclusion_reason = trimws(or_default(input$exclusion_reason, "")), method_reason = trimws(or_default(input$method_reason, ""))
      ), sign_off = tool$sign_off$report())
    }
  )

  # every table of the tool in one workbook: the ultimates, the factors, the projected
  # triangle, Mack's standard errors and, when they can be found, the other methods
  output$download_excel <- downloadHandler(
    filename = function() "reserving_results.xlsx",
    content = function(file) {
      fit <- cl()
      r <- results()
      full <- fit$full_triangle
      boot <- quiet(current_boot())
      # what the page says beside the figures of the sheets
      warnings <- list(Clark = quiet(rsv_clark_notes(clark())), `Claims inflation` = quiet(inflation()$notes),
                       `Average cost` = quiet(c(rsv_average_cost_note(tool$average_cost()), tool$average_cost()$notes)),
                       `Gross to net` = quiet(rsv_net_note(tool$net())), `Discounted reserves` = quiet(rsv_discount_basis(discounted())))
      warnings <- warnings[lengths(warnings) > 0]
      netsimr_write_excel(list(
        Ultimates = r,
        `Development factors` = data.frame(fit$selections, to_ultimate = unname(fit$cdf), check.names = FALSE),
        `Projected triangle` = data.frame(origin = rownames(full), full, check.names = FALSE),
        `Mack standard errors` = fit$by_origin,
        `Roll-forward` = recorded_roll()$walk,
        `Roll-forward by origin` = recorded_roll()$by_origin,
        `Actual vs expected` = quiet(ave()$by_origin),
        Clark = quiet(clark()$by_origin),
        `Claims inflation` = quiet(inflation()$by_origin),
        `Average cost` = quiet(tool$average_cost()$by_origin),
        `Gross to net` = quiet(tool$net()$by_origin),
        `Large claims` = quiet({
          n <- tool$net()
          if (nrow(n$claims)) n$claims
        }),
        `Tail factors` = quiet(tail_options()),
        `One-year view` = quiet({
          b <- one_year()$by_origin
          b$one_year_se_over <- tool$next_period()
          # (the figures are of the plain chain ladder, which the sheet says beside them)
          b$basis <- "Volume-weighted chain ladder of every link ratio, no tail, whatever the Development tab's choices"
          b
        }),
        Bootstrap = if (!is.null(boot)) boot$by_origin,
        `Discounted reserves` = quiet(discounted()$by_origin),
        `Cash flows` = quiet(discounted()$cash_flows),
        `Claims development` = quiet(claims_dev()$table),
        `Paid and incurred` = quiet(munich()$by_origin),
        `Case outstanding` = quiet(case_os()$by_origin),
        `Back-test` = quiet(backtest()$table),
        `Mack tests` = quiet({
          t <- mack()
          data.frame(test = c("Calendar period effects", "Correlation of the factors"), statistic = c(t$calendar$z, t$correlation$t),
                     expected = c(t$calendar$expected, 0), low = c(t$calendar$range[1], t$correlation$range[1]),
                     high = c(t$calendar$range[2], t$correlation$range[2]), level = c(t$calendar$level, t$correlation$level),
                     passed = c(t$calendar$passed, t$correlation$passed))
        }),
        `Risk adjustment` = quiet({
          r <- ra()
          if (identical(r$method, "Percentile")) {
            data.frame(method = "Percentile of the bootstrap's total reserves", confidence_level = r$confidence_level,
                       risk_adjustment = r$risk_adjustment, discounting_scale = r$scale, check.names = FALSE)
          } else {
            data.frame(r$run_off, method = "Cost of capital", regime = r$regime_label, capital_now = r$capital, coc_rate = r$coc_rate,
                       taper_rate = r$taper, taper_floor = r$taper_floor,
                       risk_adjustment = r$risk_adjustment, confidence_level = r$confidence_level, check.names = FALSE)
          }
        }),
        `Risk adjustment horizons` = quiet(tool$horizons()$horizons),
        Notes = if (length(warnings)) data.frame(sheet = rep(names(warnings), lengths(warnings)), note = unlist(warnings, use.names = FALSE))
      ), file)
    }
  )

  list(report_settings = report_settings)
}

# The Settings file tab of the reserving tool: its outputs and observers. `tool` holds what the
# earlier tabs define; the tab returns what it defines, for the tabs after it.
rsv_server_settings <- function(input, output, session, tool) {
  current_boot <- tool$current_boot
  data_premium <- tool$data_premium
  entered <- tool$entered
  excluded <- tool$excluded
  loaded <- tool$loaded
  loaded_origins <- tool$loaded_origins
  origin_defaults <- tool$origin_defaults
  shown_origins <- tool$shown_origins
  set_entered <- tool$set_entered
  origin_id <- tool$origin_id
  origin_values <- tool$origin_values
  own_updates <- tool$own_updates
  triangle <- tool$triangle
  recorded <- tool$recorded
  valuation <- tool$valuation
  from_file <- tool$from_file
  sign_off <- tool$sign_off

  # the choices behind the figures, as the settings file keeps them
  settings_values <- function() {
    values <- collect_setting_values(input, rsv_settings_inputs)
    tri <- tryCatch(triangle(), error = function(e) NULL)
    if (is.null(tri)) {
      # no triangle yet (a file to upload): the page's settings, and those a loaded settings
      # file keeps until its data is uploaded, so that saving does not fail or lose them
      for (id in names(loaded$columns)) if (is.null(values[[id]])) values[[id]] <- loaded$columns[[id]]
      pending <- loaded$pending
      if (!is.null(pending$periods)) values$periods <- pending$periods
      if (!is.null(pending$tail_from)) values$tail_from <- pending$tail_from
      if (length(pending$exclusions) > 0) values$excluded_ratios <- pending$exclusions
      if (length(pending$entered) > 0) values$entered_factors <- pending$entered
      if (length(pending$reasons) > 0) values$factor_reasons <- pending$reasons
      saved <- loaded_origins()
      if (!is.null(saved)) {
        values$origin_labels <- saved$label
        values$origin_premium <- saved$premium
        values$origin_prior <- saved$prior
        values$origin_method <- saved$method
      }
      return(values)
    }
    ex <- excluded()
    if (identical(dim(ex), dim(reserving_link_ratios(tri)))) {
      dimnames(ex) <- dimnames(reserving_link_ratios(tri))
      labels <- rsv_exclusion_labels(ex)
      if (length(labels) > 0) values$excluded_ratios <- labels
    }
    typed <- entered()
    if (!all(is.na(typed$factors))) values$entered_factors <- typed$factors[!is.na(typed$factors)]
    if (any(nzchar(typed$reasons))) values$factor_reasons <- typed$reasons[nzchar(typed$reasons)]
    ov <- origin_values()
    values$origin_labels <- rownames(tri)
    values$origin_premium <- ov$premium
    values$origin_prior <- 100 * ov$prior
    values$origin_method <- ov$method
    values
  }

  # this valuation, for the next one's roll-forward (once every origin has an ultimate), and
  # the one it is compared with; without a triangle yet, those of the settings file loaded
  valuation_values <- function() {
    if (is.null(tryCatch(triangle(), error = function(e) NULL))) {
      kept <- recorded()
      return(c(if (length(kept)) rsv_valuation_values(kept[[1]], "valuation", or_default(kept[[1]]$saved, "")),
               if (length(kept) > 1) rsv_valuation_values(kept[[2]], "previous", or_default(kept[[2]]$saved, ""))))
    }
    v <- quiet(valuation())
    before <- quiet(from_file())$valuation
    c(if (!is.null(v)) rsv_valuation_values(v, "valuation"),
      if (!is.null(before)) rsv_valuation_values(before, "previous", or_default(before$saved, "")))
  }

  sign_off$setup(
    rsv_settings_tool, rsv_settings_version, "reserving_settings.txt", settings_values, extra = valuation_values,
    # (what this valuation is compared with is not part of it: loading a file sets it)
    # and a setting added since that is not used changes nothing
    compared = function(values) rsv_without_unused(values[!names(values) %in% c("roll_source", "roll_back")]),
    files = function() if (identical(input$data_source, "upload")) list(file1 = input$file1) else list(),
    results = function() {
      r <- quiet(tool$results())
      whole <- !is.null(r) && all(is.finite(r$ultimate))
      list(`Claims to date` = if (whole) sum(r$latest), Ultimate = if (whole) sum(r$ultimate), IBNR = if (whole) sum(r$ibnr),
           `Ultimate loss ratio %` = if (whole && all(is.finite(r$premium))) sum(r$ultimate) / sum(r$premium),
           `Chain ladder IBNR` = quiet(tool$cl()$total[["ibnr"]]), `Mack standard error` = quiet(tool$cl()$total[["se"]]),
           `Bootstrap 75th percentile` = quiet(tool$current_boot()$total[["p75"]]), `Bootstrap 99.5th percentile` = quiet(tool$current_boot()$total[["p99.5"]]),
           `Discounted best estimate` = quiet(tool$discounted()$total[["discounted"]]), `Risk adjustment` = quiet(tool$ra()$risk_adjustment),
           `Net IBNR` = quiet(if (nrow(tool$net()$layers)) tool$net()$total[["net_ibnr"]]))
    },
    page = reserving_tool_UI, items = c(origin_ = "origin_labels"), kept = "^(valuation|previous)_",
    labels = list(origin_labels = "Origins", tail_method = "Tail", origin_premium = "Premium of origin", origin_prior = "Prior loss ratio of origin, %", origin_method = "Method of origin",
                  excluded_ratios = "Link ratios left out", entered_factors = "Factor entered", factor_reasons = "Reason for the factor")
  )
  output$save_settings <- downloadHandler(filename = function() "reserving_settings.txt", content = function(file) sign_off$save(file))

  observeEvent(input$load_settings, {
    v <- load_settings_values(input$load_settings$datapath, rsv_settings_tool, rsv_settings_version, input$load_settings$name)
    if (is.null(v)) return()
    part <- settings_are_part(v, "data_source")
    if (!part) sign_off$load(v)
    # the choices of the radio buttons and selects, as the page offers them
    choices <- tool_input_choices("reserving", reserving_tool_UI)
    usable <- function(id) setting_usable(v[[id]], rsv_settings_inputs[[id]], choices[[id]])
    # the data shows another triangle once these are set, which then takes the periods, tail and
    # link ratios of the file; otherwise they are set on the triangle showing
    # (of the choices of a layout, only those it reads: another's change nothing, and would leave the
    # file's choices waiting for a triangle that does not come)
    layout <- if (usable("layout")) v$layout else or_default(input$layout, "long")
    data_ids <- c("data_source", if (identical(v$data_source, "upload")) {
      c("data_includes_header", "sep", "dec", "quote", "layout", switch(
        layout,
        listing = c("value_col", "incurred_col", grep("^listing_", names(rsv_settings_inputs), value = TRUE)),
        wide = c("origin_col", "premium_col", "loss_ratio_col", "cumulative"),
        c("origin_col", "development_col", "value_col", "incurred_col", "counts_col", "premium_col", "loss_ratio_col", "cumulative")))
    } else "example")
    changes <- vapply(data_ids, function(id) usable(id) && !identical(as.character(v[[id]]), as.character(input[[id]])), logical(1))
    new_triangle <- any(changes) || (identical(v$data_source, "upload") && is.null(input$file1))

    if (usable("prior_loss_ratio") && !identical(as.numeric(v$prior_loss_ratio), as.numeric(input$prior_loss_ratio))) {
      own_updates$expect("prior_loss_ratio", v$prior_loss_ratio)
    }
    if (usable("method_all") && !identical(v$method_all, input$method_all)) own_updates$expect("method_all", v$method_all)
    # a file of before the cost of capital regimes has the rate only: it is a custom rate
    if (usable("coc_rate") && is.null(v$coc_regime)) updateSelectInput(session, "coc_regime", selected = "custom")
    # and one of before the bootstrap took the selected factors was of the volume-weighted ones
    if (usable("boot_n") && is.null(v$boot_factors)) bslib::update_switch("boot_factors", value = FALSE, session = session)
    # and one of before it could be chosen when a tail is paid had it in the period after the triangle's last
    if (usable("tail_method") && !identical(v$tail_method, "none") && is.null(v$tail_payment)) {
      updateSelectInput(session, "tail_payment", selected = "even")
      updateNumericInput(session, "tail_payment_periods", value = 1)
    }
    for (id in names(rsv_settings_inputs)) {
      if (usable(id) && !id %in% c("periods", "tail_from")) update_setting_input(session, id, rsv_settings_inputs[[id]], v[[id]])
    }
    if (part) return(settings_part_loaded(input$load_settings$name))
    # (also when it is the length showing already, which the page then does not report)
    if (usable("period_length")) loaded$period_chosen <- TRUE
    found <- rsv_recorded_valuations(v)
    if (length(found)) recorded(utils::head(c(found, recorded()), 6))
    loaded$columns <- v[intersect(names(v), names(rsv_settings_inputs)[rsv_settings_inputs == "column"])]
    labels <- v$origin_labels
    if (is.character(labels) && length(labels) > 0) {
      take <- function(x, numeric = TRUE) {
        if (length(x) != length(labels)) return(rep(if (numeric) NA_real_ else NA_character_, length(labels)))
        if (numeric) suppressWarnings(as.numeric(x)) else as.character(x)
      }
      loaded_origins(list(label = labels, premium = take(v$origin_premium), prior = take(v$origin_prior),
                          method = take(v$origin_method, numeric = FALSE), source = v$data_source, example = v$example,
                          fingerprint = if (is.character(v$data_fingerprints)) v$data_fingerprints["file1"] else NA_character_))
    }
    # (one value each, whatever a damaged file has: an error here would end the session)
    single <- function(x) if (length(x) == 1 && !is.na(x)) x
    wanted <- list(periods = single(v$periods), tail_from = single(v$tail_from),
                   exclusions = if (is.character(v$excluded_ratios)) v$excluded_ratios else character(0),
                   entered = v$entered_factors, reasons = v$factor_reasons)
    if (new_triangle) {
      loaded$pending <- wanted
    } else {
      # the triangle showing is the file's: set its periods, tail, link ratios and origins now
      loaded$pending <- NULL
      tool$use_loaded_origins()
      tri <- triangle()
      ratios <- reserving_link_ratios(tri)
      excluded(rsv_exclusion_matrix(wanted$exclusions, ratios))
      set_entered(wanted$entered, wanted$reasons)
      if (!is.null(wanted$periods)) updateSelectInput(session, "periods", selected = as.character(wanted$periods))
      if (!is.null(wanted$tail_from)) updateSelectInput(session, "tail_from", selected = as.character(wanted$tail_from))
      defaults <- origin_defaults(tri, data_premium(), v$prior_loss_ratio, or_default(v$method_all, "cl"))
      for (i in seq_len(nrow(tri))) {
        updateNumericInput(session, origin_id("premium", i), value = defaults$premium[i])
        updateNumericInput(session, origin_id("prior", i), value = defaults$prior[i])
        updateSelectInput(session, origin_id("method", i), selected = defaults$method[i])
      }
      shown_origins$defaults <- defaults
    }
    showNotification(paste0("Loaded the settings of ", input$load_settings$name,
                            if (identical(v$data_source, "upload")) ". Upload the data file to apply its columns." else "."),
                     type = "message", duration = 6)
  })

  # the summary tiles are hidden while empty, and shiny does not render hidden outputs,
  # so they must render even when hidden or they would never appear
  for (id in c("data_overview", "development_stats", "ultimate_stats", "uncertainty_stats", "munich_stats", "more_stats", "roll_stats",
              "ifrs_stats")) {
    outputOptions(output, id, suspendWhenHidden = FALSE)
  }

  residual_chart <- function(by) netsimr_chart(function(dark) rsv_residual_chart(current_boot()$residuals, by, dark),
                                       alt = paste("Scaled Pearson residuals of the chain ladder by", by, "period"))
  output$residual_origin_plot <- residual_chart("origin")
  output$residual_development_plot <- residual_chart("development")
  output$residual_calendar_plot <- residual_chart("calendar")

  list(residual_chart = residual_chart)
}
