#' Server function of the reinsurance pricing tool
#'
#' @description Reads the layer and the rating year, rates the layer on the large
#'   losses (burning cost and Pareto) and on the risk profile (exposure curve or
#'   claim size distribution), blends the rates and prices the layer; paired with
#'   \code{reinsurance_pricing_tool_UI} by
#'   \code{\link{run_shiny_reinsurance_pricing_tool}}.
#' @param input Input for the server function.
#' @param output Output for the server function.
#' @param session Session for the server function.
#' @return Called by shiny for its side effects, the outputs and observers of a
#'   session; the value is not used.
#' @keywords internal
#' @import shiny
reinsurance_pricing_tool_Server <- function(input, output, session) {

  # a single number from an input, NA when it is empty or not a number
  number <- netsimr_input_number

  # each chart is drawn for a theme (netsimr_chart()), on the page and in the report
  chart_set <- netsimr_chart_set(output)
  charts <- chart_set$charts
  add_chart <- chart_set$add

  # the value of an expression with its warnings, or an error; `netsimr_checked()` shows the
  # error in place of the outputs that use it
  attempt <- function(expr) {
    warnings <- character(0)
    result <- tryCatch(
      withCallingHandlers(expr, warning = function(w) {
        warnings <<- c(warnings, conditionMessage(w))
        invokeRestart("muffleWarning")
      }),
      error = function(e) e
    )
    if (!inherits(result, "error")) attr(result, "warnings") <- warnings
    result
  }

  # what a loaded settings file sets once its data shows: the columns of an uploaded file
  # (loaded$columns), and the first and last years (loaded$years). The years typed or loaded for each source of losses,
  # when they are not just the range of its losses, are in loaded$own_years, and what the page was last sent in loaded$shown_years
  loaded <- new.env(parent = emptyenv())
  loaded$columns <- list()
  loaded$years <- NULL
  loaded$own_years <- list()
  # the column the tool last chose for each input (loaded$placed), so that another one is known as the user's
  loaded$placed <- list()
  # goes up with each settings file loaded, whose columns are then chosen in the files on the page too
  loaded_files <- reactiveVal(0)
  # each year's premium, rate index, development and inclusion from a loaded settings file
  loaded_by_year <- reactiveVal(NULL)
  # each year's values typed in the By year card, by the source of the losses and the year, so that a
  # change of the years keeps those of the years still shown
  typed_by_year <- new.env()
  # the distributions a loaded file sets (the claim sizes, and those of the gross portfolio),
  # whose defaults must then not overwrite the file's parameters
  own_updates <- netsimr_own_updates()

  # who prepared and reviewed the work (R/sign_off.R), of the settings and files the last tab gives it
  sign_off <- netsimr_sign_off_server(input, output, session)

  # the tabs, each a function of its own (below), in the order of what they use of each other
  tool <- list(number = number, charts = charts, add_chart = add_chart, attempt = attempt,
               loaded = loaded, loaded_files = loaded_files, loaded_by_year = loaded_by_year, typed_by_year = typed_by_year, own_updates = own_updates,
               sign_off = sign_off)
  tool <- c(tool, xlp_server_layer(input, output, session, tool))
  tool <- c(tool, xlp_server_experience(input, output, session, tool))
  tool <- c(tool, xlp_server_experience_rates(input, output, session, tool))
  tool <- c(tool, xlp_server_exposure(input, output, session, tool))
  tool <- c(tool, xlp_server_pricing(input, output, session, tool))
  tool <- c(tool, xlp_server_programmes(input, output, session, tool))
  tool <- c(tool, xlp_server_portfolio(input, output, session, tool))
  tool <- c(tool, xlp_server_comparison(input, output, session, tool))
  tool <- c(tool, xlp_server_search(input, output, session, tool))
  tool <- c(tool, xlp_server_catastrophe(input, output, session, tool))
  tool <- c(tool, xlp_server_renewal(input, output, session, tool))
  tool <- c(tool, xlp_server_report(input, output, session, tool))
  tool <- c(tool, xlp_server_settings(input, output, session, tool))
  # every reactive of the tabs under its own name here too, where tests of the server find it
  list2env(tool, environment())
  invisible(NULL)
}

# The Layer tab of the reinsurance pricing tool: its outputs and observers. `tool` holds what the
# earlier tabs define; the tab returns what it defines, for the tabs after it.
xlp_server_layer <- function(input, output, session, tool) {
  number <- tool$number

  layer <- reactive({
    deductible <- number(input$deductible)
    limit <- number(input$limit)
    reinstatements <- number(input$reinstatements)
    validate(need(is.finite(deductible) && deductible >= 0, "Enter the deductible of the layer, at least 0."),
             need(is.finite(limit) && limit > 0, "Enter the limit of the layer, above 0."))
    if (is.na(reinstatements)) reinstatements <- Inf
    validate(need(reinstatements >= 0 && (!is.finite(reinstatements) || reinstatements == round(reinstatements)),
                  "The reinstatements must be a whole number of at least 0, or empty for unlimited."))
    rate <- number(input$reinstatement_rate)
    validate(need(is.finite(rate) && rate >= 0, "Enter the reinstatement rate, at least 0%."))
    aggregate_deductible <- number(input$aggregate_deductible)
    validate(netsimr_need_amount(input, "aggregate_deductible", "the annual aggregate deductible"))
    if (is.na(aggregate_deductible)) aggregate_deductible <- 0
    validate(need(aggregate_deductible >= 0, "The annual aggregate deductible must be at least 0."))
    list(deductible = deductible, limit = limit, reinstatements = reinstatements, reinstatement_rate = rate / 100,
         aggregate_deductible = aggregate_deductible,
         aggregate_limit = if (is.finite(reinstatements)) (reinstatements + 1) * limit else Inf)
  })

  rating <- reactive({
    year <- number(input$rating_year)
    premium <- number(input$rating_premium)
    loading <- number(input$loading)
    validate(need(is.finite(year) && year == round(year) && year >= 1900 && year <= 2200, "Enter the rating year, from 1900 to 2200."),
             need(is.finite(premium) && premium > 0, "Enter the subject premium of the rating year, above 0."),
             need(is.finite(loading) && loading >= 0 && loading < 100, "The loading must be from 0% to below 100%."))
    list(year = year, premium = premium, loading = loading / 100)
  })

  list(layer = layer, rating = rating)
}

# The Experience tab of the reinsurance pricing tool: its outputs and observers. `tool` holds what the
# earlier tabs define; the tab returns what it defines, for the tabs after it.
xlp_server_experience <- function(input, output, session, tool) {
  attempt <- tool$attempt
  loaded <- tool$loaded
  loaded_by_year <- tool$loaded_by_year
  loaded_files <- tool$loaded_files
  number <- tool$number
  typed_by_year <- tool$typed_by_year

  read_upload <- function(file, prefix) {
    netsimr_read_upload(input, file, list(header = paste0(prefix, "_header"), sep = paste0(prefix, "_sep"),
                                          dec = paste0(prefix, "_dec")),
                        "Upload a data file, or choose an example.", min_columns = 2)
  }

  # the column the user chose, then the one named in a loaded settings file, then the one showing, then a guess
  keep_column <- function(id, columns, guess) {
    wanted <- loaded$columns[[id]]
    current <- input[[id]]
    before <- loaded$placed[[id]]
    by_user <- !is.null(before) && !is.null(current) && !identical(current, before) && current %in% c("none", columns)
    column <- if (by_user) current else if (!is.null(wanted) && wanted %in% c("none", columns)) wanted else
      if (!is.null(current) && current %in% columns) current else guess
    loaded$placed[[id]] <- column
    column
  }

  loss_upload <- reactive(read_upload(input$loss_file, "loss"))

  observeEvent(list(loss_upload(), loaded_files()), {
    df <- loss_upload()
    columns <- names(df)
    numbers <- netsimr_numeric_columns(df, or_default(input$loss_dec, "."))
    guess <- xlp_guess_losses(numbers, netsimr_date_columns(df))
    year <- keep_column("loss_year_col", columns, guess[1])
    amount <- keep_column("loss_amount_col", columns, guess[2])
    updateSelectizeInput(session, "loss_year_col", choices = columns, selected = year, options = list(placeholder = "Choose the column"))
    updateSelectizeInput(session, "loss_amount_col", choices = columns, selected = amount, options = list(placeholder = "Choose the column"))
  })

  losses <- reactive({
    if (identical(input$loss_source, "upload")) {
      df <- loss_upload()
      netsimr_checked(attempt(xlp_upload_losses(df, input$loss_year_col, input$loss_amount_col, or_default(input$loss_dec, "."))))
    } else {
      NetSimR::xl_large_losses
    }
  })

  # new losses set the first and last years to theirs, unless a loaded settings file gives them or others were typed: a
  # year without a large loss at either end is part of the experience, which the losses do not tell
  sent <- netsimr_replaced_inputs(input)
  show_years <- function(source, years, range) {
    loaded$shown_years <- list(source = source, years = as.numeric(years), range = as.numeric(range))
    # (what the browser has already stays as the user's)
    now <- c(number(isolate(input$first_year)), number(isolate(input$last_year)))
    sent$replace(c("first_year", "last_year")[!(now %in% years & now == years)])
    updateNumericInput(session, "first_year", value = years[1])
    updateNumericInput(session, "last_year", value = years[2])
  }
  keep_typed_years <- function() {
    before <- loaded$shown_years
    typed <- c(number(isolate(sent$value("first_year"))), number(isolate(sent$value("last_year"))))
    if (is.null(before) || anyNA(typed) || identical(typed, before$years)) return()
    loaded$own_years[[before$source]] <- if (!identical(typed, before$range)) typed
  }
  # Years kept from another file, `own`, for losses that go to `last`: the years since that file, whose losses went to `seen`, are
  # added. Without what it went to, as in an older settings file, the years may be left out on purpose, which is asked.
  with_new_years <- function(own, last, seen) {
    if (last <= own[2]) return(own)
    if (is.null(seen)) {
      showNotification(paste0("The file has losses after ", own[2], ", the last year of the settings: they are left out. Change the last year on the Experience tab to use them."),
                       type = "warning", duration = 15)
    } else if (last > seen) {
      showNotification(paste0("The file has losses to ", last, ", so the last year is now ", last, " instead of ", own[2],
                              ". Enter the premiums and the factors of the new years on the Experience tab."), type = "warning", duration = 15)
      own[2] <- last
    }
    own
  }
  observeEvent(losses(), {
    range <- range(losses()$year)
    source <- if (identical(input$loss_source, "upload")) "upload" else "example"
    if (!is.null(loaded$years)) {
      # (a year left empty is the first or the last one of the losses, in the settings as on the page)
      own <- c(number(loaded$years$first), number(loaded$years$last))
      years <- with_new_years(ifelse(is.na(own), as.numeric(range), own), range[2], loaded$years$seen)
      loaded$years <- NULL
      loaded$own_years[[source]] <- if (!identical(as.numeric(years), as.numeric(range))) as.numeric(years)
    } else {
      keep_typed_years()
      own <- loaded$own_years[[source]]
      # (years that none of the losses are in are of other losses)
      years <- if (!is.null(own) && own[1] <= range[2] && own[2] >= range[1]) with_new_years(own, range[2], or_default(loaded$seen[[source]], range[2])) else range
    }
    loaded$seen[[source]] <- as.numeric(range[2])
    show_years(source, years, range)
  })

  years <- reactive({
    data_years <- range(losses()$year)
    first <- number(input$first_year)
    last <- number(input$last_year)
    if (is.na(first)) first <- data_years[1]
    if (is.na(last)) last <- data_years[2]
    validate(need(first == round(first) && last == round(last), "The first and last years must be whole numbers."),
             need(first <= last, "The first year must not be after the last."),
             need(last - first < 100, "The experience can cover at most 100 years."))
    seq(first, last)
  })

  # the inputs of each year get new ids with each set of years, so values typed for other
  # years are never read for these; what was typed is kept by year (below) instead
  generation <- reactiveVal(0)
  shown <- reactiveVal(NULL)
  # the example's figures are not those of uploaded losses, so each source keeps its own
  year_source <- function() if (identical(input$loss_source, "upload")) "upload" else "example"
  observeEvent(years(), {
    shown(list(years = years(), source = year_source()))
    generation(isolate(generation()) + 1)
  })
  year_id <- function(kind, i) paste0("year_", kind, "_", generation(), "_", i)

  # the defaults of each year's inputs: what was typed for the year, then those of a settings file
  # loaded with the same source of losses, for a year it names, otherwise the example's (or no premium, and factors of 1)
  year_defaults <- function(ys, typed = TRUE, source = year_source()) {
    n <- length(ys)
    defaults <- list(premium = rep(NA_real_, n), index = rep(1, n), development = rep(1, n), include = rep(TRUE, n))
    if (source == "example") {
      example <- NetSimR::xl_premium
      at <- match(ys, example$year)
      known <- !is.na(at)
      defaults$premium[known] <- example$premium[at[known]]
      defaults$index[known] <- example$rate_index[at[known]]
      defaults$development[known] <- example$development[at[known]]
    }
    saved <- loaded_by_year()
    if (!is.null(saved) && identical(saved$source, source)) {
      at <- match(ys, saved$year)
      known <- !is.na(at)
      for (kind in names(defaults)) defaults[[kind]][known] <- saved[[kind]][at[known]]
    }
    if (typed) {
      for (kind in names(defaults)) for (i in seq_len(n)) {
        key <- paste(source, kind, ys[i])
        if (exists(key, envir = typed_by_year, inherits = FALSE)) defaults[[kind]][i] <- get(key, envir = typed_by_year)
      }
    }
    defaults
  }

  # a value of the card that differs from its year's default is remembered by year (and
  # forgotten when it is set back to the default)
  observe({
    ys <- shown()$years
    req(length(ys) > 0)
    base <- isolate(year_defaults(ys, typed = FALSE, source = shown()$source))
    for (kind in names(base)) for (i in seq_along(ys)) {
      x <- input[[year_id(kind, i)]]
      if (is.null(x)) next
      key <- paste(shown()$source, kind, ys[i])
      default <- base[[kind]][i]
      same <- if (is.logical(default)) identical(isTRUE(x), isTRUE(default)) else {
        (is.na(x) && is.na(default)) || isTRUE(all.equal(as.numeric(x), default))
      }
      if (same) {
        if (exists(key, envir = typed_by_year, inherits = FALSE)) rm(list = key, envir = typed_by_year)
      } else {
        assign(key, x, envir = typed_by_year)
      }
    }
  })

  output$year_inputs <- renderUI({
    ys <- years()
    defaults <- isolate(year_defaults(ys))
    head <- function(x) div(class = "dft-grid-head", x)
    cells <- lapply(seq_along(ys), function(i) {
      y <- ys[i]
      cell <- function(input, col, kind, name) netsimr_paste_cell(netsimr_hidden_label(input), i, col, kind, name, y)
      tagList(
        div(class = "xlp-year-name", y),
        cell(netsimr_amount_input(year_id("premium", i), paste("Subject premium of", y), value = defaults$premium[i], min = 0),
             1, "amount", "premiums"),
        cell(numericInput(year_id("index", i), paste("Rate index of", y), value = defaults$index[i], min = 0, step = 0.01, width = "100%"),
             2, "ratio", "rate indices"),
        cell(numericInput(year_id("development", i), paste("Development of", y), value = defaults$development[i], min = 0, step = 0.01,
                          width = "100%"), 3, "ratio", "development factors"),
        checkboxInput(year_id("include", i), span(class = "visually-hidden", paste("Include", y)), value = defaults$include[i])
      )
    })
    tagList(
      netsimr_paste_grid(
        div(class = "xlp-year-wrap",
            div(class = "xlp-year-grid",
                head("Year"), head("Subject premium"), head("Rate index"), head("Development"), head("Include"), cells)),
        "year", "years", paste("To paste from Excel, copy one or more columns, click the box of the first year and press Ctrl+V.",
                               "With the years in the first column, the values go to the years they are for.")),
      netsimr_help("The rate index brings a year's premium to the rating year's rates and exposure (its on-level premium):",
                   "a factor near 1, such as the \"Factor to the latest year\" of NetRateChange's rate index;",
               "the development factor takes its layer losses to ultimate. Clear Include to leave a year out.")
    )
  })

  # each year's inputs, or their defaults before the By year card has been shown
  year_values <- reactive({
    ys <- years()
    defaults <- year_defaults(ys)
    value <- function(kind, i) {
      x <- input[[year_id(kind, i)]]
      if (is.null(x)) defaults[[kind]][i] else x
    }
    list(
      year = ys,
      premium = vapply(seq_along(ys), function(i) number(value("premium", i)), numeric(1)),
      index = vapply(seq_along(ys), function(i) number(value("index", i)), numeric(1)),
      development = vapply(seq_along(ys), function(i) number(value("development", i)), numeric(1)),
      include = vapply(seq_along(ys), function(i) isTRUE(value("include", i)), logical(1))
    )
  })

  list(read_upload = read_upload, keep_column = keep_column, loss_upload = loss_upload, losses = losses,
       years = years, show_years = show_years, generation = generation, year_id = year_id, year_defaults = year_defaults,
       year_values = year_values)
}

# The rates of the Experience tab, the burning cost and the Pareto, with their table and charts.
xlp_server_experience_rates <- function(input, output, session, tool) {
  add_chart <- tool$add_chart
  attempt <- tool$attempt
  layer <- tool$layer
  losses <- tool$losses
  number <- tool$number
  rating <- tool$rating
  year_values <- tool$year_values

  # the experience in the form of burning_cost() and pareto_rating()
  experience <- reactive({
    v <- year_values()
    l <- losses()
    validate(need(all(is.finite(v$premium) & v$premium > 0),
                  paste("Enter the subject premium of each year in the By year card:",
                        paste(v$year[!(is.finite(v$premium) & v$premium > 0)], collapse = ", "))),
             need(all(is.finite(v$index) & v$index > 0), "Every year's rate index must be above 0."),
             need(all(is.finite(v$development) & v$development >= 0), "Every year's development factor must be at least 0."),
             need(any(v$include), "Include at least one year."))
    inflation <- number(input$inflation)
    validate(need(is.finite(inflation) && inflation > -100, "Enter the claims inflation, above -100%."))
    validate(need(!(stats::median(v$index) >= 50), paste0("The rate indices look like an index of around 100. Enter the factor that brings each year's premium to the rating year: ",
                                                          "the index of the rating year over the index of the year, such as 1.05.")))
    inside <- l$year >= min(v$year) & l$year <= max(v$year)
    names_by_year <- function(x) stats::setNames(x, v$year)
    list(losses = l[inside, , drop = FALSE], outside = sum(!inside),
         premium = data.frame(year = v$year, premium = v$premium), index = names_by_year(v$index),
         development = names_by_year(v$development), exclude = v$year[!v$include], inflation = inflation / 100)
  })

  # (for any layer: the Layer tab's, and those of the Renewal tab)
  bc_for <- function(lay) {
    ex <- experience()
    r <- rating()
    threshold <- number(input$threshold)
    validate(netsimr_need_amount(input, "threshold", "the reporting threshold"))
    netsimr_checked(attempt(burning_cost(
      ex$losses, ex$premium, lay$deductible, lay$limit, aggregate_deductible = lay$aggregate_deductible,
      aggregate_limit = lay$aggregate_limit, inflation = ex$inflation, rating_year = r$year, development = ex$development,
      premium_index = ex$index, threshold = if (is.finite(threshold) && threshold > 0) threshold,
      exclude = if (length(ex$exclude) > 0) ex$exclude, weights = or_default(input$weights, "premium"),
      rating_premium = r$premium
    )))
  }
  bc <- reactive(bc_for(layer()))

  # the Pareto rating, or the error that stops it (it needs a threshold of at most the
  # deductible and at least two losses above it)
  pareto_for <- function(lay) {
    ex <- experience()
    r <- rating()
    threshold <- number(input$pareto_threshold)
    alpha <- number(input$pareto_alpha)
    reporting <- number(input$threshold)
    if (!(is.finite(threshold) && threshold > 0)) return(simpleError("Enter the Pareto threshold, above 0."))
    attempt(pareto_rating(
      ex$losses, ex$premium, threshold, lay$deductible, lay$limit, inflation = ex$inflation, rating_year = r$year,
      development = ex$development, premium_index = ex$index, exclude = if (length(ex$exclude) > 0) ex$exclude,
      alpha = if (is.finite(alpha)) alpha, rating_premium = r$premium,
      reporting_threshold = if (is.finite(reporting) && reporting > 0) reporting
    ))
  }
  pareto <- reactive(pareto_for(layer()))

  output$experience_stats <- renderUI({
    b <- bc()
    p <- pareto()
    pareto_ok <- !inherits(p, "error")
    used <- b$by_year$year[b$by_year$included]
    div(
      class = "dft-stats",
      netsimr_stat_tile("Years", length(used), icon_name = "calendar", note = paste(min(used), "to", max(used))),
      netsimr_stat_tile("Losses in the layer", format(b$n_layer_losses, big.mark = ",", scientific = FALSE), icon_name = "bolt"),
      netsimr_stat_tile("Burning cost", netsimr_percent(b$rate, 2), icon_name = "fire", accent = TRUE, note = "Of subject premium"),
      netsimr_stat_tile("Expected layer loss", netsimr_amount(b$expected_loss), icon_name = "coins", note = "Burning cost"),
      netsimr_stat_tile("Pareto", if (pareto_ok) netsimr_percent(p$rate, 2) else netsimr_dash, icon_name = "chart-line",
                    note = if (pareto_ok) paste0("Alpha ", formatC(p$alpha, format = "f", digits = 2), if (xlp_annual_terms(layer())) "; before the annual terms") else "Not available")
    )
  })

  # the tables are built as the arguments of netsimr_table(), for the page and the report
  bc_table <- function() {
    b <- bc()
    y <- b$by_year
    rows <- lapply(seq_len(nrow(y)), function(i) {
      list(as.character(y$year[i]), format(y$losses[i]), format(y$layer_count[i]), netsimr_amount(y$layer_losses[i], scale = y$layer_losses),
           netsimr_amount(y$aggregate_losses[i], scale = y$aggregate_losses), netsimr_amount(y$onlevel_premium[i], scale = y$onlevel_premium), netsimr_percent(y$burning_cost[i], 2))
    })
    used <- y[y$included, ]
    total <- list("Total", format(sum(used$losses)), format(sum(used$layer_count)), netsimr_amount(sum(used$layer_losses)),
                  netsimr_amount(sum(used$aggregate_losses)), netsimr_amount(sum(used$onlevel_premium)), netsimr_percent(b$rate, 2))
    ex <- experience()
    notes <- c(
      if (any(!y$included)) paste0("Left out: ", paste(y$year[!y$included], collapse = ", "), "."),
      if (ex$outside > 0) paste0(ex$outside, " loss", if (ex$outside > 1) "es" else "", " outside the years ",
                                 min(y$year), " to ", max(y$year), " left out."),
      "Developed: the layer losses times the year's development factor, after any annual aggregate terms.",
      if (identical(b$weights, "equal")) "The burning cost is the mean of the years'." else
        "The burning cost is the total layer losses over the total on-level premium.",
      if (is.finite(b$aggregate_limit) || b$aggregate_deductible > 0) {
        paste0("Aggregate losses after the annual deductible of ", netsimr_amount(b$aggregate_deductible), " and limit of ",
               if (is.finite(b$aggregate_limit)) netsimr_amount(b$aggregate_limit) else "none", ".")
      },
      attr(b, "warnings")
    )
    list(header = c("Year", "Losses", "In layer", "Layer losses", "Developed", "On-level premium", "Burning cost"),
         rows = rows, total = total, note = notes, excluded = !y$included)
  }

  output$burning_cost_table <- renderUI({
    t <- bc_table()
    row <- function(cells, class = NULL) tags$tr(class = class, lapply(cells, tags$td))
    tagList(
      div(class = "dft-table-wrap",
          tags$table(class = "dft-table",
                     tags$thead(tags$tr(lapply(t$header, tags$th))),
                     tags$tbody(lapply(seq_along(t$rows), function(i) row(t$rows[[i]], if (t$excluded[i]) "xlp-excluded")),
                                row(t$total, "dft-total")))),
      p(class = "dft-table-note", paste(t$note, collapse = " "))
    )
  })

  add_chart("burning_cost_plot", function(in_dark) {
    b <- bc()
    y <- b$by_year
    netsimr_category_chart(as.character(y$year), bars = list(name = "Burning cost of the year", values = y$burning_cost,
                                                        colour = xlp_chart_colours(in_dark)$accent_soft),
                       lines = list(list(name = paste("Burning cost", netsimr_percent(b$rate, 2)), values = rep(b$rate, nrow(y)),
                                         colour = netsimr_palette[1])),
                       x_title = "Year", y_title = "Layer losses over on-level premium", dark = in_dark, y_percent = TRUE)
  }, alt = "Burning cost of each year, with the burning cost of all the years")

  losses_chart <- function(in_dark) {
    b <- bc()
    lay <- layer()
    validate(need(nrow(b$losses) > 0, "There are no losses in these years."))
    xlp_losses_chart(b$losses, b$by_year$year, lay$deductible, lay$limit, in_dark)
  }
  add_chart("losses_plot", losses_chart, alt = "Indexed large losses of each year against the layer")
  add_chart("layer_losses_plot", losses_chart, alt = "Indexed large losses of each year against the layer")

  add_chart("pareto_plot", function(in_dark) {
    p <- netsimr_checked(pareto())
    validate(need(p$n > 0, "No losses above the Pareto threshold in the years included."))
    xlp_pareto_chart(p$losses$indexed[p$losses$year %in% p$by_year$year[p$by_year$included]], p$threshold, p$alpha, in_dark, isTRUE(p$estimated))
  }, alt = "Share of the large losses above each size, observed and fitted by the Pareto")

  # what the Pareto rating found, or NULL without one
  pareto_text <- function() {
    p <- pareto()
    if (inherits(p, "error")) return(NULL)
    paste0(p$n, " losses above ", netsimr_amount(p$threshold), " in the money of ", p$rating_year, "; alpha ",
           formatC(p$alpha, format = "f", digits = 3),
           if (!isTRUE(all.equal(p$alpha, p$alpha_estimated)) && is.finite(p$alpha_estimated)) {
             paste0(" (estimated ", formatC(p$alpha_estimated, format = "f", digits = 3), ")")
           } else if (isTRUE(p$estimated)) {
             paste0(" (90% interval ", paste(formatC(p$alpha_interval, format = "f", digits = 2), collapse = " to "), ")")
           },
           ". Expected ", formatC(p$expected_count, format = "f", digits = 2), " losses above the threshold in ", p$rating_year,
           if (any(p$by_year$development[p$by_year$included] != 1)) ", with each year's development factor on its number of losses",
           ", each with ", netsimr_amount(p$layer_severity), " in the layer on average.",
           if (isTRUE(p$estimated)) paste0(" With so many losses the rate of ", netsimr_percent(p$rate, 2), " could be from ", netsimr_percent(p$rate_interval[1], 2), " to ",
                                           netsimr_percent(p$rate_interval[2], 2), " (90% interval)."),
           if (length(attr(p, "warnings"))) paste0(" ", paste(attr(p, "warnings"), collapse = " ")))
  }

  output$pareto_note <- renderUI({
    text <- pareto_text()
    if (!is.null(text)) p(class = "dft-table-note", text)
  })

  output$download_burning_cost <- downloadHandler(
    filename = function() "burning_cost_by_year.csv",
    content = function(file) netsimr_write_csv(bc()$by_year, file)
  )
  output$download_losses <- downloadHandler(
    filename = function() "indexed_losses.csv",
    content = function(file) netsimr_write_csv(bc()$losses, file)
  )

  list(bc_for = bc_for, pareto_for = pareto_for, experience = experience, bc = bc, pareto = pareto,
       bc_table = bc_table, losses_chart = losses_chart, pareto_text = pareto_text)
}

# The Exposure tab of the reinsurance pricing tool: its outputs and observers. `tool` holds what the
# earlier tabs define; the tab returns what it defines, for the tabs after it.
xlp_server_exposure <- function(input, output, session, tool) {
  add_chart <- tool$add_chart
  attempt <- tool$attempt
  keep_column <- tool$keep_column
  layer <- tool$layer
  loaded_files <- tool$loaded_files
  number <- tool$number
  own_updates <- tool$own_updates
  rating <- tool$rating
  read_upload <- tool$read_upload

  profile_upload <- reactive(read_upload(input$profile_file, "profile"))

  observeEvent(list(profile_upload(), loaded_files()), {
    df <- profile_upload()
    columns <- names(df)
    numbers <- netsimr_numeric_columns(df, or_default(input$profile_dec, "."))
    ratio_guess <- or_default(netsimr_guess_column(numbers, "loss.?ratio|^lr$|elr"), "none")
    guess <- xlp_guess_profile(numbers, ratio_guess)
    size <- keep_column("size_col", columns, guess[1])
    premium <- keep_column("premium_col", columns, guess[2])
    ratio <- keep_column("loss_ratio_col", columns, if (ratio_guess %in% c(size, premium)) "none" else ratio_guess)
    band <- keep_column("band_col", columns, or_default(netsimr_guess_column(columns, "band|label|name|range", c(size, premium, ratio)),
                                                        "none"))
    updateSelectizeInput(session, "size_col", choices = columns, selected = size, options = list(placeholder = "Choose the column"))
    updateSelectizeInput(session, "premium_col", choices = columns, selected = premium, options = list(placeholder = "Choose the column"))
    updateSelectizeInput(session, "loss_ratio_col", choices = c("None" = "none", columns), selected = ratio)
    updateSelectizeInput(session, "band_col", choices = c("None" = "none", columns), selected = band)
  })

  profile <- reactive({
    if (identical(input$profile_source, "upload")) {
      df <- profile_upload()
      type <- or_default(input$profile_type, "property")
      result <- netsimr_checked(attempt(xlp_upload_profile(df, type, input$size_col, input$premium_col, input$loss_ratio_col,
                                                   input$band_col, or_default(input$profile_dec, "."))))
      list(profile = result, type = type, description = NULL)
    } else {
      xlp_example_profile(or_default(input$profile_example, "property"))
    }
  })

  # the business of the profile, for the curve settings that show
  output$profile_type <- renderText(profile()$type)

  observeEvent(input$severity, {
    s <- xlp_severities[[input$severity]]
    if (is.null(s)) return()
    # (a settings file sets the values itself)
    from_file <- own_updates$is_echo("severity", input$severity)
    for (j in seq_along(s$params)) {
      updateNumericInput(session, paste0("severity_p", j), label = s$params[j], value = if (!from_file) s$defaults[j])
    }
  }, ignoreInit = TRUE)

  curve <- reactive({
    choice <- or_default(input$curve, "Y3")
    if (identical(choice, "c")) {
      c <- number(input$curve_c)
      validate(need(is.finite(c) && c >= 0, "Enter the Swiss Re c, at least 0."))
      c
    } else if (identical(choice, "bg")) {
      b <- number(input$curve_b)
      g <- number(input$curve_g)
      validate(need(is.finite(b) && b >= 0, "Enter b, at least 0."), need(is.finite(g) && g >= 1, "Enter g, at least 1."))
      c(b = b, g = g)
    } else {
      choice
    }
  })

  severity <- reactive({
    id <- or_default(input$severity, "LogNormal")
    s <- xlp_severities[[id]]
    validate(need(!is.null(s), "Choose a claim size distribution."))
    params <- vapply(seq_along(s$params), function(j) number(input[[paste0("severity_p", j)]]), numeric(1))
    validate(need(all(is.finite(params)), "Enter the parameters of the claim size distribution."))
    tail <- NULL
    if (isTRUE(input$severity_tail) && id != "Riebesell") {
      threshold <- number(input$severity_tail_threshold)
      alpha <- number(input$severity_tail_alpha)
      validate(need(is.finite(threshold) && threshold > 0, "Enter the tail threshold, above 0."),
               need(is.finite(alpha) && alpha > 0, "Enter the tail alpha, above 0."))
      tail <- list(threshold = threshold, alpha = alpha)
    }
    list(id = id, params = params, tail = tail)
  })

  exposure_for <- function(lay) {
    pr <- profile()
    lr <- number(input$loss_ratio)
    has_ratio <- "loss_ratio" %in% names(pr$profile)
    validate(need(has_ratio || (is.finite(lr) && lr >= 0), "Enter the expected loss ratio, at least 0%."))
    loss_ratio <- if (has_ratio) NULL else lr / 100
    if (identical(pr$type, "casualty")) {
      s <- severity()
      netsimr_checked(attempt(casualty_exposure_rating(pr$profile, lay$deductible, lay$limit, s$id, s$params, loss_ratio = loss_ratio,
                                                       pareto_thresholds = s$tail$threshold, pareto_alphas = s$tail$alpha)))
    } else {
      netsimr_checked(attempt(property_exposure_rating(pr$profile, lay$deductible, lay$limit, curve(), loss_ratio = loss_ratio)))
    }
  }
  exposure <- reactive(exposure_for(layer()))
  # what the exposure rates rest on, in words: the curve or the claim sizes, and the loss ratio
  exposure_basis <- function() {
    e <- exposure()
    ratio <- unique(e$bands$loss_ratio)
    paste0(if (identical(e$type, "property")) paste0("Property, ", e$curve$label) else paste0("Casualty, ", xlp_severity_text(e$severity)),
           "; loss ratio ", if (length(ratio) == 1) netsimr_percent_typed(ratio) else "by band, from the profile")
  }

  output$exposure_stats <- renderUI({
    e <- exposure()
    r <- rating()
    basis <- if (identical(e$type, "property")) e$curve$label else xlp_severity_text(e$severity)
    div(
      class = "dft-stats",
      netsimr_stat_tile("Bands", nrow(e$bands), icon_name = "table-list",
                    note = paste0(if (identical(e$type, "property")) "Property" else "Casualty", "; ", basis)),
      netsimr_stat_tile("Ground-up loss", netsimr_amount(e$ground_up_loss), icon_name = "coins",
                    note = paste("Of a premium of", netsimr_amount(e$subject_premium))),
      netsimr_stat_tile("Exposure rate", netsimr_percent(e$rate, 2), icon_name = "percent", accent = TRUE, note = "Of subject premium"),
      netsimr_stat_tile("Expected layer loss", netsimr_amount(e$rate * r$premium), icon_name = "flag-checkered",
                    note = paste0("At the rating year's premium of ", netsimr_amount(r$premium), if (xlp_annual_terms(layer())) ", before the annual terms"))
    )
  })

  exposure_table <- function() {
    e <- exposure()
    bands <- e$bands
    property <- identical(e$type, "property")
    size <- if (property) bands$sum_insured else bands$policy_limit
    label <- if ("band" %in% names(bands)) as.character(bands$band) else netsimr_amount(size)
    # the loss ratio has a column only when the bands' differ
    one_ratio <- length(unique(bands$loss_ratio)) == 1
    # (a profile of thousands of policies shows those that matter to the layer)
    shown <- xlp_largest(bands$layer_loss, 250)
    cells <- c(list(label, netsimr_amount(size), netsimr_amount(bands$premium)),
               if (!one_ratio) list(netsimr_percent(bands$loss_ratio)),
               list(netsimr_amount(bands$expected_loss)),
               if (property) list(paste(netsimr_percent(bands$deductible_share, 0), "to", netsimr_percent(bands$exhaustion_share, 0))),
               list(netsimr_percent(bands$layer_share, 2), netsimr_amount(bands$layer_loss)))
    rows <- lapply(shown, function(i) lapply(cells, `[[`, i))
    total <- c(list("Total", "", netsimr_amount(e$subject_premium)),
               if (!one_ratio) list(netsimr_percent(e$ground_up_loss / e$subject_premium)),
               list(netsimr_amount(e$ground_up_loss)), if (property) list(""),
               list(netsimr_percent(e$expected_loss / e$ground_up_loss, 2), netsimr_amount(e$expected_loss)))
    header <- c("Band", if (property) "Sum insured" else "Policy limit", "Premium", if (!one_ratio) "Loss ratio",
                "Expected loss", if (property) "Layer, of sum insured", "Layer share", "Layer loss")
    note <- c(
      if (length(shown) < nrow(bands)) {
        paste0("The ", length(shown), " rows with the largest layer loss, of ", netsimr_count(nrow(bands)), ": the total and the downloads have them all.")
      },
      if (one_ratio) paste0("Expected loss: the premium times the loss ratio of ", netsimr_percent_typed(bands$loss_ratio[1]), "."),
      if (property) {
        paste0("Layer, of sum insured: the layer's deductible and top as shares of the band's sum insured; the layer",
               " share is the exposure curve's increase between them (", e$curve$label, ").")
      } else {
        paste0("The layer share is the layer's part of the ", if (identical(e$severity$id, "Riebesell")) "factor of" else "limited expected value of a claim up to", " the policy limit (",
               xlp_severity_text(e$severity), ").")
      },
      profile()$description
    )
    list(header = header, rows = rows, total = total, note = note)
  }

  output$exposure_table <- renderUI(do.call(netsimr_table, exposure_table()))

  add_chart("band_plot", function(in_dark) {
    e <- exposure()
    bands <- e$bands
    size <- if (identical(e$type, "property")) bands$sum_insured else bands$policy_limit
    label <- if ("band" %in% names(bands)) as.character(bands$band) else netsimr_amount(size)
    shown <- xlp_largest(bands$layer_loss, 50)
    netsimr_category_chart(label[shown], bars = list(name = "Expected layer loss", values = bands$layer_loss[shown],
                                          colour = xlp_chart_colours(in_dark)$accent_soft),
                       x_title = if (length(shown) < nrow(bands)) paste("Band, the", length(shown), "with the largest layer loss") else "Band", y_title = "Expected layer loss", dark = in_dark)
  }, alt = "Expected loss to the layer of each band of the risk profile")

  add_chart("curve_plot", function(in_dark) {
    e <- exposure()
    if (identical(e$type, "property")) {
      xlp_property_curve_chart(e$curve, in_dark)
    } else {
      lay <- layer()
      s <- severity()
      lev <- pricing_lev(s$id, s$params, s$tail$threshold, s$tail$alpha)
      xlp_casualty_curve_chart(lev$fn, lev$label, e$bands$policy_limit, lay$deductible, lay$limit, in_dark)
    }
  }, alt = "The exposure curve or limited expected value of the exposure rating")

  output$download_exposure <- downloadHandler(
    filename = function() "exposure_rating.csv",
    content = function(file) netsimr_write_csv(xlp_exposure_download(exposure()), file)
  )

  list(profile_upload = profile_upload, profile = profile, exposure_basis = exposure_basis, curve = curve, severity = severity,
       exposure = exposure, exposure_for = exposure_for, exposure_table = exposure_table)
}

# The Pricing tab of the reinsurance pricing tool: its outputs and observers. `tool` holds what the
# earlier tabs define; the tab returns what it defines, for the tabs after it.
xlp_server_pricing <- function(input, output, session, tool) {
  add_chart <- tool$add_chart
  bc <- tool$bc
  exposure <- tool$exposure
  layer <- tool$layer
  number <- tool$number
  pareto <- tool$pareto
  rating <- tool$rating
  years <- tool$years

  # the rate of each method, NA (with the reason) when it cannot be found
  method_rates_for <- function(lay, bc = function() tool$bc_for(lay), pareto = function() tool$pareto_for(lay), exposure = function() tool$exposure_for(lay)) {
    rate_of <- function(expr) {
      result <- tryCatch(expr, error = function(e) e)
      if (inherits(result, "error")) list(rate = NA_real_, note = conditionMessage(result)) else result
    }
    terms <- if (is.null(lay)) layer() else lay
    premium <- rating()$premium
    # the exposure and the Pareto ratings are before the annual terms: the rate after them, with the
    # reinstated cover used, from the distribution of the layer's losses in a year. (The burning cost
    # applies them to each past year.)
    after_terms <- function(x) {
      if (!xlp_annual_terms(terms)) {
        return(list(rate = x$rate, before = x$rate, used = if (terms$reinstatements > 0) x$rate * premium / terms$limit else 0))
      }
      a <- annual_layer_loss(x, terms$aggregate_deductible, terms$aggregate_limit, premium)
      list(rate = a$rate, before = x$rate, used = a$reinstated)
    }
    # (the burning cost's terms are on the past years as they were: those of a much smaller book, brought
    # to the rating year's premium, can come to more than the layer pays)
    most <- (1 + terms$reinstatements) * terms$limit
    burning <- rate_of({
      b <- bc()
      if (is.finite(b$rate) && b$rate * premium > most * (1 + 1e-9)) {
        stop("Its expected loss of ", netsimr_amount(b$rate * premium), " is more than the layer can pay in a year with its reinstatements (", netsimr_amount(most),
             "): the past years, at the rating year's premium, would use up the cover. The Pareto and the exposure rates allow for that.", call. = FALSE)
      }
      list(rate = b$rate, used = reinstated_share(b$rate * premium, terms, past_years_of(b)), n = b$n_layer_losses, note = NULL)
    })
    par <- rate_of({
      p <- pareto()
      if (inherits(p, "error")) stop(conditionMessage(p))
      c(after_terms(p), list(n = p$n, note = NULL))
    })
    expo <- rate_of(c(after_terms(exposure()), list(note = NULL)))
    method <- or_default(input$experience_method, "burning_cost")
    experience_rate <- if (identical(method, "pareto")) par else burning
    weight <- or_default(input$experience_weight, 50) / 100
    blended <- if (is.finite(experience_rate$rate) && is.finite(expo$rate)) {
      list(rate = weight * experience_rate$rate + (1 - weight) * expo$rate, used = weight * experience_rate$used + (1 - weight) * expo$used, note = NULL)
    } else if (is.finite(experience_rate$rate)) {
      # (the weight said everywhere is the one used: all of the rating that is available)
      weight <- 1
      list(rate = experience_rate$rate, used = experience_rate$used, note = "The exposure rating is not available, so the blend is the experience rate.")
    } else if (is.finite(expo$rate)) {
      weight <- 0
      list(rate = expo$rate, used = expo$used, note = "The experience rating is not available, so the blend is the exposure rate.")
    } else {
      list(rate = NA_real_, note = "Neither rating is available.")
    }
    list(`Burning cost` = burning, Pareto = par, Exposure = expo, Blended = blended,
         experience = if (identical(method, "pareto")) "Pareto" else "Burning cost", weight = weight,
         experience_n = experience_rate$n)
  }
  method_rates <- reactive(method_rates_for(NULL, bc, pareto, exposure))

  # the past years' layer losses at the rating year's premium, from the burning cost, or NULL:
  # they give the reinstated cover the burning cost can expect to use
  past_years_of <- function(b) {
    if (is.null(b) || !(b$expected_loss > 0)) return(NULL)
    used <- b$by_year[b$by_year$included, ]
    # each year weighs as it does in the burning cost: by its on-level premium, or equally
    weights <- if (identical(b$weights, "premium")) used$onlevel_premium else rep(1, nrow(used))
    list(losses = used$at_rating_premium, weights = weights,
         expected_loss = stats::weighted.mean(used$at_rating_premium, weights))
  }

  # the expected reinstated cover as a share of the limit, for an expected loss: the past
  # years' layer losses scaled so that their (weighted) mean is that expected loss, each
  # capped at the reinstated cover; without them, the expected loss over the limit, at most
  # the reinstatements
  reinstated_share <- function(expected_loss, lay, years) {
    n <- lay$reinstatements
    if (n == 0) return(0)
    if (is.null(years)) return(min(expected_loss / lay$limit, n))
    scaled <- years$losses * expected_loss / years$expected_loss
    stats::weighted.mean(pmin(scaled, n * lay$limit), years$weights) / lay$limit
  }

  # each method's rate, expected loss and technical premium
  pricing <- reactive({
    m <- method_rates()
    lay <- layer()
    r <- rating()
    methods <- c("Burning cost", "Pareto", "Exposure", "Blended")
    rows <- lapply(methods, function(name) {
      rate <- m[[name]]$rate
      if (!is.finite(rate)) {
        return(data.frame(method = name, rate = NA_real_, expected_loss = NA_real_, total_premium = NA_real_,
                          upfront_premium = NA_real_, reinstatement_premium = NA_real_, rate_on_line = NA_real_,
                          payback = NA_real_, note = or_default(m[[name]]$note, "")))
      }
      el <- rate * r$premium
      tp <- technical_premium(el, lay$limit, loading = r$loading, reinstatements = lay$reinstatements,
                              reinstatement_rate = lay$reinstatement_rate, used = m[[name]]$used)
      data.frame(method = name, rate = rate, expected_loss = el, total_premium = tp$total_premium,
                 upfront_premium = tp$upfront_premium, reinstatement_premium = tp$reinstatement_premium,
                 rate_on_line = tp$rate_on_line, payback = tp$payback, note = or_default(m[[name]]$note, ""))
    })
    out <- do.call(rbind, rows)
    attr(out, "experience") <- m$experience
    attr(out, "weight") <- m$weight
    # what the annual terms take off the rates that are before them
    attr(out, "terms_take") <- vapply(m[c("Pareto", "Exposure")], function(x) if (is.finite(x$rate) && x$before > 0) 1 - x$rate / x$before else NA_real_, numeric(1))
    out
  })

  observeEvent(input$use_credibility, {
    m <- method_rates()
    full <- number(input$full_credibility)
    if (!is.finite(or_default(m$experience_n, NA_real_)) || !is.finite(full) || full <= 0) {
      showNotification("The credibility weight needs the experience rating and a number of losses for full credibility.",
                       type = "error", duration = 6)
      return()
    }
    z <- credibility_weight(m$experience_n, full)
    updateSliderInput(session, "experience_weight", value = round(100 * z))
    showNotification(paste0("Weight of the experience: ", round(100 * z), "% (", m$experience_n, " losses)."),
                     type = "message", duration = 5)
  })

  # a blend of the user's own losses with the example's risk profile, or the other way round, in words: the
  # rate is then partly that of a made-up portfolio
  half_example <- function(p) {
    uploaded <- c(losses = identical(input$loss_source, "upload"), profile = identical(input$profile_source, "upload"))
    weight <- attr(p, "weight")
    if (all(uploaded) || !any(uploaded) || !is.finite(weight) || weight == uploaded[["losses"]]) return(NULL)
    if (uploaded[["losses"]]) {
      return(paste0("The blend gives ", netsimr_percent(1 - weight, 0), " to the exposure rating of the example's risk profile, a made-up portfolio: ",
                    "upload yours on the Exposure tab, or give the experience a weight of 100%."))
    }
    paste0("The blend gives ", netsimr_percent(weight, 0), " to the experience of the example's losses, which are made up: upload yours on the ",
           "Experience tab, or give the experience a weight of 0%.")
  }

  output$pricing_stats <- renderUI({
    p <- pricing()
    blended <- p[p$method == "Blended", ]
    lay <- layer()
    ok <- is.finite(blended$rate)
    made_up <- half_example(p)
    tagList(if (!is.null(made_up)) netsimr_help(made_up), div(
      class = "dft-stats",
      netsimr_stat_tile("Expected layer loss", if (ok) netsimr_amount(blended$expected_loss) else netsimr_dash, icon_name = "coins",
                    note = paste0(round(100 * attr(p, "weight")), "% ", attr(p, "experience"), ", ",
                                  round(100 * (1 - attr(p, "weight"))), "% exposure")),
      netsimr_stat_tile("Technical premium", if (ok) netsimr_amount(blended$upfront_premium) else netsimr_dash, icon_name = "tags", accent = TRUE,
                    note = if (ok && blended$reinstatement_premium > 0) {
                      paste("Upfront; and", netsimr_amount(blended$reinstatement_premium), "expected from reinstatements")
                    } else "Upfront"),
      netsimr_stat_tile("Rate on line", if (ok) netsimr_percent(blended$rate_on_line, 2) else netsimr_dash, icon_name = "percent",
                    note = paste("Of the limit of", netsimr_amount(lay$limit))),
      netsimr_stat_tile("Payback", if (ok) xlp_payback_text(blended$payback) else netsimr_dash,
                    icon_name = "rotate"),
      netsimr_stat_tile("Rate", if (ok) netsimr_percent(blended$upfront_premium / rating()$premium, 2) else netsimr_dash,
                    icon_name = "scale-balanced", note = "Upfront premium over subject premium")
    ))
  })

  pricing_rows <- function(p, full = TRUE) {
    lapply(seq_len(nrow(p)), function(i) {
      cells <- list(p$method[i], netsimr_percent(p$rate[i], 2), netsimr_amount(p$expected_loss[i], scale = p$expected_loss))
      if (full) cells <- c(cells, list(netsimr_amount(p$upfront_premium[i], scale = p$upfront_premium), netsimr_amount(p$reinstatement_premium[i], scale = p$reinstatement_premium)))
      c(cells, list(netsimr_percent(p$rate_on_line[i], 2)))
    })
  }

  # (`made_up`: with the note of half_example(), which the Pricing tab has above its figures)
  pricing_notes <- function(p, made_up = TRUE) {
    lay <- layer()
    with_note <- nzchar(p$note)
    c(if (any(with_note)) paste0(p$method[with_note], ": ", p$note[with_note]),
      if (made_up) half_example(p),
      paste0("Blended: ", round(100 * attr(p, "weight")), "% ", attr(p, "experience"), " and ",
             round(100 * (1 - attr(p, "weight"))), "% exposure."),
      if (xlp_annual_terms(lay)) {
        take <- attr(p, "terms_take")
        take <- take[is.finite(take)]
        paste0("The annual terms (", paste(c(if (lay$aggregate_deductible > 0) paste("a deductible of", netsimr_amount(lay$aggregate_deductible)),
                                             if (is.finite(lay$aggregate_limit)) paste("at most", netsimr_amount(lay$aggregate_limit), "a year")), collapse = ", "),
               ") apply to every method: to each past year of the burning cost",
               if (length(take)) paste0(", and to the year's losses that the ", paste(c(Pareto = "Pareto", Exposure = "exposure")[names(take)], collapse = " and the "),
                                        if (length(take) > 1) " ratings expect" else " rating expects", ", one by one at a constant rate, where they take off ", paste(netsimr_percent(take, 1), collapse = " and ")), ".")
      })
  }

  pricing_table <- function(made_up = TRUE) {
    p <- pricing()
    r <- rating()
    lay <- layer()
    reinstatement_note <- if (lay$reinstatements > 0) {
      paste0("The reinstatement premium is the expected reinstated cover, at ", netsimr_percent_typed(lay$reinstatement_rate),
             " of the upfront premium; the cover each method expects to use is ",
             "that of the past years for the burning cost, of the distribution of the year's losses for the Pareto and the exposure rates, and their mix for the blend.")
    }
    list(header = c("Method", "Rate", "Expected loss", "Upfront premium", "Reinstatement premium", "Rate on line"),
         rows = pricing_rows(p), stack = TRUE, note = c(
           paste0("Rates are shares of the subject premium of ", netsimr_amount(r$premium), ". The upfront and expected",
                  " reinstatement premiums add up to the expected loss over one minus the loading of ",
                  netsimr_percent_typed(r$loading), "."),
           reinstatement_note, pricing_notes(p, made_up)))
  }

  output$pricing_table <- renderUI(do.call(netsimr_table, pricing_table(made_up = FALSE)))

  output$glance_table <- renderUI({
    p <- pricing()
    netsimr_table(c("Method", "Rate", "Expected loss", "Rate on line"), pricing_rows(p, full = FALSE), note = pricing_notes(p))
  })

  add_chart("method_plot", function(in_dark) {
    p <- pricing()
    ok <- is.finite(p$expected_loss)
    validate(need(any(ok), "No method can rate the layer yet."))
    netsimr_category_chart(p$method, bars = list(name = "Expected layer loss", values = ifelse(ok, p$expected_loss, 0),
                                             colour = xlp_chart_colours(in_dark)$accent_soft),
                       lines = list(list(name = "Upfront technical premium", values = p$upfront_premium,
                                         colour = netsimr_palette[1])),
                       x_title = "Method", y_title = "Amount", dark = in_dark)
  }, alt = "Expected layer loss and technical premium of each method")

  output$download_pricing <- downloadHandler(
    filename = function() "reinsurance_pricing.csv",
    content = function(file) {
      p <- pricing()
      lay <- layer()
      p$deductible <- lay$deductible
      p$limit <- lay$limit
      p$rating_premium <- rating()$premium
      netsimr_write_csv(p, file)
    }
  )

  # every table of the tool in one workbook, those that can be found
  output$layer_stats <- renderUI({
    lay <- layer()
    r <- rating()
    div(
      class = "dft-stats",
      netsimr_stat_tile("Layer", xlp_layer_label(lay$deductible, lay$limit), icon_name = "layer-group", accent = TRUE),
      netsimr_stat_tile("Reinstatements", if (is.finite(lay$reinstatements)) format(lay$reinstatements) else "Unlimited",
                    icon_name = "rotate", note = paste("At", netsimr_percent_typed(lay$reinstatement_rate))),
      netsimr_stat_tile("Annual aggregate limit", if (is.finite(lay$aggregate_limit)) netsimr_amount(lay$aggregate_limit) else "None",
                    icon_name = "lock", note = if (lay$aggregate_deductible > 0) paste("Deductible", netsimr_amount(lay$aggregate_deductible))),
      netsimr_stat_tile("Rating year", format(r$year), icon_name = "calendar", note = paste("Premium", netsimr_amount(r$premium)))
    )
  })

  list(method_rates = method_rates, method_rates_for = method_rates_for, past_years_of = past_years_of, reinstated_share = reinstated_share,
       pricing = pricing, pricing_rows = pricing_rows, pricing_notes = pricing_notes,
       pricing_table = pricing_table)
}

# The Programmes tab of the reinsurance pricing tool: its outputs and observers. `tool` holds what the
# earlier tabs define; the tab returns what it defines, for the tabs after it.
xlp_server_programmes <- function(input, output, session, tool) {
  layer <- tool$layer
  number <- tool$number
  profile <- tool$profile

  # the programmes of the grid: by default a quota share, a layer (the Layer tab's starting
  # one, named for its figures, as it does not follow that tab), a stop loss, a quota share with
  # the layer, and a surplus treaty on the Exposure tab's risk profile
  prog_defaults <- data.frame(
    name = c("Quota share 30%", "Layer 4m xs 1m", "Stop loss", "Quota share 20% and layer 4m xs 1m", "Surplus 4 lines"),
    surplus_retention = c(NA, NA, NA, NA, 1e6), surplus_lines = c(NA, NA, NA, NA, 4),
    qs = c(30, NA, NA, 20, NA), commission = c(25, NA, NA, 25, 30),
    xl_deductible = c(NA, 1e6, NA, 1e6, NA), xl_limit = c(NA, 4e6, NA, 4e6, NA), xl_reinstatements = c(NA, 1, NA, 1, NA),
    xl_premium = NA_real_, sl_attachment = c(NA, NA, 45e6, NA, NA), sl_limit = c(NA, NA, 30e6, NA, NA), sl_premium = NA_real_,
    # (the further terms, in a grid of their own that starts empty)
    ss_high = NA_real_, ss_high_at = NA_real_, ss_low = NA_real_, ss_low_at = NA_real_, pc_share = NA_real_, pc_expenses = NA_real_,
    lc_from = NA_real_, lc_to = NA_real_, lc_share = NA_real_, lr_cap = NA_real_, xl_aad = NA_real_, xl_time = 0,
    stringsAsFactors = FALSE
  )
  prog_fields <- names(prog_defaults)
  prog_rows <- seq_len(nrow(prog_defaults))
  prog_id <- function(field, i) paste0("prog_", field, "_", i)
  loaded_programmes <- reactiveVal(NULL)
  prog_value <- function(field, i) {
    x <- input[[prog_id(field, i)]]
    # (a select gives its number as text)
    if (!is.null(x)) return(if (field == "xl_time") as.numeric(x) else x)
    saved <- loaded_programmes()
    if (!is.null(saved) && !is.null(saved[[field]])) return(saved[[field]][i])
    prog_defaults[[field]][i]
  }

  output$programme_inputs <- renderUI({
    head <- function(x) div(class = "dft-grid-head", x)
    columns <- c("Programme", "Surplus retention", "Lines", "QS %", "Comm. %", "Layer deductible", "Layer limit", "Reinst.",
                 "Layer premium", "Stop loss attachment", "Stop loss limit", "Stop loss premium")
    amount_in <- function(i) function(field, label) {
      netsimr_hidden_label(netsimr_amount_input(prog_id(field, i), paste(label, "of programme", i), value = prog_value(field, i), min = 0))
    }
    percent_in <- function(i) function(field, label, step = 5) {
      netsimr_hidden_label(numericInput(prog_id(field, i), paste(label, "of programme", i), value = prog_value(field, i), min = 0, step = step, width = "100%"))
    }
    # a row of a grid on a wide screen; a card on a phone, each input under its column's name
    row_of <- function(inputs, columns) {
      div(class = "xlp-prog-row", Map(function(input, label) div(class = "xlp-prog-cell", `data-label` = label, input), inputs, columns))
    }
    cells <- isolate(lapply(prog_rows, function(i) {
      amount <- amount_in(i)
      number_in <- percent_in(i)
      row_of(list(
        netsimr_hidden_label(textInput(prog_id("name", i), paste("Name of programme", i), value = prog_value("name", i), width = "100%")),
        amount("surplus_retention", "Surplus retention"), number_in("surplus_lines", "Surplus lines", 1),
        number_in("qs", "Quota share (%)", 5), number_in("commission", "Commission (%)", 1),
        amount("xl_deductible", "Layer deductible"), amount("xl_limit", "Layer limit"),
        number_in("xl_reinstatements", "Reinstatements", 1), amount("xl_premium", "Layer premium"),
        amount("sl_attachment", "Stop loss attachment"), amount("sl_limit", "Stop loss limit"), amount("sl_premium", "Stop loss premium")
      ), columns)
    }))
    term_columns <- c("Programme", "Highest comm. %", "Up to loss ratio %", "Lowest comm. %", "From loss ratio %", "Profit comm. %", "Expenses %",
                      "Corridor from %", "Corridor to %", "Kept in it %", "Loss ratio cap %", "Layer agg. deductible", "Reinst. paid by")
    terms <- isolate(lapply(prog_rows, function(i) {
      percent <- percent_in(i)
      row_of(list(
        div(class = "xlp-prog-name", textOutput(prog_id("label", i), inline = TRUE)),
        percent("ss_high", "Highest sliding commission (%)", 1), percent("ss_high_at", "Loss ratio up to which it is paid (%)"),
        percent("ss_low", "Lowest sliding commission (%)", 1), percent("ss_low_at", "Loss ratio from which it is paid (%)"),
        percent("pc_share", "Profit commission (%)"), percent("pc_expenses", "Reinsurer's expenses in the profit commission (%)", 1),
        percent("lc_from", "Loss corridor from a loss ratio of (%)"), percent("lc_to", "Loss corridor to a loss ratio of (%)"),
        percent("lc_share", "Share kept in the loss corridor (%)"), percent("lr_cap", "Loss ratio cap (%)"),
        amount_in(i)("xl_aad", "Layer annual aggregate deductible"),
        netsimr_hidden_label(selectInput(prog_id("xl_time", i), paste("Reinstatements paid by, of programme", i), c("Amount" = "0", "Amount and time" = "1"),
                                         selected = if (isTRUE(number(prog_value("xl_time", i)) == 1)) "1" else "0", selectize = FALSE, width = "100%"))
      ), term_columns)
    }))
    tagList(
      div(class = "xlp-year-wrap",
          div(class = "xlp-year-grid xlp-prog-grid",
              style = paste0("grid-template-columns: minmax(14rem, 1.8fr) minmax(7rem, 1fr) repeat(3, minmax(4.5rem, 0.6fr)) ",
                             "repeat(2, minmax(7rem, 1fr)) minmax(4.5rem, 0.6fr) repeat(4, minmax(7rem, 1fr));",
                             " min-width: 1420px;"),
              lapply(columns, head), cells)),
      netsimr_help("Leave a programme's name empty to leave it out, and a part empty when the programme does not have it. Empty",
               "premiums are priced at the loading; empty reinstatements are unlimited. Each layer's reinstatements are paid",
               "at the Layer tab's reinstatement rate, and the premiums are shares of its subject premium; the grid's layers",
               "are its own, whatever the Layer tab's deductible and limit."),
      netsimr_help("A surplus treaty cedes of each risk the part of its sum insured above the retention, up to the lines (each a",
               "retention), and that share of its premium and claims. Its risks are the Exposure tab's risk profile: a claim",
               "falls on a band with the chance of the band's share of the premium, whatever the claim's size. The",
               "commission is the quota share's and the surplus treaty's."),
      tags$details(
        class = "xlp-more-terms", open = if (isolate(any_terms())) NA,
        tags$summary("Further terms: sliding and profit commissions, loss corridors, aggregate deductibles"),
        div(class = "xlp-year-wrap mt-2",
            div(class = "xlp-year-grid xlp-prog-grid",
                style = "grid-template-columns: minmax(13rem, 1.6fr) repeat(10, minmax(5.2rem, 0.7fr)) minmax(7rem, 1fr) minmax(8.5rem, 1fr); min-width: 1420px;",
                lapply(term_columns, head), terms)),
        netsimr_help("The commissions, the corridor and the cap are of the quota share and the surplus treaty, each on its own loss ratio. A sliding",
                     "commission takes the place of the commission above: the highest up to its loss ratio, the lowest from its own, and in a straight",
                     "line between. The profit commission is a share of what is left of the ceded premium after the losses, the commission and the",
                     "reinsurer's expenses, with no loss carried forward."),
        netsimr_help("In the loss corridor you keep the share given (all of it when left empty) of the ceded losses between the two loss ratios, and above",
                     "the cap all of them. The layer's aggregate deductible comes off its recoveries of the year. Reinstatements paid by amount and time",
                     "cost less the later in the year the loss.")
      )
    )
  })
  for (i in prog_rows) local({
    j <- i
    output[[prog_id("label", j)]] <- renderText({
      name <- trimws(as.character(or_default(prog_value("name", j), "")))
      if (nzchar(name)) name else netsimr_dash
    })
    outputOptions(output, prog_id("label", j), suspendWhenHidden = FALSE)
  })

  # the further terms of a programme, in the parts of compare_reinsurance(): those of its quota share and its
  # surplus treaty
  term_fields <- c("ss_high", "ss_high_at", "ss_low", "ss_low_at", "pc_share", "pc_expenses", "lc_from", "lc_to", "lc_share", "lr_cap", "xl_aad", "xl_time")
  any_terms <- function() {
    saved <- loaded_programmes()
    any(vapply(term_fields, function(f) any(vapply(prog_rows, function(i) isTRUE(number(if (is.null(saved)) prog_value(f, i) else saved[[f]][i]) > 0), logical(1))), logical(1)))
  }
  treaty_terms <- function(v, name) {
    given <- function(fields) vapply(fields, function(f) is.finite(v(f)), logical(1))
    scale <- given(c("ss_high", "ss_high_at", "ss_low", "ss_low_at"))
    corridor <- given(c("lc_from", "lc_to"))
    share <- function(field, otherwise) if (is.finite(v(field))) v(field) / 100 else otherwise
    percents <- setdiff(term_fields, c("xl_aad", "xl_time", "ss_high_at", "ss_low_at", "lc_from", "lc_to", "lr_cap"))
    validate(need(all(vapply(percents, function(f) !is.finite(v(f)) || v(f) <= 100, logical(1))), paste0("The commissions and shares of '", name, "' must be at most 100%.")),
             need(all(scale) || !any(scale), paste0("Enter both commissions of the sliding scale of '", name, "' and the loss ratio of each, or clear them.")),
             need(!all(scale) || (v("ss_low_at") > v("ss_high_at") && v("ss_low") <= v("ss_high")),
                  paste0("The sliding scale of '", name, "' must fall from its highest commission at a loss ratio to its lowest at a higher one.")),
             need(all(corridor) || !(any(corridor) || is.finite(v("lc_share"))), paste0("Enter the loss ratios the corridor of '", name, "' starts and ends at, or clear it.")),
             need(!all(corridor) || v("lc_to") > v("lc_from"), paste0("The loss corridor of '", name, "' must end above its start.")),
             need(!is.finite(v("pc_expenses")) || is.finite(v("pc_share")), paste0("Enter the profit commission of '", name, "', or clear the reinsurer's expenses.")),
             need(!is.finite(v("lr_cap")) || v("lr_cap") > 0, paste0("The loss ratio cap of '", name, "' must be above 0%.")))
    c(if (all(scale)) list(sliding_scale = list(loss_ratio = c(v("ss_high_at"), v("ss_low_at")) / 100, commission = c(v("ss_high"), v("ss_low")) / 100)) else
        list(commission = share("commission", 0)),
      if (is.finite(v("pc_share"))) list(profit_commission = list(share = share("pc_share", 0), expenses = share("pc_expenses", 0))),
      if (all(corridor)) list(loss_corridor = list(from = v("lc_from") / 100, to = v("lc_to") / 100, share = share("lc_share", 1))),
      if (is.finite(v("lr_cap"))) list(loss_ratio_cap = v("lr_cap") / 100))
  }

  # the programmes of compare_reinsurance() from the grid
  programme_list <- reactive({
    out <- list()
    for (i in prog_rows) {
      name <- trimws(as.character(or_default(prog_value("name", i), "")))
      if (!nzchar(name)) next
      v <- function(field) number(prog_value(field, i))
      p <- list()
      # (an amount that cannot be read is not an empty one: a deductible would be 0 and a premium priced)
      amounts <- c(surplus_retention = "surplus retention", xl_deductible = "layer deductible", xl_limit = "layer limit", xl_premium = "layer premium",
                   xl_aad = "layer aggregate deductible", sl_attachment = "stop loss attachment", sl_limit = "stop loss limit", sl_premium = "stop loss premium")
      do.call(validate, lapply(names(amounts), function(f) netsimr_need_amount(input, prog_id(f, i), paste0("the ", amounts[[f]], " of '", name, "'"))))
      # a layer or a stop loss needs its limit: its other figures alone are not left out unsaid
      given <- function(fields) any(vapply(fields, function(f) is.finite(v(f)), logical(1)))
      negative <- vapply(setdiff(prog_fields, "name"), function(f) is.finite(v(f)) && v(f) < 0, logical(1))
      validate(need(!any(negative), paste0("The figures of '", name, "' must be at least 0.")),
               need(!given("surplus_lines") || (is.finite(v("surplus_retention")) && v("surplus_retention") > 0),
                    paste0("Enter the retention of the surplus treaty of '", name, "', above 0, or clear its lines.")),
               need(!given(c("xl_deductible", "xl_reinstatements", "xl_premium", "xl_aad")) || (is.finite(v("xl_limit")) && v("xl_limit") > 0),
                    paste0("Enter the limit of the layer of '", name, "', above 0, or clear its other figures.")),
               need(!given(c("sl_attachment", "sl_premium")) || (is.finite(v("sl_limit")) && v("sl_limit") > 0),
                    paste0("Enter the limit of the stop loss of '", name, "', above 0, or clear its other figures.")),
               need(!given(c("ss_high", "ss_high_at", "ss_low", "ss_low_at", "pc_share", "pc_expenses", "lc_from", "lc_to", "lc_share", "lr_cap")) || isTRUE(v("qs") > 0) || isTRUE(v("surplus_retention") > 0),
                    paste0("The commission terms of '", name, "' need a quota share or a surplus treaty: enter one, or clear them.")))
      terms <- treaty_terms(v, name)
      if (is.finite(v("surplus_retention")) && v("surplus_retention") > 0) {
        validate(need(is.finite(v("surplus_lines")) && v("surplus_lines") > 0,
                      paste0("Enter the lines of the surplus treaty of '", name, "', above 0.")))
        # the risks of the Exposure tab's profile, each band with its share of the premium
        risks <- profile()$profile
        sizes <- or_default(risks$sum_insured, risks$policy_limit)
        p$surplus <- c(list(retention = v("surplus_retention"), lines = v("surplus_lines"), sum_insured = sizes,
                            weights = if (sum(risks$premium) > 0) risks$premium), terms)
      }
      validate(need(!is.finite(v("commission")) || (v("commission") >= 0 && v("commission") <= 100),
                    paste0("The commission of '", name, "' must be from 0% to 100%.")),
               need(!is.finite(v("xl_reinstatements")) || (v("xl_reinstatements") >= 0 && v("xl_reinstatements") == round(v("xl_reinstatements"))),
                    paste0("The reinstatements of the layer of '", name, "' must be a whole number of at least 0.")))
      if (is.finite(v("qs")) && v("qs") > 0) {
        validate(need(v("qs") <= 100, paste0("The quota share of '", name, "' must be at most 100%.")))
        p <- c(p, list(quota_share = v("qs") / 100), terms)
      }
      if (is.finite(v("xl_limit")) && v("xl_limit") > 0) {
        p$xl <- list(deductible = if (is.finite(v("xl_deductible"))) v("xl_deductible") else 0, limit = v("xl_limit"),
                     reinstatements = if (is.finite(v("xl_reinstatements"))) v("xl_reinstatements") else Inf,
                     reinstatement_rate = layer()$reinstatement_rate)
        if (is.finite(v("xl_premium"))) p$xl$premium <- v("xl_premium")
        if (isTRUE(v("xl_aad") > 0)) p$xl$aggregate_deductible <- v("xl_aad")
        if (isTRUE(v("xl_time") == 1)) p$xl$reinstatement_time <- TRUE
      }
      if (is.finite(v("sl_limit")) && v("sl_limit") > 0) {
        p$stop_loss <- list(attachment = if (is.finite(v("sl_attachment"))) v("sl_attachment") else 0, limit = v("sl_limit"))
        if (is.finite(v("sl_premium"))) p$stop_loss$premium <- v("sl_premium")
      }
      validate(need(length(p) > 0, paste0("Give '", name, "' a surplus retention, a quota share, a layer limit or a stop loss limit.")),
               need(is.null(out[[name]]) && name != "No reinsurance", paste0("Give each programme its own name ('", name, "').")))
      out[[name]] <- p
    }
    validate(need(length(out) > 0, "Name at least one programme."))
    out
  })

  list(prog_defaults = prog_defaults, prog_fields = prog_fields, prog_rows = prog_rows, prog_id = prog_id,
       loaded_programmes = loaded_programmes, prog_value = prog_value, programme_list = programme_list)
}

# The gross portfolio of the Programmes tab: the claim counts and sizes, chosen or from a fitted model.
xlp_server_portfolio <- function(input, output, session, tool) {
  loaded <- tool$loaded
  number <- tool$number
  own_updates <- tool$own_updates
  rating <- tool$rating
  severity <- tool$severity

  # the gross portfolio: a claim count and a claim size distribution, each with up to three
  # parameters, and the Pareto slices of a fitted model that was loaded
  prog_models <- list(frequency = xlp_prog_frequencies, severity = xlp_prog_severities)
  prog_param_id <- function(what, j) paste0(if (what == "frequency") "prog_f" else "prog_s", j)
  prog_slices <- reactiveVal(NULL)
  # a distribution chosen: its parameters' names, and their defaults unless a file gave them
  for (kind in names(prog_models)) local({
    what <- kind
    observeEvent(input[[paste0("prog_", what)]], {
      d <- prog_models[[what]][[input[[paste0("prog_", what)]]]]
      if (is.null(d)) return()
      keep <- own_updates$is_echo(paste0("prog_", what), input[[paste0("prog_", what)]])
      for (j in seq_along(d$params)) {
        if (keep) {
          updateNumericInput(session, prog_param_id(what, j), label = d$params[j])
        } else {
          updateNumericInput(session, prog_param_id(what, j), label = d$params[j], value = d$defaults[j])
        }
      }
    }, ignoreInit = TRUE)
  })

  # sets a distribution and its parameters, from a file
  set_prog_model <- function(what, name, params) {
    id <- paste0("prog_", what)
    if (!identical(name, input[[id]])) own_updates$expect(id, name)
    updateSelectInput(session, id, selected = name)
    labels <- prog_models[[what]][[name]]$params
    for (j in seq_along(labels)) updateNumericInput(session, prog_param_id(what, j), label = labels[j], value = params[j])
  }

  # the chosen distribution with its parameters, as compare_reinsurance() takes them, and in words
  prog_model <- function(what) {
    name <- or_default(input[[paste0("prog_", what)]], names(prog_models[[what]])[1])
    d <- prog_models[[what]][[name]]
    validate(need(!is.null(d), paste("Choose the claim", if (what == "frequency") "count" else "size", "distribution.")))
    list(name = name, labels = d$params,
         params = vapply(seq_along(d$params), function(j) number(input[[prog_param_id(what, j)]]), numeric(1)))
  }
  prog_model_text <- function(model) paste0(model$name, " (", paste(netsimr_fmt(model$params, 6), collapse = ", "), ")")

  # a fitted model: a settings file of NetDisFit's Export tab, or of the simulator
  observeEvent(input$prog_fit, {
    fail <- function(message) showNotification(paste("The fitted model could not be loaded:", message), type = "error", duration = 10)
    settings <- tryCatch(read_settings_file(input$prog_fit$datapath, sim_settings_tool), error = function(e) e)
    if (inherits(settings, "error")) return(fail(conditionMessage(settings)))
    if (settings$version > sim_settings_version) return(fail("it was saved by a newer version of NetSimR."))
    fit <- xlp_fit_from_settings(settings$values)
    if (is.null(fit$frequency) && is.null(fit$severity)) {
      return(fail(if (length(fit$notes) > 0) paste0(paste(fit$notes, collapse = "; "), ".") else
        "the file holds no claim count or claim size distribution."))
    }
    if (!is.null(fit$frequency)) set_prog_model("frequency", fit$frequency$name, fit$frequency$params)
    if (!is.null(fit$severity)) {
      set_prog_model("severity", fit$severity$name, fit$severity$params)
      prog_slices(fit$slices)
    }
    loaded <- c(if (!is.null(fit$frequency)) paste("the", fit$frequency$name, "claim count"),
                if (!is.null(fit$severity)) paste0("the ", fit$severity$name, " claim size",
                                                   if (!is.null(fit$slices)) " with its Pareto tail"))
    showNotification(paste0("Loaded ", paste(loaded, collapse = " and "), " of ", input$prog_fit$name, ".",
                            if (length(fit$notes) > 0) paste0(" Left out: ", paste(fit$notes, collapse = "; "), "."),
                            " Click Compare to simulate with ", if (length(loaded) > 1) "them." else "it."),
                     type = if (length(fit$notes) > 0) "warning" else "message", duration = 8)
  })

  observeEvent(input$prog_tail_remove, prog_slices(NULL))

  prog_tail_text <- function() {
    s <- prog_slices()
    if (is.null(s)) return(NULL)
    paste0("Pareto tail: ", paste0("alpha ", netsimr_fmt(s$alpha, 4), " above ", netsimr_amount(s$threshold), collapse = "; "), ".")
  }

  # the Pareto slices of the loaded model, which have no inputs of their own
  output$prog_tail <- renderUI({
    text <- prog_tail_text()
    if (is.null(text)) return(NULL)
    netsimr_help(text, "It replaces the tail of the claim size above, from the fitted model that was loaded.",
             actionLink("prog_tail_remove", "Remove the tail"))
  })

  # the gross portfolio with the simulation, the loading and the cost of capital, of a comparison and of a search
  portfolio_spec <- reactive({
    frequency <- prog_model("frequency")
    severity <- prog_model("severity")
    fp <- frequency$params
    sp <- severity$params
    # (the probability of an extra zero may be 0, and is below 1)
    zero <- grepl("Extra zeros", frequency$labels, fixed = TRUE)
    validate(need(all(is.finite(fp)) && all(fp[!zero] > 0), "Enter the claim count parameters, above 0."),
             need(all(fp[zero] >= 0 & fp[zero] < 1), "The probability of an extra zero must be at least 0 and below 1."),
             need(all(is.finite(sp)), "Enter the claim size parameters."))
    tail <- prog_slices()
    n <- number(input$prog_n)
    validate(need(is.finite(n) && n >= 1000 && n <= 2e5, "The simulated years must be from 1,000 to 200,000."))
    loading <- number(input$prog_loading)
    coc <- number(input$prog_coc)
    validate(need(is.finite(loading) && loading >= 0 && loading < 100, "The loading must be from 0% to below 100%."),
             need(is.finite(coc) && coc >= 0, "Enter the cost of capital, at least 0%."))
    list(
      arguments = list(
        frequency = frequency$name, frequency_params = fp, severity = severity$name, severity_params = sp,
        premium = rating()$premium, n = round(n), level = as.numeric(or_default(input$prog_level, "0.995")), loading = loading / 100,
        coc_rate = coc / 100, seed = netsimr_input_seed(input$prog_seed), pareto_thresholds = tail$threshold, pareto_alphas = tail$alpha
      ),
      # the gross portfolio in words, for the report
      portfolio = list(frequency = prog_model_text(frequency), severity = prog_model_text(severity), tail = prog_tail_text())
    )
  })

  # whether the claims are still those the page opens with, beside losses or risks of the user's own
  prog_example <- reactive({
    is.null(prog_slices()) && (identical(input$loss_source, "upload") || identical(input$profile_source, "upload")) &&
      all(vapply(names(prog_models), function(what) {
        model <- prog_model(what)
        identical(model$name, names(prog_models[[what]])[1]) && isTRUE(all.equal(model$params, as.numeric(prog_models[[what]][[1]]$defaults)))
      }, logical(1)))
  })

  list(prog_example = prog_example, prog_models = prog_models, prog_param_id = prog_param_id, prog_slices = prog_slices,
       set_prog_model = set_prog_model, prog_model = prog_model, prog_model_text = prog_model_text,
       prog_tail_text = prog_tail_text, portfolio_spec = portfolio_spec)
}

# The comparison of the programmes on the Programmes tab, run on the simulated portfolio, with its table and charts.
xlp_server_comparison <- function(input, output, session, tool) {
  add_chart <- tool$add_chart
  attempt <- tool$attempt
  portfolio_spec <- tool$portfolio_spec
  programme_list <- tool$programme_list

  # everything a comparison is made with, to run it and to see whether it has changed since
  programmes_spec <- reactive({
    spec <- portfolio_spec()
    spec$arguments$programmes <- programme_list()
    spec
  })

  programmes_run <- eventReactive(input$run_programmes, {
    spec <- programmes_spec()
    withProgress(message = "Simulating the programmes", value = 0.3, {
      cmp <- netsimr_checked(attempt(do.call(compare_reinsurance, spec$arguments)))
      cmp$portfolio <- spec$portfolio
      cmp$spec <- spec
      cmp
    })
  })

  current_programmes <- reactive({
    validate(need(isTruthy(input$run_programmes), "Click Compare to simulate the programmes."))
    programmes_run()
  })

  # whether the settings changed since the comparison shown
  programmes_stale <- reactive({
    cmp <- current_programmes()
    !identical(tryCatch(programmes_spec(), error = function(e) NULL), cmp$spec)
  })

  output$programme_stats <- renderUI({
    cmp <- current_programmes()
    s <- cmp$summary
    best <- s[-1, ][which.max(s$value[-1]), ]
    gross <- s[1, ]
    tagList(
      if (programmes_stale()) netsimr_help("The settings have changed since this comparison: click Compare to simulate them."),
      if (tool$prog_example()) netsimr_help(xlp_example_claims_note),
      div(class = "dft-stats",
        netsimr_stat_tile("Capital without reinsurance", netsimr_amount(gross$capital), icon_name = "triangle-exclamation",
                      note = paste0("Mean result ", netsimr_amount(gross$mean_result), " less the result of its 1-in-",
                                    format(round(1 / (1 - cmp$level))), " bad year")),
        netsimr_stat_tile("Best value", best$programme, icon_name = "trophy", accent = TRUE,
                      note = paste0(if (best$value >= 0) "Saves " else "Costs ", netsimr_amount(abs(best$value)), " a year net of its margin")),
        netsimr_stat_tile("Its capital relief", netsimr_amount(best$capital_relief), icon_name = "shield-halved",
                      note = paste("For a margin of", netsimr_amount(best$margin))),
        netsimr_stat_tile("Subject premium", netsimr_amount(cmp$premium), icon_name = "coins",
                      note = paste(format(cmp$n, big.mark = ",", scientific = FALSE), "simulated years"))))
  })

  programme_table <- function() {
    cmp <- current_programmes()
    s <- cmp$summary
    rows <- lapply(seq_len(nrow(s)), function(i) {
      list(s$programme[i], netsimr_amount(s$expected_ceded[i], scale = s$expected_ceded), netsimr_amount(s$reinsurance_premium[i], scale = s$reinsurance_premium), netsimr_amount(s$margin[i], scale = s$margin),
           netsimr_amount(s$mean_result[i], scale = s$mean_result), netsimr_percent(s$p_loss[i]), netsimr_amount(s$capital[i], scale = s$capital), netsimr_amount(s$capital_relief[i], scale = s$capital_relief),
           netsimr_amount(s$value[i], scale = s$value))
    })
    list(header = c("Programme", "Expected ceded", "Reinsurance premium", "Margin", "Mean result", "Loss-making years", "Capital",
                    "Capital relief", "Value"), rows = rows, stack = TRUE,
         note = paste0("Reinsurance premium: the premiums paid less any ceding commission, with the expected reinstatement premiums.",
                            " Margin: that premium less the expected recoveries. Capital: the mean net result less the result of ",
                            "the 1-in-", format(round(1 / (1 - cmp$level))), " bad year (its ", format(100 * (1 - cmp$level)),
                            "% quantile). Value: ", netsimr_percent_typed(cmp$coc_rate),
                            " of the capital relief less the margin, positive when the capital saved is worth more than the",
                            " reinsurance costs.", if (tool$prog_example()) paste0(" ", xlp_example_claims_note)))
  }

  output$programme_table <- renderUI(tagList(
    do.call(netsimr_table, programme_table()),
    if (!is.null(xlp_treaty_table(current_programmes()))) div(class = "mt-4", do.call(netsimr_table, xlp_treaty_table(current_programmes())))
  ))

  add_chart("programme_plot", function(in_dark) {
    s <- current_programmes()$summary
    netsimr_category_chart(s$programme, bars = list(name = "Capital", values = s$capital, colour = xlp_chart_colours(in_dark)$accent_soft),
                       lines = list(list(name = "Margin paid to reinsurers", values = s$margin, colour = netsimr_palette[1])),
                       x_title = "Programme", y_title = "Amount", dark = in_dark)
  }, alt = "The capital each programme needs and the margin it pays to the reinsurers")

  add_chart("programme_return_plot", function(in_dark) {
    cmp <- current_programmes()
    p <- exp(seq(log(0.5), log(1 - 10 / cmp$n), length.out = 200))
    periods <- 1 / (1 - p)
    series <- lapply(seq_len(ncol(cmp$results)), function(j) {
      list(name = colnames(cmp$results)[j], x = periods, y = stats::quantile(cmp$results[, j], 1 - p, names = FALSE),
           colour = c(xlp_chart_colours(in_dark)$accent, netsimr_palette)[j])
    })
    netsimr_line_chart(series, "Return period (years)", "Net result in the 1 in N bad year", in_dark, x_log = TRUE)
  }, alt = "The net result of each programme in a bad year of each return period")

  output$download_programmes <- downloadHandler(
    filename = function() "reinsurance_programmes.csv",
    content = function(file) netsimr_write_csv(current_programmes()$summary, file)
  )

  list(programmes_run = programmes_run, current_programmes = current_programmes, programmes_stale = programmes_stale,
       programme_table = programme_table)
}

# The Report tab of the reinsurance pricing tool: its outputs and observers. `tool` holds what the
# earlier tabs define; the tab returns what it defines, for the tabs after it.
xlp_server_report <- function(input, output, session, tool) {
  bc <- tool$bc
  bc_table <- tool$bc_table
  charts <- tool$charts
  current_programmes <- tool$current_programmes
  current_search <- tool$current_search
  experience <- tool$experience
  exposure <- tool$exposure
  exposure_table <- tool$exposure_table
  layer <- tool$layer
  number <- tool$number
  pareto <- tool$pareto
  pareto_text <- tool$pareto_text
  pricing <- tool$pricing
  pricing_table <- tool$pricing_table
  profile <- tool$profile
  programme_table <- tool$programme_table
  rating <- tool$rating

  # every table of the tool in one workbook: the pricing, the experience (burning cost and
  # Pareto rating), the exposure rating and, once compared, the programmes
  output$download_excel <- downloadHandler(
    filename = function() "reinsurance_pricing.xlsx",
    content = function(file) {
      lay <- layer()
      p <- pricing()
      p$deductible <- lay$deductible
      p$limit <- lay$limit
      p$rating_premium <- rating()$premium
      if ("note" %in% names(p)) p$note[is.na(p$note)] <- ""
      pr <- quiet(pareto())
      if (inherits(pr, "error")) pr <- NULL
      cmp <- quiet(current_programmes())
      netsimr_write_excel(list(
        Pricing = p,
        # the terms and options the prices are made with, as the report states them
        Settings = quiet({
          settings <- Filter(length, lapply(report_data()$settings, function(x) unlist(Filter(Negate(is.null), x))))
          data.frame(part = rep(names(settings), lengths(settings)), setting = unlist(lapply(settings, names), use.names = FALSE), value = unlist(settings, use.names = FALSE))
        }),
        `Burning cost by year` = quiet(bc()$by_year),
        `Indexed losses` = quiet(bc()$losses),
        `Pareto rating` = if (!is.null(pr)) data.frame(
          threshold = pr$threshold, alpha = pr$alpha, alpha_estimated = pr$alpha_estimated, losses_above_threshold = pr$n,
          frequency = pr$frequency, expected_count = pr$expected_count, layer_severity = pr$layer_severity, rate = pr$rate,
          expected_loss = pr$expected_loss, alpha_from = pr$alpha_interval[1], alpha_to = pr$alpha_interval[2],
          rate_from = pr$rate_interval[1], rate_to = pr$rate_interval[2], check.names = FALSE),
        `Pareto by year` = if (!is.null(pr)) pr$by_year,
        `Exposure rating` = quiet(xlp_exposure_download(exposure())),
        Programmes = if (!is.null(cmp)) cmp$summary,
        `Treaties of the programmes` = if (!is.null(cmp)) cmp$treaties,
        `Programmes tried` = quiet(tool$current_search()$programmes),
        `Layer without simulation` = if (!is.null(cmp)) quiet({
          a <- tool$exact_layer()
          levels <- c(0.8, 0.9, 0.95, 0.99, 0.995, 0.999)
          data.frame(measure = c("Mean", "Standard deviation", "Years without a loss", paste("VaR", levels), paste("TVaR", levels)),
                     value = c(a$mean, a$sd, a$p_zero, unname(stats::quantile(a, levels)), aggregate_tvar(a, levels)),
                     portfolio = tool$exact_portfolio())
        }),
        `Exceedance curves` = if (tool$cat_table$used()) quiet(tool$cat_curve()$curve),
        `Catastrophe layer` = if (tool$cat_table$used()) quiet(data.frame(measure = names(tool$cat_priced()$summary), value = unname(tool$cat_priced()$summary))),
        `Renewal quotes` = if (isTRUE(quiet(tool$rnw_quoted()))) quiet(as.data.frame(unclass(tool$renewal()$quotes)))
      ), file)
    }
  )

  # what the report shows: the layer and its pricing, and each part of the tool that can be
  # found (a part that cannot, such as a Pareto rating without enough losses, is left out)
  report_data <- function() {
    figure <- function(id, title, note = NULL, wide = FALSE) c(charts[[id]], list(title = title, note = note, wide = wide))
    count <- function(n) format(n, big.mark = ",", scientific = FALSE)
    seed_text <- function(seed) if (is.null(seed)) "None" else format(seed, scientific = FALSE)
    lay <- layer()
    rt <- rating()
    # each part the report cannot have is listed in its section of what it leaves out, with why
    omitted <- list()
    part <- function(name, expr) {
      x <- netsimr_report_part(expr)
      if (!inherits(x, "error")) return(x)
      omitted[[name]] <<- x
      NULL
    }
    p <- part("Pricing", pricing())
    blended <- if (!is.null(p)) p[p$method == "Blended", ]
    ok <- !is.null(blended) && is.finite(blended$rate)
    b <- part("Burning cost", bc())
    pa <- part("Pareto rating", pareto())
    e <- part("Exposure rating", exposure())
    cmp <- if (isTruthy(input$run_programmes)) part("Reinsurance programmes", current_programmes())
    found <- if (isTruthy(input$run_search)) part("The search for a layer", current_search())
    reinstatements <- if (is.finite(lay$reinstatements)) format(lay$reinstatements) else "Unlimited"

    r <- list()
    r$key <- c(
      list(Layer = list(value = xlp_layer_label(lay$deductible, lay$limit),
                        note = paste(reinstatements, if (identical(reinstatements, "1")) "reinstatement at" else "reinstatements at",
                                     netsimr_percent_typed(lay$reinstatement_rate))),
           `Technical premium` = list(value = if (ok) netsimr_amount(blended$upfront_premium) else netsimr_dash,
                                      note = if (ok && blended$reinstatement_premium > 0) {
                                        paste("Upfront; and", netsimr_amount(blended$reinstatement_premium), "expected from reinstatements")
                                      } else "Upfront"),
           `Rate on line` = list(value = if (ok) netsimr_percent(blended$rate_on_line, 2) else netsimr_dash,
                                 note = if (ok) paste("Payback", xlp_payback_text(blended$payback))),
           `Expected layer loss` = list(value = if (ok) netsimr_amount(blended$expected_loss) else netsimr_dash,
                                        note = if (!is.null(p)) paste0(round(100 * attr(p, "weight")), "% ", attr(p, "experience"),
                                                                       ", ", round(100 * (1 - attr(p, "weight"))), "% exposure"))),
      if (!is.null(cmp)) {
        best <- cmp$summary[-1, ][which.max(cmp$summary$value[-1]), ]
        list(`Best value programme` = list(value = best$programme, note = paste0(if (best$value >= 0) "Saves " else "Costs ",
                                                                                netsimr_amount(abs(best$value)), " a year")))
      }
    )
    r$warnings <- if (!is.null(p)) {
      missing <- !is.finite(p$rate) & nzchar(p$note)
      if (any(missing)) paste0(p$method[missing], ": ", p$note[missing])
    } else "The layer cannot be priced: check the settings of the Experience and Exposure tabs."
    if (!is.null(cmp) && tool$programmes_stale()) {
      r$warnings <- c(r$warnings, "Programmes: the settings have changed since the comparison was run. It is of the settings stated under Programmes.")
    }
    if (!is.null(found) && tool$search_stale()) r$warnings <- c(r$warnings, "Programmes: the settings have changed since the search was run. It is of the settings it was run with.")

    used <- if (!is.null(b)) b$by_year$year[b$by_year$included]
    threshold <- number(input$threshold)
    pareto_alpha <- number(input$pareto_alpha)
    property <- !is.null(e) && identical(e$type, "property")
    profile_source <- if (identical(input$profile_source, "upload")) or_default(input$profile_file$name, "An uploaded file") else
      names(xlp_profile_examples)[match(or_default(input$profile_example, "property"), xlp_profile_examples)]
    r$settings <- list(
      Layer = list(Deductible = netsimr_amount(lay$deductible), Limit = netsimr_amount(lay$limit), Reinstatements = reinstatements,
                   `Reinstatement rate` = netsimr_percent_typed(lay$reinstatement_rate),
                   `Annual aggregate deductible` = if (lay$aggregate_deductible > 0) netsimr_amount(lay$aggregate_deductible),
                   `Annual aggregate limit` = if (is.finite(lay$aggregate_limit)) netsimr_amount(lay$aggregate_limit)),
      `Rating year` = list(`Rating year` = format(rt$year), `Subject premium` = netsimr_amount(rt$premium),
                           Loading = netsimr_percent_typed(rt$loading)),
      Experience = list(
        Losses = if (identical(input$loss_source, "upload")) or_default(input$loss_file$name, "An uploaded file") else "Example large losses",
        Years = if (length(used) > 0) paste(min(used), "to", max(used)),
        `Years left out` = if (!is.null(b) && any(!b$by_year$included)) paste(b$by_year$year[!b$by_year$included], collapse = ", "),
        `Claims inflation` = if (is.finite(number(input$inflation))) paste0(format(number(input$inflation)), "% a year"),
        `Reporting threshold` = if (is.finite(threshold) && threshold > 0) netsimr_amount(threshold) else "None",
        Weights = if (identical(input$weights, "equal")) "Equal" else "By premium",
        `Pareto threshold` = if (is.finite(number(input$pareto_threshold))) netsimr_amount(number(input$pareto_threshold)),
        `Pareto alpha` = if (is.finite(pareto_alpha)) format(pareto_alpha) else "Estimated",
        # each year's figures, so that the burning cost can be worked out again from the report
        `By year` = {
          ex <- quiet(experience())
          if (!is.null(ex)) {
            paste0(ex$premium$year, ": premium ", netsimr_amount(ex$premium$premium), ", rate index ",
                   format(unname(ex$index)), ", development ", format(unname(ex$development)), collapse = "; ")
          }
        }),
      Exposure = list(Profile = profile_source,
                      Business = if (!is.null(e)) if (property) "Property" else "Casualty",
                      `Exposure curve` = if (property) e$curve$label,
                      `Claim sizes` = if (!is.null(e) && !property) xlp_severity_text(e$severity),
                      `Expected loss ratio` = if ("loss_ratio" %in% names(quiet(profile()$profile))) "From the profile" else
                        if (is.finite(number(input$loss_ratio))) paste0(format(number(input$loss_ratio)), "%")),
      Blend = if (!is.null(p)) list(`Experience rate` = attr(p, "experience"),
                                    `Weight of the experience` = paste0(round(100 * attr(p, "weight")), "%")),
      Programmes = if (!is.null(cmp)) {
        list(`Claim counts` = cmp$portfolio$frequency, `Claim sizes` = cmp$portfolio$severity,
             `Pareto tail` = if (!is.null(cmp$portfolio$tail)) sub("^Pareto tail: ", "", cmp$portfolio$tail),
             `Simulated years` = count(cmp$n), Seed = seed_text(cmp$spec$arguments$seed), Level = paste0(format(100 * cmp$level), "%"),
             `Reinsurer's loading` = netsimr_percent_typed(cmp$loading), `Cost of capital` = netsimr_percent_typed(cmp$coc_rate))
      },
      `Search for a layer` = if (!is.null(found)) {
        s <- found$spec
        list(`Claim counts` = found$portfolio$frequency, `Claim sizes` = found$portfolio$severity,
             `Pareto tail` = if (!is.null(found$portfolio$tail)) sub("^Pareto tail: ", "", found$portfolio$tail),
             `Simulated years` = count(found$n), Seed = seed_text(s$seed), Level = paste0(format(100 * found$level), "%"),
             `Looks for` = xlp_search_objectives[[found$objective]],
             `Highest capital` = if (!is.null(found$max_capital)) netsimr_amount(found$max_capital) else "None",
             `Highest reinsurance premium` = if (!is.null(found$max_premium)) netsimr_amount(found$max_premium) else "None",
             `Reinsurer's loading` = netsimr_percent_typed(found$loading), `Cost of capital` = netsimr_percent_typed(found$coc_rate),
             `Commission of the quota share` = if (any(s$quota_shares > 0)) netsimr_percent_typed(found$commission))
      },
      Catastrophe = if (tool$cat_table$used()) {
        c(list(Table = tool$cat_table$source(), `Simulated years` = if (!is.null(quiet(tool$cat_ylt()))) count(tool$cat_ylt()$years),
               Seed = if (!tool$cat_given_years()) seed_text(netsimr_input_seed(input$cat_seed))), quiet(tool$cat_terms()))
      }
    )

    if (!is.null(p)) r$pricing <- part("The pricing section", list(
      tiles = list(`Expected layer loss` = if (ok) netsimr_amount(blended$expected_loss) else netsimr_dash,
                   `Technical premium` = if (ok) netsimr_amount(blended$upfront_premium) else netsimr_dash,
                   `Rate on line` = if (ok) netsimr_percent(blended$rate_on_line, 2) else netsimr_dash,
                   Payback = if (ok) xlp_payback_text(blended$payback) else netsimr_dash,
                   Rate = list(value = if (ok) netsimr_percent(blended$upfront_premium / rt$premium, 2) else netsimr_dash,
                               note = "Upfront premium over subject premium")),
      tables = list(list(table = pricing_table(), title = "Methods")),
      # (the chart needs a method that rates the layer; without one it is left out)
      charts = if (any(is.finite(p$expected_loss))) list(figure("method_plot", "Expected loss by method"))
    ))

    if (!is.null(b)) r$experience <- part("The experience section", list(
      tiles = list(Years = list(value = as.character(length(used)), note = paste(min(used), "to", max(used))),
                   `Losses in the layer` = count(b$n_layer_losses),
                   `Burning cost` = list(value = netsimr_percent(b$rate, 2), note = "Of subject premium"),
                   `Expected layer loss` = list(value = netsimr_amount(b$expected_loss), note = "Burning cost"),
                   Pareto = list(value = if (!is.null(pa)) netsimr_percent(pa$rate, 2) else netsimr_dash,
                                 note = if (!is.null(pa)) paste0("Alpha ", formatC(pa$alpha, format = "f", digits = 2), if (xlp_annual_terms(lay)) "; before the annual terms") else "Not available")),
      tables = list(list(table = bc_table(), title = "Burning cost by year")),
      charts = list(figure("burning_cost_plot", "Burning cost by year", wide = TRUE),
                    figure("losses_plot", "Large losses against the layer", wide = TRUE),
                    if (!is.null(pa) && pa$n > 0) figure("pareto_plot", "Pareto fit", note = pareto_text(), wide = TRUE))
    ))

    if (!is.null(e)) r$exposure <- part("The exposure section", list(
      tiles = list(Bands = list(value = as.character(nrow(e$bands)),
                                note = paste0(if (property) "Property" else "Casualty", "; ",
                                              if (property) e$curve$label else xlp_severity_text(e$severity))),
                   `Ground-up loss` = list(value = netsimr_amount(e$ground_up_loss), note = paste("Of a premium of", netsimr_amount(e$subject_premium))),
                   `Exposure rate` = list(value = netsimr_percent(e$rate, 2), note = "Of subject premium"),
                   `Expected layer loss` = list(value = netsimr_amount(e$rate * rt$premium), note = paste0("At the rating year's premium", if (xlp_annual_terms(lay)) ", before the annual terms"))),
      tables = list(list(table = exposure_table(), title = "Bands of the risk profile")),
      charts = list(figure("band_plot", "Expected layer loss by band"),
                    figure("curve_plot", if (property) "Exposure curve" else "Limited expected value"))
    ))

    if (!is.null(cmp)) r$programmes <- part("The programmes section", {
      s <- cmp$summary
      best <- s[-1, ][which.max(s$value[-1]), ]
      list(
        tiles = list(`Capital without reinsurance` = netsimr_amount(s$capital[1]),
                     `Best value` = list(value = best$programme, note = paste0(if (best$value >= 0) "Saves " else "Costs ",
                                                                             netsimr_amount(abs(best$value)), " a year net of its margin")),
                     `Its capital relief` = list(value = netsimr_amount(best$capital_relief), note = paste("For a margin of", netsimr_amount(best$margin))),
                     `Subject premium` = list(value = netsimr_amount(cmp$premium), note = paste(count(cmp$n), "simulated years"))),
        tables = c(list(list(table = programme_table(), title = "Programmes"),
                        list(table = xlp_programme_terms_table(cmp), title = "Terms of the programmes")),
                   if (!is.null(xlp_treaty_table(cmp))) list(list(table = xlp_treaty_table(cmp), title = "Commissions and loss ratios of the treaties")),
                   if (!is.null(quiet(tool$exact_layer()))) list(list(table = tool$exact_table(), title = "The layer priced, without simulation"))),
        charts = list(figure("programme_plot", "Capital and margin", wide = TRUE),
                      figure("programme_return_plot", "Net result by return period", wide = TRUE))
      )
    })
    if (!is.null(found)) r$programmes <- part("The search for a layer", {
      so_far <- r$programmes
      b <- if (!is.na(found$best)) found$programmes[found$best, ]
      so_far$tiles <- c(so_far$tiles, list(`Best of the search` = list(value = if (is.null(b)) "None" else b$programme,
                                                                      note = if (is.null(b)) xlp_search_none(found) else
                                                                        paste0(xlp_search_objectives[[found$objective]], " of ", nrow(found$programmes) - 1, " programmes")),
                                           `Its value` = if (!is.null(b)) list(value = netsimr_amount(b$value), note = paste("Capital", netsimr_amount(b$capital)))))
      so_far$tiles <- Filter(Negate(is.null), so_far$tiles)
      so_far$tables <- c(so_far$tables, if (!is.null(xlp_search_grid(found))) list(list(table = xlp_search_grid(found), title = "Search: retentions and limits")),
                         list(list(table = xlp_search_table(found), title = "Search: programmes that no other beats")))
      so_far$charts <- c(so_far$charts, list(figure("search_plot", "Margin and capital of the programmes tried", wide = TRUE)))
      so_far
    })
    if (tool$cat_table$used()) r$catastrophe <- part("The catastrophe section", tool$cat_report(figure))
    r$omitted <- omitted
    r
  }

  output$download_report <- downloadHandler(
    filename = function() "reinsurance_pricing_report.html",
    content = function(file) write_reinsurance_report(file, report_data(), sign_off = tool$sign_off$report())
  )

  list(report_data = report_data)
}

# The Settings file tab of the reinsurance pricing tool: its outputs and observers. `tool` holds what the
# earlier tabs define; the tab returns what it defines, for the tabs after it.
xlp_server_settings <- function(input, output, session, tool) {
  loaded <- tool$loaded
  loaded_files <- tool$loaded_files
  loaded_by_year <- tool$loaded_by_year
  typed_by_year <- tool$typed_by_year
  loaded_programmes <- tool$loaded_programmes
  number <- tool$number
  own_updates <- tool$own_updates
  prog_fields <- tool$prog_fields
  prog_id <- tool$prog_id
  prog_rows <- tool$prog_rows
  prog_slices <- tool$prog_slices
  prog_value <- tool$prog_value
  year_id <- tool$year_id
  year_values <- tool$year_values
  years <- tool$years
  sign_off <- tool$sign_off

  # what the settings file keeps
  settings_values <- function() {
    values <- collect_setting_values(input, xlp_settings_inputs)
    # (a loaded settings file whose data is still to be uploaded keeps its columns and its years)
    file_of <- function(id) if (startsWith(id, "cat_")) "cat_file" else if (id %in% c("loss_year_col", "loss_amount_col")) "loss_file" else "profile_file"
    for (id in names(loaded$columns)) if (is.null(input[[file_of(id)]])) values[[id]] <- loaded$columns[[id]]
    v <- tryCatch(year_values(), error = function(e) NULL)
    if (is.null(v) && is.null(input$loss_file)) {
      saved <- loaded_by_year()
      if (identical(saved$source, input$loss_source)) v <- saved
    }
    # (the last year of the losses, by which the losses of a later file are known)
    values$loss_data_last <- or_default(quiet(as.numeric(max(tool$losses()$year))), loaded$years$seen)
    if (!is.null(v)) {
      values$year_labels <- v$year
      values$year_premium <- v$premium
      values$year_index <- v$index
      values$year_development <- v$development
      values$year_include <- v$include
    }
    # the Pareto tail of a fitted model that was loaded
    tail <- prog_slices()
    if (!is.null(tail)) {
      values$prog_tail_thresholds <- tail$threshold
      values$prog_tail_alphas <- tail$alpha
    }
    # the programmes' grid, a vector per column
    for (field in prog_fields) {
      values[[paste0("prog_", field, "s")]] <- if (field == "name") {
        vapply(prog_rows, function(i) as.character(or_default(prog_value("name", i), "")), character(1))
      } else {
        vapply(prog_rows, function(i) number(prog_value(field, i)), numeric(1))
      }
    }
    # the renewal's layers, a vector per column
    for (field in rnw_fields) {
      cells <- lapply(seq_len(nrow(rnw_defaults)), function(i) tool$rnw_value(field, i))
      values[[rnw_keys[[field]]]] <- if (field == "name") vapply(cells, function(x) as.character(or_default(x, "")), character(1)) else vapply(cells, number, numeric(1))
    }
    values
  }
  sign_off$setup(
    xlp_settings_tool, xlp_settings_version, "reinsurance_pricing_settings.txt", settings_values,
    # (a work that uses neither the Catastrophe nor the Renewal tab is the work it was before them)
    compared = function(values) {
      values$loss_data_last <- NULL
      values <- settings_without_part(values, "cat_", !identical(or_default(values$cat_source, "none"), "none"))
      # (a third parameter counts for the distributions that have one, and reinstatements by amount are as before)
      if (length(xlp_severities[[or_default(values$severity, "LogNormal")]]$params) < 3) values$severity_p3 <- NULL
      if (all(values$prog_xl_times %in% c(0, NA))) values$prog_xl_times <- NULL
      as_given <- all(vapply(rnw_fields, function(field) settings_same(values[[rnw_keys[[field]]]], rnw_defaults[[field]]), logical(1))) || is.null(values$rnw_names)
      settings_without_part(values, "rnw_", !as_given || nzchar(or_default(values$rnw_text, "")))
    },
    files = function() c(if (identical(input$loss_source, "upload")) list(loss_file = input$loss_file),
                         if (identical(input$profile_source, "upload")) list(profile_file = input$profile_file),
                         if (identical(input$cat_source, "upload")) list(cat_file = input$cat_file)),
    results = function() {
      p <- quiet(tool$pricing())
      b <- p[p$method == "Blended", ]
      list(`Expected layer loss` = b$expected_loss, `Technical premium` = b$upfront_premium, `Rate on line %` = b$rate_on_line,
           `Burning cost %` = quiet(tool$bc()$rate), `Pareto rate %` = quiet(tool$pareto()$rate), `Exposure rate %` = quiet(tool$exposure()$rate),
           `Catastrophe layer premium` = if (tool$cat_table$used()) quiet(tool$cat_priced()$summary[["upfront_premium"]]),
           `Renewal premiums quoted` = if (isTRUE(quiet(tool$rnw_quoted()))) quiet(sum(tool$renewal()$quotes$quoted, na.rm = TRUE)))
    },
    page = reinsurance_pricing_tool_UI, items = c(year_ = "year_labels", prog_ = "prog_names", rnw_ = "rnw_names"),
    labels = list(year_labels = "Years", year_premium = "Premium of year", year_index = "Index of year", year_development = "Development factor of year",
                  year_include = "Year used", prog_names = "Programmes", prog_tail_thresholds = "Pareto tail, threshold", prog_tail_alphas = "Pareto tail, alpha",
                  rnw_names = "Renewal layers", rnw_deductibles = "Renewal deductible", rnw_limits = "Renewal limit", rnw_reinstatements = "Renewal reinstatements",
                  rnw_quoted = "Premium quoted", rnw_expiring = "Expiring premium")
  )
  output$save_settings <- downloadHandler(filename = function() "reinsurance_pricing_settings.txt",
                                          content = function(file) sign_off$save(file))

  observeEvent(input$load_settings, {
    v <- load_settings_values(input$load_settings$datapath, xlp_settings_tool, xlp_settings_version, input$load_settings$name)
    if (is.null(v)) return()
    part <- settings_are_part(v, "loss_source")
    if (!part) {
      sign_off$load(v)
      # (a file saved before the tool had these tabs uses neither)
      v$cat_source <- or_default(v$cat_source, "none")
      renewal <- lapply(stats::setNames(rnw_fields, rnw_fields), function(field) {
        x <- v[[rnw_keys[[field]]]]
        if (is.null(v$rnw_names) || length(x) != nrow(rnw_defaults)) return(rnw_defaults[[field]])
        if (field == "name") ifelse(is.na(x), "", as.character(x)) else suppressWarnings(as.numeric(x))
      })
      tool$loaded_renewal(renewal)
      for (field in rnw_fields) for (i in seq_len(nrow(rnw_defaults))) {
        if (field == "name") updateTextInput(session, tool$rnw_id(field, i), value = renewal[[field]][i]) else
          updateNumericInput(session, tool$rnw_id(field, i), value = renewal[[field]][i])
      }
      if (is.null(v$rnw_text)) v$rnw_text <- ""
    }
    # the choices of the radio buttons and selects, as the page offers them
    choices <- tool_input_choices("reinsurance", reinsurance_pricing_tool_UI)
    usable <- function(id) setting_usable(v[[id]], xlp_settings_inputs[[id]], choices[[id]])
    if (usable("severity") && !identical(v$severity, input$severity)) own_updates$expect("severity", v$severity)
    # (the gross portfolio's distributions too; a file without a Pareto tail has none)
    for (what in c("frequency", "severity")) {
      id <- paste0("prog_", what)
      if (usable(id) && !identical(v[[id]], input[[id]])) own_updates$expect(id, v[[id]])
    }
    thresholds <- suppressWarnings(as.numeric(v$prog_tail_thresholds))
    alphas <- suppressWarnings(as.numeric(v$prog_tail_alphas))
    if (!part || usable("prog_severity")) prog_slices(if (length(thresholds) > 0 && length(alphas) == length(thresholds) && !anyNA(c(thresholds, alphas)) &&
                    all(thresholds > 0) && all(alphas > 0) && all(diff(thresholds) > 0)) {
      data.frame(threshold = thresholds, alpha = alphas)
    })
    for (id in names(xlp_settings_inputs)) {
      if (usable(id)) update_setting_input(session, id, xlp_settings_inputs[[id]], v[[id]])
    }
    if (part) return(settings_part_loaded(input$load_settings$name))
    loaded$columns <- v[intersect(names(v), names(xlp_settings_inputs)[xlp_settings_inputs == "column"])]
    loaded$placed <- list()
    loaded_files(loaded_files() + 1)
    # the first and last years apply once the file's losses show (new losses reset them, and so does a file
    # on the page that is read again, with the options or the columns of the settings)
    read_again <- vapply(c("loss_header", "loss_sep", "loss_dec", "loss_year_col", "loss_amount_col"),
                         function(id) usable(id) && !identical(v[[id]], input[[id]]), logical(1))
    new_losses <- (usable("loss_source") && !identical(v$loss_source, input$loss_source)) ||
      (identical(v$loss_source, "upload") && (is.null(input$loss_file) || any(read_again)))
    if (new_losses) {
      loaded$years <- list(first = if (usable("first_year")) v$first_year, last = if (usable("last_year")) v$last_year,
                           seen = if (is.numeric(v$loss_data_last) && length(v$loss_data_last) == 1 && is.finite(v$loss_data_last)) v$loss_data_last)
    } else if (usable("first_year") && usable("last_year") && !anyNA(c(v$first_year, v$last_year))) {
      # (the losses on the page may be read again, for the columns of the settings, before it reports these years)
      source <- if (identical(input$loss_source, "upload")) "upload" else "example"
      own <- as.numeric(c(v$first_year, v$last_year))
      range <- quiet(range(isolate(tool$losses())$year))
      loaded$own_years[[source]] <- if (!identical(own, as.numeric(range))) own
      tool$show_years(source, own, or_default(range, own))
    }
    labels <- suppressWarnings(as.numeric(v$year_labels))
    if (length(labels) > 0 && !anyNA(labels)) {
      take <- function(x, logical = FALSE) {
        if (length(x) != length(labels)) return(rep(if (logical) TRUE else NA_real_, length(labels)))
        if (logical) as.logical(x) %in% TRUE else suppressWarnings(as.numeric(x))
      }
      # (the values are those of the losses the file was saved with)
      saved <- list(source = if (usable("loss_source")) v$loss_source else or_default(input$loss_source, "example"),
                    year = labels, premium = take(v$year_premium), index = take(v$year_index),
                    development = take(v$year_development), include = take(v$year_include, logical = TRUE))
      # (a file's values replace those typed before)
      rm(list = ls(typed_by_year, all.names = TRUE), envir = typed_by_year)
      loaded_by_year(saved)
      if (!new_losses) {
        # the years showing may be the file's: set their inputs now (none show when the page's own
        # first and last years are not valid, which the file's then replace)
        ys <- quiet(isolate(years()))
        at <- match(ys, saved$year)
        for (i in which(!is.na(at))) {
          updateNumericInput(session, year_id("premium", i), value = saved$premium[at[i]])
          updateNumericInput(session, year_id("index", i), value = saved$index[at[i]])
          updateNumericInput(session, year_id("development", i), value = saved$development[at[i]])
          updateCheckboxInput(session, year_id("include", i), value = saved$include[at[i]])
        }
      }
    }
    # the programmes' grid: a file of fewer programmes, or without a column (one saved before
    # the surplus treaty), leaves the rest empty
    grid <- if (length(v$prog_names) > 0) lapply(stats::setNames(prog_fields, prog_fields), function(field) {
      x <- v[[paste0("prog_", field, "s")]]
      x <- if (field == "name") as.character(x) else suppressWarnings(as.numeric(x))
      c(x, rep(if (field == "name") "" else NA_real_, length(prog_rows)))[prog_rows]
    })
    if (length(grid) > 0) {
      loaded_programmes(grid)
      for (field in names(grid)) for (i in prog_rows) {
        switch(field, name = updateTextInput(session, prog_id(field, i), value = grid[[field]][i]),
               xl_time = updateSelectInput(session, prog_id(field, i), selected = if (isTRUE(grid[[field]][i] == 1)) "1" else "0"),
               updateNumericInput(session, prog_id(field, i), value = grid[[field]][i]))
      }
    }
    uploads <- c(if (identical(v$loss_source, "upload")) "the losses", if (identical(v$profile_source, "upload")) "the risk profile",
                 if (identical(v$cat_source, "upload")) "the catastrophe table")
    showNotification(paste0("Loaded the settings of ", input$load_settings$name,
                            if (length(uploads) > 0) paste0(". Upload ", paste(uploads, collapse = " and "),
                                                            " to apply their columns.") else "."),
                     type = "message", duration = 6)
  })

  # the summary tiles are hidden while empty, and shiny does not render hidden outputs,
  # so they must render even when hidden or they would never appear; the profile type
  # drives the curve settings, shown on another tab
  for (id in c("layer_stats", "experience_stats", "exposure_stats", "pricing_stats", "profile_type", "programme_stats", "cat_stats", "renewal_stats",
               "exact_stats")) {
    outputOptions(output, id, suspendWhenHidden = FALSE)
  }

  list()
}
