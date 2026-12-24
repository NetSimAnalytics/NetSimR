##############
#Refining the tariff in the GLM fitting tool: the list of changes, the suggested bands and the
#files a rating engine or a spreadsheet prices with
##############

# The list of changes is text, a line per rating factor, which people read and edit, and the
# settings file and the report carry:
#   age: smooth 3, min 0.7, max 1.8 | No more than 80% above the base
#   region: North = 1.1, "East, inner" = 0.9 | Agreed with underwriting
# A name with a comma, colon, "=", "|" or quote in it is in double quotes.

refinement_quote <- function(x) {
  special <- grepl("[,:=|\"]", x) | x != trimws(x) | tolower(sub(" .*", "", x)) %in% c("smooth", "min", "max")
  ifelse(special, paste0("\"", gsub("\"", "\"\"", x, fixed = TRUE), "\""), x)
}

# Splits a text at a character that is not within double quotes: at every one, or at the first
refinement_split <- function(x, at, first = FALSE) {
  chars <- strsplit(x, "")[[1]]
  outside <- cumsum(chars == "\"") %% 2 == 0
  cuts <- which(chars == at & outside)
  if (first) cuts <- utils::head(cuts, 1)
  from <- c(1, cuts + 1)
  to <- c(cuts - 1, length(chars))
  trimws(substring(x, from, to))
}

refinement_unquote <- function(x) {
  if (grepl("^\".*\"$", x) && nchar(x) > 1) gsub("\"\"", "\"", substr(x, 2, nchar(x) - 1), fixed = TRUE) else x
}

# The list as the changes of refine_relativities(); a line that cannot be read is an error that
# names it
refinement_read <- function(text) {
  lines <- trimws(strsplit(or_default(text, ""), "\n", fixed = TRUE)[[1]])
  lines <- lines[nzchar(lines)]
  out <- list()
  for (line in lines) {
    fail <- function(why) stop("the line '", line, "' ", why, call. = FALSE)
    if (sum(strsplit(line, "")[[1]] == "\"") %% 2) fail("has a quote that is not closed.")
    halves <- refinement_split(line, "|", first = TRUE)
    parts <- refinement_split(halves[1], ":", first = TRUE)
    if (length(parts) != 2 || !nzchar(parts[1]) || !nzchar(parts[2])) fail("needs a rating factor, a colon and its change, such as 'age: smooth 3'.")
    name <- refinement_unquote(parts[1])
    if (name %in% names(out)) fail(paste0("is the second for '", name, "': put its changes on one line."))
    change <- list()
    for (item in refinement_split(parts[2], ",")) {
      if (!nzchar(item)) next
      pair <- refinement_split(item, "=")
      if (length(pair) == 1) {
        word <- regmatches(item, regexec("^(smooth|min|max)\\s+(\\S+)$", item, ignore.case = TRUE))[[1]]
        value <- if (length(word)) suppressWarnings(as.numeric(word[3])) else NA
        if (is.na(value)) fail(paste0("has '", item, "', which is not 'smooth 3', 'min 0.8', 'max 1.5' or 'level = 1.1'."))
        change[[tolower(word[2])]] <- value
      } else {
        value <- if (length(pair) == 2) suppressWarnings(as.numeric(pair[2])) else NA
        if (is.na(value)) fail(paste0("has '", item, "', whose relativity is not a number."))
        level <- refinement_unquote(pair[1])
        if (level %in% names(change$set)) fail(paste0("sets '", level, "' twice."))
        change$set <- c(change$set, stats::setNames(value, level))
      }
    }
    if (!length(change)) fail("has no change.")
    if (length(halves) == 2 && nzchar(halves[2])) change$reason <- halves[2]
    out[[name]] <- change
  }
  out
}

# The changes as the text of the list
refinement_write <- function(changes) {
  number <- function(x) vapply(x, function(v) format(v, digits = 15, scientific = FALSE, trim = TRUE), character(1))
  paste(vapply(names(changes), function(name) {
    change <- changes[[name]]
    items <- c(if (!is.null(change$smooth)) paste("smooth", number(change$smooth)),
               if (!is.null(change$min)) paste("min", number(change$min)),
               if (!is.null(change$max)) paste("max", number(change$max)),
               if (length(change$set)) paste(refinement_quote(names(change$set)), "=", number(change$set)))
    reason <- trimws(gsub("\\s+", " ", or_default(change$reason, "")))
    paste0(refinement_quote(name), ": ", paste(items, collapse = ", "), if (nzchar(reason)) paste0(" | ", reason))
  }, character(1)), collapse = "\n")
}

# The box of the list: it is read when it is left, where shiny can do that, as each reading fits
# the model again
glm_refinement_list <- function() {
  box <- list("refinements", "Refinements", rows = 4, width = "100%", placeholder = "age: smooth 3, max 1.8 | No more than 80% above the base")
  if ("updateOn" %in% names(formals(textAreaInput))) box$updateOn <- "blur"
  do.call(textAreaInput, box)
}

# The bands between breaks in words: "Up to 15,200", "15,200 to 23,500", "Over 30,700" (each takes its upper limit)
glm_bands_text <- function(breaks) {
  inner <- breaks[is.finite(breaks)]
  text <- vapply(inner, function(b) format(b, digits = 12, big.mark = ",", scientific = FALSE, trim = TRUE), character(1))
  n <- length(text)
  c(paste("Up to", text[1]), if (n > 1) paste("Over", text[-n], "to", text[-1]), paste("Over", text[n]))
}

# A formula's terms with the bands of a column in place of the terms of that column alone; a term with
# another column too, such as an interaction, stays
glm_formula_with_bands <- function(formula, column, term) {
  parsed <- tryCatch(str2lang(formula), error = function(e) NULL)
  if (is.null(parsed)) return(if (nzchar(trimws(formula))) paste(trimws(formula), "+", term) else term)
  added <- function(x) if (is.call(x) && identical(x[[1]], as.name("+")) && length(x) == 3) c(added(x[[2]]), added(x[[3]])) else list(x)
  kept <- Filter(function(x) !identical(all.vars(x), column) && !identical(x, 1), added(parsed))
  paste(c(vapply(kept, function(x) paste(deparse(x, width.cutoff = 500), collapse = " "), character(1)), term), collapse = " + ")
}

# The refining part of the Rates tab: `tool` holds what the earlier tabs define; it returns the
# tariff, for the tabs after it.
glm_server_refine <- function(input, output, session, tool) {
  fit_result <- tool$fit_result
  fitted_model <- tool$fitted_model
  model_outdated <- tool$model_outdated
  validation_measures <- tool$validation_measures
  validation_rows <- tool$validation_rows

  shown_model <- function() tryCatch(fitted_model(), error = function(e) NULL)
  shown_values <- reactive({
    values <- suppressWarnings(as.numeric(or_default(input$rate_values, 100)))
    if (length(values) == 1 && is.finite(values)) min(max(round(values), 5), 500) else 100
  })

  # the tariff the list makes of the shown model: NULL without a model or a list, or the error
  tariff_result <- reactive({
    text <- or_default(input$refinements, "")
    model <- shown_model()
    if (!nzchar(trimws(text)) || is.null(model) || model_outdated()) return(NULL)
    result <- fit_result()
    tryCatch(refine_relativities(model, result$data[!result$test, , drop = FALSE], refinement_read(text),
                                 refit = !isFALSE(input$refine_refit), max_values = shown_values()),
             error = function(e) e)
  })
  # stops, with the reason, when the list cannot be applied: the rates shown would not be its
  tariff <- reactive({
    result <- tariff_result()
    validate(need(!inherits(result, "error"),
                  if (inherits(result, "error")) paste("The refinements cannot be applied:", conditionMessage(result))))
    result
  })
  # what the policies are priced with: the tariff when there is one, else the model
  priced_model <- function() or_default(tariff(), shown_model())

  # puts the form's change on the list, in place of the factor's line
  observeEvent(input$refine_add, {
    say <- function(message) showNotification(message, type = "warning", duration = 8)
    name <- input$rate_factor
    if (is.null(shown_model()) || is.null(name) || !nzchar(name)) return(say("Fit a model first, then choose a rating factor."))
    listed <- tryCatch(refinement_read(input$refinements), error = function(e) e)
    if (inherits(listed, "error")) return(say(paste("Correct the list first:", conditionMessage(listed))))
    given <- function(id) {
      x <- input[[id]]
      if (is.numeric(x) && length(x) == 1 && is.finite(x)) x
    }
    smooth <- suppressWarnings(as.numeric(or_default(input$refine_smooth, "0")))
    change <- list()
    if (is.finite(smooth) && smooth > 0) change$smooth <- smooth
    change$min <- given("refine_min")
    change$max <- given("refine_max")
    if (nzchar(trimws(or_default(input$refine_set, "")))) {
      set <- tryCatch(refinement_read(paste0("x: ", gsub("\n", ", ", trimws(input$refine_set), fixed = TRUE)))$x$set, error = function(e) e)
      if (inherits(set, "error") || is.null(set)) return(say("Write each relativity to set as value = relativity, such as North = 1.1."))
      change$set <- set
    }
    if (!length(change)) return(say("Choose a curve, a limit or a relativity to set."))
    reason <- trimws(or_default(input$refine_reason, ""))
    if (nzchar(reason)) change$reason <- reason
    listed[[name]] <- change
    # said here rather than on the page, so that the list keeps only what can be applied
    result <- fit_result()
    tried <- tryCatch(refine_relativities(shown_model(), result$data[!result$test, , drop = FALSE], listed[name], max_values = shown_values()),
                      error = function(e) e)
    if (inherits(tried, "error")) return(say(conditionMessage(tried)))
    updateTextAreaInput(session, "refinements", value = refinement_write(listed))
  })
  observeEvent(input$refine_clear, updateTextAreaInput(session, "refinements", value = ""))

  # how the tariff does beside the model, on the rows fitted to and on those held out
  tariff_measures <- reactive({
    t <- tariff()
    if (is.null(t)) return(NULL)
    v <- validation_rows()
    of_tariff <- v
    of_tariff$predicted <- stats::predict(t, v$result$data)
    sets <- list(`Training rows` = !v$test, `Test rows` = if (any(v$test)) v$test)
    sets <- Filter(Negate(is.null), sets)
    ratio <- function(x, rows) {
      ok <- rows & is.finite(x$actual) & is.finite(x$predicted) & is.finite(x$weight)
      sum((x$actual * x$weight)[ok]) / sum((x$predicted * x$weight)[ok])
    }
    do.call(rbind, lapply(names(sets), function(set) {
      a <- validation_measures(v, sets[[set]])
      b <- validation_measures(of_tariff, sets[[set]])
      data.frame(rows = set, basis = c("Model", "Tariff"), deviance = c(a$deviance, b$deviance), gini = c(a$gini, b$gini),
                 actual_to_expected = c(ratio(v, sets[[set]]), ratio(of_tariff, sets[[set]])), stringsAsFactors = FALSE)
    }))
  })

  output$refine_result <- renderUI({
    result <- tariff_result()
    if (is.null(result)) return(NULL)
    t <- tariff()
    m <- tariff_measures()
    div(class = "mt-2",
        netsimr_html_table(c("Rows", "Rates", "Deviance per row", "Gini", "Actual / expected"),
                           lapply(seq_len(nrow(m)), function(i) list(m$rows[i], m$basis[i], netsimr_fmt(m$deviance[i], 5), netsimr_fmt(m$gini[i], 3),
                                                                     netsimr_percent(m$actual_to_expected[i]))),
                           align = c("left", "left"),
                           note = paste0(length(t$changes), if (length(t$changes) == 1) " rating factor" else " rating factors", " refined, ",
                                         if (t$refit) "and the others fitted again around the changes." else "and only the base rate fitted again.",
                                         " A tariff that differs from the model fits its own rows less well: that is the price of the changes.")))
  })

  # the suggested bands of a number, from the response against the model's expected or the exposure
  observeEvent(fit_result(), {
    data <- fit_result()$data
    if (is.null(data)) return(NULL)
    spec <- fit_result()$spec
    numbers <- setdiff(names(data)[vapply(data, is.numeric, logical(1))], c(spec$response, spec$offset, spec$weights))
    current <- isolate(input$bands_column)
    updateSelectInput(session, "bands_column", choices = numbers, selected = if (!is.null(current) && current %in% numbers) current else numbers[1])
  })
  bands <- eventReactive(input$suggest_bands, {
    tryCatch({
      if (is.null(shown_model())) stop("fit a model first: the bands separate its response", call. = FALSE)
      if (model_outdated()) stop("the data was imported again since the model was fitted: fit it again first", call. = FALSE)
      v <- validation_rows()
      name <- input$bands_column
      data <- v$result$data
      if (is.null(name) || !name %in% names(data)) stop("choose a column of numbers", call. = FALSE)
      rows <- !v$test
      beyond <- !name %in% all.vars(stats::formula(v$result$model))
      expected <- if (beyond) v$predicted else v$exposure
      count <- suppressWarnings(as.numeric(or_default(input$bands_count, 6)))
      found <- suggest_bands(data[[name]][rows], (v$actual * v$weight)[rows], (expected * v$weight)[rows],
                             bands = if (length(count) == 1 && is.finite(count)) min(max(round(count), 2), 20) else 6)
      number <- vapply(found$breaks, function(b) format(b, digits = 15, scientific = FALSE, trim = TRUE), character(1))
      found$term <- paste0("cut(", glm_term(name), ", c(", paste(number, collapse = ", "), "))")
      found$column <- name
      found$values <- length(unique(data[[name]][rows]))
      found$beyond <- beyond
      found
    }, error = function(e) e)
  })
  output$bands_result <- renderUI({
    b <- bands()
    if (inherits(b, "error")) return(netsimr_help(paste0("No bands: ", sub("[.]$", "", conditionMessage(b)), ".")))
    tagList(
      netsimr_html_table(c("Band", if (b$beyond) "Expected" else "Exposure", "Response", "Against the average"),
                         lapply(seq_len(nrow(b$table)), function(i) list(glm_bands_text(b$breaks)[i], netsimr_amount(b$table$exposure[i]), netsimr_amount(b$table$claims[i]),
                                                                         netsimr_fmt(b$table$rate[i], 3))),
                         note = if (b$values <= 100) paste0("The bands keep ", netsimr_percent(b$explained), " of what the ", b$values, " values of ", b$column, " explain one by one.")),
      div(class = "glm-slot-formula", b$term),
      actionButton("use_bands", "Use these bands", icon = icon("arrow-up"), class = "btn-outline-glm mt-1"),
      netsimr_help(if (b$beyond) paste0("The model does not use ", b$column, ", so the bands separate what it leaves unexplained. ") else
        paste0("The model already uses ", b$column, ", so the bands are of its response per unit of exposure, and take the place of its terms. "),
        "They are chosen on the training rows, so check them on rows held out."))
  })
  observeEvent(input$use_bands, {
    b <- bands()
    req(!inherits(b, "error"))
    formula <- glm_formula_with_bands(or_default(tool$spec_value("formula"), ""), b$column, b$term)
    tool$hold_spec_input("formula", formula)
    updateTextAreaInput(session, "formula", value = formula)
    showNotification("The bands are in the formula. Click Fit model to fit them.", type = "message", duration = 6)
  })

  list(tariff = tariff, tariff_result = tariff_result, tariff_measures = tariff_measures, priced_model = priced_model,
       shown_values = shown_values, suggested_bands = bands)
}

# The refinements in the report of a model, NULL without any: the list with its reasons, how the
# tariff does beside the model, and each changed factor as fitted and in the tariff
glm_refine_section <- function(tariff, measures) {
  if (is.null(tariff)) return(NULL)
  changes <- tariff$changes
  reason <- vapply(changes, function(x) or_default(x$reason, netsimr_dash), character(1))
  factors <- lapply(names(changes), function(name) {
    f <- tariff$rates$factors[[name]]
    list(name = name, table = f, before = tariff$before$factors[[name]])
  })
  list(id = "refinements", title = "Refined relativities", content = tagList(
    tags$p(class = "section-intro", paste0("The tariff differs from the fitted model in these rating factors. ",
                                           if (tariff$refit) "The others were fitted again around the changes." else "Only the base rate was fitted again.")),
    netsimr_report_table(data.frame(`Rating factor` = names(changes), Change = vapply(changes, refinement_text, character(1)), Reason = unname(reason),
                                    check.names = FALSE, stringsAsFactors = FALSE), text_cols = 1:3),
    if (!is.null(measures)) netsimr_report_table(
      data.frame(Rows = measures$rows, Rates = measures$basis, `Deviance per row` = netsimr_fmt(measures$deviance, 5), Gini = netsimr_fmt(measures$gini, 3),
                 `Actual / expected` = netsimr_percent(measures$actual_to_expected), check.names = FALSE, stringsAsFactors = FALSE),
      text_cols = 1:2, title = "The tariff beside the model"),
    lapply(factors, function(x) netsimr_report_chart(function(dark) glm_rate_chart(x$table, tariff$rates, dark, x$before),
                                                     paste("The relativities of", x$name, "as fitted and in the tariff"), title = x$name, height = 3.8))
  ))
}

# The rate tables as JSON for a rating engine: what they are of, the base rate, each rating factor
# with its values and relativities, how a number between two values is read, and the SHA-256
# fingerprint of the base rate and the tables, which names the version loaded
glm_rate_json <- function(rates, spec, tariff = NULL, created = Sys.time()) {
  variables <- function(f) setdiff(names(f), c("effect", "relativity", "base", "rows"))
  factors <- lapply(names(rates$factors), function(name) {
    f <- rates$factors[[name]]
    vars <- variables(f)
    list(name = name, variables = I(vars),
         kind = if (length(vars) > 1) "interaction" else if (is.numeric(f[[vars]])) "number" else "level",
         base = lapply(stats::setNames(vars, vars), function(v) if (is.numeric(f[[v]])) rates$base[[v]] else as.character(rates$base[[v]])),
         rows = lapply(seq_len(nrow(f)), function(i) {
           c(lapply(stats::setNames(vars, vars), function(v) if (is.numeric(f[[v]])) f[[v]][i] else as.character(f[[v]][i])),
             list(relativity = if (is.na(rates$relativity)) NULL else f$relativity[i], effect = f$effect[i]))
         }))
  })
  logit <- identical(rates$link, "logit")
  tables <- list(link = rates$link, base = if (logit) rates$base_odds else rates$base_rate,
                 base_is = if (logit) "odds" else if (is.na(rates$relativity)) "prediction" else "rate", factors = factors)
  body <- netsimr_json(tables)
  how <- if (is.na(rates$relativity)) "Add the effects to the base on the link scale, then invert the link." else if (logit) {
    "odds = base x the relativity of every factor; probability = odds / (1 + odds)."
  } else "prediction = base x the relativity of every factor (x exposure when the model has an offset)."
  head <- netsimr_json(list(
    format = "netsimr-rate-table", format_version = 1, netsimr_version = netsimr_version(), created = format(created, "%Y-%m-%dT%H:%M:%SZ", tz = "UTC"),
    model = list(response = spec$response, family = spec$family, terms = spec$formula, offset = spec$offset, weights = spec$weights),
    refinements = if (!is.null(tariff)) I(strsplit(refinement_write(tariff$changes), "\n", fixed = TRUE)[[1]]),
    how_to_price = how,
    numbers = "Between two values, read the effect on the straight line between theirs; beyond the first or last value, use that value.",
    fingerprint = digest::digest(body, algo = "sha256", serialize = FALSE)))
  paste0(substr(head, 1, nchar(head) - 1), ",\"tables\":", body, "}")
}

# A workbook that prices a policy with formulas, for checking the rates by eye or in a rating
# engine's tests: a sheet to type the policy in, and the tables it looks the relativities up in.
# Its sheets are data frames for netsimr_write_excel().
glm_pricing_workbook <- function(rates, spec) {
  if (is.na(rates$relativity)) stop("only a model with relativities (the log or the logit link) has a pricing workbook", call. = FALSE)
  if (!length(rates$factors)) stop("the model has no rating factors", call. = FALSE)
  variables <- function(f) setdiff(names(f), c("effect", "relativity", "base", "rows"))
  many <- vapply(rates$factors, function(f) length(variables(f)) > 1 && any(vapply(f[variables(f)], is.numeric, logical(1))), logical(1))
  if (any(many)) {
    stop("the workbook cannot look up an interaction with a number (", paste(names(rates$factors)[many], collapse = ", "), "): put the number in bands", call. = FALSE)
  }
  letters_of <- function(k) if (k > 26) paste0(LETTERS[(k - 1) %/% 26], LETTERS[(k - 1) %% 26 + 1]) else LETTERS[k]
  text <- function(x) paste0("\"", gsub("\"", "\"\"", x, fixed = TRUE), "\"")
  number <- function(x) vapply(x, function(v) format(v, digits = 15, scientific = FALSE, trim = TRUE), character(1))
  # three columns per factor on the sheet of tables: the value, the relativity and its logarithm
  longest <- max(vapply(rates$factors, nrow, integer(1)))
  pad <- function(x) c(x, rep(NA, longest - length(x)))
  tables <- list()
  single <- names(rates$factors)[vapply(rates$factors, function(f) length(variables(f)) == 1, logical(1))]
  row_of <- stats::setNames(seq_along(single) + 2, vapply(rates$factors[single], variables, character(1)))
  formulas <- character(0)
  for (k in seq_along(rates$factors)) {
    name <- names(rates$factors)[k]
    f <- rates$factors[[k]]
    vars <- variables(f)
    keys <- if (length(vars) == 1) f[[vars]] else do.call(paste, c(lapply(vars, function(v) as.character(f[[v]])), sep = " | "))
    # (TRUE and FALSE as text, which a cell can hold beside the other levels)
    if (!is.numeric(keys)) keys <- as.character(keys)
    tables[[name]] <- pad(keys)
    tables[[paste(name, rates$relativity)]] <- pad(f$relativity)
    tables[[paste(name, "log")]] <- pad(f$effect)
    range <- function(offset) {
      column <- letters_of(3 * (k - 1) + offset)
      paste0("Tables!$", column, "$2:$", column, "$", nrow(f) + 1)
    }
    cell <- paste0("$B$", row_of[vars])
    formulas[k] <- if (length(vars) == 1 && is.numeric(keys) && nrow(f) > 1) {
      at <- paste0("MATCH(", cell, ",", range(1), ",1)")
      value <- function(offset, plus = "") paste0("INDEX(", range(offset), ",", at, plus, ")")
      paste0("=IF(", cell, "<=", number(keys[1]), ",INDEX(", range(2), ",1),IF(", cell, ">=", number(keys[nrow(f)]), ",INDEX(", range(2), ",", nrow(f),
             "),EXP(", value(3), "+(", cell, "-", value(1), ")/(", value(1, "+1"), "-", value(1), ")*(", value(3, "+1"), "-", value(3), "))))")
    } else {
      key <- paste(paste0(cell, if (!is.numeric(keys)) "&\"\""), collapse = "&\" | \"&")
      paste0("=INDEX(", range(2), ",MATCH(", key, ",", range(1), ",0))")
    }
  }
  names(formulas) <- names(rates$factors)
  crossed <- setdiff(names(rates$factors), single)
  base_value <- vapply(names(row_of), function(v) {
    b <- rates$base[[v]]
    if (is.numeric(b)) paste0("=", number(b)) else paste0("=", text(as.character(b)))
  }, character(1))
  logit <- identical(rates$link, "logit")
  exposed <- !identical(spec$offset, "None") && !logit
  last <- 2 + length(single) + length(crossed) + exposed
  item <- c(if (logit) "Base odds" else "Base rate", names(row_of), crossed, if (exposed) paste("Exposure:", spec$offset), if (logit) "Odds", "Prediction")
  value <- c("=\"\"", unname(base_value), rep("=\"\"", length(crossed)), if (exposed) "=1", if (logit) "=\"\"", "=\"\"")
  product <- paste0("=PRODUCT(C2:C", last, ")")
  relativity <- c(paste0("=", number(if (logit) rates$base_odds else rates$base_rate)), unname(formulas[c(single, crossed)]),
                  if (exposed) paste0("=B", last), product, if (logit) paste0("=C", last + 1, "/(1+C", last + 1, ")"))
  note <- c("From the model; change it only with the tables", vapply(single, function(name) {
    f <- rates$factors[[name]]
    v <- f[[variables(f)]]
    if (is.numeric(v)) paste("A number from", number(min(v)), "to", number(max(v))) else paste("One of:", paste(utils::head(as.character(v), 12), collapse = ", "),
                                                                                             if (length(v) > 12) "... (see Tables)")
  }, character(1)), rep("From the values above", length(crossed)), if (exposed) "As the model's exposure", if (logit) "The product of the column", paste(if (logit) "Odds / (1 + odds)." else "The product of the column.", "All zeros in LibreOffice? Press Ctrl+Shift+F9"))
  price <- data.frame(Item = item, Value = writexl::xl_formula(value), Relativity = writexl::xl_formula(relativity), Note = unname(note), stringsAsFactors = FALSE)
  names(price)[3] <- if (logit) "Odds ratio" else "Relativity"
  list(Price = price, Tables = data.frame(tables, check.names = FALSE, stringsAsFactors = FALSE))
}
