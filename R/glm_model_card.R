##############
#The model card of the GLM fitting tool: what a model is for and why it rates as it does, its rates
#against the previous ones, and how it does on new experience and by group of customers
##############

# The uploaded files beside the model's own data, whose fingerprints the sign-off keeps
glm_side_files <- c("inforce", "previous_rates", "experience")

# The reasons for the rating factors: a line each, "age: Claims fall with experience". A line without a
# colon is an error; the names need not be the model's yet.
glm_card_reasons <- function(text) {
  lines <- trimws(strsplit(or_default(text, ""), "\n", fixed = TRUE)[[1]])
  lines <- lines[nzchar(lines)]
  out <- character(0)
  for (line in lines) {
    parts <- refinement_split(line, ":", first = TRUE)
    if (length(parts) != 2 || !nzchar(parts[1]) || !nzchar(parts[2])) {
      stop("the line '", line, "' needs a rating factor, a colon and the reason for it.", call. = FALSE)
    }
    out[[refinement_unquote(parts[1])]] <- parts[2]
  }
  out
}

# A rate table this tool saved (the CSV, or the first sheet of the workbook): its base rate and each
# rating factor's levels and effects
glm_read_rate_table <- function(path) {
  df <- netsimr_read_data(path)
  names(df) <- tolower(names(df))
  if (!all(c("rating_factor", "level", "effect", "base") %in% names(df)) || nrow(df) == 0) {
    stop("it is not a rate table saved by this tool: use the file of its Rate table (CSV) or (Excel) button", call. = FALSE)
  }
  # (text a spreadsheet would read as a formula is saved after an apostrophe)
  plain <- function(x) sub("^'(?=[-=+@\t\r])", "", as.character(x), perl = TRUE)
  df$rating_factor <- plain(df$rating_factor)
  df$level <- plain(df$level)
  df$effect <- suppressWarnings(as.numeric(df$effect))
  if (!df$rating_factor[1] %in% c("Base rate", "Base odds") || !all(is.finite(df$effect))) {
    stop("it has no base rate or base odds in its first row, or an effect that is not a number", call. = FALSE)
  }
  rest <- df[-1, , drop = FALSE]
  factors <- lapply(split(rest, factor(rest$rating_factor, unique(rest$rating_factor))), function(f) list(level = f$level, effect = f$effect))
  list(kind = df$rating_factor[1], constant = df$effect[1], factors = factors)
}

# The effect in a saved rate table of each of these levels: a number between two of its values is on the
# line between them, and a level or number it does not reach is NA
glm_previous_effect <- function(previous, levels) {
  known <- suppressWarnings(as.numeric(previous$level))
  at <- suppressWarnings(as.numeric(levels))
  if (length(known) > 1 && !anyNA(known) && !anyNA(at)) return(stats::approx(known, previous$effect, xout = at)$y)
  previous$effect[match(levels, previous$level)]
}

# The rates against saved ones. Both are put on the same base, that of the rates now, so a factor whose
# base moved is not shown as changed; a factor only one of them has is in one column.
glm_compare_previous <- function(rates, previous) {
  now <- glm_rate_table_long(rates)
  if (!identical(now$rating_factor[1], previous$kind)) {
    stop("it has ", tolower(previous$kind), " and these rates have ", tolower(now$rating_factor[1]), ", which cannot be compared", call. = FALSE)
  }
  now <- now[-1, , drop = FALSE]
  constant <- previous$constant
  parts <- lapply(unique(c(now$rating_factor, names(previous$factors))), function(name) {
    f <- now[now$rating_factor == name, , drop = FALSE]
    before <- previous$factors[[name]]
    if (nrow(f) == 0) {
      return(data.frame(rating_factor = name, level = before$level, previous = exp(before$effect), now = NA_real_, rows = NA_real_, stringsAsFactors = FALSE))
    }
    effect <- rep(NA_real_, nrow(f))
    if (!is.null(before)) {
      effect <- glm_previous_effect(before, f$level)
      at_base <- effect[f$base][1]
      if (is.finite(at_base)) {
        constant <<- constant + at_base
        effect <- effect - at_base
      }
    }
    out <- data.frame(rating_factor = name, level = f$level, previous = exp(effect), now = exp(f$effect), rows = f$rows, stringsAsFactors = FALSE)
    # the levels that are no longer there (a number's values are only where the table is read)
    numbers <- !is.null(before) && !anyNA(suppressWarnings(as.numeric(c(before$level, f$level))))
    gone <- if (!numbers) setdiff(before$level, f$level)
    if (length(gone)) {
      shift <- if (is.finite(at_base)) at_base else 0
      out <- rbind(out, data.frame(rating_factor = name, level = gone, previous = exp(before$effect[match(gone, before$level)] - shift), now = NA_real_,
                                   rows = NA_real_, stringsAsFactors = FALSE))
    }
    out
  })
  table <- do.call(rbind, parts)
  table$change <- table$now / table$previous - 1
  rownames(table) <- NULL
  list(base = c(previous = exp(constant), now = exp(rates$constant)), kind = previous$kind, table = table)
}

# One line per rating factor of the comparison: how far its relativities moved
glm_compare_summary <- function(comparison) {
  t <- comparison$table
  do.call(rbind, lapply(unique(t$rating_factor), function(name) {
    f <- t[t$rating_factor == name, , drop = FALSE]
    both <- f[is.finite(f$change), , drop = FALSE]
    status <- if (all(is.na(f$previous))) "New" else if (all(is.na(f$now))) "Removed" else if (all(abs(both$change) < 5e-5) && nrow(both) == nrow(f)) "Unchanged" else "Changed"
    largest <- if (nrow(both)) both[which.max(abs(log1p(both$change))), ]
    data.frame(rating_factor = name, status = status, level = if (is.null(largest) || status != "Changed") NA else largest$level,
               previous = if (is.null(largest) || status != "Changed") NA_real_ else largest$previous,
               now = if (is.null(largest) || status != "Changed") NA_real_ else largest$now,
               change = if (is.null(largest) || status != "Changed") NA_real_ else largest$change,
               only_one = if (status == "Changed") sum(!is.finite(f$change)) else 0, stringsAsFactors = FALSE)
  }))
}

# Actual against expected at each value of x (a number of many values in bands), and the actual and the
# expected rate against those of all the rows. Rows without a response or a prediction are left out.
glm_experience_table <- function(x, actual, predicted, exposure = 1, weight = 1, bands = 10) {
  n <- length(actual)
  exposure <- rep_len(exposure, n)
  weight <- rep_len(weight, n)
  ok <- is.finite(actual) & is.finite(predicted) & is.finite(exposure) & is.finite(weight) & exposure > 0 & weight > 0
  if (!any(ok)) stop("no row has a response and a prediction", call. = FALSE)
  level <- rate_impact_levels(x[ok], bands)
  sums <- function(v) rate_impact_sums((v * weight)[ok], level)
  out <- data.frame(level = levels(level), rows = as.integer(table(level)), exposure = sums(exposure), actual = sums(actual), expected = sums(predicted),
                    stringsAsFactors = FALSE)
  out$actual_to_expected <- ifelse(out$expected > 0, out$actual / out$expected, NA_real_)
  rate <- function(v) (v / out$exposure) / (sum(v) / sum(out$exposure))
  out$actual_rate <- rate(out$actual)
  out$expected_rate <- rate(out$expected)
  out
}

glm_experience_cells <- function(table) {
  count <- function(x) format(x, big.mark = ",", scientific = FALSE, trim = TRUE)
  data.frame(Value = table$level, Rows = count(table$rows), Exposure = netsimr_amount(table$exposure), Actual = netsimr_amount(table$actual),
             Expected = netsimr_amount(table$expected), `Actual / expected` = netsimr_percent(table$actual_to_expected),
             `Actual rate` = netsimr_fmt(table$actual_rate, 3), `Expected rate` = netsimr_fmt(table$expected_rate, 3), check.names = FALSE, stringsAsFactors = FALSE)
}

glm_experience_chart <- function(table, name, dark = FALSE) {
  netsimr_category_chart(table$level, bars = list(name = "Exposure", values = table$exposure, colour = "band_bar", y2 = "Exposure"),
                         lines = list(list(name = "Actual", values = table$actual_rate, colour = "empirical"),
                                      list(name = "Expected", values = table$expected_rate, colour = netsimr_palette[2])),
                         x_title = name, y_title = "Rate, against all the rows", dark = dark)
}

# The model card tab: `tool` holds what the earlier tabs define.
glm_server_card <- function(input, output, session, tool) {
  fit_result <- tool$fit_result
  priced_model <- tool$priced_model
  rate_table <- tool$rate_table
  validation_rows <- tool$validation_rows

  previous <- reactiveVal(NULL)
  experience <- reactiveVal(NULL)
  read_file <- function(input_id, into, read) {
    observeEvent(input[[input_id]], {
      file <- input[[input_id]]
      got <- tryCatch(read(file$datapath), error = function(e) e)
      if (inherits(got, "error")) {
        showNotification(paste0("The file could not be read: ", sub("[.]$", "", conditionMessage(got)), "."), type = "error", duration = 10)
        return(invisible(NULL))
      }
      into(list(data = got, name = file$name, fingerprint = netsimr_file_fingerprint(file$datapath)))
    })
  }
  read_file("previous_file", previous, glm_read_rate_table)
  read_file("experience_file", experience, function(path) glm_read_policies(path, input))

  reasons <- reactive(tryCatch(glm_card_reasons(input$card_reasons), error = function(e) e))
  # each rating factor with its reason, and the reasons for factors the model does not have
  factor_reasons <- reactive({
    rates <- rate_table()
    given <- reasons()
    validate(need(!inherits(given, "error"), if (inherits(given, "error")) paste("The reasons cannot be read:", conditionMessage(given))))
    data.frame(factor = names(rates$factors), terms = vapply(rates$factors, function(f) paste(attr(f, "terms"), collapse = ", "), character(1)),
               reason = unname(given[names(rates$factors)]), stringsAsFactors = FALSE, row.names = NULL)
  })

  comparison <- reactive({
    validate(need(!is.null(previous()), "Upload the rate table of the previous model, saved by this tool, to see what changed."))
    rates <- rate_table()
    validate(need(!is.na(rates$relativity), "Only a model with the log or the logit link has relativities to compare."))
    out <- tryCatch(glm_compare_previous(rates, previous()$data), error = function(e) e)
    validate(need(!inherits(out, "error"), if (inherits(out, "error")) paste0("No comparison: ", conditionMessage(out), ".")))
    out
  })

  # the rows of new experience with their response, prediction, exposure and weight
  experience_rows <- reactive({
    validate(need(!is.null(experience()), "Upload policies with their claims, from after the model's data, to see how the rates do on them."))
    rate_table()
    result <- fit_result()
    spec <- result$spec
    data <- experience()$data
    lacks <- setdiff(c(spec$response, setdiff(spec$weights, "None")), names(data))
    validate(need(length(lacks) == 0, paste0("The file has no column ", paste0("'", lacks, "'", collapse = ", "), ", which the check needs.")))
    scored <- tryCatch(glm_score(priced_model(), data), error = function(e) e)
    validate(need(!inherits(scored, "error"), if (inherits(scored, "error")) paste0("The file cannot be priced: ", conditionMessage(scored), ".")))
    response <- data[[spec$response]]
    # (a response of two levels is coded as the model's was)
    was <- result$data[[spec$response]]
    actual <- if (is.factor(was) || is.character(was)) glm_response_coded(factor(response, levels = levels(factor(was)))) else suppressWarnings(as.numeric(response))
    like <- list(spec = spec, data = data)
    exposure <- tool$model_exposure(like)
    list(data = data, actual = actual, predicted = scored$data[[scored$column]], exposure = exposure$values, weight = tool$model_weights(like))
  })
  experience_total <- reactive({
    r <- experience_rows()
    out <- tryCatch(glm_experience_table(rep("All", length(r$actual)), r$actual, r$predicted, r$exposure, r$weight), error = function(e) e)
    validate(need(!inherits(out, "error"), if (inherits(out, "error")) paste0("No check: ", conditionMessage(out), ".")))
    out
  })
  # the columns of the model's rating factors
  model_columns <- function() unique(unlist(lapply(rate_table()$factors, function(f) setdiff(names(f), c("effect", "relativity", "base", "rows")))))
  experience_table <- reactive({
    r <- experience_rows()
    experience_total()
    name <- input$card_experience_by
    if (is.null(name) || !name %in% model_columns()) name <- model_columns()[1]
    validate(need(!is.null(name) && !is.na(name), "The model has no rating factors to show the experience by."))
    list(name = name, table = glm_experience_table(r$data[[name]], r$actual, r$predicted, r$exposure, r$weight))
  })
  observeEvent(tryCatch(rate_table(), error = function(e) NULL), {
    columns <- model_columns()
    current <- isolate(input$card_experience_by)
    updateSelectInput(session, "card_experience_by", choices = columns, selected = if (!is.null(current) && current %in% columns) current else columns[1])
  })

  # the groups of customers: a column of the data, whether or not the model uses it
  group_table <- reactive({
    rate_table()
    v <- validation_rows()
    name <- input$card_group
    validate(need(!is.null(name) && name %in% names(v$result$data), "Choose a column of the data that says which group each customer is in."))
    predicted <- as.numeric(glm_predict_all(priced_model(), v$result$data)$predicted)
    out <- tryCatch(glm_experience_table(v$result$data[[name]], v$actual, predicted, v$exposure, v$weight), error = function(e) e)
    validate(need(!inherits(out, "error"), if (inherits(out, "error")) paste0("No check: ", conditionMessage(out), ".")))
    list(name = name, used = name %in% model_columns(), table = out)
  })

  output$card_factors <- renderUI({
    f <- factor_reasons()
    extra <- setdiff(names(reasons()), f$factor)
    tagList(
      netsimr_html_table(c("Rating factor", "Terms", "Why it is in the model"),
                         lapply(seq_len(nrow(f)), function(i) list(f$factor[i], f$terms[i], if (is.na(f$reason[i])) tags$em("No reason written") else f$reason[i])),
                         align = c("left", "left", "left"), note = "Write the reasons on the left, a line for each rating factor."),
      if (length(extra)) netsimr_help(paste0("Not in the model, so not in the card: ", paste(extra, collapse = ", "), "."))
    )
  })
  output$card_comparison <- renderUI({
    c <- comparison()
    cells <- glm_compare_cells(c)
    tagList(
      netsimr_html_table(names(cells), lapply(seq_len(nrow(cells)), function(i) as.list(cells[i, ])), align = c("left", "left", "left"), note = glm_compare_note(c, previous()$name)),
      downloadButton("download_comparison", "Every level (CSV)", class = "btn-outline-glm mt-1")
    )
  })
  output$download_comparison <- downloadHandler(
    filename = function() "rates_against_previous.csv",
    content = function(file) utils::write.csv(csv_safe(comparison()$table), file, row.names = FALSE)
  )
  output$card_experience_note <- renderUI(p(class = "dft-table-note", glm_experience_note(experience_total(), rate_table(), experience()$name)))
  output$card_experience_plot <- netsimr_chart(function(dark) glm_experience_chart(experience_table()$table, experience_table()$name, dark),
                                               alt = "Actual and expected rates of the new experience by the chosen rating factor")
  show_table <- function(table) {
    cells <- glm_experience_cells(table)
    netsimr_html_table(names(cells), lapply(seq_len(nrow(cells)), function(i) as.list(cells[i, ])), class = "dft-table-scroll")
  }
  output$card_experience_table <- renderUI(show_table(experience_table()$table))
  output$card_group_plot <- netsimr_chart(function(dark) glm_experience_chart(group_table()$table, group_table()$name, dark),
                                          alt = "Actual and expected rates by group of customers")
  output$card_group_table <- renderUI({
    g <- group_table()
    tagList(show_table(g$table), p(class = "dft-table-note", glm_group_note(g)))
  })

  text <- function(id) {
    x <- trimws(or_default(input[[id]], ""))
    if (nzchar(x)) x
  }
  # what the report has of the card: each part, or NULL
  card_for_report <- function() {
    list(purpose = text("card_purpose"), period = text("card_period"), limitations = text("card_limitations"),
         factors = quiet(factor_reasons()), comparison = if (!is.null(previous())) quiet(comparison()), previous = previous()$name,
         experience = if (!is.null(experience())) quiet(list(total = experience_total(), by = experience_table(), name = experience()$name,
                                                            note = glm_experience_note(experience_total(), rate_table(), experience()$name))),
         group = quiet(group_table()))
  }

  # (for the report's button, on an earlier tab)
  tool$card$report <- card_for_report

  list(previous_rates = previous, experience = experience, comparison = comparison, experience_total = experience_total,
       experience_table = experience_table, group_table = group_table, factor_reasons = factor_reasons, card_for_report = card_for_report)
}

glm_compare_cells <- function(comparison) {
  s <- glm_compare_summary(comparison)
  dash <- function(x, f) ifelse(is.na(x), netsimr_dash, f(x))
  data.frame(`Rating factor` = s$rating_factor, Status = ifelse(s$only_one > 0, paste0(s$status, ", ", s$only_one, " levels in one only"), s$status),
             `Largest change at` = dash(s$level, as.character), Previous = dash(s$previous, function(x) netsimr_fmt(x, 3)),
             Now = dash(s$now, function(x) netsimr_fmt(x, 3)), Change = dash(s$change, glm_signed_percent), check.names = FALSE, stringsAsFactors = FALSE)
}

glm_compare_note <- function(comparison, name) {
  b <- comparison$base
  paste0("Against ", name, ". ", comparison$kind, ": ", netsimr_fmt(b[["previous"]], 5), " before and ", netsimr_fmt(b[["now"]], 5), " now (",
         glm_signed_percent(b[["now"]] / b[["previous"]] - 1), "), both at the base values of the rates now.")
}

# How the rates do on new experience, and the base that would match it
glm_experience_note <- function(total, rates, name) {
  ratio <- total$actual_to_expected
  paste0(name, ": ", format(total$rows, big.mark = ",", scientific = FALSE), " rows priced, actual ", netsimr_amount(total$actual), " against ",
         netsimr_amount(total$expected), " expected, ", netsimr_percent(ratio), ".",
         if (identical(rates$link, "log") && is.finite(ratio) && ratio > 0) {
           paste0(" A base rate of ", netsimr_fmt(rates$base_rate * ratio, 5), " in place of ", netsimr_fmt(rates$base_rate, 5),
                  " would match it, if the claims are as developed as those the model was fitted to.")
         })
}

glm_group_note <- function(g) {
  paste0(if (g$used) paste0("The rates use ", g$name, " directly. ") else paste0("The rates do not use ", g$name, "; a difference in its expected rates comes through the factors they do use. "),
         "Actual over expected near 100% in every group says the differences in price follow those in claims. A group with few claims moves a lot by chance. ",
         "This shows differences; whether they are fair or lawful is for you to judge.")
}

# The card in the report, NULL when nothing of it is filled in
glm_card_section <- function(card) {
  if (is.null(card)) return(NULL)
  written <- !is.null(card$purpose) || !is.null(card$period) || !is.null(card$limitations) || any(!is.na(card$factors$reason))
  if (!written && is.null(card$comparison) && is.null(card$experience) && is.null(card$group)) return(NULL)
  about <- Filter(Negate(is.null), list(Purpose = card$purpose, `Data period` = card$period, `Limits of its use` = card$limitations))
  experience <- function(table, title, note = NULL) {
    cells <- glm_experience_cells(table)
    netsimr_report_table(cells[setdiff(names(cells), "Exposure")], title = title, note = note)
  }
  list(id = "model-card", title = "Model card", content = tagList(
    if (length(about)) netsimr_report_table(data.frame(Item = names(about), Text = unlist(about), stringsAsFactors = FALSE, row.names = NULL), text_cols = 1:2),
    if (!is.null(card$factors) && nrow(card$factors) && written) netsimr_report_table(
      data.frame(`Rating factor` = card$factors$factor, `Why it is in the model` = ifelse(is.na(card$factors$reason), "No reason written", card$factors$reason),
                 check.names = FALSE, stringsAsFactors = FALSE), text_cols = 1:2, title = "Rating factors"),
    if (!is.null(card$comparison)) netsimr_report_table(glm_compare_cells(card$comparison), text_cols = 1:3, title = "Against the previous rates",
                                                        note = glm_compare_note(card$comparison, card$previous)),
    if (!is.null(card$experience)) tagList(
      experience(card$experience$by$table, paste("New experience by", card$experience$by$name), card$experience$note),
      netsimr_report_chart(function(dark) glm_experience_chart(card$experience$by$table, card$experience$by$name, dark),
                           "Actual and expected rates of the new experience", height = 3.8)),
    if (!is.null(card$group)) tagList(
      experience(card$group$table, paste("Customers by", card$group$name), glm_group_note(card$group)),
      netsimr_report_chart(function(dark) glm_experience_chart(card$group$table, card$group$name, dark), "Actual and expected rates by group", height = 3.8))
  ))
}
