##############
#Rate chart and report of the GLM fitting tool
##############

# The name of a rate table's values: "Relativity", "Odds ratio", or the effect on the link
# scale when the link has no relativity.
glm_rate_label <- function(rates) {
  if (is.na(rates$relativity)) "Effect on the link scale" else paste0(toupper(substring(rates$relativity, 1, 1)),
                                                                     substring(rates$relativity, 2))
}

# What a price takes beside the relativities, in brackets, "" for a model without an offset
glm_times_exposure <- function(spec) {
  chosen <- glm_offset_words(spec)
  typed <- glm_typed_offsets(spec$formula)
  if (!length(typed)) return(if (is.null(chosen)) "" else if (isFALSE(spec$offset_log)) paste0(" (times ", chosen, ")") else " (times its exposure)")
  # (an offset the formula has itself: offset(log(exposure)) multiplies the price by the exposure)
  factor_of <- function(text) {
    given <- str2lang(text)[[2]]
    logged <- is.call(given) && identical(given[[1]], quote(log)) && length(given) == 2
    words <- paste(deparse(if (logged) given[[2]] else given, width.cutoff = 500), collapse = " ")
    if (logged) words else paste0("exp(", words, ")")
  }
  paste0(" (times ", paste(c(chosen, vapply(typed, factor_of, character(1))), collapse = " and "), ")")
}

# The values of a rating factor as the page and the report write them: whole numbers, such as a code or
# 1,000,000, in full, and others with six digits
glm_shown_values <- function(x) {
  if (!is.numeric(x)) return(as.character(x))
  netsimr_fmt(x, if (all(x == round(x), na.rm = TRUE)) 15 else 6)
}

# The chart of a rating factor (a data frame of glm_rate_table()'s factors): a line for a
# number, bars for a factor, and for an interaction a line per value of its second
# variable, at most eight of them, spread over the values of a number. The variables after the
# second are at their first value that is not the base, where the table is all 1.
glm_rate_chart <- function(f, rates, dark = FALSE, before = NULL) {
  vars <- glm_factor_variables(f)
  y <- if (is.na(rates$relativity)) f$effect else f$relativity
  y_title <- glm_rate_label(rates)
  if (length(vars) == 1 && is.numeric(f[[vars]])) {
    netsimr_line_chart(c(if (!is.null(before)) list(list(x = before[[vars]], y = before$relativity, name = "As fitted", colour = "muted", lwd = 1.6)),
                         list(list(x = f[[vars]], y = y, name = if (is.null(before)) y_title else "Tariff", colour = netsimr_palette[1]))),
                       vars, y_title, dark)
  } else if (length(vars) == 1) {
    netsimr_category_chart(as.character(f[[vars]]), bars = list(name = if (is.null(before)) y_title else "Tariff", values = y, colour = netsimr_palette[1]),
                       lines = if (is.null(before)) list() else list(list(name = "As fitted", values = before$relativity, colour = netsimr_palette[2])),
                       x_title = vars, y_title = y_title, dark = dark)
  } else {
    at <- character(0)
    for (v in vars[-(1:2)]) {
      value <- setdiff(unique(f[[v]]), f[[v]][f$base])[1]
      f <- f[f[[v]] == value, , drop = FALSE]
      at <- c(at, paste(v, "=", glm_shown_values(value)))
    }
    if (length(at)) y <- if (is.na(rates$relativity)) f$effect else f$relativity
    second <- unique(f[[vars[2]]])
    shown <- min(length(second), 8)
    second <- second[if (is.numeric(second)) unique(round(seq(1, length(second), length.out = shown))) else seq_len(shown)]
    first <- unique(f[[vars[1]]])
    lines <- lapply(seq_along(second), function(k) {
      rows <- f[[vars[2]]] == second[k]
      list(name = paste(vars[2], "=", glm_shown_values(second)[k]), values = y[rows][match(first, f[[vars[1]]][rows])],
           colour = netsimr_palette[(k - 1) %% length(netsimr_palette) + 1])
    })
    netsimr_category_chart(glm_shown_values(first), lines = lines,
                       x_title = paste(c(vars[1], at), collapse = ", "), y_title = y_title, dark = dark)
  }
}

# Writes the GLM fitting tool's report, the documentation of a model: the data and the
# choices, the fit's figures, the coefficients, the rate table with a chart per rating
# factor, and the validation (deviance, Gini, lift chart and Lorenz curve) on the rows held
# out, or on the training rows without them.
#
# `r` is a list of what the tool shows: source and rows (of the data), spec (the model's
# choices), model, rates (glm_rate_table(), or an error), table_error (glm_table_error(), if any), training and test (the deviance,
# Gini and rows of each set; test NULL without rows held out), lift (glm_lift_table() of
# the set charted), lorenz (glm_gini_curve()), used (the label of that set), y_title and
# bar_name (the lift chart's titles), response, tests (glm_term_tests()) and combined, the product of the
# rates with another model's (glm_combined_rates()), if any.
#
# (a tariff or its measures may be the error that says why the refinements cannot be applied)
write_glm_report <- function(file, r, generated = Sys.time(), sign_off = NULL) {
  model <- r$model
  spec <- r$spec
  fmt <- function(x, digits = 4) if (length(x) == 1 && is.finite(x)) netsimr_fmt(x, digits) else netsimr_dash
  aic <- stats::AIC(model)
  explained <- if (model$null.deviance > 0) 1 - model$deviance / model$null.deviance else NA_real_
  formula_text <- paste(deparse(stats::formula(model), width.cutoff = 500), collapse = " ")
  test <- r$test
  training <- r$training
  count <- function(n) format(n, big.mark = ",", scientific = FALSE)
  # (a row held out with a value missing has no prediction, and no part in the figures)
  held_out <- if (!is.null(test)) paste0(count(or_default(test$held, test$rows)), " rows")
  complete <- if (isTRUE(test$held > test$rows)) paste0(", ", count(test$rows), " of them with every value")

  key <- list(id = "key-results", title = "Key results", content = tagList(
    tags$p(class = "section-intro", paste0(formula_text, ", ", if (identical(spec$family, "tweedie")) {
      paste0("Tweedie family (power ", format(glm_tweedie_power(spec$power)), ")")
    } else paste(spec$family, "family"), " with the ", spec$link, " link.", if (!is.null(r$outcome)) paste0(" It predicts ", r$outcome, "."))),
    netsimr_report_tiles(c(
      list(Observations = list(value = format(stats::nobs(model), big.mark = ",", scientific = FALSE),
                               note = if (!is.null(test)) paste0(held_out, " held out for testing", complete)),
           Parameters = format(sum(!is.na(stats::coef(model)))),
           AIC = list(value = fmt(aic, 7), note = if (!is.finite(aic)) paste0("None: ", glm_no_aic_reason(model))),
           `Deviance explained` = if (is.finite(explained)) paste0(netsimr_fmt(100 * explained, 3), "%") else netsimr_dash),
      list(`Gini` = list(value = if (!is.null(test)) fmt(test$gini, 3) else fmt(training$gini, 3),
                         note = if (!is.null(test)) paste("Test rows; training", fmt(training$gini, 3)) else "Training rows"),
           `Deviance per row` = list(value = if (!is.null(test)) fmt(test$deviance) else fmt(training$deviance),
                                     note = if (!is.null(test)) paste("Test rows; training", fmt(training$deviance)) else "Training rows"))
    ))
  ))

  settings <- list(id = "model", title = "Data and model", content = netsimr_report_settings(list(
    Data = list(Source = r$source, Rows = format(r$rows, big.mark = ",", scientific = FALSE),
                `Left out` = if (isTRUE(r$left_out > 0)) paste(format(r$left_out, big.mark = ",", scientific = FALSE), glm_rows_left_out),
               `Held out for testing` = if (!is.null(test)) paste0(held_out, complete, " (seed ", spec$seed, ")") else "None"),
    Model = list(Response = paste0(spec$response, if (!is.null(r$outcome)) paste0(" (predicted: ", r$outcome, ")")), Family = glm_family_label(spec), Link = spec$link,
                 Offset = if (spec$offset == "None") "None" else if (spec$offset_log) paste0("log(", spec$offset, ")") else spec$offset,
                 Weights = spec$weights, Terms = if (nzchar(spec$formula)) spec$formula else "1")
  )))

  # every term, as in the app: one that is aliased with others was not estimated and has dashes
  estimates <- stats::coef(model)
  co <- summary(model)$coefficients
  co <- co[match(names(estimates), rownames(co)), , drop = FALSE]
  rownames(co) <- NULL
  p_values <- ifelse(is.finite(co[, 4]), formatC(co[, 4], format = "g", digits = 3), netsimr_dash)
  coefficients <- netsimr_report_frame(Term = names(estimates), Estimate = netsimr_fmt(co[, 1], 5), `Std. error` = netsimr_fmt(co[, 2], 4), `p-value` = p_values)
  # the intercept's exp() is the base rate, not a relativity: a dash, as in the app
  relativity <- switch(spec$link, log = "Relativity", logit = "Odds ratio")
  if (!is.null(relativity)) coefficients[[relativity]] <- ifelse(names(estimates) == "(Intercept)", netsimr_dash, netsimr_fmt(exp(co[, 1]), 4))
  coefficient_notes <- c(
    if (!is.null(relativity)) paste0(relativity, ": exp(estimate); the intercept, which the others multiply, has none."),
    if (anyNA(estimates)) "A dash marks a term that is aliased with others and was not estimated.")
  coefficient_section <- list(id = "coefficients", title = "Coefficients", content = tagList(
    netsimr_report_table(coefficients, note = if (length(coefficient_notes)) paste(coefficient_notes, collapse = " ")),
    if (!is.null(r$tests) && nrow(r$tests$table) > 0) {
      netsimr_report_table(glm_term_test_cells(r$tests), title = "Significance of each term", note = glm_term_test_note(r$tests))
    }))

  rates_section <- if (netsimr_report_has(r$rates) && length(r$rates$factors) > 0) {
    rates <- r$rates
    label <- glm_rate_label(rates)
    factor_cards <- lapply(names(rates$factors), function(name) {
      f <- rates$factors[[name]]
      vars <- glm_factor_variables(f)
      # (the base among them, as the others are against it)
      shown <- if (nrow(f) > 30) f[sort(union(round(seq(1, nrow(f), length.out = 30)), which(f$base))), ] else f
      table <- netsimr_report_frame(Value = do.call(paste, c(lapply(vars, function(v) glm_shown_values(shown[[v]])), sep = ", ")),
                     Rows = ifelse(is.na(shown$rows), netsimr_dash, format(shown$rows, big.mark = ",", scientific = FALSE)))
      table[[label]] <- netsimr_fmt(if (is.na(rates$relativity)) shown$effect else shown$relativity, 4)
      div(class = "two-col",
          netsimr_report_table(table, title = name,
                               note = paste0("Terms: ", paste(attr(f, "terms"), collapse = ", "), ". Base: ",
                                             paste(vapply(vars, function(v) glm_shown_values(rates$base[[v]]), character(1)), collapse = ", "),
                                             if (nrow(f) > 30) paste0(". ", nrow(shown), " of its ", nrow(f), " values are shown.") else ".")),
          netsimr_report_chart(function(dark) glm_rate_chart(f, rates, dark), paste(label, "of", name), height = 4))
    })
    list(id = "rates", title = "Rate table", content = tagList(
      tags$p(class = "section-intro", paste0(
        if (identical(rates$link, "logit")) {
          paste0("Base odds ", netsimr_fmt(rates$base_odds, 5), " (a probability of ", netsimr_fmt(rates$base_rate, 4),
                 "): a policy's odds are the base odds times its odds ratio in every rating factor", glm_times_exposure(spec), ", and its probability ",
                 "is its odds over one plus its odds.")
        } else {
          paste0(if (is.na(rates$relativity)) "Base prediction " else "Base rate ", netsimr_fmt(rates$base_rate, 5),
                 if (identical(rates$relativity, "relativity")) {
                   paste0(": a policy's prediction is the base rate times its relativity in every rating factor",
                          glm_times_exposure(spec), ".")
                 } else
                   ": the effects add up on the scale of the link.")
        }, if (!is.null(r$table_error) && !r$table_error$exact) {
          paste0(" At the rows fitted, the ", r$table_error$of, " read from the tables is at most ", glm_table_error_value(r$table_error), " from the ",
                 if (is.null(r$tariff)) "model's" else "tariff's own", ", and ", glm_table_error_value(r$table_error, "average"), " on average.")
        }, if (!is.null(r$tariff)) " These are the tariff's rates: the fitted model with the refinements below. The coefficients and the validation are the fitted model's.")),
      if (!is.null(glm_rates_of_nothing(rates))) div(class = "callout callout-warning", tags$p(glm_rates_of_nothing(rates))),
      factor_cards
    ))
  }

  words <- if (!is.null(r$words)) r$words else glm_validation_words("exposure", "None")
  validation <- if (!is.null(r$lift) || !is.null(r$lorenz)) {
    list(id = "validation", title = "Validation", content = tagList(
      tags$p(class = "section-intro", paste0("On the ", r$used, if (identical(r$used, "training rows") && is.null(test))
        ": no rows were held out, so these figures flatter the model." else ".")),
      if (!is.null(r$lift)) netsimr_report_chart(function(dark) {
        netsimr_category_chart(as.character(r$lift$band),
                           bars = list(name = r$bar_name, values = r$lift$exposure, colour = "band_bar", y2 = r$bar_name),
                           lines = list(list(name = "Actual", values = r$lift$actual, colour = "empirical"),
                                        list(name = "Predicted", values = r$lift$predicted, colour = netsimr_palette[2])),
                           x_title = paste0("Band of ", words$rate, ", lowest to highest"), y_title = r$y_title, dark = dark)
      }, "Lift chart", title = "Lift chart",
      note = paste0("The rows sorted by their ", words$rate, ", in bands of ", words$same,
                    ": the actual line should rise steeply and the predicted line follow it.")),
      if (!is.null(r$lorenz)) netsimr_report_chart(function(dark) {
        curve <- glm_thin_curve(r$lorenz)
        netsimr_line_chart(list(list(x = curve$x, y = curve$y, name = paste0("Model (Gini ", netsimr_fmt(curve$gini, 3), ")"),
                                 colour = netsimr_palette[2]),
                            list(x = c(0, 1), y = c(0, 1), name = "No better than chance", colour = "muted", lwd = 1.4)),
                       x_title = paste0("Share of ", words$amount, ", lowest ", words$rate, " first"), y_title = paste("Share of", r$response),
                       dark = dark, ylim = c(0, 1), x_percent = TRUE, y_percent = TRUE)
      }, "Lorenz curve", title = "Lorenz curve")
    ))
  }

  guide <- list(id = "how-to-read", title = "How to read this report", content = div(class = "callout", tags$ul(
    tags$li("The deviance per row measures how far the predictions are from the actual values: on rows held out it shows how the model does on data it has not seen."),
    tags$li("The Gini coefficient measures how well the predictions rank the rows, from 0 (no better than chance) up."),
    if (!is.null(r$impact)) tags$li("The rate impact compares each policy's premium now with the one proposed: the changes, and the premium at stake, not whether customers stay."),
    if (netsimr_report_has(r$rates)) tags$li(switch(
      if (identical(r$rates$link, "logit")) "logit" else if (identical(r$rates$relativity, "relativity")) "log" else "other",
      log = "The rate table gives every prediction as a base rate times a relativity for each rating factor, so a rating engine can price with it.",
      logit = "The rate table gives every policy's odds as the base odds times an odds ratio for each rating factor, so a rating engine can price with it.",
      other = "The rate table gives each rating factor's effect on the scale of the link: a policy's effects add up, and the inverse of the link turns their sum into its prediction."
    ))
  )))

  netsimr_write_report(file, "GLM Report", "NetGLM by NetSimR",
                       list(key, glm_card_section(r$card), settings, coefficient_section, rates_section, glm_refine_section(r$tariff, r$tariff_measures),
                            glm_combined_section(r$combined), validation,
                            glm_impact_section(r$impact), guide),
                       accent = c(glow = "rgba(45, 212, 191, 0.30)", dark = "#042f2e", middle = "#115e59", bright = "#0d9488",
                                  eyebrow = "#99f6e4"),
                       generated = generated, sign_off = sign_off)
}
