##############
#A frequency and a severity model in one rate table
##############

# The effect of a rating factor of a rate table for each row of x, whose numbers are numbers even where the
# table is in bands: a level's own, that of the band a number is in, and between two values of a number the
# straight line. NA for a level or a number the table has no rate for.
glm_effect_at <- function(rates, name, x) {
  f <- rates$factors[[name]]
  vars <- glm_factor_variables(f)
  if (length(vars) == 1) return(refined_effect(f, vars, x[[vars]], rates$bands[[vars]], vars %in% rates$codes))
  curve <- vars[vapply(vars, function(v) is.numeric(f[[v]]) && is.null(rates$bands[[v]]) && !v %in% rates$codes, logical(1))]
  text <- function(d, v) {
    if (is.null(rates$bands[[v]]) || !is.numeric(d[[v]])) glm_level_text(d[[v]]) else glm_band_text(rates$bands[[v]], d[[v]])
  }
  # (between two values of a second number too, the straight line between the effects at them)
  if (length(curve) > 1) {
    second <- curve[2]
    values <- sort(unique(f[[second]]))
    lower <- pmax(findInterval(x[[second]], values), 1)
    upper <- pmin(lower + 1, length(values))
    share <- ifelse(upper == lower, 0, pmax((x[[second]] - values[lower]) / (values[upper] - values[lower]), 0))
    end <- function(i) {
      at <- rates
      # (each effect at a value of the table, which the number then has as a level)
      at$codes <- c(at$codes, second)
      x[[second]] <- values[i]
      glm_effect_at(at, name, x)
    }
    return(ifelse(share == 0, end(lower), (1 - share) * end(lower) + share * end(upper)))
  }
  key <- function(d) do.call(paste, c(lapply(setdiff(vars, curve), function(v) text(d, v)), sep = "\r"))
  if (!length(curve)) return(f$effect[match(key(x), key(f))])
  out <- rep(NA_real_, nrow(x))
  own <- split(seq_len(nrow(f)), key(f))
  asked <- split(seq_len(nrow(x)), key(x))
  for (k in intersect(names(asked), names(own))) {
    rows <- own[[k]]
    at <- x[[curve]][asked[[k]]]
    out[asked[[k]]] <- if (length(rows) == 1) f$effect[rows] else stats::approx(f[[curve]][rows], f$effect[rows], xout = at, rule = 2)$y
  }
  out
}

# The values that a variable of one or both of two rate tables is shown at in their product, and how: its
# `bands`, when no table has a curve of it, or whether it is a `code`. `values` are the values of each table's
# rows of a factor that has it, numbers where they are in bands.
glm_combined_values <- function(v, tables, values) {
  in_table <- vapply(tables, function(t) v %in% names(t$base), logical(1))
  tables <- tables[in_table]
  bands <- lapply(tables, function(t) t$bands[[v]])
  banded <- !vapply(bands, is.null, logical(1))
  all_values <- unlist(if (all(vapply(values, is.numeric, logical(1)))) values else lapply(values, glm_level_text))
  if (all(banded)) {
    if (length(bands) == 1) return(list(values = unname(bands[[1]]$typical), bands = bands[[1]]))
    if (bands[[1]]$right != bands[[2]]$right) {
      stop("the bands of '", v, "' take their upper limit in one model and their lower one in the other: write both cut() alike", call. = FALSE)
    }
    # the bands between the breaks of both, each at a value of the data or its middle
    breaks <- sort(unique(c(bands[[1]]$breaks, bands[[2]]$breaks)))
    end <- if (bands[[1]]$right) breaks[1] else breaks[length(breaks)]
    lowest <- any(vapply(bands, function(b) b$lowest && end %in% b$breaks, logical(1)))
    merged <- list(breaks = breaks, right = bands[[1]]$right, lowest = lowest)
    texts <- glm_bands_text(breaks, merged$right, merged$lowest, "")
    from <- breaks[-length(breaks)]
    to <- breaks[-1]
    middle <- ifelse(is.finite(from) & is.finite(to), (from + to) / 2, ifelse(is.finite(from), from + 1, to - 1))
    known <- unlist(lapply(bands, function(b) unname(b$typical)))
    at <- match(texts, glm_band_text(merged, known))
    merged$typical <- stats::setNames(ifelse(is.na(at), middle, known[at]), texts)
    return(list(values = unname(merged$typical), bands = merged))
  }
  code <- any(vapply(tables, function(t) v %in% t$codes, logical(1)))
  if (is.numeric(all_values) && !code) {
    # the ends of a band, where the curve of the other table jumps: its last value and the next one
    whole <- all(all_values == round(all_values))
    step <- if (whole) 1 else signif(diff(range(all_values)) / 1e4, 1)
    jumps <- unlist(lapply(bands[banded], function(b) {
      inner <- b$breaks[is.finite(b$breaks)]
      if (b$right) c(inner, inner + step) else c(inner - step, inner)
    }))
    if (length(jumps)) jumps <- jumps[jumps >= min(all_values) & jumps <= max(all_values)]
    return(list(values = sort(unique(c(all_values, jumps)))))
  }
  if (is.numeric(all_values)) return(list(values = sort(unique(all_values)), code = TRUE))
  if (all(vapply(values, is.logical, logical(1)))) return(list(values = unique(unlist(values))))
  list(values = unique(all_values))
}

# The product of two rate tables with the log link, such as those of the claim frequency and of the average
# claim: a rate table in the form of glm_rate_table(), whose base rate and relativities are the products of
# theirs. The base values are the first table's (the second's relativities are put on them), and each
# factor has the relativities of the two as the data frame `parts`, an attribute. `missing` has the levels
# that one of the models has no rate for, which the product leaves out. `labels` name the two.
glm_combined_rates <- function(first, second, labels = c("first", "second")) {
  tables <- list(first, second)
  for (k in 1:2) if (!identical(tables[[k]]$link, "log")) {
    stop("rates multiply with the log link only, and the model of ", labels[k], " has the ", tables[[k]]$link, " link", call. = FALSE)
  }
  names_all <- union(names(first$factors), names(second$factors))
  if (!length(names_all)) stop("neither model has a rating factor", call. = FALSE)
  vars_of <- lapply(stats::setNames(nm = names_all), function(name) glm_factor_variables(or_default(first$factors[[name]], second$factors[[name]])))
  numbers_of <- function(t, name, v) {
    x <- t$factors[[name]][[v]]
    b <- t$bands[[v]]
    if (is.null(x) || is.null(b)) x else unname(b$typical[as.character(x)])
  }
  shown <- lapply(vars_of, function(vars) NULL)
  for (name in names_all[order(lengths(vars_of))]) {
    shown[[name]] <- lapply(stats::setNames(nm = vars_of[[name]]), function(v) {
      # (an interaction has every value of a code, as nothing is read between two of them)
      if (length(vars_of[[name]]) > 1 && isTRUE(shown[[v]][[v]]$code)) return(shown[[v]][[v]])
      glm_combined_values(v, tables, Filter(Negate(is.null), lapply(tables, numbers_of, name = name, v = v)))
    })
  }
  variables <- unique(unlist(vars_of))
  # the log of each table's rate, less its constant, at each row of x
  log_rate <- function(t, x) {
    total <- rep(0, nrow(x))
    for (name in names(t$factors)) total <- total + glm_effect_at(t, name, x)
    total
  }
  base_of <- function(t, v) if (is.null(t$bands[[v]])) t$base[[v]] else t$bands[[v]]$base
  # the base value of each variable: the first table's, where the second has a rate for it too
  base <- lapply(stats::setNames(nm = variables), function(v) {
    values <- shown[[v]][[v]]$values
    if (is.factor(values)) values <- as.character(values)
    asked <- Filter(Negate(is.null), lapply(tables, base_of, v = v))
    asked <- unlist(lapply(asked, function(b) if (is.numeric(values)) suppressWarnings(as.numeric(as.character(b))) else glm_level_text(b)))
    at <- c(asked, if (is.numeric(values)) values else as.character(values))
    known <- Reduce(`&`, lapply(tables, function(t) if (is.null(t$factors[[v]])) TRUE else is.finite(glm_effect_at(t, v, stats::setNames(data.frame(at, stringsAsFactors = FALSE), v)))))
    if (!any(known)) stop("the two models have no value of '", v, "' in common", call. = FALSE)
    found <- at[known][1]
    if (is.logical(values)) as.logical(found) else found
  })
  for (v in variables) {
    b <- shown[[v]][[v]]$bands
    if (!is.null(b)) base[[v]] <- unname(b$typical[[glm_band_text(b, base[[v]])]])
  }
  at_base <- function(grid) {
    rows <- as.data.frame(lapply(base, rep, length.out = nrow(grid)), optional = TRUE, stringsAsFactors = FALSE)
    names(rows) <- variables
    rows[names(grid)] <- grid
    rows
  }
  start <- vapply(tables, function(t) log_rate(t, at_base(data.frame(row.names = 1))), numeric(1))
  # (as in glm_rate_table(): the change from the base, less the effects of the smaller factors within it)
  anchored <- function(t, k, vars, grid) {
    change <- log_rate(t, at_base(grid[vars])) - start[k]
    for (size in seq_len(length(vars) - 1)) for (inner in utils::combn(vars, size, simplify = FALSE)) change <- change - anchored(t, k, inner, grid)
    change
  }
  missing <- list()
  factors <- lapply(stats::setNames(nm = names_all), function(name) {
    vars <- vars_of[[name]]
    values <- lapply(stats::setNames(nm = vars), function(v) {
      x <- shown[[name]][[v]]$values
      if (is.factor(x)) x <- as.character(x)
      if (base[[v]] %in% x) x else if (is.numeric(x)) sort(c(x, base[[v]])) else c(x, base[[v]])
    })
    grid <- expand.grid(values, KEEP.OUT.ATTRS = FALSE, stringsAsFactors = FALSE)
    effects <- lapply(1:2, function(k) {
      e <- anchored(tables[[k]], k, vars, grid)
      e[abs(e) < 1e-12] <- 0
      e
    })
    out <- grid
    out$base <- Reduce(`&`, lapply(vars, function(v) grid[[v]] == base[[v]]))
    for (v in vars) if (!is.null(shown[[name]][[v]]$bands)) out[[v]] <- glm_band_text(shown[[name]][[v]]$bands, grid[[v]])
    for (k in 1:2) if (length(vars) == 1 && any(gone <- !is.finite(effects[[k]]))) {
      missing[[length(missing) + 1]] <<- data.frame(rating_factor = name, level = glm_level_text(out[[vars]][gone]), model = labels[k], stringsAsFactors = FALSE)
    }
    effect <- effects[[1]] + effects[[2]]
    key <- function(d) do.call(paste, c(lapply(vars, function(v) glm_level_text(d[[v]])), sep = "\r"))
    counted <- or_default(first$factors[[name]], second$factors[[name]])
    out <- data.frame(out[vars], effect = effect, relativity = exp(effect), base = out$base, rows = counted$rows[match(key(out), key(counted))],
                      check.names = FALSE, stringsAsFactors = FALSE)
    kept <- is.finite(effect)
    result <- out[kept, , drop = FALSE]
    rownames(result) <- NULL
    attr(result, "terms") <- unique(unlist(lapply(tables, function(t) attr(t$factors[[name]], "terms"))))
    attr(result, "exact") <- all(vapply(tables, function(t) is.null(t$factors[[name]]) || isTRUE(attr(t$factors[[name]], "exact")), logical(1)))
    attr(result, "parts") <- data.frame(first = exp(effects[[1]][kept]), second = exp(effects[[2]][kept]))
    result
  })
  bands <- Filter(Negate(is.null), lapply(stats::setNames(nm = variables), function(v) {
    b <- shown[[v]][[v]]$bands
    if (is.null(b)) return(NULL)
    b$typical <- b$typical[names(b$typical) %in% factors[[v]][[v]]]
    b$base <- base[[v]]
    b
  }))
  shown_base <- base
  for (v in names(bands)) shown_base[[v]] <- glm_band_text(bands[[v]], base[[v]])
  constants <- c(first$constant, second$constant) + start
  list(factors = factors, base = shown_base, bands = bands,
       codes = variables[vapply(variables, function(v) isTRUE(shown[[v]][[v]]$code), logical(1))],
       constant = sum(constants), base_rate = exp(sum(constants)), link = "log", relativity = "relativity",
       offset = c(first$offset, second$offset), exact = isTRUE(first$exact) && isTRUE(second$exact),
       labels = labels, base_rates = exp(constants), missing = do.call(rbind, missing))
}

# What the product of two models is of, in the form of a model's choices: for its JSON, its workbook and
# the words on its exposure. Only one of the two can have an offset, which the product would take twice.
# `zeros`: whether the response of each is 0 in some rows, as a number of claims is and an average claim is not.
glm_combined_spec <- function(first, second, zeros = c(FALSE, FALSE)) {
  if (identical(first$response, second$response)) {
    stop("both models predict ", first$response, ": one must be of the number of claims and the other of their average cost. Remove the kept table to start again", call. = FALSE)
  }
  if (all(zeros)) {
    stop(first$response, " and ", second$response, " are both 0 in some rows, as the number and the cost of all claims are: the second must be the average claim, ",
         "of the policies with claims, or the claims count twice", call. = FALSE)
  }
  has_offset <- function(spec) !is.null(glm_offset_words(spec)) || length(glm_typed_offsets(spec$formula)) > 0
  if (has_offset(first) && has_offset(second)) {
    stop("both models have an offset, and their product would take the exposure twice: fit the average claim without one", call. = FALSE)
  }
  exposed <- if (is.null(glm_offset_words(first))) second else first
  terms_of <- function(spec) if (nzchar(spec$formula)) spec$formula else "1"
  list(response = paste(first$response, "x", second$response), family = paste(first$family, "x", second$family), link = "log",
       formula = paste(terms_of(first), "|", terms_of(second)), offset = exposed$offset, offset_log = exposed$offset_log,
       weights = paste(unique(c(first$weights, second$weights)), collapse = " | "))
}

# The product as one data frame, with the relativity of each model beside it
glm_combined_long <- function(rates) {
  out <- glm_rate_table_long(rates)
  parts <- rbind(as.data.frame(as.list(stats::setNames(rates$base_rates, c("first", "second")))), do.call(rbind, lapply(rates$factors, attr, "parts")))
  names(parts) <- make.unique(c(names(out), rates$labels))[ncol(out) + 1:2]
  cbind(out, parts, row.names = NULL)
}

# The table of one factor of the product, as the page and the report show it
glm_combined_cells <- function(rates, name, most = Inf) {
  f <- rates$factors[[name]]
  parts <- attr(f, "parts")
  rows <- seq_len(nrow(f))
  if (nrow(f) > most) rows <- sort(union(round(seq(1, nrow(f), length.out = most)), which(f$base)))
  vars <- glm_factor_variables(f)
  out <- lapply(vars, function(v) glm_shown_values(f[[v]])[rows])
  out <- c(out, list(netsimr_fmt(parts$first[rows], 4), netsimr_fmt(parts$second[rows], 4), netsimr_fmt(f$relativity[rows], 4)))
  out <- as.data.frame(out, stringsAsFactors = FALSE)
  names(out) <- c(vars, rates$labels, "Together")
  attr(out, "base") <- match(TRUE, f$base[rows])
  out
}

# What the page and the report say of the levels left out, NULL without any
glm_combined_missing <- function(rates) {
  m <- rates$missing
  if (is.null(m)) return(NULL)
  each <- vapply(split(m, paste(m$rating_factor, m$model, sep = "\r")), function(d) {
    paste0(d$rating_factor[1], " = ", paste(utils::head(d$level, 5), collapse = ", "), if (nrow(d) > 5) paste(" and", nrow(d) - 5, "more"), " (", d$model[1], ")")
  }, character(1))
  paste0("Left out, as one model has no rate for them: ", paste(each, collapse = "; "), ". Group them with others in that model.")
}

# The card of the Rates tab for the product of two models
glm_combined_card <- function() {
  bslib::card(
    netsimr_card_header("xmark", "Frequency \u00d7 severity", "One rate table of the claims cost from two models, each fitted on its own."),
    bslib::card_body(
      div(class = "d-flex flex-wrap gap-2 align-items-center",
          actionButton("combine_keep", "Keep this rate table", icon = icon("thumbtack"), class = "btn-outline-dft"),
          uiOutput("combine_kept", inline = TRUE)),
      netsimr_help("Fit the claim frequency, refine it if you wish, and keep its rate table here. Then fit the average claim, on the same data or another file: ",
                   "the two multiply into one table. Both models need the log link, and only one an exposure. A kept table is not in the settings file."),
      uiOutput("combine_result")
    )
  )
}

# The product of the kept rate table and the shown one: its outputs and observers. `tool` holds what the
# earlier tabs define; it returns what it defines, for the tabs after it.
glm_server_combined <- function(input, output, session, tool) {
  kept <- reactiveVal(NULL)
  has_zeros <- function(result) {
    y <- result$data[[result$spec$response]]
    is.numeric(y) && any(y == 0, na.rm = TRUE)
  }
  observeEvent(input$combine_keep, {
    rates <- tryCatch(tool$rate_table(), error = function(e) e)
    if (inherits(rates, "error")) {
      # (a model whose table cannot be made, or is of data imported before, has its own reason)
      why <- if (is.null(tryCatch(tool$fit_result()$model, error = function(e) NULL))) "" else conditionMessage(rates)
      showNotification(if (nzchar(why)) why else "Fit a model on the Model tab first, then keep its rate table.", type = "warning", duration = 6)
      return(invisible(NULL))
    }
    if (!identical(rates$link, "log")) {
      showNotification(paste0("Rates multiply with the log link only, and this model has the ", rates$link, " link."), type = "warning", duration = 8)
      return(invisible(NULL))
    }
    result <- tool$fit_result()
    refined <- !is.null(tool$tariff())
    list_kept <- if (refined) input$refinements
    kept(list(rates = rates, spec = result$spec, import = result$import, refined = refined, refinements = list_kept, zeros = has_zeros(result)))
    # (the list is this model's: left in its box it would change the next model's rates as well)
    if (refined) updateTextAreaInput(session, "refinements", value = "")
    showNotification(paste0("Kept the rate table of ", result$spec$response, if (refined) " with its refinements, whose list is now empty for the other model",
                            ". Now fit the other model."), type = "message", duration = 8)
  })
  output$combine_kept <- renderUI({
    k <- kept()
    if (is.null(k)) return(tags$span(class = "sim-muted", "None kept yet."))
    tagList(tags$span(class = "sim-muted", paste0("Kept: ", k$spec$response, " (", glm_family_label(k$spec), "), of '", k$import$source, "'", if (k$refined) ", as refined", ".")),
            if (k$refined) tags$details(class = "sim-muted", tags$summary("Its refinements"), tags$pre(k$refinements)),
            actionButton("combine_remove", "Remove it", icon = icon("xmark"), class = "btn-sm btn-outline-dft"))
  })
  observeEvent(input$combine_remove, kept(NULL))

  # the product, NULL without a kept table or before another model is fitted
  combined <- reactive({
    k <- kept()
    if (is.null(k)) return(NULL)
    result <- tool$fit_result()
    rates <- tool$rate_table()
    if (identical(k$spec, result$spec) && identical(k$import$id, result$import$id)) return(NULL)
    labels <- make.unique(c(k$spec$response, result$spec$response), sep = " ")
    netsimr_checked({
      spec <- glm_combined_spec(k$spec, result$spec, c(k$zeros, has_zeros(result)))
      c(glm_combined_rates(k$rates, rates, labels), list(spec = spec, kept_source = k$import$source))
    }, "The two rate tables do not multiply: ", ".")
  })
  output$combine_result <- renderUI({
    if (is.null(kept())) return(NULL)
    rates <- combined()
    if (is.null(rates)) return(netsimr_help("Fit the other model on the Model tab to multiply it by the one kept."))
    choices <- names(rates$factors)
    chosen <- isolate(input$combine_factor)
    tagList(
      div(
        class = "dft-stats",
        netsimr_stat_tile("Base rate", netsimr_fmt(rates$base_rate, 5), icon_name = "tag", accent = TRUE,
                          note = paste0(netsimr_fmt(rates$base_rates[1], 4), " \u00d7 ", netsimr_fmt(rates$base_rates[2], 5), glm_times_exposure(rates$spec))),
        netsimr_stat_tile("Rating factors", length(choices), icon_name = "table-list", note = "Of either model")
      ),
      if (!is.null(glm_combined_missing(rates))) netsimr_help(glm_combined_missing(rates)),
      if (!is.null(glm_rates_of_nothing(rates))) netsimr_help(glm_rates_of_nothing(rates)),
      selectInput("combine_factor", "Rating factor", choices = choices, selected = if (isTRUE(chosen %in% choices)) chosen else choices[1]),
      uiOutput("combine_table"),
      div(class = "d-flex flex-wrap gap-2 mt-2",
          downloadButton("download_combined", "Combined rates (CSV)", class = "btn-outline-dft"),
          downloadButton("download_combined_json", "Combined rates (JSON)", class = "btn-outline-dft"),
          netsimr_excel_button("download_combined_workbook", "Pricing workbook (Excel)", class = "btn-outline-dft"))
    )
  })
  output$combine_table <- renderUI({
    rates <- req(combined())
    name <- req(input$combine_factor)
    req(name %in% names(rates$factors))
    cells <- glm_combined_cells(rates, name)
    base <- attr(cells, "base")
    f <- rates$factors[[name]]
    curved <- any(vapply(f[setdiff(glm_factor_variables(f), rates$codes)], is.numeric, logical(1)))
    netsimr_html_table(names(cells), lapply(seq_len(nrow(cells)), function(i) as.list(cells[i, ])), best = base, best_label = "Base", class = "dft-table-scroll",
                       note = paste0("A policy's claims cost is the base rate times the relativity of every factor", glm_times_exposure(rates$spec),
                                     ". The base values are those of ", rates$labels[1], ".",
                                     if (curved) " At a value outside a model's own data, its relativity is that of the nearest value in them."))
  })

  downloadable <- function() {
    rates <- combined()
    validate(need(!is.null(rates), "Keep the rate table of one model and fit the other first."))
    rates
  }
  output$download_combined <- downloadHandler(
    filename = function() "glm_combined_rates.csv",
    content = function(file) netsimr_write_csv(glm_combined_long(downloadable()), file)
  )
  output$download_combined_json <- downloadHandler(
    filename = function() "glm_combined_rates.json",
    content = function(file) {
      rates <- downloadable()
      writeLines(glm_rate_json(rates, rates$spec), file, useBytes = TRUE)
    }
  )
  output$download_combined_workbook <- downloadHandler(
    filename = function() "glm_combined_workbook.xlsx",
    content = function(file) {
      rates <- downloadable()
      netsimr_write_excel(c(netsimr_checked(glm_pricing_workbook(rates, rates$spec), "No workbook: ", "."), list(`Rate table` = glm_combined_long(rates))), file)
    }
  )

  list(kept_rates = kept, combined = combined)
}

# The section of the report on the product, NULL without one
glm_combined_section <- function(rates) {
  if (is.null(rates)) return(NULL)
  list(id = "combined", title = "Frequency and severity together", content = tagList(
    tags$p(class = "section-intro", paste0(
      "The rate table of ", rates$labels[1], ", kept", if (!is.null(rates$kept_source)) paste0(" from a model of '", rates$kept_source, "'"), ", times that of ", rates$labels[2], ", the model of this report. Base rate ", netsimr_fmt(rates$base_rate, 5), " (",
      netsimr_fmt(rates$base_rates[1], 4), " \u00d7 ", netsimr_fmt(rates$base_rates[2], 5), "): a policy's claims cost is the base rate times its relativity in every rating factor",
      glm_times_exposure(rates$spec), ". ", glm_combined_missing(rates))),
    if (!is.null(glm_rates_of_nothing(rates))) div(class = "callout callout-warning", tags$p(glm_rates_of_nothing(rates))),
    lapply(names(rates$factors), function(name) {
      cells <- glm_combined_cells(rates, name, 30)
      shown <- nrow(cells)
      netsimr_report_table(cells, title = name, text_cols = seq_along(glm_factor_variables(rates$factors[[name]])),
                           note = if (shown < nrow(rates$factors[[name]])) paste0(shown, " of its ", nrow(rates$factors[[name]]), " values are shown."))
    })
  ))
}
