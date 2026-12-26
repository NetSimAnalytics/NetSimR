##############
#Rate impact tab of the GLM fitting tool
##############

# The tab compares the premiums the in-force policies pay now with those of the fitted model, or
# with those of a column of their file, by rate_impact() (R/rate_impact.R).

# The columns of the in-force file that the tab's selects choose.
glm_impact_columns <- c("impact_current", "impact_proposed", "impact_exposure", "impact_segment")

# The column of a file of policies that looks like the premium paid now, or with `proposed` the
# premium proposed; "" when none does.
glm_impact_guess <- function(df, proposed = FALSE) {
  numbers <- names(df)[vapply(df, is.numeric, logical(1))]
  text <- tolower(numbers)
  premium <- grepl("premium|price|tariff", text)
  new <- grepl("propos|renewal|new|technical|target|predict", text)
  now <- grepl("current|expiring|inforce|in_force|in.force|existing|charged|old", text)
  found <- if (proposed) c(numbers[premium & new & !now], numbers[new & !now]) else {
    c(numbers[premium & now], numbers[premium & !new], numbers[now & !new])
  }
  if (length(found)) found[[1]] else ""
}

# The columns of a file of policies that can be a segment: not one with a value of its own for
# most policies (a policy number), nor text of very many values. The model's come first.
glm_impact_segments <- function(df, model_columns = character(0), exclude = character(0)) {
  columns <- setdiff(netsimr_grouping_columns(df), exclude)
  c(intersect(model_columns, columns), setdiff(columns, model_columns))
}

# The example: the motor policies with the premiums of a simulated tariff, simpler than a model
# (two ages, the vehicle and its value) and with nothing for the region.
glm_impact_example <- function() {
  d <- NetSimR::motor_policies
  d <- d[setdiff(names(d), c("claim_count", "claim_cost"))]
  vehicles <- sort(unique(d$vehicle))
  d$current_premium <- round(d$exposure * (180 + 0.012 * d$vehicle_value) * ifelse(d$age < 25, 1.5, 1) *
                               (1 + 0.1 * (match(d$vehicle, vehicles) - 1)), 2)
  d
}

# The size of change policies are counted above, as text: "10%", "7.5%".
glm_impact_size <- function(threshold) netsimr_percent(threshold, if (abs(100 * threshold - round(100 * threshold)) < 1e-9) 0 else 1)

# The distribution of the changes as a chart, without the empty bands at either end.
glm_impact_chart <- function(impact, dark = FALSE) {
  d <- impact$distribution
  d <- d[seq(min(which(d$policies > 0)), max(which(d$policies > 0))), , drop = FALSE]
  netsimr_category_chart(d$band, bars = list(name = "Policies", values = d$share, colour = netsimr_palette[1]),
                         x_title = "Change of the premium", y_title = "Share of policies", dark = dark, y_percent = TRUE)
}

# The change of the total premium at each level of a segment, a rate_impact_segment() table.
glm_impact_segment_chart <- function(table, dark = FALSE) {
  netsimr_category_chart(table$level, bars = list(name = "Change of the total premium", values = table$change, colour = netsimr_palette[1]),
                         x_title = table$segment[1], y_title = "Change of the total premium", dark = dark, y_percent = TRUE)
}

# The cells of a segment's table, as text: a data frame for the page and the report.
glm_impact_segment_cells <- function(table, threshold) {
  size <- glm_impact_size(threshold)
  out <- data.frame(level = table$level, policies = format(table$policies, big.mark = ",", scientific = FALSE, trim = TRUE),
                    current = netsimr_amount(table$current), proposed = netsimr_amount(table$proposed),
                    change = netsimr_signed_percent(table$change), median = netsimr_signed_percent(table$median),
                    above = netsimr_percent(table$share_above), below = netsimr_percent(table$share_below), stringsAsFactors = FALSE)
  names(out) <- c(table$segment[1], "Policies", "Current premium", "Proposed premium", "Change", "Median policy",
                  paste("Up over", size), paste("Down over", size))
  out
}

# The policies with their comparison: the columns of the in-force file, then the premiums, the
# change and whether the cap or floor holds it, named so that no column of the file is lost.
glm_impact_export <- function(data, impact) {
  p <- impact$policies
  added <- data.frame(premium_now = p$current, premium_uncapped = p$uncapped, premium_proposed = p$proposed,
                      premium_change = p$change, held_by = p$held, stringsAsFactors = FALSE)
  netsimr_add_columns(data, added)
}

# The headline figures, shared by the page and the report: a list of labels, values and notes.
glm_impact_figures <- function(impact) {
  t <- impact$total
  size <- glm_impact_size(impact$threshold)
  held <- !is.null(impact$cap) || !is.null(impact$floor)
  list(
    list(label = "Total premium", value = netsimr_signed_percent(t$change), icon = "scale-balanced",
         note = paste("From", netsimr_amount(t$current), "to", netsimr_amount(t$proposed))),
    list(label = "Median change", value = netsimr_signed_percent(t$median), icon = "arrows-left-right",
         note = paste("90% of policies from", netsimr_signed_percent(t$p5), "to", netsimr_signed_percent(t$p95))),
    list(label = paste("Up over", size), value = netsimr_percent(t$share_above), icon = "arrow-trend-up",
         note = paste0("Of policies; down by more than that: ", netsimr_percent(t$share_below))),
    list(label = "At the cap or floor", value = if (held) netsimr_percent(t$share_capped + t$share_floored) else netsimr_dash, icon = "hand",
         note = if (!held) "No cap or floor is set" else if (impact$rebalance) "The other policies make up for them" else {
           paste("Without them the total premium changes by", netsimr_signed_percent(t$uncapped_change))
         }),
    list(label = "Policies", value = netsimr_count(t$policies), icon = "users",
         note = if (impact$left_out > 0) paste(netsimr_count(impact$left_out), "left out, without a current or a proposed premium") else "All of the file's")
  )
}

# The rate impact tab: `tool` holds what the earlier tabs define; the tab returns what it
# defines, for the tabs after it.
glm_server_impact <- function(input, output, session, tool) {
  fit_result <- tool$fit_result
  fitted_model <- tool$fitted_model
  model_outdated <- tool$model_outdated

  # the in-force policies: their data, name and fingerprint
  inforce <- reactiveVal(NULL)
  # the columns chosen for them by the tab or a settings file, until the browser reports its own
  picked <- reactiveVal(list())
  # the exposure a model of these weights and offset is likely to need, when the select was last set for it
  likely_for <- reactiveVal(NULL)

  # the model shown, or NULL before one is fitted (fit_result() stops until then)
  shown_model <- function() tryCatch(fitted_model(), error = function(e) NULL)
  shown_spec <- function() tryCatch(fit_result()$spec, error = function(e) NULL)
  # the columns of the model's rating factors (not its offset's)
  model_columns <- function() {
    model <- shown_model()
    if (is.null(model)) return(character(0))
    as.character(unique(unlist(lapply(attr(stats::terms(model), "term.labels"), function(x) all.vars(str2lang(x))))))
  }

  # the column a select has: the browser's when the file has it, else the one picked
  column <- function(id) {
    df <- inforce()$data
    chosen <- input[[id]]
    wanted <- picked()[[id]]
    if (!is.null(wanted)) return(wanted)
    if (is.null(df)) return("")
    if (!is.null(chosen) && chosen %in% c("None", names(df))) chosen else ""
  }
  # once the browser reports a choice, the tab's own or the user's, it is the one to take
  lapply(glm_impact_columns, function(id) {
    observeEvent(input[[id]], {
      if (!is.null(inforce())) picked(utils::modifyList(picked(), stats::setNames(list(NULL), id)))
    }, ignoreInit = TRUE)
  })

  # predictions per unit of the model's weights (its exposure) are multiplied by them. Weights that are 0 for
  # some policies are not their exposure, such as the claim counts that weigh a model of the average claim
  likely_exposure <- function() {
    spec <- shown_spec()
    df <- inforce()$data
    if (!is.null(spec) && identical(spec$offset, "None") && spec$weights %in% names(df) && is.numeric(df[[spec$weights]]) &&
        !any(df[[spec$weights]] <= 0, na.rm = TRUE)) spec$weights else "None"
  }

  # selects the columns of the file in use: those wanted (a settings file's), else those the
  # selects have, else the likely ones
  choose_columns <- function(wanted = list()) {
    df <- inforce()$data
    if (is.null(df)) {
      picked(utils::modifyList(picked(), wanted))
      return(invisible(NULL))
    }
    numbers <- names(df)[vapply(df, is.numeric, logical(1))]
    current <- glm_impact_guess(df)
    proposed <- glm_impact_guess(df, proposed = TRUE)
    exposure <- likely_exposure()
    # (a settings file's exposure is of the model it is about to be fitted with)
    likely_for(if (is.null(wanted$impact_exposure)) exposure)
    segments <- glm_impact_segments(df, model_columns(), c(current, proposed))
    choices <- list(impact_current = numbers, impact_proposed = numbers, impact_exposure = c("None", numbers), impact_segment = segments)
    likely <- list(impact_current = current, impact_proposed = proposed, impact_exposure = exposure,
                   impact_segment = if (length(segments)) segments[[1]] else "")
    chosen <- lapply(stats::setNames(names(choices), names(choices)), function(id) {
      for (x in list(wanted[[id]], input[[id]])) if (!is.null(x) && x %in% choices[[id]] && !identical(x, "None")) return(x)
      if (identical(wanted[[id]], "None")) "None" else likely[[id]]
    })
    # (a select already showing its choice reports nothing)
    picked(chosen[!vapply(names(chosen), function(id) identical(input[[id]], chosen[[id]]), logical(1))])
    for (id in names(choices)) {
      shown <- if (nzchar(chosen[[id]])) choices[[id]] else c("Choose a column" = "", choices[[id]])
      updateSelectInput(session, id, choices = shown, selected = chosen[[id]])
    }
    invisible(NULL)
  }

  # a model fitted since with other weights or offset needs another exposure, or none
  observeEvent(fit_result(), {
    if (is.null(inforce()) || is.null(shown_model())) return(NULL)
    exposure <- likely_exposure()
    if (!is.null(likely_for()) && !identical(likely_for(), exposure)) {
      picked(utils::modifyList(picked(), list(impact_exposure = if (!identical(input$impact_exposure, exposure)) exposure)))
      updateSelectInput(session, "impact_exposure", selected = exposure)
    }
    likely_for(exposure)
  })

  use_policies <- function(df, name, fingerprint) {
    wanted <- picked()
    inforce(list(data = df, name = name, fingerprint = fingerprint))
    choose_columns(wanted)
  }

  observeEvent(input$impact_file, {
    file <- input$impact_file
    df <- tryCatch(glm_read_policies(file$datapath, input), error = function(e) e)
    if (inherits(df, "error")) {
      showNotification(paste("The file could not be read:", conditionMessage(df)), type = "error", duration = 10)
      return(invisible(NULL))
    }
    use_policies(df, file$name, netsimr_file_fingerprint(file$datapath))
  })
  observeEvent(input$impact_example, {
    df <- glm_impact_example()
    use_policies(df, "Example: motor policies with a simulated tariff", digest::digest(df, algo = "sha256"))
  })

  # the proposed premium of each policy before its scaling: the model's predictions, over the
  # target loss ratio when they are taken as they are, or a column of the file
  proposed <- reactive({
    policies <- inforce()
    if (identical(input$impact_source, "file")) {
      name <- column("impact_proposed")
      validate(need(nzchar(name), "Choose the column with the proposed premium."))
      return(policies$data[[name]])
    }
    model <- shown_model()
    validate(need(!is.null(model), "Fit a model on the Model tab first, or compare with a column of the file."))
    validate(need(!model_outdated(), "This model was fitted to data imported before: fit it again to see its impact."))
    # (the tariff made of the model on the Rates tab, when there is one)
    model <- tool$priced_model()
    scored <- netsimr_checked(glm_score(model, policies$data, response = shown_spec()$response), "The model cannot price these policies: ", ".")
    out <- scored$data[[scored$column]]
    exposure <- column("impact_exposure")
    if (!exposure %in% c("", "None")) out <- out * policies$data[[exposure]]
    if (identical(input$impact_basis, "asis")) {
      ratio <- input$impact_loss_ratio
      validate(need(is.numeric(ratio) && is.finite(ratio) && ratio > 0, "Enter a target loss ratio above 0%."))
      out <- out / (ratio / 100)
    }
    out
  })

  # an optional limit in percent: NULL when it is left empty
  limit <- function(id) {
    x <- input[[id]]
    if (is.numeric(x) && length(x) == 1 && is.finite(x)) x / 100
  }

  impact <- reactive({
    policies <- inforce()
    validate(need(!is.null(policies), "Upload the in-force policies, with the premium each pays now, to see who gets what change."))
    name <- column("impact_current")
    validate(need(nzchar(name), "Choose the column with the current premium."))
    overall <- limit("impact_overall")
    validate(need(identical(input$impact_basis, "asis") || !is.null(overall), "Enter the change wanted in the total premium, 0 for the same total."))
    cap <- limit("impact_cap")
    floor <- limit("impact_floor")
    validate(need(is.null(cap) || cap >= 0, "The largest increase is a size: enter 20 for +20%."),
             need(is.null(floor) || (floor >= 0 && floor <= 1), "The largest decrease is a size from 0 to 100: enter 10 for -10%."))
    premiums <- proposed()
    netsimr_checked(
      rate_impact(policies$data[[name]], premiums, overall = if (!identical(input$impact_basis, "asis")) overall, cap = cap,
                  floor = if (!is.null(floor)) -floor, rebalance = isTRUE(input$impact_rebalance),
                  threshold = or_default(limit("impact_threshold"), 0.1)),
      "No comparison: ")
  })

  segment_table <- function(name) {
    result <- impact()
    rate_impact_segment(result$policies, inforce()$data[[name]], name, result$threshold)
  }
  chosen_segment <- reactive({
    impact()
    name <- column("impact_segment")
    validate(need(nzchar(name) && name != "None", "Choose a column to show the changes by."))
    segment_table(name)
  })

  # what the proposed premiums are, in words
  basis_text <- function() {
    from <- if (identical(input$impact_source, "file")) paste0("The proposed premiums are the column '", column("impact_proposed"), "' of the file") else {
      exposure <- column("impact_exposure")
      paste0("The proposed premiums are the ", if (is.null(tool$tariff())) "model's" else "tariff's", " predictions", if (!is.null(tool$tariff())) " (the model with the refinements of the Rates tab)", if (!exposure %in% c("", "None")) paste0(" times '", exposure, "'"),
             if (identical(input$impact_basis, "asis")) paste0(" over a target loss ratio of ", netsimr_percent(limit("impact_loss_ratio"))))
    }
    result <- impact()
    limits <- c(if (!is.null(result$cap)) paste("no increase above", netsimr_percent(result$cap)),
                if (!is.null(result$floor)) paste("no decrease below", netsimr_percent(result$floor)))
    paste0(from, if (!is.null(result$overall)) paste0(", scaled so that the total premium changes by ", netsimr_signed_percent(result$overall),
                                                    if (length(limits) && !result$rebalance) " before the limits"),
           if (length(limits)) paste0(", with ", paste(limits, collapse = " and ")),
           if (length(limits) && result$rebalance) ", which the other policies make up for", ".")
  }
  # a model of claim counts or of a probability prices every claim the same
  counts_note <- function() {
    spec <- shown_spec()
    if (!identical(input$impact_source, "file") && !is.null(spec) && spec$family %in% c("poisson", "binomial")) {
      paste0("This model predicts ", if (spec$family == "poisson") "a number of claims" else "a probability",
             ", not a cost: the changes take the average cost of a claim as the same for every policy.",
             if (identical(input$impact_basis, "asis")) " Set the overall change instead of taking the predictions as they are.")
    } else if (!identical(input$impact_source, "file") && !is.null(spec) && spec$family %in% c("Gamma", "inverse.gaussian")) {
      paste0("If this model predicts the average cost of a claim, the changes take every policy to have the same number of claims: ",
             "combine it with a model of the frequency on the Rates tab, or fit one of the claims cost, for the whole premium.")
    }
  }

  output$impact_note <- renderUI({
    policies <- inforce()
    if (is.null(policies)) return(netsimr_help("The file needs the premium each policy pays now and the columns of the model's terms (and its offset). ",
                                               "Read with the file options of the Data tab."))
    netsimr_help(paste0(policies$name, ": ", format(nrow(policies$data), big.mark = ",", scientific = FALSE), " policies."))
  })

  output$impact_stats <- renderUI({
    netsimr_figure_tiles(glm_impact_figures(impact()))
  })

  output$impact_plot <- netsimr_chart(function(dark) glm_impact_chart(impact(), dark),
                                      alt = "The share of policies by the change of their premium")
  output$impact_plot_note <- renderUI({
    note <- c(basis_text(), counts_note())
    p(class = "dft-table-note", paste(note, collapse = " "))
  })

  output$impact_segment_plot <- netsimr_chart(function(dark) glm_impact_segment_chart(chosen_segment(), dark),
                                              alt = "The change of the total premium by the chosen segment")
  output$impact_segment_table <- renderUI({
    cells <- glm_impact_segment_cells(chosen_segment(), impact()$threshold)
    netsimr_html_table(names(cells), netsimr_cell_rows(cells),
                       note = "The change is of the total premium at each value; the median policy has as many changes above as below it.",
                       class = "dft-table-scroll")
  })

  # the ten largest increases and decreases, by the row of the file and its policy number; those
  # at a limit in the order of what they would be without it
  output$impact_largest <- renderUI({
    result <- impact()
    p <- result$policies
    limits <- !is.null(result$cap) || !is.null(result$floor)
    before <- p$uncapped / p$current - 1
    df <- inforce()$data
    id <- names(df)[vapply(df, function(x) (is.character(x) || is.factor(x) || is.numeric(x)) && glm_id_like(x), logical(1))]
    o <- order(p$change, before)[seq_len(sum(!is.na(p$change)))]
    up <- rev(o[p$change[o] > 1e-9])
    down <- o[p$change[o] < -1e-9]
    rows <- c(utils::head(up, 10), rev(utils::head(down, 10)))
    if (length(rows) == 0) return(netsimr_help("No policy's premium changes."))
    netsimr_html_table(
      c("Row", if (length(id)) id[[1]], "Current premium", "Proposed premium", "Change",
        if (limits) c("Before the limits", "Held by")),
      lapply(rows, function(i) c(list(format(i, big.mark = ",")), if (length(id)) list(as.character(df[[id[[1]]]][i])),
                                 list(netsimr_amount(p$current[i]), netsimr_amount(p$proposed[i]), netsimr_signed_percent(p$change[i])),
                                 if (limits) list(netsimr_signed_percent(before[i]), if (nzchar(p$held[i])) p$held[i] else netsimr_dash))),
      note = "The ten largest increases, then the ten largest decreases. The download has every policy.", class = "dft-table-scroll")
  })

  output$impact_downloads <- renderUI({
    if (is.null(inforce())) return(NULL)
    div(class = "d-flex flex-wrap gap-2 mt-1",
        downloadButton("download_impact", "Every policy (CSV)", class = "btn-outline-dft"),
        netsimr_excel_button("download_impact_excel", "Impact (Excel)", class = "btn-outline-dft"))
  })
  output$download_impact <- downloadHandler(
    filename = function() "rate_impact_policies.csv",
    content = function(file) netsimr_write_csv(glm_impact_export(inforce()$data, impact()), file)
  )

  # the segments of the workbook and the report: the model's columns and the chosen one
  segment_tables <- function(most = 8) {
    df <- inforce()$data
    usable <- glm_impact_segments(df, model_columns(), c(column("impact_current"), column("impact_proposed")))
    shown <- unique(c(setdiff(column("impact_segment"), c("", "None")), intersect(model_columns(), usable)))
    lapply(stats::setNames(nm = utils::head(shown, most)), segment_table)
  }
  output$download_impact_excel <- downloadHandler(
    filename = function() "rate_impact.xlsx",
    content = function(file) {
      result <- impact()
      summary <- data.frame(figure = names(result$total), value = as.numeric(result$total[1, ]), stringsAsFactors = FALSE)
      netsimr_write_excel(c(list(Summary = summary, Distribution = result$distribution), segment_tables(),
                            list(Policies = glm_impact_export(inforce()$data, result))), file)
    }
  )

  # the comparison for the report of the model, NULL when there is none to show
  impact_for_report <- function() {
    if (is.null(inforce())) return(NULL)
    tryCatch(list(result = impact(), source = inforce()$name, basis = basis_text(), counts = counts_note(), segments = segment_tables()),
             error = function(e) NULL)
  }

  list(inforce = inforce, impact = impact, impact_column = column, impact_choose = choose_columns,
       impact_for_report = impact_for_report)
}

# The rate impact in the report of a model (write_glm_report()), NULL without one.
glm_impact_section <- function(x) {
  if (is.null(x)) return(NULL)
  list(id = "rate-impact", title = "Rate impact", content = tagList(
    tags$p(class = "section-intro", paste0("On the policies of ", x$source, ". ", x$basis, if (!is.null(x$counts)) paste0(" ", x$counts))),
    netsimr_report_figures(glm_impact_figures(x$result)),
    netsimr_report_chart(function(dark) glm_impact_chart(x$result, dark), "The share of policies by the change of their premium",
                         title = "Changes of the premium"),
    lapply(x$segments, function(table) {
      shown <- if (nrow(table) > 30) table[sort(order(-table$policies)[1:30]), ] else table
      # (shorter headings than the page's, for the width of a printed page)
      cells <- glm_impact_segment_cells(shown, x$result$threshold)
      names(cells)[3:6] <- c("Current", "Proposed", "Change", "Median")
      tagList(
        netsimr_report_table(cells, title = paste("By", table$segment[1]),
                             note = paste0("Current and proposed: the total premium. Median: the change of the median policy.",
                                           if (nrow(table) > 30) paste0(" The 30 values with the most policies, of ", nrow(table), "."))),
        netsimr_report_chart(function(dark) glm_impact_segment_chart(table, dark), paste("The change of the total premium by", table$segment[1]), height = 3.6))
    })
  ))
}
