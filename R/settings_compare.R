##############
#Comparing two settings files: what changed between two versions of a work, what it did to the
#results, and a change record of it
##############

# The labels of a page's inputs, by input id, and the names of the choices of its radio buttons and
# selects: list(labels, choices), read from the page as page_input_choices() is.
page_input_labels <- function(page) {
  labels <- list()
  choices <- list()
  plain <- function(x) {
    x <- gsub("<[^>]*>", "", paste(vapply(list(x), function(v) as.character(tagList(v)), character(1)), collapse = " "))
    for (code in list(c("&lt;", "<"), c("&gt;", ">"), c("&quot;", "\""), c("&#39;", "'"), c("&amp;", "&"))) x <- gsub(code[1], code[2], x, fixed = TRUE)
    trimws(gsub("\\s+", " ", x))
  }
  first_input <- function(x) {
    if (inherits(x, "shiny.tag")) {
      if (identical(x$name, "input")) return(x)
      x <- x$children
    }
    if (is.list(x)) for (child in x) {
      found <- first_input(child)
      if (!is.null(found)) return(found)
    }
    NULL
  }
  walk <- function(x) {
    if (inherits(x, "shiny.tag")) {
      if (identical(x$name, "label")) {
        inside <- first_input(x$children)
        text <- plain(x$children)
        if (!is.null(inside) && identical(inside$attribs$type, "radio")) {
          choices[[inside$attribs$name]][[inside$attribs$value]] <<- text
        } else {
          id <- if (!is.null(inside)) inside$attribs$id else x$attribs$`for`
          if (!is.null(id) && nzchar(text) && is.null(labels[[id]])) labels[[id]] <<- text
        }
      } else if (identical(x$name, "select") && !is.null(x$attribs$id)) {
        html <- paste(vapply(x$children, as.character, character(1)), collapse = "")
        options <- regmatches(html, gregexpr("<option value=\"[^\"]*\"[^>]*>[^<]*", html))[[1]]
        for (option in options) {
          value <- plain(sub("^<option value=\"([^\"]*)\".*$", "\\1", option))
          if (nzchar(value)) choices[[x$attribs$id]][[value]] <<- plain(sub("^[^>]*>", "", option))
        }
      }
      lapply(x$children, walk)
    } else if (is.list(x)) {
      lapply(x, walk)
    }
    invisible(NULL)
  }
  walk(page)
  list(labels = labels, choices = choices)
}

# A setting's name when the page has no label for it: "line_s1" as "Line s1"
settings_plain_name <- function(id) {
  x <- gsub("[_.]+", " ", id)
  paste0(toupper(substr(x, 1, 1)), substring(x, 2))
}

# One value as people read it; `names_of` has the names of a select's or radio's choices
settings_value_text <- function(x, names_of = NULL) {
  if (length(x) == 0) return("Not set")
  one <- function(v) {
    if (is.na(v)) return("Empty")
    if (is.logical(v)) return(if (v) "On" else "Off")
    if (is.numeric(v)) return(format(v, digits = 10, big.mark = ",", scientific = if (v != 0 && (abs(v) >= 1e15 || abs(v) < 1e-6)) TRUE else FALSE, trim = TRUE))
    if (!nzchar(v)) return("Empty")
    or_default(names_of[[v]], v)
  }
  paste(vapply(unname(x), one, character(1)), collapse = ", ")
}

# Whether two settings are the same to the tools: 1 and 1L are, and so are a missing setting and an
# empty one
settings_same <- function(a, b) {
  empty <- function(x) length(x) == 0 || all(is.na(x) | !nzchar(as.character(x)))
  if (empty(a) || empty(b)) return(empty(a) && empty(b))
  if (length(a) != length(b)) return(FALSE)
  if (is.numeric(a) && is.numeric(b)) {
    return(identical(is.na(a), is.na(b)) && isTRUE(all.equal(as.numeric(a), as.numeric(b), tolerance = 1e-10)) && setequal(or_default(names(a), ""), or_default(names(b), "")))
  }
  identical(as.character(a), as.character(b)) && identical(names(a), names(b))
}

# The changes from the settings `before` to those `after`, a row for each setting that differs, or for each
# item of a list of them (a factor of each origin): the setting, the item, both values and whether it
# was changed, added or removed. `items` gives the settings that are lists over the values of another:
# c(origin_ = "origin_labels") for every setting that starts with "origin_".
compare_settings <- function(before, after, labels = list(), choices = list(), items = character(0)) {
  named <- function(values) {
    for (id in names(values)) {
      x <- values[[id]]
      if (length(x) < 1 || !is.null(names(x))) next
      prefix <- names(items)[startsWith(id, as.character(names(items)))]
      over <- if (length(prefix)) values[[items[[prefix[1]]]]]
      # (the list the others go by is compared as it is)
      if (length(over) == length(x) && !id %in% items && !anyDuplicated(over)) names(values[[id]]) <- as.character(over)
    }
    values
  }
  before <- named(before)
  after <- named(after)
  rows <- list()
  add <- function(id, item, a, b) {
    status <- if (length(a) == 0 || all(is.na(a))) "Added" else if (length(b) == 0 || all(is.na(b))) "Removed" else "Changed"
    rows[[length(rows) + 1]] <<- data.frame(id = id, setting = or_default(labels[[id]], settings_plain_name(id)), item = item,
                                            before = settings_value_text(a, choices[[id]]), after = settings_value_text(b, choices[[id]]),
                                            status = status, stringsAsFactors = FALSE)
  }
  # in the order of the file, those only the first has last
  for (id in union(names(after), names(before))) {
    a <- before[[id]]
    b <- after[[id]]
    if (settings_same(a, b)) next
    by_name <- (length(a) == 0 || !is.null(names(a))) && (length(b) == 0 || !is.null(names(b))) && max(length(a), length(b)) > 0
    if (by_name) {
      for (item in union(names(b), names(a))) {
        x <- if (item %in% names(a)) a[[item]]
        y <- if (item %in% names(b)) b[[item]]
        if (!settings_same(x, y)) add(id, item, x, y)
      }
    } else if (length(a) == length(b) && length(a) > 1) {
      for (i in seq_along(a)) if (!settings_same(a[[i]], b[[i]])) add(id, as.character(i), a[[i]], b[[i]])
    } else {
      add(id, "", a, b)
    }
  }
  if (!length(rows)) {
    return(data.frame(id = character(0), setting = character(0), item = character(0), before = character(0), after = character(0), status = character(0)))
  }
  do.call(rbind, rows)
}

# The results saved with two settings files side by side, a row per result that either has
compare_results <- function(before, after) {
  names <- union(names(after), names(before))
  value <- function(x) vapply(names, function(n) if (n %in% names(x)) as.numeric(x[[n]]) else NA_real_, numeric(1), USE.NAMES = FALSE)
  out <- data.frame(result = as.character(names), before = value(before), after = value(after), stringsAsFactors = FALSE)
  out$difference <- out$after - out$before
  out$change <- ifelse(out$before != 0, out$after / out$before - 1, NA_real_)
  out
}

# The cells of both tables, as text
settings_change_cells <- function(changes) {
  data.frame(Setting = ifelse(nzchar(changes$item), paste0(changes$setting, ": ", changes$item), changes$setting), Before = changes$before,
             After = changes$after, stringsAsFactors = FALSE)
}
settings_result_cells <- function(results) {
  amount <- function(x) vapply(x, function(v) if (is.finite(v)) netsimr_amount(v) else netsimr_dash, character(1))
  # (a share is a percentage, and its change is in points)
  share <- grepl("%$", results$result)
  value <- function(x) ifelse(share, ifelse(is.finite(x), netsimr_percent(x, 2), netsimr_dash), amount(x))
  data.frame(Result = sub(" %$", "", results$result), Before = value(results$before), After = value(results$after),
             Change = ifelse(share, ifelse(is.finite(results$difference), paste0(sprintf("%+.2f", 100 * results$difference), " points"), netsimr_dash),
                             ifelse(is.finite(results$change), glm_signed_percent(results$change), netsimr_dash)), stringsAsFactors = FALSE)
}

# The data files of two settings files: those that differ, by input
compare_data_files <- function(before, after) {
  ids <- union(names(before$fingerprints), names(after$fingerprints))
  get <- function(x, id) if (id %in% names(x)) x[[id]] else ""
  rows <- lapply(ids, function(id) {
    data.frame(before = get(before$files, id), after = get(after$files, id),
               same = identical(get(before$fingerprints, id), get(after$fingerprints, id)), stringsAsFactors = FALSE)
  })
  if (length(rows)) do.call(rbind, rows) else data.frame(before = character(0), after = character(0), same = logical(0))
}

# The comparison part of the sign-off (R/sign_off.R): the server side of the dialog that its "Compare"
# button opens. `about` is what the tool gave setup(), current() gives the work in the tool as read_work()
# gives a file's.
netsimr_compare_server <- function(input, output, session, about, current) {
  first <- reactiveVal(NULL)
  second <- reactiveVal(NULL)

  # a settings file's work: its settings, results, data files, sign-off and name
  read_work <- function(path, name) {
    file <- read_settings_file(path, about$tool)
    if (file$version > about$version) stop("it was saved by a newer version of NetSimR.", call. = FALSE)
    v <- file$values
    text <- function(id) if (is.character(v[[id]]) && length(v[[id]]) == 1) v[[id]] else ""
    list(name = name, settings = v[!names(v) %in% netsimr_sign_off_fields], results = if (is.numeric(v$sign_results)) v$sign_results,
         data = list(files = v$data_files, fingerprints = v$data_fingerprints), prepared_by = text("sign_prepared_by"), reviewed_by = text("sign_reviewed_by"),
         status = or_default(v$sign_status, "draft"), date = text("sign_date"))
  }
  upload <- function(id, into) {
    observeEvent(input[[id]], {
      work <- tryCatch(read_work(input[[id]]$datapath, input[[id]]$name), error = function(e) e)
      if (inherits(work, "error")) {
        into(NULL)
        showNotification(netsimr_settings_not_loaded(conditionMessage(work), input[[id]]$name), type = "error", duration = 10)
      } else into(work)
    })
  }
  upload("compare_first", first)
  upload("compare_second", second)

  observeEvent(input$compare_open, {
    first(NULL)
    second(NULL)
    showModal(modalDialog(
      title = "Compare with a saved settings file", size = "l", easyClose = TRUE, footer = modalButton("Close"),
      div(class = "param-grid-2",
          fileInput("compare_first", "Before", accept = ".txt", placeholder = "No file selected"),
          fileInput("compare_second", "After (optional)", accept = ".txt", placeholder = "The work in the tool now")),
      textInput("compare_reason", "Reason for the change (optional)", width = "100%"),
      uiOutput("compare_result")
    ))
  })

  comparison <- reactive({
    before <- first()
    if (is.null(before)) return(NULL)
    after <- or_default(second(), current())
    # what the tool says is not of the work, and the results of a valuation it keeps, are left out
    of_work <- function(settings) {
      settings <- settings[!names(settings) %in% names(quiet(isolate(about$extra())))]
      if (length(about$kept)) settings <- settings[!grepl(about$kept, names(settings))]
      or_default(quiet(about$compared(settings)), settings)
    }
    page <- tool_input_labels(about$tool, about$page)
    labels <- page$labels
    labels[names(about$labels)] <- about$labels
    list(before = before, after = after, changes = compare_settings(of_work(before$settings), of_work(after$settings), labels, page$choices, about$items),
         results = compare_results(before$results, after$results), files = compare_data_files(before$data, after$data))
  })

  output$compare_result <- renderUI({
    c <- comparison()
    if (is.null(c)) {
      return(netsimr_help("Choose the settings file of the earlier work. It is compared with the work in the tool now, or with a second file. ",
                          "Settings files saved from this version on keep the main results too, so the effect on them is shown."))
    }
    table <- function(cells) netsimr_html_table(names(cells), lapply(seq_len(nrow(cells)), function(i) as.list(cells[i, ])),
                                                align = rep("left", length(cells)), class = "dft-table-scroll", stack = TRUE)
    moved <- c$files[!c$files$same, ]
    tagList(
      p(tags$strong(compare_headline(c))),
      if (nrow(moved)) netsimr_help(compare_files_text(moved)),
      if (nrow(c$changes)) table(settings_change_cells(c$changes)),
      if (nrow(c$results)) tagList(div(class = "sim-section-label mt-3", "Effect on the results"), table(settings_result_cells(c$results))) else
        netsimr_help("Neither file has results to compare: they are kept in the files this version saves, once the tool shows them."),
      div(class = "d-flex flex-wrap gap-2 mt-2",
          downloadButton("download_change_record", "Change record (HTML)"),
          downloadButton("download_change_csv", "Changes (CSV)"))
    )
  })

  output$download_change_record <- downloadHandler(
    filename = function() "change_record.html",
    content = function(file) {
      c <- comparison()
      validate(need(!is.null(c), "Choose the settings file of the earlier work first."))
      write_change_record(file, c, about$tool, trimws(or_default(input$compare_reason, "")))
    }
  )
  output$download_change_csv <- downloadHandler(
    filename = function() "changes.csv",
    content = function(file) {
      c <- comparison()
      validate(need(!is.null(c), "Choose the settings file of the earlier work first."))
      results <- c$results
      utils::write.csv(csv_safe(rbind(
        data.frame(kind = rep("setting", nrow(c$changes)), name = c$changes$setting, item = c$changes$item, before = c$changes$before, after = c$changes$after, stringsAsFactors = FALSE),
        data.frame(kind = rep("result", nrow(results)), name = results$result, item = rep("", nrow(results)), before = as.character(results$before),
                   after = as.character(results$after), stringsAsFactors = FALSE))), file, row.names = FALSE)
    }
  )
  list(comparison = comparison)
}

compare_headline <- function(c) {
  n <- nrow(c$changes)
  paste0(if (n == 0) "No setting differs" else if (n == 1) "1 setting differs" else paste(n, "settings differ"), " between '", c$before$name, "' and ",
         if (is.null(c$after$name)) "the work in the tool now" else paste0("'", c$after$name, "'"), ".")
}

compare_files_text <- function(moved) {
  shown <- function(x) ifelse(nzchar(x), paste0("'", x, "'"), "none")
  paste0("The data is not the same: ", paste(paste(shown(moved$before), "before,", shown(moved$after), "after"), collapse = "; "), ".")
}

# The change record: what changed, why, its effect, and who prepared and reviewed each version
write_change_record <- function(file, c, tool, reason = "", generated = Sys.time()) {
  person <- function(x) if (nzchar(x)) x else "Not given"
  work <- function(w) list(File = or_default(w$name, "The work in the tool"), `Prepared by` = person(w$prepared_by), `Reviewed by` = person(w$reviewed_by),
                           Status = paste0(names(netsimr_sign_statuses)[match(w$status, netsimr_sign_statuses)], if (nzchar(w$date)) paste(" on", netsimr_sign_date(w$date))),
                           Settings = tags$code(class = "fingerprint", netsimr_settings_fingerprint(w$settings)))
  moved <- c$files[!c$files$same, ]
  netsimr_write_report(file, "Change record", paste("NetSimR,", tool), list(
    list(id = "summary", title = "What changed", content = tagList(
      tags$p(class = "section-intro", compare_headline(c), if (nrow(moved)) paste0(" ", compare_files_text(moved))),
      if (nzchar(reason)) div(class = "table-card", tags$h3("Reason"), tags$p(reason)),
      if (nrow(c$changes)) netsimr_report_table(settings_change_cells(c$changes), text_cols = 1:3))),
    if (nrow(c$results)) list(id = "effect", title = "Effect on the results", content = netsimr_report_table(settings_result_cells(c$results),
      note = "The results each version was saved with. A simulated result also moves with its seed and its number of simulations.")),
    list(id = "versions", title = "The two versions", content = netsimr_report_settings(list(Before = work(c$before), After = work(c$after))))
  ), generated = generated)
}

# The labels of a tool's page, read once for each tool
tool_input_labels <- function(tool, page) {
  if (is.null(page)) return(list(labels = list(), choices = list()))
  if (is.null(tool_input_labels_read[[tool]])) tool_input_labels_read[[tool]] <- page_input_labels(page(NULL))
  tool_input_labels_read[[tool]]
}
tool_input_labels_read <- new.env(parent = emptyenv())
