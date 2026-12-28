##############
#What the tools' servers share
##############

# The pieces every tool's server builds the same way: the theme its page shows, its chart
# outputs, results that stop with a message, and a data file read with the options of its page.

# A chart output of a tool (netsimr_plot_output()): `draw(dark)` returns the chart
# (netsimr_chart_model()) in the colours of a theme, as for the reports, and the page draws it
# (R/chart_output.R) in the colours of the theme it shows, at its width, with the values under
# the pointer. `alt` describes it for screen readers: a string, or a function that returns one.
netsimr_chart <- function(draw, alt) {
  netsimr_render_chart({
    spec <- netsimr_chart_spec_of(draw)
    spec$alt <- if (is.function(alt)) alt() else alt
    spec
  })
}

# The charts of a tool that its report draws too: `add(id, draw, alt)` puts the chart on the
# page (netsimr_chart()), drawn by `page_draw` when the page needs more than `draw` (a message
# until its analysis has run), and keeps it under `id` in `charts`, where the report finds it
# (as netsimr_report_chart_rows() takes it, with a title and a note).
netsimr_chart_set <- function(output) {
  charts <- new.env(parent = emptyenv())
  add <- function(id, draw, alt, page_draw = draw) {
    charts[[id]] <- list(draw = draw, alt = alt)
    output[[id]] <- netsimr_chart(page_draw, alt)
  }
  list(charts = charts, add = add)
}

# The value of an expression or, when it stops (or is an error), its message shown in place of
# the outputs that use it, between `before` and `after`. An expression that waits for an input, or
# has its own message (validate()), does as it would without this.
netsimr_checked <- function(expr, before = "", after = "") {
  result <- tryCatch(expr, error = function(e) if (inherits(e, "shiny.silent.error")) stop(e) else e)
  if (inherits(result, "error")) validate(paste0(before, conditionMessage(result), after))
  result
}

# A single number from an input, NA when it is empty or not a number.
netsimr_input_number <- function(x) if (length(x) == 1 && is.numeric(x)) as.numeric(x) else NA_real_

# The seed of a simulation from its input: a whole number, or NULL when it is empty.
netsimr_input_seed <- function(x) {
  seed <- netsimr_input_number(x)
  if (is.finite(seed)) round(seed)
}

# A data file uploaded to a tool (`file`, from fileInput()), read with the file options of its
# page (netsimr_file_options()): `ids` names their inputs, `header`, `sep`, `dec` and, on a page
# that has it, `quote` (otherwise the double quote). Without a file, or when the file cannot be
# read or has no rows (or fewer than `min_columns` columns), the outputs that use it show why.
# `check_separator` says when the header shows that the file uses another separator; `as_text` is that of
# netsimr_read_data().
netsimr_read_upload <- function(input, file, ids, missing, min_columns = 1, check_separator = min_columns > 1, as_text = character(0)) {
  validate(need(file, missing))
  quote <- if (is.null(ids$quote)) "\"" else or_default(input[[ids$quote]], "\"")
  df <- tryCatch(
    netsimr_read_data(file$datapath, header = isTRUE(input[[ids$header]]), sep = or_default(input[[ids$sep]], ","),
                      quote = quote, dec = or_default(input[[ids$dec]], "."), as_text = as_text),
    error = function(e) e
  )
  if (inherits(df, "error")) {
    # the upload limit is generous (shiny_tool_max_request_size): what a tool can read is set by
    # the memory of the computer, or of the browser on the website
    if (grepl("cannot allocate|memory", conditionMessage(df), ignore.case = TRUE)) {
      validate(paste0("The file is too large for the memory available (", conditionMessage(df), "). Use fewer rows or ",
                      "columns, or, on the website, the tool installed in R, which can use all of the computer's memory."))
    }
    if (inherits(df, "netsimr_excel_error")) validate(conditionMessage(df))
    validate(paste0("The file could not be read (", conditionMessage(df), "). Check the separator",
                    if (!is.null(ids$quote)) " and quote settings", "."))
  }
  # a header that holds another common separator (A;B read with commas) means the file uses it:
  # read with the wrong one, its numbers would be split into nonsense columns
  sep <- or_default(input[[ids$sep]], ",")
  others <- setdiff(c(";", "\t"), sep)
  # (only in the tools that need a table of several columns: the distribution fitting tool reads
  # such a file and says on its Data tab what to check, guessing the columns again once fixed)
  if (check_separator && isTRUE(input[[ids$header]]) &&
      any(vapply(others, function(o) any(grepl(o, names(df), fixed = TRUE)), logical(1)))) {
    found <- others[vapply(others, function(o) any(grepl(o, names(df), fixed = TRUE)), logical(1))][1]
    validate(paste0("The header has a ", if (found == "\t") "tab" else paste0("'", found, "'"), " in it: the file seems to use ",
                    "it as its separator. Choose that separator (and the decimal mark the file uses)."))
  }
  if (min_columns > 1) {
    validate(need(ncol(df) != 1 || nrow(df) == 0, paste0("The file has one column: check the separator (the file may use another ",
                                                         "one than the separator chosen).")),
             need(ncol(df) >= min_columns && nrow(df) > 0, "The file needs at least two columns and one row of data."))
  } else {
    validate(need(ncol(df) > 0 && nrow(df) > 0, "The file has no data rows."))
  }
  netsimr_show_read_notes(df)
  df
}

# The data `df` of an uploaded file with the numbers of its claims, in `column`, as they are written in the
# file: read as numbers, the claims 2024.01 and 2024.010 are one. The file is read again only when the
# column has numbers that are not whole. In a workbook they are numbers already.
netsimr_claims_as_written <- function(df, column, input, file, ids) {
  if (length(column) != 1 || !isTRUE(column %in% names(df)) || !is.double(df[[column]])) return(df)
  if (all(df[[column]] == round(df[[column]]), na.rm = TRUE)) return(df)
  written <- tryCatch(
    netsimr_read_data(file$datapath, header = isTRUE(input[[ids$header]]), sep = or_default(input[[ids$sep]], ","),
                      quote = if (is.null(ids$quote)) "\"" else or_default(input[[ids$quote]], "\""),
                      dec = or_default(input[[ids$dec]], "."), as_text = column)[[column]],
    error = function(e) NULL)
  if (length(written) == nrow(df)) df[[column]] <- written
  df
}

# Shows what the user should know of how a file was read (netsimr_read_result()): a title over the
# table, a row of totals under it, or the other sheets of the workbook.
netsimr_show_read_notes <- function(df) {
  notes <- attr(df, "netsimr_notes")
  if (is.null(notes) || is.null(getDefaultReactiveDomain())) return(invisible(NULL))
  showNotification(tagList(lapply(notes, p, class = "mb-1")), type = "message", duration = 15, id = "netsimr_read_notes")
  invisible(NULL)
}

# A part of a report: its value or, when the tool cannot work it out (an analysis not run yet,
# or a method the data is too thin for), the error that says why, which the report lists in its
# section of what it leaves out (netsimr_report_omitted()) instead of leaving it out unsaid.
netsimr_report_part <- function(expr) tryCatch(expr, error = function(e) e)

# The values a tool sets in its own inputs (loading a settings file, say), so that an observer of
# such an input can tell the input reporting a value the tool set, which it must not act on as
# if the user had chosen it, from a change the user made. expect(id, value) notes a value the
# tool sets; is_echo(id, value), when the input reports a value, is TRUE for the first value
# expected (which it then forgets) and FALSE for any other, after which nothing more is expected
# of that input: the user changed it; waiting(id) gives the values still expected. Values are
# compared as text, as the page sends them.
netsimr_own_updates <- function() {
  expected <- list()
  list(
    expect = function(id, value) {
      expected[[id]] <<- c(expected[[id]], as.character(value))
      invisible(NULL)
    },
    is_echo = function(id, value) {
      queue <- expected[[id]]
      if (length(queue) > 0 && length(value) == 1 && identical(queue[1], as.character(value))) {
        expected[[id]] <<- queue[-1]
        return(TRUE)
      }
      expected[[id]] <<- NULL
      FALSE
    },
    waiting = function(id) expected[[id]]
  )
}

# Whether an amount field (netsimr_amount_input()) holds text it cannot read, such as "50k"
# or "2.500,00": its value is then NA, as an empty field's, which an optional field would
# take for "none". The field is marked as invalid on the page.
netsimr_amount_unread <- function(input, id) isTRUE(input[[paste0(id, "_unread")]])

# The validate() check of an optional amount field: a message when it holds text that is not
# a number, so that it is not taken for an empty field.
netsimr_need_amount <- function(input, id, what) {
  need(!netsimr_amount_unread(input, id), paste0("Enter ", what, " as a number, such as 500,000, or leave it empty: ",
                                                 "the tool cannot read what is typed. A point is a decimal mark, so 500.000 could be 500 or 500,000."))
}

# The values of inputs that the server draws, after a settings file was loaded: an input whose box is
# not on the page keeps the value it had, and the message that sets it finds no box. replace(ids) says
# that a file has given new values for these inputs, and value(id) is then NULL, for the file's value to
# be used, until the input reports another one.
netsimr_replaced_inputs <- function(input) {
  replaced <- reactiveVal(list())
  observe({
    old <- replaced()
    still <- vapply(names(old), function(id) identical(input[[id]], old[[id]]), logical(1))
    if (!all(still)) replaced(old[still])
  })
  list(
    replace = function(ids) {
      old <- isolate(replaced())
      for (id in ids) old[[id]] <- isolate(input[[id]])
      replaced(old)
    },
    value = function(id) {
      x <- input[[id]]
      if (!is.null(x) && identical(x, replaced()[[id]])) NULL else x
    }
  )
}

# The selects of the columns of an uploaded file: `table` has their ids and names. choose(df, likely)
# fills them with the file's columns, choosing the user's own choice, else the one asked for by want() (a
# settings file's), else the one chosen before, else the likely one; chosen(df) gives the columns by name,
# "" for none, and now(name) the choice of one, in the file or not. A select's own choice is used from the
# moment the tool makes it: the browser reports it later. saved(df) is what a settings file keeps: the columns
# chosen, or those that a settings file brought while there is no data yet.
netsimr_column_selects <- function(input, session, table) {
  picked <- reactiveVal(list())
  # `wanted`: a settings file's columns, until a file has them all. `placed`: what choose() last put in the
  # selects, of a file with the columns `names`, so that another value is known as the user's. `made`: the
  # choices of the user and of settings files, each with the columns `among` which it was made
  memory <- new.env(parent = emptyenv())
  memory$made <- list()
  lapply(table$id, function(id) {
    # (before the outputs: they would be drawn again after each select that the browser reports)
    observeEvent(input[[id]], {
      if (!is.null(picked()[[id]])) picked(utils::modifyList(picked(), stats::setNames(list(NULL), id)))
    }, ignoreInit = TRUE, priority = 10)
  })
  now <- function(name) {
    id <- table$id[match(name, table$name)]
    or_default(picked()[[id]], or_default(input[[id]], ""))
  }
  chosen <- function(df) {
    vapply(table$name, function(name) if (now(name) %in% names(df)) now(name) else "", character(1))
  }
  choose <- function(df, likely) {
    current <- isolate(vapply(table$name, now, character(1)))
    by_user <- if (!is.null(memory$placed)) table$name[current != memory$placed]
    for (name in by_user) memory$made[[name]] <- list(column = current[[name]], among = memory$names)
    memory$wanted <- memory$wanted[setdiff(names(memory$wanted), by_user)]
    for (name in names(memory$wanted)) memory$made[[name]] <- list(column = memory$wanted[[name]], among = names(df))
    lost <- memory$wanted[!memory$wanted %in% c("", names(df))]
    if (!length(lost)) memory$wanted <- NULL
    out <- vapply(table$name, function(name) {
      made <- memory$made[[name]]
      # (None stays None, unless the file has a likely column that was not there to choose)
      stands <- if (is.null(made)) FALSE else if (nzchar(made$column)) made$column %in% names(df) else
        likely[[name]] %in% c("", made$among)
      if (stands) made$column else if (current[[name]] %in% names(df)) current[[name]] else likely[[name]]
    }, character(1))
    # (said once for a file: what the settings chose is not in it, and the checks that rest on it may be left out)
    if (length(lost) && !identical(memory$told, list(lost, names(df)))) {
      memory$told <- list(lost, names(df))
      label <- table$label[match(names(lost), table$name)]
      now_is <- ifelse(nzchar(out[names(lost)]), paste0("'", out[names(lost)], "' is taken"), "none is chosen")
      showNotification(paste0("The file does not have these columns of the settings: ", paste0("'", lost, "' (", label, ", ", now_is, ")", collapse = "; "),
                              ". Check the columns chosen."), type = "warning", duration = 20, session = session)
    }
    memory$placed <- out
    memory$names <- names(df)
    picks <- stats::setNames(as.list(unname(out)), table$id)
    picked(picks[!vapply(names(picks), function(id) identical(isolate(input[[id]]), picks[[id]]), logical(1))])
    for (id in table$id) updateSelectInput(session, id, choices = c("None" = "", names(df)), selected = picks[[id]])
    invisible(out)
  }
  # (a settings file is a new start)
  want <- function(columns) {
    memory$wanted <- columns
    memory$made <- list()
    memory$placed <- NULL
    memory$told <- NULL
  }
  saved <- function(df) if (is.null(df)) memory$wanted else chosen(df)
  list(chosen = chosen, choose = choose, want = want, now = now, saved = saved)
}

# The columns of a settings file, a character vector by name, given to the selects of a `table` of them (netsimr_column_selects()): now
# when the data `df` they are of is there, with `choose` the tool's own choosing, else once it is.
netsimr_load_columns <- function(columns, table, selects, choose, df = NULL) {
  if (!is.character(columns) || is.null(names(columns))) return(invisible(NULL))
  columns <- columns[names(columns) %in% table$name & !is.na(columns)]
  others <- setdiff(table$name, names(columns))
  selects$want(c(columns, stats::setNames(rep("", length(others)), others)))
  if (!is.null(df)) choose(df)
  invisible(NULL)
}
