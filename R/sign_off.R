##############
#Sign-off of the tools' work
##############

# Every tool can record who prepared and reviewed its work, its status and comments. They go into
# the settings file and the report, with fingerprints (SHA-256) of the data files and of the
# settings: a work marked as reviewed or approved keeps those it had then, so that the tool and
# its report say when something changed since. The names are as typed. Nothing here proves who
# signed, which needs users who sign in, and the page and the report say so.

netsimr_sign_statuses <- c(Draft = "draft", Reviewed = "reviewed", Approved = "approved")

# The fields of a settings file that hold the sign-off and the data files' fingerprints.
netsimr_sign_off_fields <- c("sign_prepared_by", "sign_reviewed_by", "sign_status", "sign_comments", "sign_date",
                             "sign_settings", "sign_data", "sign_results", "data_files", "data_fingerprints")

# The fingerprint of a file: the SHA-256 of its bytes, or NA when it cannot be read.
netsimr_file_fingerprint <- function(path) {
  tryCatch(digest::digest(file = path, algo = "sha256"), error = function(e) NA_character_)
}

# The fingerprint of settings, a named list of vectors: the same for the same values whatever
# their order, whether whole numbers are integers or doubles, and whether an empty setting is
# there or not, as a settings file saved and loaded again may differ in all three.
netsimr_settings_fingerprint <- function(values) {
  text <- vapply(values, function(x) {
    x <- unlist(x)
    if (is.null(x) || all(is.na(x) | !nzchar(as.character(x)))) return(NA_character_)
    shown <- if (is.numeric(x)) formatC(as.numeric(x), digits = 12, format = "g", width = 1) else enc2utf8(as.character(x))
    paste0(or_default(names(x), ""), "=", encodeString(shown, quote = "\""), collapse = ",")
  }, character(1))
  text <- text[!is.na(text)]
  # (in the same order in every locale; without any settings there are no names to sort)
  if (length(text)) text <- text[order(names(text), method = "radix")]
  digest::digest(paste(names(text), text, sep = ":", collapse = "\n"), algo = "sha256", serialize = FALSE)
}

# A date of a settings file ("2026-12-23") as people read it, or as it is when it is not one.
netsimr_sign_date <- function(x) {
  date <- tryCatch(as.Date(x, format = "%Y-%m-%d"), error = function(e) NA)
  if (length(date) == 1 && !is.na(date)) format(date, "%d %B %Y") else x
}

# The inputs of the sign-off, in a card of a tool's page (netsimr_sign_off_card()) or, in the
# simulator, in its settings.
netsimr_sign_off_inputs <- function() {
  tagList(
    textInput("sign_prepared_by", "Prepared by"),
    textInput("sign_reviewed_by", "Reviewed by"),
    selectInput("sign_status", "Status", netsimr_sign_statuses, "draft", selectize = FALSE),
    textAreaInput("sign_comments", "Comments", rows = 3),
    uiOutput("sign_note"),
    actionButton("compare_open", "Compare with a saved settings file", icon = icon("code-compare"), class = "btn-sm sign-compare"),
    netsimr_help("Optional. These go into the settings file and the report, and nowhere else. The names are as typed:",
                 "the tool does not check who signs.")
  )
}

netsimr_sign_off_card <- function() {
  netsimr_settings_card("clipboard-check", "Sign-off", "Who prepared and reviewed this work.", netsimr_sign_off_inputs(),
                        class = "netsimr-card-last")
}

# The server of the sign-off. A tool makes it before its tabs, and its settings part then calls
# setup() with what the sign-off is of:
#   tool, version, file_name  of its settings file;
#   settings()  the values its settings file keeps, a named list;
#   compared(settings)  those of them that make the work what it is, by default all: a change in
#               one is a change since the approval;
#   extra()     what else the settings file keeps (results, for a later comparison);
#   results()   the main results now, a named list of numbers (a name ending in " %" is a share), kept in the
#               settings file so that two versions can be compared (R/settings_compare.R). With an
#               argument it is given the settings the results are wanted for, and says itself whether
#               they are of those settings;
#   page        the function that builds its page, whose labels name the settings in a comparison;
#   labels      names for the settings that have no input of their own, by id, and
#   items       which of them go by the values of another: c(origin_ = "origin_labels");
#   kept        a pattern of the names in its settings file that are not settings;
#   files()     the uploaded files in use, a named list of the values of their fileInput()s, each
#               NULL while the file is still to be uploaded, or a list(name, fingerprint);
# and calls save(file) to write a settings file, load(values) with those of one loaded, and
# report() for netsimr_write_report(). A tool whose report is of a run or a fit keeps now(), the
# settings and data at the time, with it and passes them to report().
netsimr_sign_off_server <- function(input, output, session) {
  about <- new.env(parent = emptyenv())
  # what was reviewed or approved: the status, the date and the fingerprints then
  signed <- reactiveVal(NULL)
  # the data files of the settings file loaded: their fingerprints and names
  loaded_data <- reactiveVal(NULL)
  own <- netsimr_own_updates()

  setup <- function(tool, version, file_name, settings, compared = identity, extra = function() list(),
                    files = function() list(), results = function() list(), page = NULL, labels = list(), items = character(0), kept = NULL) {
    list2env(list(tool = tool, version = version, file_name = file_name, settings = settings, compared = compared,
                  extra = extra, files = files, results = results, page = page, labels = labels, items = items, kept = kept), about)
    invisible(NULL)
  }

  # the data files in use: their names and fingerprints, by input, and those still to be uploaded
  data <- reactive({
    files <- about$files()
    there <- !vapply(files, is.null, logical(1))
    prints <- vapply(files[there], function(f) or_default(f$fingerprint, netsimr_file_fingerprint(f$datapath)), character(1))
    list(files = vapply(files[there], function(f) as.character(or_default(f$name, "")), character(1)),
         fingerprints = prints, waiting = names(files)[!there])
  })

  fingerprint <- function(settings) netsimr_settings_fingerprint(about$compared(settings))
  now <- function() isolate(list(settings = about$settings(), data = data()))
  # the main results of the work with these settings, a named vector: none for a work that is not the
  # one in the tool
  results_of <- function(settings) isolate({
    own <- length(formals(about$results)) > 0
    if (!own && !identical(fingerprint(settings), fingerprint(about$settings()))) return(NULL)
    found <- quiet(if (own) about$results(settings) else about$results())
    found <- Filter(function(x) is.numeric(x) && length(x) == 1 && is.finite(x), found)
    if (length(found)) vapply(found, as.numeric, numeric(1))
  })

  sign <- function(status) {
    signed(list(status = status, date = format(Sys.Date()), settings = fingerprint(about$settings()), data = data()$fingerprints))
  }
  observeEvent(input$sign_status, {
    if (own$is_echo("sign_status", input$sign_status)) return()
    if (input$sign_status %in% c("reviewed", "approved")) sign(input$sign_status) else signed(NULL)
  }, ignoreInit = TRUE)
  observeEvent(input$sign_again, if (!is.null(signed())) sign(signed()$status))

  # whether two named vectors of fingerprints are the same, in whatever order (none have no names)
  same <- function(a, b) setequal(names(a), names(b)) && identical(unname(a[names(b)]), unname(b))
  # what changed since the sign-off `s` of settings and data as given: "the settings", "the data",
  # both or nothing; NA while a data file that was signed off is still to be uploaded
  changes <- function(s, settings, data) {
    if (any(names(s$data) %in% data$waiting)) return(NA_character_)
    c(if (!identical(fingerprint(settings), s$settings)) "the settings",
      if (!same(data$fingerprints, s$data)) "the data")
  }

  text_input <- function(id) trimws(or_default(input[[id]], ""))

  output$sign_note <- renderUI({
    s <- signed()
    current <- data()
    label <- function(status) names(netsimr_sign_statuses)[netsimr_sign_statuses == status]
    state <- if (!is.null(s)) {
      when <- paste(label(s$status), "on", netsimr_sign_date(s$date))
      changed <- changes(s, about$settings(), current)
      if (anyNA(changed)) {
        netsimr_help(paste0(when, ". Upload its data file to check that nothing has changed since."))
      } else if (length(changed)) {
        div(class = "sign-changed", role = "status",
            p(tags$strong(paste0("Changed since it was ", s$status, ".")),
              paste0(" Not the same as on ", netsimr_sign_date(s$date), ": ", paste(changed, collapse = " and "),
                     ". The report says so too.")),
            actionButton("sign_again", paste("Mark this version as", s$status), icon = icon("check"), class = "btn-sm"))
      } else {
        netsimr_help(paste0(when, ". Nothing has changed since."))
      }
    }
    people <- if (!is.null(s)) {
      if (!nzchar(text_input("sign_reviewed_by"))) {
        netsimr_help("Enter who reviewed it.")
      } else if (identical(tolower(text_input("sign_reviewed_by")), tolower(text_input("sign_prepared_by")))) {
        netsimr_help("The same person prepared and reviewed it.")
      }
    }
    files <- if (length(current$files)) {
      div(class = "sign-files", lapply(seq_along(current$files), function(i) {
        div(title = paste("SHA-256", current$fingerprints[[i]]), current$files[[i]],
            tags$code(substr(current$fingerprints[[i]], 1, 12)))
      }))
    }
    tagList(state, people, if (!is.null(files)) tagList(div(class = "sim-section-label", "Data fingerprint"), files))
  })
  # (an empty output has no size, and shiny does not render hidden outputs)
  outputOptions(output, "sign_note", suspendWhenHidden = FALSE)

  # another data file than the one the loaded settings were saved with
  observeEvent(data(), {
    before <- loaded_data()
    current <- data()
    both <- intersect(names(before$fingerprints), names(current$fingerprints))
    other <- both[!before$fingerprints[both] %in% NA & before$fingerprints[both] != current$fingerprints[both]]
    if (length(other)) {
      showNotification(paste0(paste0("'", current$files[other], "'", collapse = " and "), " is not the data the settings were saved with (",
                              paste0("'", before$files[other], "'", collapse = " and "), "). That is expected with new data; ",
                              "otherwise, check that it is the right file."), type = "warning", duration = 12)
    }
    # (said once for each file uploaded; a file still to come is waited for)
    if (length(both)) loaded_data(lapply(before, function(x) x[setdiff(names(x), both)]))
  })

  # the fields of a settings file
  fields <- function(data, settings) {
    s <- signed()
    # a data file still to be uploaded keeps the name and fingerprint it was loaded with
    before <- loaded_data()
    kept <- intersect(data$waiting, names(before$fingerprints))
    prints <- c(data$fingerprints, before$fingerprints[kept])
    values <- list(sign_prepared_by = text_input("sign_prepared_by"), sign_reviewed_by = text_input("sign_reviewed_by"),
                   sign_comments = or_default(input$sign_comments, ""))
    values <- values[nzchar(trimws(unlist(values)))]
    results <- results_of(settings)
    c(values,
      if (length(results)) list(sign_results = results),
      if (!is.null(s)) list(sign_status = s$status, sign_date = s$date, sign_settings = s$settings),
      if (length(s$data)) list(sign_data = s$data),
      if (length(prints)) list(data_files = c(data$files, before$files[kept]), data_fingerprints = prints))
  }

  save <- function(file, with = now()) {
    values <- c(with$settings, isolate(about$extra()))
    values <- values[!names(values) %in% netsimr_sign_off_fields]
    write_settings_file(c(values, isolate(fields(with$data, with$settings))), file, about$tool, about$version)
  }

  load <- function(v) {
    one <- function(id) if (is.character(v[[id]]) && length(v[[id]]) == 1 && !is.na(v[[id]])) v[[id]] else ""
    named <- function(id) {
      x <- v[[id]]
      if (is.character(x) && !is.null(names(x)) && !anyNA(x) && !anyDuplicated(names(x))) x
    }
    status <- one("sign_status")
    was_signed <- status %in% c("reviewed", "approved") && nzchar(one("sign_settings")) && nzchar(one("sign_date"))
    # a file without a sign-off leaves the names typed, and is a draft (the results a file keeps are
    # no sign-off)
    if (any(startsWith(setdiff(names(v), "sign_results"), "sign_"))) {
      for (id in c("sign_prepared_by", "sign_reviewed_by")) updateTextInput(session, id, value = one(id))
      updateTextAreaInput(session, "sign_comments", value = one("sign_comments"))
    }
    signed(if (was_signed) {
      list(status = status, date = one("sign_date"), settings = one("sign_settings"), data = or_default(named("sign_data"), character(0)))
    })
    status <- if (was_signed) status else "draft"
    if (!identical(status, isolate(input$sign_status))) {
      own$expect("sign_status", status)
      updateSelectInput(session, "sign_status", selected = status)
    }
    prints <- named("data_fingerprints")
    files <- named("data_files")
    loaded_data(if (length(prints) && setequal(names(prints), names(files))) list(files = files, fingerprints = prints))
    invisible(NULL)
  }

  # the sign-off of a report, and the settings file it was made with
  report <- function(with = now()) {
    s <- isolate(signed())
    data <- with$data
    file <- tempfile(fileext = ".txt")
    on.exit(unlink(file))
    save(file, with)
    list(
      status = if (is.null(s)) "draft" else s$status, date = s$date,
      changed = if (!is.null(s)) changes(s, with$settings, data),
      prepared_by = isolate(text_input("sign_prepared_by")), reviewed_by = isolate(text_input("sign_reviewed_by")),
      comments = isolate(text_input("sign_comments")),
      data_files = data$files, data_fingerprints = data$fingerprints,
      random = settings_without_seed(with$settings), settings_fingerprint = fingerprint(with$settings),
      file_name = about$file_name, text = paste(readLines(file, warn = FALSE, encoding = "UTF-8"), collapse = "\n")
    )
  }

  netsimr_compare_server(input, output, session, about, function() {
    signed_off <- signed()
    data <- data()
    settings <- about$settings()
    list(name = NULL, settings = settings, results = results_of(settings), data = data[c("files", "fingerprints")],
         prepared_by = text_input("sign_prepared_by"), reviewed_by = text_input("sign_reviewed_by"),
         status = or_default(signed_off$status, "draft"), date = or_default(signed_off$date, ""))
  })

  # what a reactive that shows the report follows: the sign-off as it is filled in
  watch <- function() {
    for (id in c("sign_prepared_by", "sign_reviewed_by", "sign_comments")) input[[id]]
    signed()
  }

  list(setup = setup, now = now, save = save, load = load, report = report, data = data, signed = signed, watch = watch)
}

# ---------- in the reports ----------

# The status in words: a work that changed since it was reviewed or approved is a draft again.
netsimr_sign_off_status <- function(s) {
  if (identical(s$status, "draft")) return("Draft")
  when <- paste(names(netsimr_sign_statuses)[netsimr_sign_statuses == s$status], "on", netsimr_sign_date(s$date))
  if (anyNA(s$changed)) return(paste0(when, " (not checked against its data)"))
  if (length(s$changed)) {
    return(paste0("Draft: ", paste(s$changed, collapse = " and "), " changed since it was ", s$status, " on ", netsimr_sign_date(s$date)))
  }
  when
}

# The line under a report's title, when anything was filled in.
netsimr_sign_off_line <- function(s) {
  if (is.null(s) || (identical(s$status, "draft") && !any(nzchar(c(s$prepared_by, s$reviewed_by, s$comments))))) return(NULL)
  tags$p(class = "report-date", paste(c(netsimr_sign_off_status(s),
                                        if (nzchar(s$prepared_by)) paste("Prepared by", s$prepared_by),
                                        if (nzchar(s$reviewed_by)) paste("Reviewed by", s$reviewed_by)), collapse = ". "))
}

netsimr_sign_off_section <- function(s) {
  if (is.null(s)) return(NULL)
  code <- function(x) tags$code(class = "fingerprint", x)
  shown <- function(x) if (nzchar(x)) x else "Not given"
  data <- if (length(s$data_files)) {
    stats::setNames(lapply(s$data_fingerprints, code), s$data_files)
  } else list(`Data file` = "None uploaded")
  list(id = "sign-off", title = "Sign-off", content = tagList(
    if (length(s$changed) && !anyNA(s$changed)) {
      div(class = "callout sign-changed", tags$strong("Changed since the sign-off. "),
          paste0("This report is not of the work that was ", s$status, " on ", netsimr_sign_date(s$date), ": ",
                 paste(s$changed, collapse = " and "), " changed since."))
    },
    netsimr_report_settings(list(
      `Sign-off` = list(Status = netsimr_sign_off_status(s), `Prepared by` = shown(s$prepared_by), `Reviewed by` = shown(s$reviewed_by)),
      Fingerprints = c(data, list(Settings = code(s$settings_fingerprint)))
    )),
    if (nzchar(s$comments)) div(class = "table-card sign-comments", tags$h3("Comments"), tags$p(s$comments)),
    tags$p(class = "table-note", paste("The names are as typed in the tool, which does not check who signs. A fingerprint (SHA-256)",
                                       "changes when anything in the file, or in the settings, does: reports with the same",
                                       "fingerprints were made from the same data and settings."))
  ))
}

# Whether a tool's settings leave the seed of its simulations open: the switch for one is off, or its box is empty.
settings_without_seed <- function(settings) {
  if (!is.null(settings$seedSetBinary)) return(!isTRUE(settings$seedSetBinary))
  length(settings$seed) == 1 && is.na(settings$seed)
}

# The settings file as an appendix: its text, and a link that saves it.
netsimr_settings_file_section <- function(s) {
  if (is.null(s)) return(NULL)
  link <- paste0("data:text/plain;charset=utf-8,", utils::URLencode(s$text, reserved = TRUE))
  again <- if (isTRUE(s$random)) " they give this work again, but not the same simulated figures: without a seed, each run has other random numbers. Set a seed for a report that can be repeated." else
    " they give this work again."
  list(id = "settings-file", title = "Settings file", content = tagList(
    tags$p(class = "section-intro", paste0("The settings this report was made with. Loaded in the tool",
                                           if (length(s$data_files)) ", with the same data file uploaded,", again)),
    tags$p(tags$a(class = "settings-link", href = link, download = s$file_name, paste("Save as", s$file_name))),
    tags$pre(class = "settings-text", s$text)
  ))
}
