##############
#Catastrophe model losses in the tools: the inputs and the reading of a loss table, for NetTreaty and NetCapital
##############

# The inputs of a catastrophe table, for the settings files of both tools
cat_settings_inputs <- c(
  cat_source = "radio", cat_type = "radio", cat_header = "switch", cat_sep = "radio", cat_dec = "radio",
  cat_loss_col = "column", cat_year_col = "column", cat_rate_col = "column", cat_sd_col = "column",
  cat_sd2_col = "column", cat_exposure_col = "column", cat_event_col = "column", cat_model_years = "numeric", cat_seed = "numeric",
  cat_retention = "numeric", cat_limit = "numeric", cat_reinstatements = "numeric"
)

# The settings of a tool without those of a part that is not used, so that a work approved before the
# part was added is still the work approved
settings_without_part <- function(values, prefix, used) if (used) values else values[!startsWith(or_default(names(values), character(0)), prefix)]

# An event loss table of an invented portfolio: 400 events, each with a rate of 1 in 200 years (two
# events a year), the largest of about 66 million times `scale`
cat_example_table <- function(scale = 1) {
  size <- signif(3e5 * scale * (400 / seq_len(400))^0.9, 3)
  data.frame(event = sprintf("EV%03d", seq_len(400)), rate = 0.005, mean_loss = size, sd = signif(0.5 * size, 3), exposure = signif(6 * size, 3))
}

# The inputs of the table: where it comes from, its kind and its columns. `years` adds the number of
# years to simulate (NetCapital uses its own number of simulations).
cat_table_inputs <- function(years = TRUE) {
  column <- function(id, label, none = FALSE) {
    selectizeInput(id, label, choices = if (none) c("None" = "none"), selected = if (none) "none", options = list(placeholder = "Upload a data file first"))
  }
  tagList(
    div(class = "sim-section-label", "Catastrophe table"),
    netsimr_pill_radio("cat_source", "Catastrophe table", c("None" = "none", "Example" = "example", "Upload" = "upload"), "none"),
    conditionalPanel(
      condition = "input.cat_source == 'upload'",
      div(class = "sim-section-label mt-2", "Kind of table"),
      netsimr_pill_radio("cat_type", "Kind of table", c("Events (ELT)" = "elt", "Years (YLT)" = "ylt"), "elt"),
      fileInput("cat_file", "File", accept = netsimr_data_accept, placeholder = "No file selected"),
      netsimr_private_note(),
      netsimr_file_options("cat_header", "cat_sep", "cat_dec"),
      column("cat_loss_col", "Loss (the mean, in an event table)"),
      conditionalPanel(
        condition = "input.cat_type == 'ylt'",
        column("cat_year_col", "Simulated year"),
        numericInput("cat_model_years", "Years the model ran (empty for the last year of the file)", value = NA, min = 1, step = 1000),
        netsimr_help("The years without an event are often left out of the file: give the number the model ran, or the average",
                     "annual loss is too high.")
      ),
      conditionalPanel(
        condition = "input.cat_type == 'elt'",
        column("cat_rate_col", "Annual rate"),
        column("cat_sd_col", "Standard deviation", TRUE),
        column("cat_sd2_col", "Second standard deviation (correlated)", TRUE),
        column("cat_exposure_col", "Exposed value (needed with a standard deviation)", TRUE)
      ),
      column("cat_event_col", "Event identifier", TRUE)
    ),
    conditionalPanel(
      condition = if (years) "input.cat_source == 'example' || (input.cat_source == 'upload' && input.cat_type == 'elt')" else "false",
      netsimr_amount_input("cat_years", "Years to simulate from the events", value = 50000, min = 1000, max = 1e6)
    ),
    conditionalPanel(
      condition = "input.cat_source == 'example' || (input.cat_source == 'upload' && input.cat_type == 'elt')",
      numericInput("cat_seed", "Seed of the events (optional)", value = 1, min = 0, step = 1)
    )
  )
}

# The columns of a catastrophe model's table by the names the models give them: `numbers` are those of
# numbers and `type` the kind of table. Only the columns of that kind are looked for, each is taken once,
# and one that is needed and not found is left empty for the user to choose, as a wrong one would be read
# without an error. The losses may be the one column of numbers that is left.
cat_optional_columns <- c("cat_event_col", "cat_exposure_col", "cat_sd_col", "cat_sd2_col")
cat_guess_columns <- function(columns, numbers, type) {
  taken <- character(0)
  find <- function(pattern, from = numbers, missing = "none") {
    found <- or_default(netsimr_guess_column(from, pattern, taken), missing)
    taken <<- c(taken, found)
    found
  }
  # (the narrow names first, as "expected loss" and "exposure value" share words)
  out <- list(cat_event_col = find("^event|event.?id|^id$|^ev", columns))
  elt <- identical(type, "elt")
  out$cat_rate_col <- if (elt) find("rate|freq|annual.?prob", missing = "") else ""
  out$cat_exposure_col <- if (elt) find("expos|exp.?val|tiv|sum.?insured|max") else "none"
  out$cat_sd2_col <- if (elt) find("sdc|stddevc|std.?dev.?c|correlated") else "none"
  out$cat_sd_col <- if (elt) find("^sd|std|st.?dev|sdi|sigma|deviation") else "none"
  out$cat_year_col <- if (elt) "" else find("year|trial|period|simulation", missing = "")
  loss <- find("mean|loss|gross|ground|amount|persp|value", missing = "")
  # (a day in the year is not a loss)
  left <- setdiff(numbers[!grepl("day|date|time|order|seq|occurrence", numbers, ignore.case = TRUE)], taken)
  out$cat_loss_col <- if (!nzchar(loss) && length(left) == 1) left else loss
  out
}

# The reading of the table: `used()`, whether there is one, and `table(years)`, the year loss table, with
# `years` simulated years when it is made from events. `saved_column` gives the column a loaded settings
# file named for an input, or NULL; `scale` makes the example the size of the tool's other examples.
cat_table_server <- function(input, output, session, saved_column = function(id) NULL, scale = 1) {
  number <- netsimr_input_number
  used <- reactive(or_default(input$cat_source, "none") %in% c("example", "upload"))
  uploading <- reactive(identical(input$cat_source, "upload"))
  upload <- reactive(netsimr_read_upload(input, input$cat_file, list(header = "cat_header", sep = "cat_sep", dec = "cat_dec"),
                                         "Upload the event or year loss table of the catastrophe model.", min_columns = 2))
  # the columns: the user's own choice, then a loaded settings file's, then a guess. `placed` is what
  # the tool chose, so that another value in an input is known as the user's; a file loaded since counts
  # as a new start
  placed <- new.env(parent = emptyenv())
  place_columns <- function() {
    df <- upload()
    loads <- or_default(session$userData$netsimr_settings_loaded, 0)
    columns <- names(df)
    guess <- cat_guess_columns(columns, netsimr_numeric_columns(df, or_default(input$cat_dec, ".")), or_default(input$cat_type, "elt"))
    for (id in names(guess)) {
      optional <- id %in% cat_optional_columns
      valid <- function(x) !is.null(x) && x %in% c(if (optional) "none", columns)
      saved <- saved_column(id)
      before <- placed[[id]]
      current <- input[[id]]
      by_user <- !is.null(before) && identical(loads, before$loads) && !identical(current, before$column)
      column <- if (by_user && valid(current)) current else if (valid(saved)) saved else guess[[id]]
      assign(id, list(column = column, loads = loads), envir = placed)
      updateSelectizeInput(session, id, choices = c(if (optional) c("None" = "none"), stats::setNames(columns, columns)), selected = column)
    }
  }
  observeEvent(list(upload(), input$cat_type), place_columns())
  # a settings file loaded with the table already on the page (after the tool has read the file, which the
  # priority sees to)
  observeEvent(input$load_settings, place_columns(), priority = -1)
  choice <- function(id) {
    x <- input[[id]]
    if (is.null(x) || !nzchar(x) || identical(x, "none")) NULL else x
  }
  table <- function(years) {
    seed <- netsimr_input_seed(input$cat_seed)
    if (!isTRUE(uploading())) {
      return(cat_loss_table(cat_example_table(scale), "elt", loss = "mean_loss", rate = "rate", sd = "sd", exposure = "exposure", event = "event", years = years, seed = seed))
    }
    df <- upload()
    # the numbers in the file's decimal mark
    for (id in c("cat_loss_col", "cat_year_col", "cat_rate_col", "cat_sd_col", "cat_sd2_col", "cat_exposure_col")) {
      name <- choice(id)
      if (!is.null(name) && name %in% names(df)) df[[name]] <- netsimr_as_numeric(df[[name]], or_default(input$cat_dec, "."))
    }
    validate(need(!is.null(choice("cat_loss_col")) && choice("cat_loss_col") %in% names(df), "Choose the column of the losses."))
    if (identical(input$cat_type, "ylt")) {
      validate(need(!is.null(choice("cat_year_col")), "Choose the column of the simulated year."))
      model_years <- number(input$cat_model_years)
      netsimr_checked(cat_loss_table(df, "ylt", loss = choice("cat_loss_col"), year = choice("cat_year_col"),
                                     event = choice("cat_event_col"), years = if (is.finite(model_years)) model_years))
    } else {
      validate(need(!is.null(choice("cat_rate_col")), "Choose the column of the annual rates."))
      sd <- c(choice("cat_sd_col"), choice("cat_sd2_col"))
      validate(need(is.null(sd) || !is.null(choice("cat_exposure_col")), "Choose the exposed value's column: the events' standard deviations need it. Or set the standard deviations to None."))
      netsimr_checked(cat_loss_table(df, "elt", loss = choice("cat_loss_col"), rate = choice("cat_rate_col"), sd = sd, exposure = if (!is.null(sd)) choice("cat_exposure_col"),
                                     event = choice("cat_event_col"), years = years, seed = seed))
    }
  }
  list(used = used, uploading = uploading, table = table,
       source = reactive(if (uploading()) or_default(input$cat_file$name, "An uploaded file") else "Example event table"))
}

# n years with the distribution of `annual`, in order of size (a copula puts them in its own order): the
# years themselves when there are n of them, an even spread of them when there are fewer, and the averages
# of n equal parts of them when there are more, as leaving years out would lose the largest ones
cat_years_spread <- function(annual, n) {
  m <- length(annual)
  if (m == n) return(annual)
  x <- sort(annual)
  if (m < n) return(x[ceiling((seq_len(n) - 0.5) / n * m)])
  # (a year on the border of two parts is shared between them)
  parts <- stats::approx(0:m, c(0, cumsum(x)), seq(0, m, length.out = n + 1), rule = 2)$y
  diff(parts) * n / m
}
