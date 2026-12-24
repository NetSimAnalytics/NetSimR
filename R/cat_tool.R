##############
#Catastrophe model losses in the tools: the inputs and the reading of a loss table, for NetTreaty and NetCapital
##############

# The inputs of a catastrophe table, for the settings files of both tools
cat_settings_inputs <- c(
  cat_source = "radio", cat_type = "radio", cat_header = "switch", cat_sep = "radio", cat_dec = "radio",
  cat_loss_col = "column", cat_year_col = "column", cat_order_col = "column", cat_rate_col = "column", cat_sd_col = "column",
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
        column("cat_order_col", "Day or order in the year", TRUE),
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

# The reading of the table: `used()`, whether there is one, and `table(years)`, the year loss table, with
# `years` simulated years when it is made from events. `saved_column` gives the column a loaded settings
# file named for an input, or NULL; `scale` makes the example the size of the tool's other examples.
cat_table_server <- function(input, output, session, saved_column = function(id) NULL, scale = 1) {
  number <- function(x) if (length(x) == 1 && is.numeric(x)) as.numeric(x) else NA_real_
  used <- reactive(or_default(input$cat_source, "none") %in% c("example", "upload"))
  uploading <- reactive(identical(input$cat_source, "upload"))
  upload <- reactive(netsimr_read_upload(input, input$cat_file, list(header = "cat_header", sep = "cat_sep", dec = "cat_dec"),
                                         "Upload the event or year loss table of the catastrophe model.", min_columns = 2))
  observeEvent(upload(), {
    df <- upload()
    columns <- names(df)
    numbers <- netsimr_numeric_columns(df, or_default(input$cat_dec, "."))
    taken <- character(0)
    set <- function(id, pattern, from = numbers, none = TRUE) {
      wanted <- or_default(saved_column(id), input[[id]])
      found <- if (!is.null(wanted) && wanted %in% c(if (none) "none", columns)  && !identical(wanted, "none")) wanted else
        or_default(netsimr_guess_column(from, pattern, taken), if (none) "none" else or_default(setdiff(from, taken)[1], ""))
      if (!identical(saved_column(id), NULL) && identical(saved_column(id), "none")) found <- "none"
      if (!identical(found, "none")) taken <<- c(taken, found)
      updateSelectizeInput(session, id, choices = c(if (none) c("None" = "none"), stats::setNames(columns, columns)), selected = found)
    }
    # (the narrow names first, as "expected loss" and "exposure value" share words)
    set("cat_event_col", "^event|event.?id|^id$|^ev", columns)
    set("cat_rate_col", "rate|freq|annual.?prob", none = FALSE)
    set("cat_exposure_col", "expos|exp.?val|tiv|sum.?insured|max")
    set("cat_sd_col", "^sd|std|st.?dev|sdi|sigma|deviation")
    set("cat_sd2_col", "sdc|stddevc|std.?dev.?c|correlated")
    set("cat_year_col", "year|trial|period|simulation", none = FALSE)
    set("cat_order_col", "day|date|time|order|seq|occurrence", columns)
    set("cat_loss_col", "mean|loss|gross|ground|amount|persp|value", none = FALSE)
  })
  choice <- function(id) {
    x <- input[[id]]
    if (is.null(x) || !nzchar(x) || identical(x, "none")) NULL else x
  }
  table <- function(years) {
    seed <- number(input$cat_seed)
    seed <- if (is.finite(seed)) round(seed)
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
      netsimr_checked(tryCatch(cat_loss_table(df, "ylt", loss = choice("cat_loss_col"), year = choice("cat_year_col"), order = choice("cat_order_col"),
                                              event = choice("cat_event_col"), years = if (is.finite(model_years)) model_years), error = function(e) e))
    } else {
      validate(need(!is.null(choice("cat_rate_col")), "Choose the column of the annual rates."))
      sd <- c(choice("cat_sd_col"), choice("cat_sd2_col"))
      validate(need(is.null(sd) || !is.null(choice("cat_exposure_col")), "Choose the exposed value's column: the events' standard deviations need it. Or set the standard deviations to None."))
      netsimr_checked(tryCatch(cat_loss_table(df, "elt", loss = choice("cat_loss_col"), rate = choice("cat_rate_col"), sd = sd, exposure = if (!is.null(sd)) choice("cat_exposure_col"),
                                              event = choice("cat_event_col"), years = years, seed = seed), error = function(e) e))
    }
  }
  list(used = used, uploading = uploading, table = table,
       source = reactive(if (uploading()) or_default(input$cat_file$name, "An uploaded file") else "Example event table"))
}

# n years with the distribution of `annual`, in order of size (a copula puts them in its own order): the
# years themselves when there are n of them, and otherwise an even spread of them
cat_years_spread <- function(annual, n) if (length(annual) == n) annual else sort(annual)[ceiling((seq_len(n) - 0.5) / n * length(annual))]
