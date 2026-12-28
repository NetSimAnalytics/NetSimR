#' User interface of the Shiny data check tool
#'
#' @description The page of the data check application: a welcome tab, the data, the problems found in it,
#'   their fixes and the clean data;
#'   \code{\link{run_shiny_data_check_tool}} pairs it with \code{data_check_tool_Server}.
#'   Like the package's other applications, the page is built each time the
#'   application starts, not when the package is installed.
#' @param request The request of the browser, passed by shiny; not used.
#' @return The user interface of the application, a bslib navbar page.
#' @keywords internal
data_check_tool_UI <- function(request) {
  netsimr_tool_page(
    dck_welcome_panel(),
    dck_data_panel(),
    dck_problems_panel(),
    dck_fixes_panel(),
    dck_clean_panel(),
    id = "dck_navbar", name = "NetDataCheck", by = "Claims data", title = "Data Check Tool", icon_name = "clipboard-check",
    colours = c(bar = "#083344", accent = "#0e7490", busy_dark = "#67e8f9", busy = "#0e7490"),
    theme_key = "netsimr-data-check-theme", styles = c("tools", "results", "analysis", "data-check")
  )
}

# The Welcome tab
dck_welcome_panel <- function() {
  netsimr_welcome_panel(
    name = "NetDataCheck", title = "Data Check Tool",
    text = c("Every analysis rests on its data. Find the claims that are there twice, the dates that cannot be right and the amounts that do not add up, ",
             "choose what to do about each, and take away a clean file with a record of every change."),
    start = c("data", "upload", "Load the claims"), example = "Try the example",
    steps = c("Load the claims" = "A row per claim or per payment, from CSV, text or Excel.",
              "See the problems" = "With the rows they are in.",
              "Choose the fixes" = "Nothing changes until you say so.",
              "Take the clean file" = "With its record, the totals compared with the ledger's, and a report."),
    covers = list(
      list("magnifying-glass", "Checks", c("Repeated claims", "Dates", "Amounts", "Status", "Spellings")),
      list("wrench", "Fixes", c("You choose each", "A reason for each", "Every cell recorded")),
      list("scale-balanced", "Evidence", c("Control totals", "Report", "Sign-off"))),
    about = "Data check tool",
    note = tagList("The functions behind the tool, ", tags$code("check_claims()"), " and ", tags$code("clean_claims()"), ", can also be used from R.")
  )
}

# The Data tab
dck_data_panel <- function() {
  column <- function(name) {
    i <- match(name, dck_columns$name)
    selectInput(dck_columns$id[i], dck_columns$label[i], choices = c("None" = ""), selectize = FALSE, width = "100%")
  }
  pairs <- function(...) div(class = "netsimr-column-pair", lapply(c(...), column))
  bslib::nav_panel(
    title = "Data",
    value = "data",
    icon = icon("table"),

    netsimr_page_intro("Data", "The claims, and what each column of them holds."),

    netsimr_layout(
      div(class = "netsimr-settings-stack",
        netsimr_settings_card(
          "file-arrow-up", "File", "Claims as CSV, text or Excel.",
          div(class = "sim-section-label", "Source"),
          netsimr_pill_radio("source", "Source", c("Upload a file" = "upload", "Example" = "example"), "upload"),
          conditionalPanel(
            condition = "input.source == 'example'",
            netsimr_help("1,200 simulated motor claims with errors put in on purpose, the package's messy_claims. Nothing in it comes from a real book.")
          ),
          conditionalPanel(
            condition = "input.source != 'example'",
            fileInput("file", "File", accept = netsimr_data_accept, placeholder = "No file selected"),
            netsimr_private_note(),
            netsimr_file_options("header", "sep", "dec")
          )
        ),
        netsimr_settings_card(
          "table-columns", "Columns", "What each column of the file holds. The checks are of the ones chosen.",
          pairs("claim", "policy", "loss_date", "report_date", "close_date", "status", "policy_start", "policy_end", "type", "class", "valued", "paid", "outstanding", "incurred"),
          netsimr_help("The other columns stay in the clean file as they are.")
        ),
        netsimr_settings_card(
          "sliders", "Checks", "What counts as an error.",
          div(class = "sim-section-label", "Rows of the file"),
          netsimr_pill_radio("layout", "Rows of the file", c("One per claim" = "claim", "Several per claim" = "several"), "claim"),
          netsimr_help("Several: a row for each payment, or for each valuation of a claim. With valuations choose the column Valued at: the totals are then of each claim's latest, and else of all its rows."),
          textInput("as_at", "Date of the extract", placeholder = "Today"),
          netsimr_help("A claim cannot have happened, been reported or been closed after it."),
          selectInput("day_order", "Dates such as 03/04/2024", dck_day_orders, "auto", selectize = FALSE),
          numericInput("tolerance", "Paid and outstanding may be out by", value = 1, min = 0, step = 1),
          div(class = "sim-section-label mt-2", "Unusually large amounts pointed out"),
          netsimr_pill_radio("unusual", "Unusually large amounts pointed out", dck_unusual, "4.5"),
          numericInput("rare", "A type or class is rare below this many rows", value = 5, min = 0, step = 1)
        ),
        netsimr_settings_file_card(
          "The file keeps the columns, the choices, the fixes and their reasons, so the next extract can be cleaned the same way: upload it, then",
          "load the settings. The claims themselves are not kept."
        ),
        netsimr_sign_off_card()
      ),
      uiOutput("data_stats"),
      bslib::card(
        netsimr_card_header("table-columns", "Columns of the file", "How full each is, and its range."),
        bslib::card_body(uiOutput("profile"))
      ),
      bslib::card(
        netsimr_card_header("table-list", "Preview", "The first rows of the file."),
        bslib::card_body(uiOutput("preview"))
      )
    )
  )
}

# The Problems tab
dck_problems_panel <- function() {
  bslib::nav_panel(
    title = "Problems",
    value = "problems",
    icon = icon("magnifying-glass"),

    netsimr_page_intro("Problems", "What the checks found, and in which rows."),
    div(class = "mb-3", uiOutput("problem_stats")),
    uiOutput("either_note"),
    bslib::card(
      netsimr_card_header("list-check", "What was found", "The errors first."),
      bslib::card_body(uiOutput("problem_table"))
    ),
    bslib::card(
      netsimr_card_header("table-list", "The rows of a problem", "As they are in the file."),
      bslib::card_body(
        div(style = "max-width: 34rem;", selectInput("shown_problem", "Problem", choices = c("None" = ""), selectize = FALSE, width = "100%")),
        uiOutput("problem_rows"),
        uiOutput("problem_download")
      )
    )
  )
}

# The Fixes tab
dck_fixes_panel <- function() {
  bslib::nav_panel(
    title = "Fixes",
    value = "fixes",
    icon = icon("wrench"),

    netsimr_page_intro("Fixes", "What to do about each problem. Nothing is changed that you do not choose."),
    bslib::card(
      netsimr_card_header("wrench", "Problems and their fixes", "A fix is for all the rows of its problem, and the reason goes into the record."),
      bslib::card_body(
        div(class = "netsimr-downloads mt-0",
            actionButton("suggested", "Use the suggested fixes", icon = icon("wand-magic-sparkles"), class = "btn-outline-dft"),
            actionButton("leave_all", "Leave all", icon = icon("rotate-left"), class = "btn-outline-dft")),
        netsimr_help("The suggested fixes cannot do harm: they remove empty rows, totals and exact copies of a claim, and write a value the way most rows do.",
                     "The others are for you to judge."),
        uiOutput("fix_grid"),
        uiOutput("fix_note")
      )
    )
  )
}

# The Clean data tab
dck_clean_panel <- function() {
  amount <- function(name, label) netsimr_amount_input(paste0("control_", name), label, value = NA)
  bslib::nav_panel(
    title = "Clean data",
    value = "clean",
    icon = icon("clipboard-check"),

    netsimr_page_intro("Clean data", "The claims after the fixes, with the record of them."),

    netsimr_layout(
      netsimr_settings_card(
        "scale-balanced", "Control totals", "The totals the claims should have, such as the ledger's. All optional.",
        amount("claims", "Number of claims"),
        amount("paid", "Paid"),
        amount("outstanding", "Outstanding"),
        amount("incurred", "Incurred"),
        numericInput("control_tolerance", "An amount may be out by", value = 1, min = 0, step = 1),
        uiOutput("downloads")
      ),
      uiOutput("clean_stats"),
      netsimr_result_tabs(
        id = "clean_tabs",
        bslib::nav_panel("Totals", uiOutput("total_table"), netsimr_plot_output("moved_plot", height = 360)),
        bslib::nav_panel("Fixes made", uiOutput("log_table")),
        bslib::nav_panel("Cells changed", uiOutput("change_table")),
        bslib::nav_panel("Still open", uiOutput("open_table")),
        bslib::nav_panel("By year", netsimr_plot_output("years_plot", height = 380), uiOutput("years_table")),
        bslib::nav_panel("Clean file", uiOutput("clean_preview"))
      )
    )
  )
}
