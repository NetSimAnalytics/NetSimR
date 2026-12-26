# A select of a column of an uploaded file, filled once there is one.
rch_column_input <- function(id, label = NULL) {
  labels <- stats::setNames(c(rch_columns$label, rch_plan_columns$label), c(rch_columns$id, rch_plan_columns$id))
  selectInput(id, or_default(label, labels[[id]]), choices = c("None" = ""), selectize = FALSE, width = "100%")
}

#' User interface of the Shiny rate change tool
#'
#' @description The page of the rate change monitoring application: a welcome tab, the
#'   renewals, their rate change, the price adequacy and the plan against actual;
#'   \code{\link{run_shiny_rate_change_tool}} pairs it with \code{rate_change_tool_Server}.
#'   Like the package's other applications, the page is built each time the
#'   application starts, not when the package is installed.
#' @param request The request of the browser, passed by shiny; not used.
#' @return The user interface of the application, a bslib navbar page.
#' @keywords internal
rate_change_tool_UI <- function(request) {
  netsimr_tool_page(
    rch_welcome_panel(),
    rch_renewals_panel(),
    rch_rate_panel(),
    rch_adequacy_panel(),
    rch_plan_panel(),
    id = "rch_navbar", name = "NetRateChange", by = "Rate monitoring", title = "Rate Monitoring Tool", icon_name = "arrow-trend-up",
    colours = c(bar = "#4a044e", accent = "#a21caf", busy_dark = "#f0abfc", busy = "#a21caf"),
    theme_key = "netsimr-rate-change-theme", styles = c("tools", "results", "analysis", "rate-change"), paste = TRUE
  )
}

# The columns of two figures side by side
rch_column_pair <- function(a, b, first = "Expiring", second = "Renewing") {
  div(class = "netsimr-column-pair", rch_column_input(a, first), rch_column_input(b, second))
}

# The Welcome tab
rch_welcome_panel <- function() {
  netsimr_welcome_panel(
    name = "NetRateChange", title = "Rate Monitoring Tool",
    text = c("Are the premiums up because the rates are, or because the risks grew? Split the change of a book of renewals ",
             "into exposure, limits, deductibles and the rate itself, compare the premium with the technical premium, and ",
             "the plan with what happened."),
    start = c("renewals", "upload", "Load the renewals"), example = "Try the example",
    steps = c("Load the renewals" = "A row per policy, with last year's and this year's premium and terms.",
              "Value the changes of cover" = "An exposure curve or a claim size distribution for each class.",
              "Read the rate change" = "By class, underwriter, month or any other column, with the price adequacy.",
              "Compare with the plan" = "Loss ratios and rate changes, planned and actual, and a report."),
    covers = list(
      list("scale-balanced", "Rate change", c("Share", "Term", "Exposure", "Limit", "Deductible", "RARC", "Retention")),
      list("ruler", "Changes of cover", c("Swiss Re and Lloyd's curves", "% per doubling", "LogNormal", "Pareto")),
      list("bullseye", "Plan", c("Plan against actual", "Effect of the rates", "Loss ratios at the latest rates", "Rate index"))),
    about = "Rate change tool",
    note = tagList("The functions behind the tool, ", tags$code("rate_change()"), ", ", tags$code("plan_against_actual()"), " and ", tags$code("rate_index()"),
                   ", can also be used from R.")
  )
}

# The Renewals tab
rch_renewals_panel <- function() {
  bslib::nav_panel(
    title = "Renewals",
    value = "renewals",
    icon = icon("table"),

    netsimr_page_intro("Renewals", "The policies due in the year, with their premium and terms before and after."),

    netsimr_layout(
      div(class = "netsimr-settings-stack",
        netsimr_settings_card(
          "file-arrow-up", "Data", "A row per policy, CSV, text or Excel.",
          div(class = "sim-section-label", "Source"),
          netsimr_pill_radio("source", "Source", c("Upload a file" = "upload", "Example" = "example"), "upload"),
          conditionalPanel(
            condition = "input.source == 'example'",
            netsimr_help("600 simulated policies of three classes, the package's renewal_book. Nothing in it comes from a real book.")
          ),
          conditionalPanel(
            condition = "input.source != 'example'",
            fileInput("file", "File", accept = netsimr_data_accept, placeholder = "No file selected"),
            netsimr_private_note(),
            netsimr_file_options("header", "sep", "dec")
          )
        ),
        netsimr_settings_card(
          "table-columns", "Columns", "What each column of the file holds.",
          div(class = "sim-section-label", "Premium"),
          rch_column_pair("col_expiring_premium", "col_renewing_premium"),
          rch_column_input("col_technical_premium", "Technical premium (optional)"),
          netsimr_help("A policy without an expiring premium is new; one without a renewing premium has lapsed."),
          rch_column_input("col_currency", "Currency (optional)"),
          uiOutput("exchange_inputs"),
          tags$hr(class = "sim-divider"),
          div(class = "sim-section-label", "Your share, such as the signed line (optional)"),
          rch_column_pair("col_expiring_share", "col_renewing_share"),
          div(class = "sim-section-label", "Length of the policy, such as its months (optional)"),
          rch_column_pair("col_expiring_term", "col_renewing_term"),
          netsimr_help("The premiums are those of your share and of the whole term. If either changed and is not chosen here, its change",
                       "passes for a change of the rate."),
          div(class = "sim-section-label", "Exposure (optional)"),
          rch_column_pair("col_expiring_exposure", "col_renewing_exposure"),
          div(class = "sim-section-label", "Limit, in excess of the deductible (optional)"),
          rch_column_pair("col_expiring_limit", "col_renewing_limit"),
          div(class = "sim-section-label", "Deductible (optional)"),
          rch_column_pair("col_expiring_deductible", "col_renewing_deductible"),
          rch_column_input("col_other_change", "Other changes of the cover (optional)"),
          conditionalPanel(
            condition = "input.col_other_change != ''",
            netsimr_pill_radio("other_units", "Other changes are written as",
                               c("Shares (0.05)" = "share", "Percentages (5)" = "percent", "Factors (1.05)" = "factor"), "share"),
            netsimr_help("What the change is worth: -3%, or a factor of 0.97, for an exclusion worth 3% of the premium.")
          ),
          tags$hr(class = "sim-divider"),
          div(class = "sim-section-label", "Details (optional)"),
          rch_column_input("col_class"),
          rch_column_input("col_date"),
          rch_column_input("col_policy")
        ),
        netsimr_settings_file_card(
          "The file keeps the columns, how each class is valued and the plan typed in. An uploaded file is not",
          "kept: upload it again, and its columns are chosen as they were."
        ),
        netsimr_sign_off_card()
      ),
      uiOutput("renewals_stats"),
      bslib::card(
        netsimr_card_header("ruler", "Changes of limit and deductible", "How a change of the cover is valued in each class."),
        bslib::card_body(uiOutput("term_inputs"))
      ),
      uiOutput("problems_card"),
      bslib::card(
        netsimr_card_header("table-list", "Preview", "The first rows of the file."),
        bslib::card_body(uiOutput("preview"))
      )
    )
  )
}

# The Rate change tab
rch_rate_panel <- function() {
  bslib::nav_panel(
    title = "Rate change",
    value = "rate",
    icon = icon("scale-balanced"),

    netsimr_page_intro("Rate change", "How much of the change of the premium is the rate, and how much the risk."),

    netsimr_layout(
      div(class = "netsimr-settings-stack",
        netsimr_settings_card(
          "sliders", "Results", "How the figures are shown.",
          selectInput("segment", "Show the figures by", choices = c("Load the renewals first" = ""), selectize = FALSE),
          netsimr_help("The rate change of several policies is their premium over the premium at last year's rates for this",
                   "year's risks, so a large policy counts for more."),
          netsimr_help("Claims inflation is not in it: a rate change below inflation is a fall in real terms."),
          uiOutput("downloads")
        )
      ),
      uiOutput("rate_stats"),
      netsimr_result_tabs(
        id = "rate_tabs",
        bslib::nav_panel("What changed", netsimr_plot_output("steps_plot"), uiOutput("steps_table")),
        bslib::nav_panel("By segment", netsimr_plot_output("segment_plot", height = 400), uiOutput("segment_table")),
        bslib::nav_panel("Spread", netsimr_plot_output("spread_plot", height = 400), uiOutput("spread_note")),
        bslib::nav_panel("Largest changes", uiOutput("largest"))
      )
    )
  )
}

# The Price adequacy tab
rch_adequacy_panel <- function() {
  bslib::nav_panel(
    title = "Price adequacy",
    value = "adequacy",
    icon = icon("bullseye"),

    netsimr_page_intro("Price adequacy", "The premium charged against the technical premium, for renewals and new business."),

    netsimr_layout(
      netsimr_settings_card(
        "sliders", "Results", "How the figures are shown.",
        selectInput("adequacy_segment", "Show the figures by", choices = c("Load the renewals first" = ""), selectize = FALSE),
        netsimr_help("100% is the technical premium. Rates can rise and still be too low, and fall and still be enough.")
      ),
      uiOutput("adequacy_stats"),
      netsimr_result_tabs(
        id = "adequacy_tabs",
        bslib::nav_panel("By segment", netsimr_plot_output("adequacy_plot", height = 400), uiOutput("adequacy_table")),
        bslib::nav_panel("With the rate change", netsimr_plot_output("scatter_plot"), uiOutput("scatter_note"))
      )
    )
  )
}

# The Plan against actual tab
rch_plan_panel <- function() {
  bslib::nav_panel(
    title = "Plan against actual",
    value = "plan",
    icon = icon("clipboard-list"),

    netsimr_page_intro("Plan against actual", "The planned loss ratios and rate changes, and what happened."),

    netsimr_layout(
      div(class = "netsimr-settings-stack",
        netsimr_settings_card(
          "file-arrow-up", "Plans and results", "A row per underwriting year, and class.",
          div(class = "sim-section-label", "Source"),
          netsimr_pill_radio("plan_source", "Source", c("Enter or paste" = "enter", "Upload a file" = "upload", "Example" = "example"), "enter"),
          conditionalPanel(
            condition = "input.plan_source == 'enter'",
            div(class = "netsimr-column-pair",
                numericInput("plan_first", "First year", value = as.integer(format(Sys.Date(), "%Y")) - 8L, min = 1950, max = 2100, step = 1),
                numericInput("plan_years", "Number of years", value = 8, min = 2, max = rch_max_years, step = 1))
          ),
          conditionalPanel(
            condition = "input.plan_source == 'upload'",
            fileInput("plan_file", "File", accept = netsimr_data_accept, placeholder = "No file selected"),
            netsimr_private_note(),
            netsimr_file_options("plan_header", "plan_sep", "plan_dec"),
            tags$hr(class = "sim-divider"),
            div(class = "sim-section-label", "Columns"),
            rch_column_pair("plan_col_year", "plan_col_premium", "Year", "Premium"),
            rch_column_pair("plan_col_plan_lr", "plan_col_actual_lr", "Planned loss ratio", "Actual loss ratio"),
            rch_column_pair("plan_col_plan_rate", "plan_col_actual_rate", "Planned rate change", "Achieved rate change"),
            rch_column_input("plan_col_class", "Class (optional)"),
            div(class = "sim-section-label", "Loss ratios and rate changes are written as"),
            netsimr_pill_radio("plan_units", "Written as", c("Shares (0.65)" = "share", "Percentages (65)" = "percent"), "share")
          ),
          conditionalPanel(
            condition = "input.plan_source == 'example'",
            netsimr_help("Nine made-up years of three classes, the package's plan_history.")
          )
        ),
        netsimr_settings_card(
          "forward", "Next year", "For the loss ratio indicated for the next plan.",
          numericInput("plan_trend", "Claims trend a year, %", value = 4, step = 0.5),
          numericInput("plan_next", "Planned rate change, %", value = 0, step = 0.5),
          netsimr_help("The trend is the growth of the claims over that of the exposure. It is an assumption: the figures at",
                   "the latest rates depend on it."),
          uiOutput("plan_downloads")
        )
      ),
      conditionalPanel(
        condition = "input.plan_source == 'enter'",
        bslib::card(
          netsimr_card_header("list-check", "By year", "The premium, and the loss ratios and rate changes in %."),
          bslib::card_body(uiOutput("plan_inputs"))
        )
      ),
      uiOutput("plan_stats"),
      netsimr_result_tabs(
        id = "plan_tabs",
        bslib::nav_panel("Loss ratios", uiOutput("plan_class_choice"), netsimr_plot_output("plan_plot", height = 400), uiOutput("plan_year_table")),
        bslib::nav_panel("Difference", netsimr_plot_output("difference_plot", height = 400), uiOutput("difference_note")),
        bslib::nav_panel("By class", uiOutput("plan_class_table")),
        bslib::nav_panel("Rate index", netsimr_plot_output("index_plot", height = 400), uiOutput("index_table"))
      )
    )
  )
}
