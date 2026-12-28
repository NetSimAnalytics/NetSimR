#' User interface of the Shiny claims inflation tool
#'
#' @description The page of the claims inflation application: a welcome tab, the claims, what
#'   changed their average cost, the trends and the projection;
#'   \code{\link{run_shiny_claims_inflation_tool}} pairs it with \code{claims_inflation_tool_Server}.
#'   Like the package's other applications, the page is built each time the
#'   application starts, not when the package is installed.
#' @param request The request of the browser, passed by shiny; not used.
#' @return The user interface of the application, a bslib navbar page.
#' @keywords internal
claims_inflation_tool_UI <- function(request) {
  netsimr_tool_page(
    cit_welcome_panel(),
    cit_claims_panel(),
    cit_change_panel(),
    cit_trends_panel(),
    cit_projection_panel(),
    id = "cit_navbar", name = "NetInflation", by = "Claims trends", title = "Claims Inflation Tool", icon_name = "chart-line",
    colours = c(bar = "#422006", accent = "#a16207", busy_dark = "#fde047", busy = "#a16207"),
    theme_key = "netsimr-claims-inflation-theme", styles = c("tools", "results", "analysis", "claims-inflation"), paste = TRUE
  )
}

# The select of a column of the claims file
cit_column_input <- function(name) {
  i <- match(name, cit_columns$name)
  selectInput(cit_columns$id[i], cit_columns$label[i], choices = c("None" = ""), selectize = FALSE, width = "100%")
}

# The Welcome tab
cit_welcome_panel <- function() {
  netsimr_welcome_panel(
    name = "NetInflation", title = "Claims Inflation Tool",
    text = c("Do claims cost more because prices rose, because there are fewer small ones, or because of one large loss? ",
             "Split the change of the average cost, measure the trends of frequency and severity with their uncertainty, ",
             "and project the cost of the years to come."),
    start = c("claims", "upload", "Load the claims"), example = "Try the example",
    steps = c("Load the claims" = "A row per claim, with its date, cost and type.",
              "Enter the exposure" = "Paste it from Excel, with what is still to come of the latest periods.",
              "Read the inflation" = "Apart from the mix of claims and the large losses, by type and by size.",
              "Project the cost" = "With the trends measured or your own, and a report."),
    covers = list(
      list("layer-group", "What changed", c("Inflation", "Mix of claims", "Large losses", "Years, halves or quarters")),
      list("chart-line", "Trends", c("Frequency", "Severity", "By type", "By size", "Intervals")),
      list("forward", "Projection", c("Claims", "Average cost", "Claims cost", "Trends for the other tools"))),
    about = "Claims inflation tool",
    note = tagList("The functions behind the tool, ", tags$code("claims_inflation()"), " and ", tags$code("project_claims()"), ", can also be used from R.")
  )
}

# The Claims tab
cit_claims_panel <- function() {
  bslib::nav_panel(
    title = "Claims",
    value = "claims",
    icon = icon("table"),

    netsimr_page_intro("Claims", "The claims, the exposure and what is still to come of the latest periods."),

    netsimr_layout(
      div(class = "netsimr-settings-stack",
        netsimr_settings_card(
          "file-arrow-up", "Data", "A row per claim, CSV, text or Excel.",
          div(class = "sim-section-label", "Source"),
          netsimr_pill_radio("source", "Source", c("Upload a file" = "upload", "Example" = "example"), "upload"),
          conditionalPanel(
            condition = "input.source == 'example'",
            netsimr_help("Nine years of simulated motor claims, the package's motor_claims_history. Nothing in it comes from a real book.")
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
          cit_column_input("date"),
          cit_column_input("amount"),
          cit_column_input("type"),
          netsimr_help("The type tells the mix of claims from the inflation: the peril, the cause or the cover. Without one, a change of the",
                       "mix passes for inflation."),
          cit_column_input("claim"),
          netsimr_help("With a claim number, the rows of a claim are added up: they must be its payments, not valuations of it.")
        ),
        netsimr_settings_card(
          "sliders", "Periods and large losses", "How the claims are grouped.",
          netsimr_pill_radio("period", "Length of a period", c("Year" = "year", "Half" = "half", "Quarter" = "quarter"), "year"),
          bslib::layout_columns(col_widths = c(6, 6), gap = "0.75rem",
                                textInput("first_period", "First period (optional)", placeholder = "Of the claims"),
                                textInput("last_period", "Last period (optional)", placeholder = "Of the claims")),
          netsimr_help("When the listing covers periods without a claim before the first or after the last one, such as 2016: they count in the frequency."),
          netsimr_amount_input("large_loss", "Large losses above (optional)", value = NA, min = 0),
          numericInput("threshold_trend", "Change of this amount a year (%)", value = 5, step = 0.5),
          netsimr_help("What a claim costs above the amount is the large losses, kept apart from the inflation. It is at the prices of the latest",
                       "period and changes with the years: enter about the inflation you find.")
        ),
        netsimr_settings_file_card(
          "The file keeps the columns, the exposure and the factors typed in, and the choices. An uploaded file is not",
          "kept: upload it again, and its columns are chosen as they were."
        ),
        netsimr_sign_off_card()
      ),
      uiOutput("claims_stats"),
      uiOutput("valuations_note"),
      bslib::card(
        netsimr_card_header("list-check", "Exposure and development", "What is known of each period besides its claims, all optional."),
        bslib::card_body(uiOutput("period_inputs"))
      ),
      bslib::card(
        netsimr_card_header("table-list", "Preview", "The first rows of the file."),
        bslib::card_body(uiOutput("preview"))
      )
    )
  )
}

# The What changed tab
cit_change_panel <- function() {
  bslib::nav_panel(
    title = "What changed",
    value = "change",
    icon = icon("layer-group"),

    netsimr_page_intro("What changed", "How much of the change of the average cost is inflation, and how much the claims themselves."),
    div(class = "mb-3", uiOutput("change_stats")),
    netsimr_result_tabs(
      id = "change_tabs",
      bslib::nav_panel("From first to last", netsimr_plot_output("steps_plot"), uiOutput("steps_table")),
      bslib::nav_panel("Index", netsimr_plot_output("index_plot", height = 400), uiOutput("index_note")),
      bslib::nav_panel("By period", uiOutput("period_table"))
    )
  )
}

# The Trends tab
cit_trends_panel <- function() {
  bslib::nav_panel(
    title = "Trends",
    value = "trends",
    icon = icon("chart-line"),

    netsimr_page_intro("Trends", "The change a year of the frequency and the cost, and how sure it is."),

    netsimr_layout(
      netsimr_settings_card(
        "sliders", "Settings", "What the trends are measured on.",
        numericInput("trend_periods", "Latest periods used (empty for all)", value = NA, min = 2, step = 1),
        textInput("exclude", "Periods left out", placeholder = "2020, 2025"),
        netsimr_help("Leave out a period that is not like those to come, such as a year of lockdowns, or one that has only begun."),
        numericInput("level", "Level of the intervals (%)", value = 90, min = 50, max = 99.9, step = 5),
        numericInput("published", "Published inflation, % a year (optional)", value = NA, step = 0.1),
        netsimr_help("Such as consumer prices or repair costs over the same periods, to see what your claims rose by above it.")
      ),
      uiOutput("unfinished_trends"),
      uiOutput("trend_stats"),
      netsimr_result_tabs(
        id = "trend_tabs",
        bslib::nav_panel(
          "Lines",
          div(class = "mt-2", style = "max-width: 18rem;",
              selectInput("measure", "Show", c("Inflation", "Average cost", "Frequency", "Claims cost"), selectize = FALSE)),
          netsimr_plot_output("line_plot", height = 400), uiOutput("trend_table")),
        bslib::nav_panel("By type", netsimr_plot_output("type_plot", height = 400), uiOutput("type_table")),
        bslib::nav_panel("By size", netsimr_plot_output("size_plot", height = 400), uiOutput("size_table")),
        bslib::nav_panel("Latest periods", uiOutput("window_table"))
      )
    )
  )
}

# The Projection tab
cit_projection_panel <- function() {
  bslib::nav_panel(
    title = "Projection",
    value = "projection",
    icon = icon("forward"),

    netsimr_page_intro("Projection", "The claims of the periods to come, and the trends for the other tools."),

    netsimr_layout(
      div(class = "netsimr-settings-stack",
        netsimr_settings_card(
          "sliders", "Assumptions", "The trends measured, unless you enter your own.",
          numericInput("ahead", "Periods to project", value = 3, min = 1, max = 40, step = 1),
          numericInput("own_inflation", "Your inflation to come, % a year (optional)", value = NA, step = 0.5),
          numericInput("own_frequency", "Your frequency trend to come, % a year (optional)", value = NA, step = 0.5),
          netsimr_help("Your own trends start at the level measured for the latest period: they do not change the past."),
          numericInput("exposure_growth", "Growth of the exposure, % a year", value = 0, step = 0.5),
          bslib::input_switch("mix_trend", "The mix of claims goes on changing", value = FALSE),
          numericInput("projection_level", "Level of the intervals (%)", value = 80, min = 50, max = 99.9, step = 5),
          netsimr_help("The past is a guide, not a promise: a trend can change, and the intervals do not allow for that."),
          uiOutput("downloads")
        ),
        netsimr_settings_card(
          "share-nodes", "For the other tools", "A settings file with the trend, to load in each.",
          uiOutput("tool_files")
        )
      ),
      uiOutput("unfinished_projection"),
      uiOutput("projection_stats"),
      netsimr_result_tabs(
        id = "projection_tabs",
        bslib::nav_panel("Cost", netsimr_plot_output("projection_plot"), uiOutput("projection_table")),
        bslib::nav_panel("Frequency and average cost", uiOutput("projection_parts"))
      )
    )
  )
}
