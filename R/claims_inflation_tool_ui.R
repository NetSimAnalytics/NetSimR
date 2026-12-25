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
  dot <- paste0(" ", intToUtf8(183), " ")
  column <- function(name) {
    i <- match(name, cit_columns$name)
    selectInput(cit_columns$id[i], cit_columns$label[i], choices = c("None" = ""), selectize = FALSE, width = "100%")
  }
  step <- function(title, text) tags$li(div(div(class = "sim-step-title", title), div(class = "sim-step-text", text)))
  stat <- function(icon_name, title, items) {
    div(class = "sim-stat", div(class = "sim-stat-label", icon(icon_name), title), div(class = "sim-stat-value", paste(items, collapse = dot)))
  }
  bslib::page_navbar(
    lang = "en",
    title = div(
      class = "sim-brand",
      div(class = "sim-brand-mark", icon("chart-line")),
      div(
        class = "sim-brand-text",
        tags$span(class = "sim-brand-title", "NetInflation"),
        tags$span(class = "sim-brand-subtitle", "Claims trends by NetSimR")
      )
    ),
    window_title = "NetInflation \u2013 Claims Inflation Tool",
    id = "cit_navbar",
    selected = "welcome",
    fillable = FALSE,

    navbar_options = bslib::navbar_options(bg = "#422006", theme = "dark", underline = FALSE),

    theme = netsimr_bs_theme("#a16207"),

    header = tagList(
      netsimr_tool_head("netsimr-claims-inflation-theme", netsimr_css(c("tools", "results", "analysis", "claims-inflation")), netsimr_paste_script()),
      netsimr_busy_indicators("#fde047", "#a16207")
    ),

    # ---------------------------------------------------------------- Welcome
    bslib::nav_panel(
      title = "Welcome",
      value = "welcome",
      icon = icon("house"),

      bslib::layout_columns(
        col_widths = bslib::breakpoints(sm = 12, lg = c(8, 4)),
        div(
          class = "sim-hero",
          div(class = "sim-hero-eyebrow", "NetInflation"),
          div(class = "sim-hero-title", "Claims Inflation Tool"),
          p(
            class = "sim-hero-text",
            "Do claims cost more because prices rose, because there are fewer small ones, or because of one large loss? ",
            "Split the change of the average cost, measure the trends of frequency and severity with their uncertainty, ",
            "and project the cost of the years to come."
          ),
          div(class = "d-flex flex-wrap gap-2",
              tags$button(
                type = "button",
                class = "btn btn-light",
                onclick = "document.querySelector('.navbar a[data-value=\"claims\"]').click();",
                icon("upload"), " Load the claims"
              ),
              actionButton("try_example", "Try the example", icon = icon("wand-magic-sparkles"), class = "btn btn-outline-light"))
        ),
        bslib::card(
          netsimr_card_header("route", "How it works"),
          bslib::card_body(
            tags$ol(
              class = "sim-steps",
              step("Load the claims", "A row per claim, with its date, cost and type."),
              step("Enter the exposure", "Paste it from Excel, with what is still to come of the latest periods."),
              step("Read the inflation", "Apart from the mix of claims and the large losses, by type and by size."),
              step("Project the cost", "With the trends measured or your own, and a report.")
            )
          )
        )
      ),

      bslib::layout_columns(
        col_widths = bslib::breakpoints(sm = 12, md = c(4, 4, 4)),
        stat("layer-group", "What changed", c("Inflation", "Mix of claims", "Large losses", "Years, halves or quarters")),
        stat("chart-line", "Trends", c("Frequency", "Severity", "By type", "By size", "Intervals")),
        stat("forward", "Projection", c("Claims", "Average cost", "Claims cost", "Trends for the other tools"))
      ),

      netsimr_about_card("Claims inflation tool", tagList(
        "The functions behind the tool, ", tags$code("claims_inflation()"), " and ", tags$code("project_claims()"), ", can also be used from R."))
    ),

    # ----------------------------------------------------------------- Claims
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
            column("date"),
            column("amount"),
            column("type"),
            netsimr_help("The type tells the mix of claims from the inflation: the peril, the cause or the cover. Without one, a change of the",
                         "mix passes for inflation."),
            column("claim"),
            netsimr_help("With a claim number, the rows of a claim are added up, such as its payments.")
          ),
          netsimr_settings_card(
            "sliders", "Periods and large losses", "How the claims are grouped.",
            netsimr_pill_radio("period", "Length of a period", c("Year" = "year", "Half" = "half", "Quarter" = "quarter"), "year"),
            netsimr_amount_input("large_loss", "Large losses above (optional)", value = NA, min = 0),
            numericInput("threshold_trend", "Change of this amount a year (%)", value = 5, step = 0.5),
            netsimr_help("What a claim costs above the amount is the large losses, kept apart from the inflation. It is at the prices of the latest",
                         "period and changes with the years: enter about the inflation you find.")
          ),
          netsimr_settings_card(
            "floppy-disk", "Settings file", "Keep this session's choices and restore them later.",
            downloadButton("save_settings", "Save settings", class = "btn-outline-dft"),
            fileInput("load_settings", "Load settings", accept = ".txt", placeholder = "No file selected"),
            netsimr_help("The file keeps the columns, the exposure and the factors typed in, and the choices. An uploaded file is not",
                     "kept: upload it again, and its columns are chosen as they were.")
          ),
          netsimr_sign_off_card()
        ),
        uiOutput("claims_stats"),
        bslib::card(
          netsimr_card_header("list-check", "Exposure and development", "What is known of each period besides its claims, all optional."),
          bslib::card_body(uiOutput("period_inputs"))
        ),
        bslib::card(
          netsimr_card_header("table-list", "Preview", "The first rows of the file."),
          bslib::card_body(uiOutput("preview"))
        )
      )
    ),

    # ----------------------------------------------------------- What changed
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
    ),

    # ----------------------------------------------------------------- Trends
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
    ),

    # ------------------------------------------------------------- Projection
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
            numericInput("own_inflation", "Your inflation, % a year (optional)", value = NA, step = 0.5),
            numericInput("own_frequency", "Your frequency trend, % a year (optional)", value = NA, step = 0.5),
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
        uiOutput("projection_stats"),
        netsimr_result_tabs(
          id = "projection_tabs",
          bslib::nav_panel("Cost", netsimr_plot_output("projection_plot"), uiOutput("projection_table")),
          bslib::nav_panel("Frequency and average cost", uiOutput("projection_parts"))
        )
      )
    ),

    bslib::nav_spacer(),
    bslib::nav_item(netsimr_theme_switch())
  )
}
