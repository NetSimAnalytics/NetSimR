#' Script for the formula column chips: clicking a column adds it to the formula
#'
#' @noRd
glm_formula_chips_js <- "
(function () {
  document.addEventListener('click', function (event) {
    var chip = event.target.closest && event.target.closest('.glm-chip');
    if (!chip) return;
    var area = document.getElementById('formula');
    if (!area) return;
    var term = chip.getAttribute('data-term');
    var current = area.value.replace(/\\s+$/, '');
    var endsWithOperator = /[+*:~(\\-]$/.test(current);
    area.value = current === '' ? term : current + (endsWithOperator ? ' ' : ' + ') + term;
    if (window.jQuery) window.jQuery(area).trigger('change');
    area.focus();
  });
})();
"

#' User interface of the Shiny GLM fitting tool
#'
#' @description Builds the pages of the GLM fitting tool: Welcome, Data, Model,
#'   Actual vs predicted, Validation, Rates, Rate impact, Model card and Save & load, with the theme switch.
#'
#' @details A function of the request, so that it is built when the app starts,
#'   after every helper of the package is defined.
#' @param request The request, supplied by shiny.
#' @return The user interface of the application, a bslib navbar page.
#' @keywords internal
GLMFittingToolUI <- function(request) {
  bslib::page_navbar(
    lang = "en",
    title = div(
      class = "sim-brand",
      div(class = "sim-brand-mark", icon("chart-line")),
      div(
        class = "sim-brand-text",
        tags$span(class = "sim-brand-title", "NetGLM"),
        tags$span(class = "sim-brand-subtitle", "GLM fitting by NetSimR")
      )
    ),
    window_title = "NetGLM \u2013 GLM Fitting Tool",
    id = "main_navbar",
    selected = "welcome",
    fillable = FALSE,

    navbar_options = bslib::navbar_options(
      bg = "#042f2e",
      theme = "dark",
      underline = FALSE
    ),

    theme = netsimr_bs_theme("#0d9488", code = TRUE),

    header = tagList(
      netsimr_tool_head("netsimr-glm-fitting-theme", netsimr_css(c("tools", "results", "analysis", "glm")), code = TRUE, amount_inputs = FALSE),
      #tells the server which theme is showing, so the chart is drawn in matching colours
      tags$script(HTML(glm_formula_chips_js)),
      netsimr_busy_indicators("#2dd4bf", "#0d9488")
    ),

    # -------------------------------------------------------------- Welcome
    bslib::nav_panel(
      title = "Welcome",
      value = "welcome",
      icon = icon("house"),

      bslib::layout_columns(
        col_widths = bslib::breakpoints(sm = 12, lg = c(8, 4)),

        div(
          class = "sim-hero",
          div(class = "sim-hero-eyebrow", "NetGLM"),
          div(class = "sim-hero-title", "GLM Fitting Tool"),
          p(
            class = "sim-hero-text",
            paste0("Import data from a file", if (!netsimr_in_browser()) " or a database", ", fit generalised linear models, "),
            "compare formulas side by side and check actual against predicted ",
            "values across any explanatory variable."
          ),
          div(class = "d-flex flex-wrap gap-2",
              tags$button(
                type = "button",
                class = "btn btn-light",
                onclick = "document.querySelector('.navbar a[data-value=\"data\"]').click();",
                icon("upload"), " Import data"
              ),
              actionButton("try_example", "Try an example", icon = icon("wand-magic-sparkles"), class = "btn btn-outline-light"))
        ),

        bslib::card(
          netsimr_card_header("route", "How it works"),
          bslib::card_body(
            tags$ol(
              class = "sim-steps",
              tags$li(div(div(class = "sim-step-title", "Import"),
                          div(class = "sim-step-text", if (netsimr_in_browser()) "A CSV or Excel file, or the example." else {
                                "A CSV or Excel file, or a query on SQLite, SQL Server or PostgreSQL."
                              }))),
              tags$li(div(div(class = "sim-step-title", "Fit"),
                          div(class = "sim-step-text", "Choose the response, family, link, offset, weights and formula."))),
              tags$li(div(div(class = "sim-step-title", "Compare"),
                          div(class = "sim-step-text", "Store two models and compare their AIC, or let stepwise selection suggest the terms."))),
              tags$li(div(div(class = "sim-step-title", "Validate"),
                          div(class = "sim-step-text", "Hold out rows for testing: deviance, Gini, lift and double lift charts."))),
              tags$li(div(div(class = "sim-step-title", "Check and export"),
                          div(class = "sim-step-text", "Actual against predicted, the rate table, and scores for a new file."))),
              tags$li(div(div(class = "sim-step-title", "Weigh the impact"),
                          div(class = "sim-step-text", "Who gets what change of premium in force, with caps and floors.")))
            )
          )
        )
      ),

      bslib::layout_columns(
        col_widths = bslib::breakpoints(sm = 12, md = c(4, 4, 4)),
        div(
          class = "sim-stat",
          div(class = "sim-stat-label", icon("database"), "Data sources"),
          div(class = "sim-stat-value", paste(c("CSV", "Excel", if (!netsimr_in_browser()) c("SQLite", "SQL Server", "PostgreSQL")),
                                              collapse = paste0(" ", intToUtf8(183), " ")))
        ),
        div(
          class = "sim-stat",
          div(class = "sim-stat-label", icon("sitemap"), "Model families"),
          div(class = "sim-stat-value", paste(c("Gaussian", "Poisson", "Binomial", "Gamma", "Inverse Gaussian", "Tweedie"),
                                              collapse = paste0(" ", intToUtf8(183), " ")))
        ),
        div(
          class = "sim-stat",
          div(class = "sim-stat-label", icon("file-export"), "Exports"),
          div(class = "sim-stat-value", paste(c("Model (RDS)", "Rate table (CSV)", "Scored data (CSV)"),
                                              collapse = paste0(" ", intToUtf8(183), " ")))
        )
      ),

      netsimr_about_card("GLM fitting tool", tagList(
        "The Tweedie family of the tool, ", tags$code("tweedie_family()"), ", can also be used with ", tags$code("glm()"), " in R."))
    ),

    # ----------------------------------------------------------------- Data
    bslib::nav_panel(
      title = "Data",
      value = "data",
      icon = icon("table"),

      netsimr_page_intro("Data", if (netsimr_in_browser()) "Import a CSV or Excel file, or an example." else {
        "Import a CSV or Excel file, an example, or the result of a database query."
      }),

      netsimr_layout(
        netsimr_settings_card(
          "file-import", "Import", "Choose where the data comes from.",
          div(class = "sim-section-label", "Source"),
          div(class = "pill-radio",
              #(a web browser cannot reach a database)
              radioButtons("data_source", NULL,
                           c("CSV or Excel file" = "CSV File", if (!netsimr_in_browser()) c("Database" = "Database"),
                             "Example" = "Example"),
                           "CSV File", inline = TRUE)),
          conditionalPanel(
            condition = "input.data_source == 'Example'",
            netsimr_help("10,000 simulated motor policies (motor_policies): age, region, vehicle, its value, exposure, ",
                     "and the year's claim count and cost.")
          ),

          conditionalPanel(
            condition = "input.data_source == 'CSV File'",
            fileInput("csv_file", "File", accept = netsimr_data_accept, placeholder = "No file selected"),
            netsimr_private_note(),
            netsimr_file_options("csv_header", "csv_sep", "csv_dec", "csv_quote")
          ),

          conditionalPanel(
            condition = "input.data_source == 'Database'",
            selectInput("db_type", "Database type", choices = c("SQLite", "SQL Server", "PostgreSQL")),
            conditionalPanel(
              condition = "input.db_type != 'SQLite'",
              textInput("db_host", "Host", "localhost")
            ),
            textInput("db_name", "Database name (the file path for SQLite)", "public"),
            conditionalPanel(
              condition = "input.db_type == 'PostgreSQL'",
              textInput("db_port", "Port (optional)", "", placeholder = "Default port")
            ),
            conditionalPanel(
              condition = "input.db_type == 'SQL Server'",
              bslib::input_switch("windows_auth", "Windows authentication", value = FALSE)
            ),
            conditionalPanel(
              condition = "input.db_type != 'SQLite' && (input.db_type != 'SQL Server' || !input.windows_auth)",
              textInput("db_user", "User", ""),
              passwordInput("db_password", "Password", "")
            ),
            textAreaInput("sql_query", "SQL query", "SELECT * FROM your_table", rows = 5, width = "100%"),
            netsimr_help("The password is used for this connection only; it is never saved with the settings.")
          ),

          actionButton("submit", "Import data", icon = icon("file-import"), class = "btn-run mt-2")
        ),
        uiOutput("data_overview"),
        bslib::card(
          netsimr_card_header("table-list", "Preview", "The first rows of the imported data."),
          bslib::card_body(uiOutput("selected_input_data_table"))
        )
      )
    ),

    # ---------------------------------------------------------------- Model
    bslib::nav_panel(
      title = "Model",
      value = "model",
      icon = icon("sliders"),

      netsimr_page_intro("Model", "Fit a generalised linear model to the imported data."),

      netsimr_layout(
        tagList(
          netsimr_settings_card(
            "sliders", "Model", "Response, distribution and formula.",
            netsimr_column_select("response_variable", "Response"),
            div(
              class = "param-grid-2",
              selectInput("glm_distribution", "Family",
                          c("Gaussian" = "gaussian", "Poisson" = "poisson", "Binomial" = "binomial",
                            "Gamma" = "Gamma", "Inverse Gaussian" = "inverse.gaussian", "Tweedie" = "tweedie"),
                          selected = "gaussian"),
              selectInput("link_function", "Link", glm_family_links$gaussian, selected = "identity")
            ),
            conditionalPanel(
              condition = "input.glm_distribution == 'tweedie'",
              numericInput("tweedie_power", "Variance power", value = 1.5, min = 1.05, max = 1.95, step = 0.05),
              netsimr_help("Between 1 and 2: a compound Poisson-Gamma model of the loss cost, zero for most rows. ",
                       "Near 1 it behaves like a model of the claim count, near 2 like a model of the amount. ",
                       "Tweedie models have no AIC: compare those with the same variance power by their test deviance on the Validation tab (each power has a deviance on a scale of its own).")
            ),
            div(
              class = "param-grid-2",
              selectInput("offset", "Offset", choices = c("None")),
              selectInput("weights", "Weights", choices = c("None"))
            ),
            conditionalPanel(
              condition = "input.offset != 'None'",
              bslib::input_switch("offset_log", "Offset is the log of this column", value = TRUE),
              netsimr_help("With a log link, the offset of an exposure column is its log. ",
                       "Turn this off if the column already holds the offset.")
            ),
            textAreaInput("formula", "Explanatory terms", rows = 4, width = "100%",
                          placeholder = "e.g. age + region + log(sum_insured)"),
            uiOutput("formula_lhs"),
            uiOutput("formula_columns", class = "glm-chips"),
            netsimr_help("Click a column to add it. Use + between terms, * for interactions (age * region), ",
                     "and 1 for an intercept-only model. A smooth curve: ns(age, df = 4); bands with breaks you choose: ",
                     "cut(age, c(17, 25, 35, 50, 65, 100)), which predicts new data in the same bands. ",
                     "The terms may only use the data's columns, numbers, ",
                     "+ - * : / ^ and ", glm_formula_functions_text(), "; nothing else is run."),
            div(class = "sim-section-label mt-2", "Hold out for testing"),
            div(class = "pill-radio", radioButtons("holdout_share", NULL, glm_holdout_choices, "0", inline = TRUE)),
            conditionalPanel(
              condition = "input.holdout_share != '0'",
              numericInput("holdout_seed", "Seed", value = 1, min = 1, step = 1),
              netsimr_help("The model is fitted to the other rows; the Validation tab measures it on the rows held out. ",
                       "The same seed holds out the same rows.")
            ),
            actionButton("fit_model", "Fit model", icon = icon("play"), class = "btn-run mt-3")
          ),
          bslib::card(
            class = "mt-3",
            netsimr_card_header("download", "Downloads", "For the fitted model."),
            bslib::card_body(uiOutput("model_downloads"))
          )
        ),
        uiOutput("model_stats"),
        netsimr_result_tabs(
          id = "model_results_tabs",
          bslib::nav_panel("Coefficients", uiOutput("coefficients_table")),
          bslib::nav_panel("Significance", uiOutput("term_tests_table")),
          bslib::nav_panel("Summary", verbatimTextOutput("model_summary"))
        ),
        bslib::card(
          netsimr_card_header("layer-group", "Stored models", "Store the fitted model in a slot to compare it with another."),
          bslib::card_body(
            div(
              class = "glm-slots",
              lapply(1:2, function(i) {
                div(
                  class = "glm-slot",
                  div(class = "glm-slot-title", paste("Model", i)),
                  div(class = "glm-slot-body", uiOutput(paste0("aic_output_", i))),
                  div(
                    class = "glm-slot-buttons",
                    actionButton(paste0("save_formula_", i), "Store fitted", icon = icon("floppy-disk"), class = "btn-outline-dft"),
                    actionButton(paste0("load_formula_", i), "Load", icon = icon("arrow-rotate-left"), class = "btn-outline-dft")
                  )
                )
              })
            )
          )
        ),
        bslib::card(
          netsimr_card_header("wand-magic-sparkles", "Variable selection",
                          "Stepwise by AIC or BIC, or penalised: the lasso, the elastic net or ridge."),
          bslib::card_body(
            div(class = "sim-section-label", "Method"),
            div(class = "pill-radio",
                radioButtons("select_criterion", NULL,
                             c("Stepwise AIC" = "AIC", "Stepwise BIC" = "BIC", "Lasso" = "lasso",
                               "Elastic net" = "elastic", "Ridge" = "ridge"), "AIC", inline = TRUE)),
            selectizeInput("select_candidates", "Columns it may add", choices = NULL, multiple = TRUE,
                           options = list(placeholder = "Every column that can be a predictor")),
            actionButton("run_selection", "Suggest terms", icon = icon("wand-magic-sparkles"), class = "btn-outline-dft"),
            div(class = "mt-3", uiOutput("selection_result"))
          )
        ),
        bslib::card(
          netsimr_card_header("grip-lines-vertical", "Bands of a number", "The limits that separate its experience best, for a tariff in bands."),
          bslib::card_body(
            div(
              class = "param-grid-2",
              selectInput("bands_column", "Column", choices = NULL),
              numericInput("bands_count", "Most bands", value = 6, min = 2, max = 20, step = 1)
            ),
            actionButton("suggest_bands", "Suggest bands", icon = icon("wand-magic-sparkles"), class = "btn-outline-dft"),
            div(class = "mt-3", uiOutput("bands_result"))
          )
        )
      )
    ),

    # ---------------------------------------------------- Actual vs predicted
    bslib::nav_panel(
      title = "Actual vs predicted",
      value = "visualisation",
      icon = icon("chart-column"),

      netsimr_page_intro("Actual vs predicted",
                     "Compare the actual and predicted response across the bands of an explanatory variable."),

      netsimr_layout(
        netsimr_settings_card(
          "sliders", "Settings", "Choose the variable to band by.",
          selectInput("visualize_variable", "Explanatory variable", choices = c("None")),
          sliderInput("number_of_bands_input", "Number of bands for numeric variables",
                      min = glm_band_range[1], max = glm_band_range[2], value = 10),
          div(class = "sim-section-label", "Bands"),
          div(class = "pill-radio",
              radioButtons("band_method", NULL, c("Equal counts" = "quantile", "Equal width" = "width"),
                           "quantile", inline = TRUE)),
          uiOutput("avp_rows_ui"),
          actionButton("execute_visualization", "Draw chart", icon = icon("chart-column"), class = "btn-run mt-2"),
          netsimr_help("Numeric variables with more distinct values than bands are grouped into bands. ",
                   "With an offset, the chart compares rates per unit of exposure; with weights, weighted averages. ",
                   "The bars show the exposure, the weights, or the number of rows.")
        ),
        bslib::card(
          netsimr_card_header("chart-column", "Actual vs predicted", "Per band of the explanatory variable, for the fitted model."),
          bslib::card_body(netsimr_plot_output("fitness_plot", height = 520), uiOutput("fitness_note"))
        )
      )
    ),

    # ----------------------------------------------------------- Validation
    bslib::nav_panel(
      title = "Validation",
      value = "validation",
      icon = icon("bullseye"),

      netsimr_page_intro("Validation",
                     "How well the model ranks and predicts the rows, above all the rows it was not fitted to."),

      netsimr_layout(
        netsimr_settings_card(
          "sliders", "Settings", "Choose the rows and the bands.",
          div(class = "sim-section-label", "Rows"),
          div(class = "pill-radio",
              radioButtons("validation_rows", NULL, c("Test" = "test", "Training" = "training", "All" = "all"),
                           "test", inline = TRUE)),
          selectInput("validation_bands", "Bands", c("5" = "5", "10" = "10", "20" = "20"), selected = "10"),
          selectInput("validation_compare", "Double lift against", c("None" = "none", "Model 1" = "1", "Model 2" = "2")),
          netsimr_help("Hold out rows on the Model tab to test the model on rows it has not seen. ",
                   "The double lift compares this model with a stored one, fitted again to the same rows.")
        ),
        uiOutput("validation_stats"),
        netsimr_result_tabs(
          id = "validation_tabs",
          bslib::nav_panel("Lift", netsimr_plot_output("lift_plot", height = 460), uiOutput("lift_note")),
          bslib::nav_panel("Lorenz curve", netsimr_plot_output("lorenz_plot", height = 460)),
          bslib::nav_panel("Double lift", netsimr_plot_output("double_lift_plot", height = 460), uiOutput("double_lift_note"))
        )
      )
    ),

    # ---------------------------------------------------------------- Rates
    bslib::nav_panel(
      title = "Rates",
      value = "rates",
      icon = icon("tags"),

      netsimr_page_intro("Rates",
                     "The fitted model as a base rate and a table of relativities, and its predictions for a new file."),

      netsimr_layout(
        netsimr_settings_card(
          "sliders", "Rating table", "Of the model on the Model tab.",
          selectInput("rate_factor", "Rating factor", choices = NULL),
          numericInput("rate_values", "Values shown for a number", value = 100, min = 5, max = 500, step = 5),
          div(class = "d-flex flex-wrap gap-2 mt-1",
              downloadButton("download_rate_table", "Rate table (CSV)", class = "btn-outline-dft"),
              netsimr_excel_button("download_rates_excel", "Rate table (Excel)", class = "btn-outline-dft"),
              downloadButton("download_rates_json", "Rate table (JSON)", class = "btn-outline-dft"),
              netsimr_excel_button("download_pricing_workbook", "Pricing workbook (Excel)", class = "btn-outline-dft")),
          netsimr_help("Each rating factor is a column of the data, or two for an interaction, with every term that uses it: ",
                   "age and ns(age, 4), say. Its base value, at relativity 1, is the most common level, or the value ",
                   "nearest the median. The CSV and the JSON have the base rate and every rating factor, ready for a rating engine; ",
                   "the pricing workbook prices a policy you type in, with formulas."),
          tags$hr(class = "sim-divider"),
          div(class = "sim-section-label", "Score new data"),
          fileInput("score_file", "File of policies", accept = netsimr_data_accept, placeholder = "No file selected"),
          netsimr_private_note(),
          uiOutput("score_result"),
          netsimr_help("Read with the file options of the Data tab.")
        ),
        uiOutput("rate_stats"),
        bslib::card(
          netsimr_card_header("table-cells", "Relativities", "The chosen rating factor, at each of its values."),
          bslib::card_body(uiOutput("rate_table_ui"))
        ),
        bslib::card(
          netsimr_card_header("chart-column", "Chart", "The relativity of each value of the rating factor."),
          bslib::card_body(netsimr_plot_output("rate_plot", height = 420))
        ),
        bslib::card(
          netsimr_card_header("pen-ruler", "Refine into a tariff", "Smooth, limit or set relativities, and fit the other factors again around them."),
          bslib::card_body(
            div(class = "sim-section-label", "Change the chosen rating factor"),
            div(
              class = "param-grid-2",
              selectInput("refine_smooth", "Smooth (numbers only)",
                          c("No" = "0", "Straight line" = "1", "Curve, 2 df" = "2", "Curve, 3 df" = "3", "Curve, 4 df" = "4", "Curve, 5 df" = "5",
                            "Curve, 6 df" = "6", "Curve, 8 df" = "8"), selected = "0"),
              textInput("refine_reason", "Reason", placeholder = "Kept in the report"),
              numericInput("refine_min", "Smallest relativity", value = NA, min = 0, max = 1, step = 0.05),
              numericInput("refine_max", "Largest relativity", value = NA, min = 1, step = 0.05)
            ),
            textInput("refine_set", "Relativities to set", width = "100%", placeholder = "North = 1.1, East = 0.9"),
            div(class = "d-flex flex-wrap gap-2",
                actionButton("refine_add", "Apply to this factor", icon = icon("check"), class = "btn-outline-dft"),
                actionButton("refine_clear", "Clear all", icon = icon("rotate-left"), class = "btn-outline-dft")),
            tags$hr(class = "sim-divider"),
            glm_refinement_list(),
            bslib::input_switch("refine_refit", "Fit the other factors again", value = TRUE),
            uiOutput("refine_result"),
            netsimr_help("One line per rating factor; edit or delete a line to change it. The rates above, the scored file, the rate impact and the ",
                     "report use the tariff; the Model and Validation tabs stay with the fitted model. A factor in an interaction cannot be refined.")
          )
        ),
        glm_combined_card()
      )
    ),

    # ---------------------------------------------------------- Rate impact
    bslib::nav_panel(
      title = "Rate impact",
      value = "impact",
      icon = icon("scale-balanced"),

      netsimr_page_intro("Rate impact",
                     "Who gets what change: the premiums the in-force policies pay now, against those proposed."),

      netsimr_layout(
        netsimr_settings_card(
          "sliders", "Settings", "The policies, the new premiums and their limits.",
          div(class = "sim-section-label", "In-force policies"),
          fileInput("impact_file", "File of policies", accept = netsimr_data_accept, placeholder = "No file selected"),
          netsimr_private_note(),
          actionButton("impact_example", "Use the example policies", icon = icon("wand-magic-sparkles"), class = "btn-outline-dft"),
          uiOutput("impact_note"),
          selectInput("impact_current", "Current premium", choices = NULL),
          tags$hr(class = "sim-divider"),
          div(class = "sim-section-label", "Proposed premium"),
          div(class = "pill-radio",
              radioButtons("impact_source", NULL, c("The fitted model" = "model", "A column of the file" = "file"), "model", inline = TRUE)),
          conditionalPanel(
            condition = "input.impact_source == 'model'",
            selectInput("impact_exposure", "Multiply the predictions by", choices = c("None")),
            netsimr_help("Only for a model whose predictions are per unit of exposure: one with the exposure as its weights, not as its offset.")
          ),
          conditionalPanel(
            condition = "input.impact_source == 'file'",
            selectInput("impact_proposed", "Column", choices = NULL)
          ),
          div(class = "sim-section-label", "Level"),
          div(class = "pill-radio",
              radioButtons("impact_basis", NULL, c("Set the overall change" = "overall", "Take them as they are" = "asis"), "overall", inline = TRUE)),
          conditionalPanel(
            condition = "input.impact_basis == 'overall'",
            numericInput("impact_overall", "Change of the total premium, %", value = 0, step = 1)
          ),
          conditionalPanel(
            condition = "input.impact_basis == 'asis' && input.impact_source == 'model'",
            numericInput("impact_loss_ratio", "Target loss ratio, %", value = 65, min = 1, step = 1),
            netsimr_help("The premium is the predicted claims cost over the target loss ratio.")
          ),
          tags$hr(class = "sim-divider"),
          div(class = "sim-section-label", "Limits"),
          numericInput("impact_cap", "Largest increase, %", value = NA, min = 0, step = 5),
          numericInput("impact_floor", "Largest decrease, %", value = NA, min = 0, max = 100, step = 5),
          bslib::input_switch("impact_rebalance", "The other policies make up for the limits", value = FALSE),
          netsimr_help("Leave a limit empty for none. With the switch on, the total premium stays as it is without the limits."),
          tags$hr(class = "sim-divider"),
          div(class = "sim-section-label", "Results"),
          selectInput("impact_segment", "Show the changes by", choices = NULL),
          numericInput("impact_threshold", "Count the changes over, %", value = 10, min = 0, step = 5),
          uiOutput("impact_downloads")
        ),
        uiOutput("impact_stats"),
        netsimr_result_tabs(
          id = "impact_tabs",
          bslib::nav_panel("Distribution", netsimr_plot_output("impact_plot", height = 440), uiOutput("impact_plot_note")),
          bslib::nav_panel("By segment", netsimr_plot_output("impact_segment_plot", height = 400), uiOutput("impact_segment_table")),
          bslib::nav_panel("Largest changes", uiOutput("impact_largest"))
        )
      )
    ),

    # ----------------------------------------------------------- Model card
    bslib::nav_panel(
      title = "Model card",
      value = "card",
      icon = icon("id-card"),

      netsimr_page_intro("Model card",
                     "What the model is for, why it rates as it does, and how its rates compare: the part of the report a reviewer reads first."),

      netsimr_layout(
        netsimr_settings_card(
          "sliders", "The model", "All of it optional; what is filled in goes in the report.",
          textAreaInput("card_purpose", "Purpose", rows = 2, width = "100%", placeholder = "Claim frequency for the 2027 private motor rates"),
          textInput("card_period", "Data period", width = "100%", placeholder = "Policies earned in 2022 to 2025"),
          textAreaInput("card_reasons", "Why each rating factor is in it", rows = 4, width = "100%",
                        placeholder = "age: Claims fall with experience until 60"),
          textAreaInput("card_limitations", "Limits of its use", rows = 2, width = "100%", placeholder = "Not for fleets, or vehicles above 100,000"),
          tags$hr(class = "sim-divider"),
          fileInput("previous_file", "Previous rate table", accept = netsimr_data_accept, placeholder = "No file selected"),
          netsimr_private_note(),
          netsimr_help("The Rate table (CSV) or (Excel) this tool saved for the model in use now."),
          fileInput("experience_file", "New experience", accept = netsimr_data_accept, placeholder = "No file selected"),
          netsimr_private_note(),
          netsimr_help("Policies with their claims from after the model's data, in the same columns. Read with the file options of the Data tab."),
          selectInput("card_group", "Group of customers", choices = c("None")),
          netsimr_help("A column of the data, such as an age band or a flag for vulnerable customers. The model need not use it.")
        ),
        netsimr_result_tabs(
          id = "card_tabs",
          bslib::nav_panel("Rating factors", uiOutput("card_factors")),
          bslib::nav_panel("Against the previous rates", uiOutput("card_comparison")),
          bslib::nav_panel("New experience", selectInput("card_experience_by", "Show it by", choices = NULL),
                           uiOutput("card_experience_note"), netsimr_plot_output("card_experience_plot", height = 380), uiOutput("card_experience_table")),
          bslib::nav_panel("Groups of customers", netsimr_plot_output("card_group_plot", height = 380), uiOutput("card_group_table"))
        )
      )
    ),

    # --------------------------------------------------------- Save and load
    bslib::nav_panel(
      title = "Save & load",
      value = "settings",
      icon = icon("floppy-disk"),

      netsimr_page_intro("Save & load", "Sign the work off, keep the settings of a session and restore them later."),

      bslib::layout_columns(
        col_widths = bslib::breakpoints(sm = 12, lg = c(4, 4, 4)),
        netsimr_sign_off_card(),
        bslib::card(
          netsimr_card_header("floppy-disk", "Settings file", "Import options, model choices and the formula."),
          bslib::card_body(
            downloadButton("DownloadDataHandlerConf", "Save settings", class = "btn-run"),
            checkboxInput("settings_include_db",
                          "Include database connection details (server, user, database and query; never the password)",
                          value = FALSE),
            netsimr_help("Leave this unticked to share the file: it then names no server, database or table."),
            tags$hr(class = "sim-divider"),
            fileInput("load_config", "Load settings", accept = ".txt", placeholder = "No file selected"),
            netsimr_help("The settings are a text file. Database passwords and uploaded files are not saved.")
          )
        ),
        bslib::card(
          netsimr_card_header("circle-question", "Restoring a session"),
          bslib::card_body(
            tags$ol(
              class = "glm-steps-inline",
              tags$li("Load the settings file: the import options are restored."),
              tags$li("Import the same data again, from the file or the database."),
              tags$li("The response, offset, weights and variable choices from the settings file are selected once the columns are available.")
            )
          )
        )
      )
    ),

    bslib::nav_spacer(),
    bslib::nav_item(netsimr_theme_switch())
  )
}
