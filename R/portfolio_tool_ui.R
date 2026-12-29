#' User interface of the Shiny portfolio capital tool
#'
#' @description The page of the portfolio capital application: a welcome tab, the
#'   lines, their dependence and the capital, with the settings beside the results;
#'   \code{\link{run_shiny_portfolio_tool}} pairs it with \code{portfolio_tool_Server}.
#'   Like the package's other applications, the page is built each time the
#'   application starts, not when the package is installed.
#' @param request The request of the browser, passed by shiny; not used.
#' @return The user interface of the application, a bslib navbar page.
#' @keywords internal
portfolio_tool_UI <- function(request) {
  netsimr_tool_page(
    pfo_welcome_panel(),
    pfo_lines_panel(),
    pfo_dependence_panel(),
    pfo_capital_panel(),
    pfo_standard_panel(),
    id = "pfo_navbar", name = "NetCapital", by = "Portfolio capital", title = "Portfolio Capital Tool", icon_name = "cubes",
    colours = c(bar = "#052e16", accent = "#15803d", busy_dark = "#86efac", busy = "#15803d"),
    theme_key = "netsimr-portfolio-theme", styles = c("tools", "results", "analysis", "portfolio"), paste = TRUE
  )
}

# The Welcome tab
pfo_welcome_panel <- function() {
  netsimr_welcome_panel(
    name = "NetCapital", title = "Portfolio Capital Tool",
    text = c("Simulate the annual losses of several lines of business, join them with a copula, and ",
             "measure the portfolio's value at risk and tail value at risk, the diversification between the lines ",
             "and each line's share of the capital."),
    start = c("lines", "layer-group", "Set the lines"),
    steps = c("Set the lines" = "A frequency and severity for each, or upload simulated losses.",
              "Set the dependence" = "A copula, and how strongly it joins each pair of lines.",
              "Measure the capital" = "VaR, TVaR, diversification and each line's capital.",
              "Share it" = "A report, the summary and the simulated losses."),
    covers = list(
      list("layer-group", "Lines", c("Poisson", "Negative Binomial", "LogNormal", "Gamma", "Pareto", "Uploads", "Catastrophe tables")),
      list("link", "Dependence", c("Gaussian", "t", "Gumbel", "Survival Clayton", "Tail dependence")),
      list("scale-balanced", "Capital", c("VaR", "TVaR", "Diversification", "Co-TVaR allocation", "Return on capital"))),
    about = "Portfolio capital tool",
    note = tagList("The function behind the tool, ", tags$code("simulate_portfolio()"), ", can also be used from R.")
  )
}

# The Lines tab
pfo_lines_panel <- function() {
  bslib::nav_panel(
    title = "Lines",
    value = "lines",
    icon = icon("layer-group"),

    netsimr_page_intro("Lines", "The lines of business and the annual losses of each."),

    netsimr_layout(
      div(class = "netsimr-settings-stack",
        netsimr_settings_card(
          "layer-group", "Lines", "Where each line's losses come from.",
          div(class = "sim-section-label", "Source"),
          netsimr_pill_radio("line_source", "Source", c("Frequency and severity" = "model", "Upload simulated losses" = "upload"), "model"),
          conditionalPanel(
            condition = "input.line_source == 'model'",
            numericInput("n_lines", "Number of lines", value = 3, min = 1, max = pfo_max_lines, step = 1),
            netsimr_help("Each line's claims are simulated with simulate_claims(): a claim count and a claim size for each",
                     "claim, every year.")
          ),
          conditionalPanel(
            condition = "input.line_source == 'upload'",
            fileInput("upload_file", "File, or several files", multiple = TRUE, accept = netsimr_data_accept, placeholder = "No file selected"),
            netsimr_private_note(),
            netsimr_file_options("upload_header", "upload_sep", "upload_dec"),
            selectizeInput("upload_columns", "A column per line", choices = NULL, multiple = TRUE,
                           options = list(placeholder = "Upload a data file first")),
            netsimr_help("A row per simulated year and a column per line. Or choose several files together, one for each line,",
                     "such as the claims simulator's downloads: each line is named after its file, and is its net_claims,",
                     "what you keep after the layers, as its total_claims are what the layers pay. The files need the same",
                     "number of years."),
            netsimr_help("The Dependence tab says how the years of the lines go together: by a copula, or as they are in the file.")
          )
        ),
        netsimr_settings_card(
          "house-tsunami", "Catastrophe line", "A catastrophe model's losses, as a line of their own.",
          cat_table_inputs(years = FALSE),
          conditionalPanel(
            condition = "input.cat_source == 'example' || input.cat_source == 'upload'",
            textInput("cat_name", "Name of the line", value = "Catastrophe"),
            netsimr_amount_input("cat_retention", "Retention of its reinsurance (empty for gross)", value = NA, min = 0),
            conditionalPanel(
              condition = "input.cat_retention != null",
              netsimr_amount_input("cat_limit", "Limit of its reinsurance", value = NA, min = 0),
              numericInput("cat_reinstatements", "Reinstatements (empty for unlimited)", value = 1, min = 0, step = 1)
            ),
            netsimr_help("A row per event: from an event loss table (ELT), events are drawn at their rates for every simulated",
                         "year; a year loss table (YLT) gives the model's own years. With a retention and a limit, the line is",
                         "net of that layer, before its premium.")
          )
        ),
        netsimr_settings_file_card(
          "The file keeps the lines, the dependence and the simulation settings. An uploaded file is not",
          "kept: upload it again, and its columns are chosen as they were."
        ),
        netsimr_sign_off_card()
      ),
      uiOutput("lines_stats"),
      conditionalPanel(
        condition = "input.line_source == 'model'",
        bslib::card(
          netsimr_card_header("list-check", "By line", "Each line's name, claim count and claim size distributions."),
          bslib::card_body(uiOutput("line_inputs"))
        )
      ),
      bslib::card(
        netsimr_card_header("table-cells", "Expected losses", "Each line's expected annual claims and losses."),
        bslib::card_body(uiOutput("lines_table"))
      )
    )
  )
}

# The Dependence tab
pfo_dependence_panel <- function() {
  bslib::nav_panel(
    title = "Dependence",
    value = "dependence",
    icon = icon("link"),

    netsimr_page_intro("Dependence", "How the lines' bad years come together."),

    netsimr_layout(
      netsimr_settings_card(
        "link", "Copula", "The dependence between the lines' ranks.",
        conditionalPanel(
          condition = "input.line_source == 'upload'",
          div(class = "sim-section-label", "Order of the years"),
          netsimr_pill_radio("upload_order", "Order of the years", c("By a copula" = "copula", "As uploaded" = "file"), "copula"),
          netsimr_help("As uploaded, for lines that were simulated together: each year stays the same row of every line, with",
                       "the dependence it has. Lines simulated on their own need a copula: they have none, or, with the same",
                       "seed, one that only comes from the same random numbers.")
        ),
        conditionalPanel(
        condition = "!(input.line_source == 'upload' && input.upload_order == 'file')",
        div(class = "sim-section-label", "Copula"),
        netsimr_pill_radio("copula", "Copula", pfo_copulas, "gaussian"),
        conditionalPanel(
          condition = "input.copula == 't'",
          numericInput("copula_df", "Degrees of freedom", value = 4, min = 1, step = 1),
          netsimr_help("The fewer the degrees of freedom, the more often the lines have their worst years together.")
        ),
        conditionalPanel(
          condition = "input.copula == 'gumbel' || input.copula == 'survival clayton'",
          netsimr_help("Dependent in the worst years more than in the good ones. It has one strength for every pair of lines,",
                       "so it needs one correlation, of at least 0.")
        ),
        tags$hr(class = "sim-divider"),
        div(class = "sim-section-label", "Correlations"),
        netsimr_pill_radio("corr_mode", "Correlations", c("One for every pair" = "all", "A matrix" = "matrix"), "all"),
        conditionalPanel(
          condition = "input.corr_mode == 'all'",
          numericInput("corr_all", "Correlation", value = 0.25, min = -0.99, max = 0.99, step = 0.05)
        ),
        netsimr_help("The correlations of the copula's normal draws: their ranks' correlation is a little lower. Kendall's tau",
                 "is 2 / pi times asin(r) for every copula here; with the Gaussian copula Spearman's rho is 6 / pi times asin(r / 2)."),
        netsimr_help("A correlation of 0.25 between two lines is common for lines hit by the same economy or weather."))
      ),
      uiOutput("dependence_stats"),
      conditionalPanel(
        condition = "input.corr_mode == 'matrix' && !(input.line_source == 'upload' && input.upload_order == 'file')",
        bslib::card(
          netsimr_card_header("table-cells", "Correlation matrix", "Each pair's correlation, above the diagonal."),
          bslib::card_body(uiOutput("corr_inputs"))
        )
      ),
      bslib::card(
        netsimr_card_header("circle-info", "How the lines are joined"),
        bslib::card_body(
          p(class = "mb-2",
            "Each line is simulated on its own. The copula then draws, for every simulated year, a rank for each line,",
            "and each line's losses are put in that order: so each line keeps exactly its own distribution, and the",
            "ranks of the lines follow the copula (the reordering of Iman and Conover)."),
          p(class = "mb-2",
            "With a Gaussian copula, extreme years of two lines rarely coincide; a t copula, with the same correlation,",
            "makes them more likely, and leaves less diversification at the 99.5% level. The Gumbel and the survival",
            "Clayton copulas go further, and only for the bad years: the good years are no more alike than before."),
          p(class = "mb-0",
            "Uploaded lines that were simulated together already have a dependence. A copula replaces it with its own;",
            "as uploaded, it is kept, and no copula is used.")
        )
      )
    )
  )
}

# The Capital tab
pfo_capital_panel <- function() {
  bslib::nav_panel(
    title = "Capital",
    value = "capital",
    icon = icon("scale-balanced"),

    netsimr_page_intro("Capital", "The portfolio's value at risk, its diversification and each line's capital."),

    netsimr_layout(
      netsimr_settings_card(
        "sliders", "Simulation", "The run and the level of the capital.",
        netsimr_amount_input("n_sims", "Number of simulations", value = 20000, min = 1000, max = 1e6),
        selectInput("level", "Level", choices = pfo_levels, selected = "0.995", selectize = FALSE),
        numericInput("seed", "Seed (optional)", value = 1, min = 0, step = 1),
        conditionalPanel(
          condition = "input.cat_source == 'example' || (input.cat_source == 'upload' && input.cat_type == 'elt')",
          netsimr_help("The years of the catastrophe line have a seed of their own, on the Lines tab: with another seed here they",
                       "stay the same. Change both for a run that is new in every line.")
        ),
        actionButton("run", "Run", icon = icon("play"), class = "btn-run"),
        netsimr_help("With uploaded losses, the number of simulations is the file's rows. At least 10,000 simulations",
                 "are recommended for figures at 99.5%.")
      ),
      uiOutput("capital_stats"),
      bslib::card(
        netsimr_card_header("table-cells", "By line", "Each line's and the total's mean, VaR, TVaR and capital."),
        bslib::card_body(
          uiOutput("capital_table"),
          div(class = "netsimr-downloads",
              downloadButton("download_summary", "Summary (CSV)", class = "btn-outline-dft"),
              downloadButton("download_losses", "Simulated losses (CSV)", class = "btn-outline-dft"),
              netsimr_report_button("download_report"),
              netsimr_excel_button("download_excel", class = "btn-outline-dft"))
        )
      ),
      netsimr_result_tabs(
        id = "capital_tabs",
        bslib::nav_panel("Capital by line", netsimr_plot_output("capital_plot")),
        pfo_return_panel(),
        bslib::nav_panel("Methods of allocation",
                         p(class = "mt-2", "How much of each line's share rests on the method: the same capital, shared in other ways."),
                         div(class = "pill-radio", netsimr_hidden_label(radioButtons("allocation_measure", "Capital", c("TVaR" = "tvar", "VaR" = "var"), "tvar", inline = TRUE))),
                         uiOutput("allocation_table")),
        bslib::nav_panel("Total losses", netsimr_plot_output("total_plot")),
        bslib::nav_panel("Return periods", uiOutput("return_table")),
        bslib::nav_panel("Dependence",
                         div(class = "param-grid-2 mt-2",
                             selectInput("rank_x", "Line across", choices = NULL, selectize = FALSE),
                             selectInput("rank_y", "Line up", choices = NULL, selectize = FALSE)),
                         netsimr_plot_output("rank_plot", height = 480),
                         p(class = "dft-table-note",
                           "Each point is a simulated year, at the ranks of the two lines' losses. The square at the top",
                           "right holds the years in the worst 5% of both."),
                         uiOutput("dependence_table")),
        bslib::nav_panel("Choice of copula",
                         p(class = "mt-2", "How much of the capital rests on the copula chosen: the lines of this run joined by each of them."),
                         actionButton("compare_copulas", "Compare the copulas", icon = icon("code-compare"), class = "btn-outline-dft"),
                         div(class = "mt-3", uiOutput("copula_table")))
      )
    )
  )
}

# The return on capital by line, among the results of the Capital tab
pfo_return_panel <- function() {
  bslib::nav_panel(
    "Return on capital",
    p(class = "mt-2", "What each line is expected to earn on the capital it needs, and the premium it needs for a target return."),
    div(class = "param-grid-2",
        numericInput("roc_target", "Target return on capital, %", value = 10, min = 0, step = 0.5),
        selectInput("roc_method", "Capital shared by", stats::setNames(names(capital_allocation_methods), capital_allocation_methods), "euler", selectize = FALSE)),
    div(class = "pill-radio", netsimr_hidden_label(radioButtons("roc_measure", "Capital of the return", c("TVaR" = "tvar", "VaR" = "var"), "tvar", inline = TRUE))),
    uiOutput("roc_inputs"),
    div(class = "mt-3", uiOutput("roc_table")),
    conditionalPanel("output.roc_given", netsimr_plot_output("roc_plot", height = 360), uiOutput("roc_methods_table"))
  )
}

# The Standard formula tab
pfo_standard_panel <- function() {
  bslib::nav_panel(
    title = "Standard formula",
    value = "standard",
    icon = icon("building-columns"),

    netsimr_page_intro("Solvency II standard formula",
                   "The capital for non-life premium and reserve risk, from each segment's volumes."),

    netsimr_layout(
      netsimr_settings_card(
        "circle-info", "How it works", "Articles 115 to 117 of Delegated Regulation (EU) 2015/35.",
        p(class = "mb-2",
          "Each segment's premium and reserve risk are combined with a correlation of 50%, its standard deviations",
          "those of Annex II (as amended in 2019). The segments are joined with the correlations of Annex IV, and the",
          "capital is three times the standard deviation times the volume."),
        netsimr_help("The premium volume is the larger of next year's and last year's earned premium, plus the premiums of",
                 "existing and future contracts beyond next year; the reserve volume is the best estimate of the claims",
                 "provision. Both net of reinsurance."),
        netsimr_help("The 80% adjustment for non-proportional reinsurance applies to segments 1, 4 and 5 where the",
                 "reinsurance qualifies. Geographical diversification is 1 for business in one region, and at least",
                 "1/18 (business spread evenly over the 18 regions of Annex III); segments 6, 10, 11 and 12 have none.")
      ),
      uiOutput("sf_stats"),
      bslib::card(
        netsimr_card_header("list-check", "Volumes by segment", "The segments written, with their premium and reserve volumes."),
        bslib::card_body(uiOutput("sf_inputs"))
      ),
      bslib::card(
        netsimr_card_header("table-cells", "Capital by segment", "Each segment on its own, and the total after diversification."),
        bslib::card_body(uiOutput("sf_table"),
                         div(class = "netsimr-downloads", downloadButton("download_sf", "Standard formula (CSV)", class = "btn-outline-dft")))
      ),
      netsimr_result_tabs(
        id = "sf_tabs",
        bslib::nav_panel("Capital by segment", netsimr_plot_output("sf_plot"))
      )
    )
  )
}
