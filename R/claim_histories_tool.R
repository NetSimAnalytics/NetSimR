##############
#The claims simulator's Claim histories tab
##############

# The claim sizes offered, with the labels and defaults of their parameters
sim_history_severities <- list(
  LogNormal = list(params = c("meanlog", "sdlog"), defaults = c(8, 1.2)),
  Gamma = list(params = c("shape", "scale"), defaults = c(2, 3000)),
  Pareto = list(params = c("alpha", "x_m (minimum)"), defaults = c(1.8, 3000)),
  Weibull = list(params = c("shape", "scale"), defaults = c(0.7, 4500))
)

# What can change in the portfolio's practice
sim_history_changes <- c("Nothing" = "none", "Claims settled faster" = "speed", "Case estimates made stronger" = "case")

# The settings of the tab that the simulator's settings file holds, by the id each has on the page (the
# module's is "histories"), with the kind of each input
sim_history_settings <- local({
  kinds <- c(first_year = "numeric", years = "numeric", claims = "numeric", severity = "select", s1 = "numeric", s2 = "numeric",
             cap = "numeric", inflation = "numeric", loss_ratio = "numeric", report_delay = "numeric", settlement_delay = "numeric",
             payments = "numeric", size_effect = "switch", change = "select", change_year = "numeric", change_size = "numeric",
             seed = "numeric", portfolios = "numeric")
  stats::setNames(kinds, paste0("histories-", names(kinds)))
})

# UI of the tab, a module
sim_histories_tab_ui <- function(id) {
  ns <- NS(id)
  bslib::nav_panel(
    title = "Claim histories",
    value = "histories",
    icon = icon("timeline"),
    shiny::singleton(tags$head(tags$style(HTML(netsimr_css(c("results", "simulator-histories")))))),
    netsimr_page_intro("Claim histories", "Claims followed from loss to last payment: triangles whose true reserve is known."),
    div(class = "sim-histories", netsimr_layout(
      div(class = "sim-histories-stack",
        netsimr_settings_card(
          "users", "Claims", "The portfolio of every accident year.",
          div(class = "param-grid-2",
              numericInput(ns("first_year"), "First accident year", value = 2016, min = 1950, max = 2100, step = 1),
              numericInput(ns("years"), "Accident years", value = 10, min = 2, max = 30, step = 1)),
          netsimr_amount_input(ns("claims"), "Claims a year", value = 300, min = 1),
          selectInput(ns("severity"), "Claim size", names(sim_history_severities), selectize = FALSE),
          div(class = "param-grid-2",
              numericInput(ns("s1"), "meanlog", value = 8, step = 0.1), numericInput(ns("s2"), "sdlog", value = 1.2, step = 0.1)),
          netsimr_amount_input(ns("cap"), "Largest claim (empty for none)", value = NA, min = 0),
          numericInput(ns("inflation"), "Claims inflation (% a year)", value = 4, step = 0.5),
          numericInput(ns("loss_ratio"), "Loss ratio the premiums are set for (%)", value = 70, min = 1, step = 5)
        ),
        netsimr_settings_card(
          "clock", "Development", "How claims are reported, paid and estimated.",
          numericInput(ns("report_delay"), "Mean delay to report (years)", value = 0.4, min = 0, step = 0.1),
          numericInput(ns("settlement_delay"), "Mean delay to settle (years)", value = 1.5, min = 0, step = 0.1),
          numericInput(ns("payments"), "Mean number of payments", value = 3, min = 1, step = 0.5),
          bslib::input_switch(ns("size_effect"), "Large claims take longer to settle", value = TRUE),
          tags$hr(class = "sim-divider"),
          div(class = "sim-section-label", "A change of practice"),
          selectInput(ns("change"), "What changed", sim_history_changes, selectize = FALSE),
          conditionalPanel(
            condition = "input.change != 'none'", ns = ns,
            div(class = "param-grid-2",
                numericInput(ns("change_year"), "From calendar year", value = 2024, step = 1),
                numericInput(ns("change_size"), "Times", value = 1.5, min = 0.1, step = 0.1)),
            netsimr_help("1.5 times: the settlement is 1.5 times as fast, or the case estimates are 1.5 times as high, for the claims",
                         "reported from that year. A chain ladder assumes that nothing changed.")
          ),
          tags$hr(class = "sim-divider"),
          numericInput(ns("seed"), "Seed (optional)", value = 1, min = 0, step = 1),
          actionButton(ns("run"), "Simulate the claims", icon = icon("play"), class = "btn-run")
        )
      ),
      uiOutput(ns("stats")),
      bslib::card(
        netsimr_card_header("table-cells", "What was known and what it came to", "Each accident year at the valuation date, and its true cost."),
        bslib::card_body(
          uiOutput(ns("by_year")),
          div(class = "d-flex flex-wrap gap-2 mt-3",
              downloadButton(ns("download_listing"), "Claims listing (CSV)", class = "btn-outline-primary"),
              downloadButton(ns("download_excel"), "Listing, triangles and answer (Excel)", class = "btn-outline-primary")),
          netsimr_help("NetReserve reads the listing: the origin is loss_date, the date transaction_date, the amounts paid or incurred,",
                       "as movements.")
        )
      ),
      netsimr_result_tabs(
        id = ns("triangles"),
        bslib::nav_panel("Paid", uiOutput(ns("paid"))),
        bslib::nav_panel("Incurred", uiOutput(ns("incurred"))),
        bslib::nav_panel("Claims reported", uiOutput(ns("counts")))
      ),
      bslib::card(
        netsimr_card_header("vial", "Which method finds the answer", "The same portfolio simulated many times, and reserved by every method."),
        bslib::card_body(
          div(class = "param-grid-2",
              numericInput(ns("portfolios"), "Portfolios to simulate", value = 50, min = 10, max = 500, step = 10),
              div(class = "align-self-end mb-3", actionButton(ns("test"), "Test the methods", icon = icon("vial"), class = "btn-outline-primary"))),
          uiOutput(ns("methods"))
        )
      )
    ))
  )
}

# The names of the methods, and what each assumes, for the table
sim_history_methods <- c(`chain ladder paid` = "Chain ladder, paid", `chain ladder incurred` = "Chain ladder, incurred",
                         `bornhuetter-ferguson` = "Bornhuetter-Ferguson, paid", `cape cod` = "Cape Cod, paid",
                         `payments per claim` = "Payments per claim", `average cost` = "Average cost")

# A triangle as a table
sim_history_triangle <- function(x, amounts = TRUE) {
  netsimr_table(c("Accident year", paste("Year", colnames(x))),
                lapply(seq_len(nrow(x)), function(i) c(list(rownames(x)[i]), lapply(x[i, ], function(v) if (is.na(v)) "" else if (amounts) netsimr_amount(v, scale = x) else format(round(v), big.mark = ",")))),
                note = if (amounts) "Cumulative amounts at the end of each year of development, as known at the valuation date." else "Cumulative claims reported.")
}

# The sheets of the tab's workbook, from its run and its test of the methods (or NULL). A listing
# longer than a sheet (`max_rows` under its header) and a test of other settings than the run's
# are left out, and a sheet of notes says so.
sim_history_sheets <- function(run, tested = NULL, max_rows = 1048575) {
  h <- run$histories
  triangle <- function(x) data.frame(origin = rownames(x), x, check.names = FALSE)
  fits <- nrow(h$transactions) <= max_rows
  listing <- if (fits) {
    dates <- c("loss_date", "report_date", "transaction_date")
    h$transactions[dates] <- lapply(h$transactions[dates], format)
    h$transactions
  }
  same <- identical(tested[c("arguments", "seed")], run[c("arguments", "seed")])
  notes <- c(if (!fits) paste0("The listing is left out of this workbook: it has ", print_amount(nrow(h$transactions)), " rows, more than the ",
                               print_amount(max_rows), " an Excel sheet holds. The claims listing (CSV) has them all."),
             if (!is.null(tested) && !same) paste("The test of the methods is left out of this workbook: it was made with other settings than these claims.",
                                                  "Simulate the claims and test the methods with the same settings to include it."))
  a <- run$arguments
  a$seed <- or_default(run$seed, "none")
  a$severity_cap <- or_default(a$severity_cap, "none")
  # (what the bias and the error of the methods are measured by)
  if (same) a <- c(a, list(portfolios_tested = tested$result$n, mean_reserve_needed = tested$result$needed,
                                 share_paid_after_the_last_development_year = tested$result$after))
  settings <- data.frame(setting = names(a), value = vapply(a, function(x) paste(x, collapse = ", "), character(1)), stringsAsFactors = FALSE)
  list(Notes = if (length(notes)) data.frame(note = notes, stringsAsFactors = FALSE),
       Listing = listing, Paid = triangle(h$paid), Incurred = triangle(h$incurred), `Claims reported` = triangle(h$counts), Answer = h$by_origin,
       Methods = if (same) tested$result$summary, Settings = settings)
}

sim_histories_tab_server <- function(id) {
  moduleServer(id, function(input, output, session) {
    number <- netsimr_input_number

    # (before the simulator's settings are loaded, which then sets the parameters of a file over the defaults)
    observeEvent(input$severity, priority = 10, {
      s <- sim_history_severities[[input$severity]]
      if (is.null(s)) return()
      updateNumericInput(session, "s1", label = s$params[1], value = s$defaults[1])
      updateNumericInput(session, "s2", label = s$params[2], value = s$defaults[2])
    }, ignoreInit = TRUE)

    # the arguments of simulate_claim_histories()
    arguments <- reactive({
      v <- function(id) number(input[[id]])
      years <- v("years")
      claims <- v("claims")
      delays <- c(v("report_delay"), v("settlement_delay"))
      severity <- or_default(input$severity, "LogNormal")
      validate(need(is.finite(v("first_year")) && v("first_year") == round(v("first_year")) && v("first_year") >= 1950 && v("first_year") <= 2100, "Enter the first accident year, from 1950 to 2100."),
               need(is.finite(years) && years == round(years) && years >= 2 && years <= 30, "The accident years must be a whole number from 2 to 30."),
               need(is.finite(claims) && claims > 0 && !isTRUE(claims * years > 2e5), "The claims must be above 0, and at most 200,000 over the years."),
               need(is.finite(v("s1")) && is.finite(v("s2")), "Enter the parameters of the claim size."),
               netsimr_need_amount(input, "cap", "the largest claim"),
               need(is.na(v("cap")) || v("cap") > 0, "The largest claim must be above 0, or empty for none."),
               need(is.finite(v("cap")) || !isTRUE(distribution_moments(sev_dist_options, severity, c(v("s1"), v("s2")))[["mean"]] == Inf),
                    paste0("The mean claim size is infinite", if (severity == "Pareto") " with an alpha of at most 1" else " with these parameters", ": enter the largest claim.")),
               need(is.finite(v("inflation")) && v("inflation") > -100 && v("inflation") <= 1000, "Enter the claims inflation, above -100% and at most 1,000%."),
               need(is.finite(v("loss_ratio")) && v("loss_ratio") > 0, "Enter the loss ratio, above 0%."),
               # (the highest values keep a run within the memory: a claim has a row for each payment, and the
               # inflation a level for each year until the last is settled)
               need(is.finite(v("payments")) && v("payments") >= 1 && v("payments") <= 100, "The mean number of payments must be from 1 to 100."),
               need(all(is.finite(delays)) && all(delays >= 0) && all(delays <= 100), "Enter the delays, from 0 to 100 years."))
      change <- or_default(input$change, "none")
      by_year <- 1
      if (change != "none") {
        validate(need(is.finite(v("change_size")) && v("change_size") >= 0.01 && v("change_size") <= 100, "Enter the size of the change, from 0.01 to 100 times."),
                 need(is.finite(v("change_year")) && v("change_year") > v("first_year") && v("change_year") <= v("first_year") + years - 1,
                      "The change must be from a year after the first and not after the last."))
        by_year <- c(rep(1, v("change_year") - v("first_year")), v("change_size"))
      }
      list(first_year = v("first_year"), years = years, claims = claims, severity = severity, severity_params = c(v("s1"), v("s2")),
           severity_cap = if (is.finite(v("cap"))) v("cap"), report_delay = v("report_delay"), settlement_delay = v("settlement_delay"), payments = v("payments"),
           size_effect = if (isTRUE(input$size_effect)) 0.15 else 0, inflation = v("inflation") / 100, settlement_speed = if (change == "speed") by_year else 1,
           case_adequacy = if (change == "case") by_year else 1, loss_ratio = v("loss_ratio") / 100)
    })
    seed <- reactive(netsimr_input_seed(input$seed))

    run <- eventReactive(input$run, {
      a <- arguments()
      withProgress(message = "Simulating the claims", value = 0.4, {
        h <- netsimr_checked(do.call(simulate_claim_histories, c(a, list(seed = seed()))))
      })
      list(histories = h, arguments = a, seed = seed())
    })
    current <- reactive({
      validate(need(isTruthy(input$run), "Click Simulate the claims to make the listing and its triangles."))
      run()
    })
    stale <- reactive(!identical(quiet(list(arguments(), seed())), unname(current()[c("arguments", "seed")])))

    output$stats <- renderUI({
      h <- current()$histories
      b <- h$by_origin
      needed <- sum(b$ultimate - b$paid)
      # (with every claim paid, the sums leave rounding rather than a reserve)
      if (needed < 1e-9 * sum(b$ultimate)) needed <- 0
      ladder <- quiet(chain_ladder(h$paid)$total[["ultimate"]] - sum(b$paid))
      tagList(
        if (stale()) netsimr_changed_note("run", "Simulate the claims"),
        div(class = "dft-stats",
            netsimr_stat_tile("Claims", format(nrow(h$claims), big.mark = ","), icon_name = "users", note = paste(format(sum(b$reported), big.mark = ","), "reported by", format(h$valuation_date, "%d %B %Y"))),
            netsimr_stat_tile("Paid so far", netsimr_amount(sum(b$paid)), icon_name = "coins"),
            netsimr_stat_tile("Reserve needed", netsimr_amount(needed), icon_name = "bullseye", accent = TRUE, note = "What was paid after the valuation date"),
            netsimr_stat_tile("Paid chain ladder's reserve", if (is.null(ladder)) netsimr_dash else netsimr_amount(ladder), icon_name = "stairs",
                              note = if (!is.null(ladder) && needed > 0) paste0(netsimr_percent(abs(ladder / needed - 1)), if (ladder >= needed) " above" else " below", " the reserve needed")))
      )
    })

    output$by_year <- renderUI({
      b <- current()$histories$by_origin
      netsimr_table(c("Accident year", "Premium", "Claims", "Reported", "Paid", "Incurred", "True cost", "Reserve needed"),
                    lapply(seq_len(nrow(b)), function(i) {
                      list(b$origin[i], netsimr_amount(b$premium[i], scale = b$premium), format(b$claims[i], big.mark = ","), format(b$reported[i], big.mark = ","), netsimr_amount(b$paid[i], scale = b$paid),
                           netsimr_amount(b$incurred[i], scale = b$incurred), netsimr_amount(b$ultimate[i], scale = b$ultimate), netsimr_amount(b$ultimate[i] - b$paid[i], scale = b$ultimate))
                    }),
                    total = list("Total", netsimr_amount(sum(b$premium)), format(sum(b$claims), big.mark = ","), format(sum(b$reported), big.mark = ","), netsimr_amount(sum(b$paid)),
                                 netsimr_amount(sum(b$incurred)), netsimr_amount(sum(b$ultimate)), netsimr_amount(sum(b$ultimate - b$paid), scale = b$ultimate)),
                    note = "The true cost is every payment of the year's claims to their settlement, reported or not: a real portfolio does not tell it until years later.")
    })
    output$paid <- renderUI(sim_history_triangle(current()$histories$paid))
    output$incurred <- renderUI(sim_history_triangle(current()$histories$incurred))
    output$counts <- renderUI(sim_history_triangle(current()$histories$counts, FALSE))

    tested <- eventReactive(input$test, {
      a <- arguments()
      n <- number(input$portfolios)
      validate(need(is.finite(n) && n >= 10 && n <= 500 && n == round(n), "The portfolios must be a whole number from 10 to 500."),
               need(!isTRUE(n * a$claims * a$years > 5e6), "That is too many claims to simulate: use fewer portfolios or claims."))
      withProgress(message = "Simulating and reserving the portfolios", value = 0, {
        x <- netsimr_checked(do.call(compare_reserving_methods, c(list(n = n), a, list(seed = seed(), parallel = netsimr_tool_parallel(), progress = function(done) setProgress(done)))))
      })
      list(result = x, arguments = a, seed = seed())
    })
    output$methods <- renderUI({
      validate(need(isTruthy(input$test), "Click Test the methods to see how close each comes to the reserve needed."))
      x <- tested()$result
      s <- x$summary
      tagList(
        if (!identical(quiet(list(arguments(), seed(), number(input$portfolios))), list(tested()$arguments, tested()$seed, x$n)))
          netsimr_changed_note("test", "Test the methods"),
        netsimr_table(c("Method", "Mean reserve", "Bias", "Error", "Too low"),
                      lapply(seq_len(nrow(s)), function(i) list(sim_history_methods[[s$method[i]]], netsimr_amount(s$reserve[i], scale = s$reserve), netsimr_signed_percent(s$bias[i]), netsimr_percent(s$error[i]), netsimr_percent(s$too_low[i], 0))),
                      note = c(paste0(x$n, " portfolios, whose reserve needed is ", netsimr_amount(x$needed), " on average. Bias: how far the method is from it on average. Error: how far in a typical portfolio (the root mean squared error). ",
                                      "Too low: the share of the portfolios in which the method's reserve was not enough."),
                               method_comparison_after(x),
                               if (any(s$failed > 0)) paste0("Portfolios that a method could not reserve, which are not in its figures: ",
                                                             paste(paste0(sim_history_methods[s$method], " ", s$failed, " of ", x$n)[s$failed > 0], collapse = "; "), ".")))
      )
    })

    output$download_listing <- downloadHandler(
      filename = function() "simulated_claims_listing.csv",
      content = function(file) netsimr_write_csv(current()$histories$transactions, file)
    )
    output$download_excel <- downloadHandler(
      filename = function() "simulated_claims.xlsx",
      content = function(file) {
        sheets <- sim_history_sheets(current(), if (isTruthy(input$test)) quiet(tested()))
        if (!is.null(sheets$Notes)) showNotification(paste(sheets$Notes$note, collapse = " "), type = "warning", duration = 15)
        netsimr_write_excel(sheets, file)
      }
    )
    for (id in "stats") outputOptions(output, id, suspendWhenHidden = FALSE)
    list(arguments = arguments, current = current, tested = tested)
  })
}
