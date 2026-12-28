##############
#The reserving tool's average costs, large losses and net reserves, and the horizons of its risk adjustment
##############

# The settings these parts added, with the values that leave everything as it was: a work approved
# before them is still the work approved
rsv_added_settings <- list(counts_col = "none", cost_method = "payments per claim", large_threshold = NA_real_, large_method = "cl",
                           large_alpha = NA_real_, large_severity_cap = NA_real_, large_layers = "", claims_to_date = FALSE)

# The settings without those of rsv_added_settings that are not used
rsv_without_unused <- function(values) {
  unused <- vapply(names(values), function(id) id %in% names(rsv_added_settings) && settings_same(values[[id]], rsv_added_settings[[id]]), logical(1))
  values <- values[!unused]
  # when a tail is paid says nothing without one, and before it could be chosen a tail was paid in one period
  at_once <- identical(values$tail_payment, "even") && settings_same(values$tail_payment_periods, 1)
  if (at_once || identical(or_default(values$tail_method, "none"), "none")) values <- values[!startsWith(names(values), "tail_payment")]
  values
}

# The example of a claims listing: simulated claims, whose true reserve is known. Made once a session.
rsv_claims_example <- function() {
  if (is.null(rsv_claims_example_made$input)) {
    h <- simulate_claim_histories(first_year = 2016, years = 10, claims = seq(150, 240, by = 10), severity_params = c(7.8, 1.7), severity_cap = 5e6,
                                  report_delay = 0.4, settlement_delay = 1.6, payments = 3, size_effect = 0.15, inflation = 0.04, seed = 2026)
    listing <- list(data = h$transactions, origin_date = "loss_date", transaction_date = "transaction_date", value = "incurred", claim = "claim",
                    origin_period = "year", development_period = "year", valuation_date = h$valuation_date, values = "movements", dec = ".")
    b <- h$by_origin
    rsv_claims_example_made$input <- list(
      triangle = h$paid, incurred = h$incurred, counts = h$counts, premium = signif(b$premium, 3), data = h$transactions, listing = listing,
      description = paste0("Paid claims of a simulated portfolio, made from a listing of ", netsimr_amount(nrow(h$transactions)), " payments and case estimates of ",
                           netsimr_amount(sum(b$reported)), " claims, with 4% inflation a year. As every claim is simulated to its end, the reserve needed is known: ",
                           netsimr_amount(sum(b$ultimate - b$paid)), "."))
  }
  rsv_claims_example_made$input
}
rsv_claims_example_made <- new.env(parent = emptyenv())

# The number of claims reported by origin and development period of a claims listing: each claim at its
# first transaction. `listing` has the arguments of large_losses().
rsv_listing_counts <- function(listing) {
  d <- listing$data
  date <- claims_listing_dates(d[[listing$transaction_date]], listing$transaction_date)
  id <- claims_listing_ids(d[[listing$claim]])
  usable <- which(!is.na(date) & !is.na(id) & !is.na(claims_listing_dates(d[[listing$origin_date]], listing$origin_date)) &
                    !is.na(reserving_numbers(d[[listing$value]], "value", listing$dec)))
  usable <- usable[order(date[usable])]
  first <- usable[!duplicated(id[usable])]
  claims <- data.frame(origin = d[[listing$origin_date]][first], date = d[[listing$transaction_date]][first], one = rep(1, length(first)))
  suppressWarnings(claims_triangle(claims, "origin", "date", "one", listing$origin_period, listing$development_period, listing$valuation_date))
}

# The layers typed, one a line: "750,000 xs 250,000 at 90%" is 90% of 750,000 above 250,000. An amount
# may end in k or m, and the limit may be "unlimited".
rsv_read_layers <- function(text) {
  lines <- netsimr_text_lines(text)
  if (!length(lines)) return(data.frame(retention = numeric(0), limit = numeric(0), share = numeric(0)))
  amount <- function(x) {
    x <- tolower(gsub(" ", "", x))
    # (750.000 is 750,000 in much of Europe, and could be 750)
    if (netsimr_amount_unclear(x)) return(NA_real_)
    if (x %in% c("unlimited", "inf")) return(Inf)
    by <- if (grepl("k$", x)) 1e3 else if (grepl("m$", x)) 1e6 else 1
    # (a comma is between thousands: "4,5m" is not 45 million)
    netsimr_as_numeric(sub("[km]$", "", x)) * by
  }
  rows <- lapply(seq_along(lines), function(i) {
    m <- regmatches(lines[i], regexec("^(.+?)\\s+xs\\s+(.+?)(\\s+(at|@)\\s*([0-9.]+)\\s*%)?$", lines[i], ignore.case = TRUE, perl = TRUE))[[1]]
    values <- if (length(m)) c(amount(m[3]), amount(m[2]), if (nzchar(m[6])) suppressWarnings(as.numeric(m[6])) / 100 else 1)
    if (!length(m) || anyNA(values)) {
      stop("Layer ", i, " ('", lines[i], "') is not as \"750,000 xs 250,000\" or \"750,000 xs 250,000 at 90%\".", call. = FALSE)
    }
    data.frame(retention = values[1], limit = values[2], share = values[3])
  })
  do.call(rbind, rows)
}

# A threshold to start from: the amount that about 1 claim in 50 is above, to one figure
rsv_suggested_threshold <- function(listing) {
  d <- listing$data
  amount <- reserving_numbers(d[[listing$value]], "value", listing$dec)
  id <- claims_listing_ids(d[[listing$claim]])
  ok <- !is.na(amount) & !is.na(id)
  final <- if (identical(listing$values, "snapshots")) {
    o <- order(claims_listing_dates(d[[listing$transaction_date]], listing$transaction_date))
    o <- o[ok[o]]
    amount[o][!duplicated(id[o], fromLast = TRUE)]
  } else rowsum(amount[ok], id[ok])
  final <- final[final > 0]
  if (!length(final)) return(NA_real_)
  signif(stats::quantile(final, 0.98, names = FALSE), 1)
}

# The average costs of the More methods tab
rsv_server_average_cost <- function(input, output, session, tool) {
  checked <- tool$checked
  cl <- tool$cl
  triangle <- tool$triangle

  average_cost <- reactive({
    counts <- tool$data_input()$counts
    problem <- tool$data_input()$counts_problem
    validate(need(!is.null(counts), or_default(problem, paste("This method needs the number of claims: a claim count column in the data, or a claims listing with its claim",
                                                              "column. The simulated claims example has them."))))
    rate <- function(x) if (is.numeric(x) && length(x) == 1 && is.finite(x)) x / 100 else 0
    # (a tail curve in today's money, as the payments are)
    fit <- if (rate(input$inflation_past) != 0) tool$inflation()$chain_ladder else cl()
    checked(average_cost_reserve(counts, triangle(), or_default(input$cost_method, "payments per claim"), past = rate(input$inflation_past),
                                 future = rate(input$inflation_future), average = if (identical(input$average, "simple")) "simple" else "volume",
                                 periods = tool$periods_used(), tail = fit$tail,
                                 tail_payments = reserving_tail_shares(fit, tool$tail_payments())))
  })

  output$cost_table <- renderUI({
    cells <- rsv_average_cost_cells(average_cost(), cl())
    tagList(rsv_tail_warning(average_cost()$notes), netsimr_cells_table(cells, rsv_average_cost_note(average_cost()), total = TRUE))
  })
  output$cost_per_claim_table <- renderUI(rsv_per_claim_table(average_cost()))
  output$cost_plot <- netsimr_chart(function(dark) rsv_average_cost_chart(average_cost(), dark),
                                    alt = "Ultimate cost per claim and ultimate number of claims of each origin")
  list(average_cost = average_cost)
}

rsv_average_cost_note <- function(a) {
  c(if (identical(a$method, "Payments per claim")) {
      "Each development period's payments per ultimate claim, in today's money, are paid on the ultimate claims of the later origins."
    } else "The cumulative payments per claim, in today's money, are developed by the chain ladder and multiplied by the ultimate claims.",
    "The ultimate claims are the chain ladder's of their number, and the future payments are inflated at the future claims inflation.",
    paste0("The averages are ", if (identical(a$average, "simple")) "simple" else "volume-weighted", ", over the calendar periods of the Development tab and with its ",
           "tail, a tail curve fitted in today's money. Link ratios left out there, factors entered and its regression average are not used."),
    if (any(a$future != 0) && length(a$tail_payments) > 1) rsv_tail_payments_note(a$tail_payments))
}

rsv_average_cost_cells <- function(a, cl) {
  b <- a$by_origin
  t <- a$total
  chain <- cl$by_origin$ibnr
  data.frame(Origin = c(b$origin, "Total"), Claims = netsimr_amount(c(b$claims, t[["claims"]])), `Ultimate claims` = netsimr_amount(c(b$ultimate_claims, t[["ultimate_claims"]])),
             `Cost per claim` = netsimr_amount(c(b$cost_per_claim, t[["cost_per_claim"]])), `IBNR in today's money` = netsimr_amount(c(b$ibnr_today, t[["ibnr_today"]])),
             IBNR = netsimr_amount(c(b$ibnr, t[["ibnr"]])), Ultimate = netsimr_amount(c(b$ultimate, t[["ultimate"]])),
             `Chain ladder IBNR` = netsimr_amount(c(chain, sum(chain))), check.names = FALSE, stringsAsFactors = FALSE)
}

rsv_per_claim_table <- function(a) {
  payments <- identical(a$method, "Payments per claim")
  p <- a$per_claim
  cells <- lapply(seq_len(nrow(p)), function(i) c(list(rownames(p)[i]), as.list(ifelse(is.na(p[i, ]), "", netsimr_amount(p[i, ], p[!is.na(p)])))))
  averages <- if (payments) netsimr_amount(a$averages) else c("", rsv_ratio(a$averages, 4))
  netsimr_table(c("Origin", or_default(colnames(p), as.character(seq_len(ncol(p))))), cells, c(list(if (payments) "Average" else "Factor"), as.list(unname(averages))),
                if (payments) "Payments of each development period per ultimate claim, in today's money." else
                  "Cumulative payments per claim to date, in today's money, with the factor from each development period to the next.")
}

rsv_average_cost_chart <- function(a, dark = FALSE) {
  b <- a$by_origin
  netsimr_category_chart(b$origin, bars = list(name = "Ultimate claims", values = b$ultimate_claims, colour = rsv_chart_colours(dark)$latest, y2 = "Number of claims"),
                         lines = list(list(name = "Cost per claim", values = b$cost_per_claim, colour = rsv_chart_colours(dark)$accent)),
                         x_title = "Origin", y_title = "Ultimate cost per claim", dark = dark)
}

# The Large losses tab: the capped claims, the large ones, and the reserve gross and net of layers
rsv_server_large <- function(input, output, session, tool) {
  checked <- tool$checked

  listing <- reactive({
    l <- tool$data_input()$listing
    validate(need(!is.null(l), paste("Large losses need each claim: upload a claims listing with its claim column on the Data tab,",
                                     "or choose the simulated claims example.")))
    l
  })
  threshold <- reactive({
    validate(netsimr_need_amount(input, "large_threshold", "the threshold"))
    x <- input$large_threshold
    if (length(x) == 1 && is.finite(x)) {
      validate(need(x > 0, "Enter a threshold above 0."))
      return(x)
    }
    s <- rsv_suggested_threshold(listing())
    validate(need(is.finite(s) && s > 0, "Enter the threshold of a large loss."))
    s
  })
  split <- reactive(checked(do.call(large_losses, c(listing(), list(threshold = threshold())))))
  layers <- reactive(checked(rsv_read_layers(input$large_layers)))
  net <- reactive({
    s <- split()
    v <- tool$origin_values()
    method <- or_default(input$large_method, "cl")
    # developed as the Development tab says. A tail factor typed there is of the triangle's amounts, and not
    # used when they are the paid ones and these claims the incurred
    choices <- tool$development_settings()[c("average", "periods", "tail", "tail_from", "tail_periods")]
    other_tail <- is.numeric(choices$tail) && choices$tail != 1 && !is.null(tool$data_input()$incurred)
    if (other_tail) choices$tail <- 1
    developed <- checked(do.call(chain_ladder, c(list(s$capped), choices)))
    capped <- developed
    if (method != "cl") {
      validate(need(identical(nrow(s$capped), length(v$premium)), "The large losses have other origins than the triangle."),
               need(all(is.finite(v$premium)) && all(v$premium > 0), "The Cape Cod method needs every origin's premium: enter them on the Ultimates tab."))
      capped <- checked(cape_cod(developed, v$premium))
    }
    validate(netsimr_need_amount(input, "large_severity_cap", "the largest claim"))
    cap <- input$large_severity_cap
    alpha <- input$large_alpha
    l <- layers()
    number <- function(x) length(x) == 1 && is.numeric(x) && is.finite(x)
    result <- checked(gross_to_net_reserve(s, capped, retention = if (nrow(l)) l$retention, limit = if (nrow(l)) l$limit else Inf,
                                           share = if (nrow(l)) l$share else 1, alpha = if (number(alpha)) alpha,
                                           severity_cap = if (number(cap)) cap else Inf))
    result$capped_method <- names(rsv_methods)[rsv_methods == method]
    result$alpha_fitted <- !number(alpha)
    result$developed <- list(average = developed$average, periods = choices$periods, tail = developed$tail, curve = developed$tail_curve$curve,
                             other_tail = other_tail)
    result
  })

  output$large_threshold_note <- renderUI({
    s <- quiet(rsv_suggested_threshold(listing()))
    netsimr_help(paste0("Claims are capped here, and what is above it is reserved claim by claim. Empty for ",
                        if (is.null(s) || !is.finite(s)) "a suggestion" else paste0(netsimr_amount(s), ", which about 1 claim in 50 is above"), "."))
  })
  output$large_stats <- renderUI({
    r <- net()
    t <- r$total
    ceded <- nrow(r$layers) > 0
    selected <- quiet(sum(tool$results()$ultimate))
    div(class = "dft-stats",
        netsimr_stat_tile("Large claims known", format(sum(r$large$known), big.mark = ","), icon_name = "triangle-exclamation",
                          note = paste("Above", netsimr_amount(r$threshold))),
        netsimr_stat_tile("Still expected", netsimr_fmt(sum(r$large$expected), 3), icon_name = "clock",
                          note = if (is.finite(r$alpha)) paste0("Pareto alpha ", netsimr_fmt(r$alpha, 3), if (r$alpha_fitted) ", fitted")),
        netsimr_stat_tile("Gross ultimate", netsimr_amount(t[["ultimate"]]), icon_name = "layer-group",
                          note = if (!is.null(selected) && is.finite(selected)) paste0("Selected on the Ultimates tab", tool$data_input()$large_text, ": ", netsimr_amount(selected))),
        netsimr_stat_tile("Gross IBNR", netsimr_amount(t[["ibnr"]]), icon_name = "hourglass-half", note = "Above the case estimates"),
        netsimr_stat_tile("Ceded IBNR", if (ceded) netsimr_amount(t[["ceded_ibnr"]]) else netsimr_dash, icon_name = "arrow-right-from-bracket",
                          note = if (!ceded) "No layers entered"),
        netsimr_stat_tile("Net IBNR", netsimr_amount(t[["net_ibnr"]]), icon_name = "shield-halved", accent = TRUE))
  })
  output$large_table <- renderUI(netsimr_cells_table(rsv_net_cells(net()), rsv_net_note(net()), total = TRUE))
  output$large_parts_table <- renderUI(netsimr_cells_table(rsv_large_parts_cells(net()), "The gross ultimate: the capped claims, the known large claims' part above the threshold, and what is expected of the large claims still to emerge.", total = TRUE))
  output$large_claims_table <- renderUI({
    r <- net()
    if (!nrow(r$claims)) return(netsimr_help("No claim is above the threshold."))
    netsimr_cells_table(rsv_large_claims_cells(r), if (nrow(r$claims) > 100) paste("The 100 largest of", nrow(r$claims), "claims."))
  })
  output$large_plot <- netsimr_chart(function(dark) rsv_net_chart(net(), dark), alt = "Gross and net IBNR of each origin")
  output$download_large <- downloadHandler(
    filename = function() "gross_to_net.csv",
    content = function(file) netsimr_write_csv(net()$by_origin, file)
  )
  outputOptions(output, "large_stats", suspendWhenHidden = FALSE)
  list(large_split = split, net = net)
}

rsv_layer_text <- function(l) {
  if (!nrow(l)) return("None")
  paste(vapply(seq_len(nrow(l)), function(i) paste0(if (is.finite(l$limit[i])) netsimr_amount(l$limit[i]) else "Unlimited", " xs ", netsimr_amount(l$retention[i]),
                                                    if (l$share[i] < 1) paste0(" at ", format(100 * l$share[i]), "%")), character(1)), collapse = "; ")
}

rsv_net_cells <- function(r) {
  b <- r$by_origin
  t <- r$total
  of <- function(name) netsimr_amount(c(b[[name]], t[[name]]))
  data.frame(Origin = c(b$origin, "Total"), Latest = of("latest"), Ultimate = of("ultimate"), IBNR = of("ibnr"), `Ceded to date` = of("ceded_latest"),
             `Ceded ultimate` = of("ceded_ultimate"), `Ceded IBNR` = of("ceded_ibnr"), `Net ultimate` = of("net_ultimate"), `Net IBNR` = of("net_ibnr"),
             check.names = FALSE, stringsAsFactors = FALSE)
}
rsv_large_parts_cells <- function(r) {
  b <- r$by_origin
  t <- r$total
  of <- function(name) netsimr_amount(c(b[[name]], t[[name]]))
  data.frame(Origin = c(b$origin, "Total"), `Large claims known` = format(c(r$large$known, sum(r$large$known)), trim = TRUE),
             `Share known` = c(netsimr_percent(r$large$share_known), ""), `Still expected` = netsimr_fmt(c(r$large$expected, sum(r$large$expected)), 3),
             `Capped ultimate` = of("capped_ultimate"), `Known, above the threshold` = of("large_known"), `Expected, above the threshold` = of("large_future"),
             `Gross ultimate` = of("ultimate"), check.names = FALSE, stringsAsFactors = FALSE)
}
rsv_large_claims_cells <- function(r, most = 100) {
  c <- r$claims[order(-r$claims$amount), ]
  c <- utils::head(c, most)
  data.frame(Claim = c$claim, Origin = c$origin, Amount = netsimr_amount(c$amount), Ceded = netsimr_amount(c$ceded), Net = netsimr_amount(c$amount - c$ceded),
             check.names = FALSE, stringsAsFactors = FALSE)
}
rsv_net_note <- function(r) {
  d <- r$developed
  tail <- if (d$tail == 1) paste0("no tail", if (!is.null(d$curve)) ", as these claims have stopped developing by the last periods") else
    paste0("a tail factor of ", rsv_ratio(d$tail, 4), if (!is.null(d$curve)) paste0(" (that tab's ", tolower(rsv_curve_label(d$curve)), " curve, fitted to these claims)"))
  c(paste0("Claims capped at ", netsimr_amount(r$threshold), " are developed by the ", if (r$capped_method == "Chain ladder") "chain ladder" else paste(r$capped_method, "method"),
           ", as chosen on the Development tab: ", rsv_average_words[[d$average]], " of the link ratios", if (!is.null(d$periods)) paste0(" of the latest ", d$periods, " calendar periods"),
           ", and ", tail, ". Link ratios left out there and factors entered are not used."),
    if (d$other_tail) "The tail factor entered there is of the paid claims, and these are the incurred: choose a tail curve to give them a tail.",
    "The number of large claims is developed with volume-weighted factors of every period and no tail. The claims are the listing's incurred amounts, when it has them, and the IBNR is then the reserve above the case estimates.",
    if (r$mean_excess > 0) paste0("A large claim still to emerge costs ", netsimr_amount(r$mean_excess), " above the threshold on average",
                                  if (nrow(r$layers)) paste0(", of which ", netsimr_amount(r$mean_ceded), " is ceded"), "."),
    if (nrow(r$layers)) paste0("Layers: ", rsv_layer_text(r$layers), ", for each claim; aggregate limits and events of several claims are not considered."),
    r$notes)
}
rsv_net_chart <- function(r, dark = FALSE) {
  b <- r$by_origin
  netsimr_category_chart(b$origin, bars = list(name = "Gross IBNR", values = b$ibnr, colour = rsv_chart_colours(dark)$latest),
                         lines = list(list(name = "Net IBNR", values = b$net_ibnr, colour = rsv_chart_colours(dark)$accent)),
                         x_title = "Origin", y_title = "IBNR", dark = dark)
}

# The confidence level of the risk adjustment by horizon, as a table's cells
rsv_horizon_cells <- function(h) {
  x <- h$horizons
  data.frame(Horizon = x$horizon, Distribution = c(lognormal = "Lognormal", normal = "Normal", bootstrap = "Bootstrap")[x$basis],
             `Standard error` = netsimr_amount(x$se), CV = netsimr_percent(x$cv), `Confidence level` = netsimr_percent(x$confidence_level),
             check.names = FALSE, stringsAsFactors = FALSE, row.names = NULL)
}
rsv_horizon_note <- function(h) {
  c("The same risk adjustment covers more of what can happen in one year than of what can happen until the claims are paid, so a confidence",
    "level needs its horizon beside it. Compare the rows of the same distribution: the first row's standard error is Merz and W\u00fcthrich's and the",
    "other Mack's, both of the volume-weighted chain ladder without a tail.",
    if (h$horizons$horizon[1] != "One year") {
      paste("This triangle's development periods are shorter than a year, so the first row is over the next one only: its confidence level is",
            "higher than over a year.")
    })
}

# The UI of the parts above
rsv_average_cost_settings <- function() {
  tagList(tags$hr(class = "sim-divider"),
          div(class = "sim-section-label", "Average cost"),
          radioButtons("cost_method", "Projected", c("Payments per claim" = "payments per claim", "Average cost to date" = "average cost"), "payments per claim"),
          netsimr_help("The number of claims and their cost are projected apart, with the claims inflation above. Needs a claim count column, or a claims listing."))
}
rsv_large_panel <- function() {
  bslib::nav_panel(
    title = "Large losses", value = "large", icon = icon("triangle-exclamation"),
    netsimr_page_intro("Large losses and net reserves", "Large claims reserved on their own, and the reserve gross and net of excess of loss reinsurance."),
    netsimr_layout(
      netsimr_settings_card(
        "sliders", "Settings", "Large claims and the reinsurance on them.",
        netsimr_amount_input("large_threshold", "Threshold of a large claim", value = NA, min = 0),
        uiOutput("large_threshold_note"),
        selectInput("large_method", "Capped claims by", choices = rsv_methods[rsv_methods %in% c("cl", "cc")], selectize = FALSE),
        numericInput("large_alpha", "Pareto alpha above it (empty to fit)", value = NA, min = 0.01, step = 0.1),
        netsimr_amount_input("large_severity_cap", "Largest possible claim (empty for none)", value = NA, min = 0),
        tags$hr(class = "sim-divider"),
        textAreaInput("large_layers", "Reinsurance layers, one a line", rows = 3, width = "100%", placeholder = "750,000 xs 250,000\n4m xs 1m at 90%"),
        netsimr_help("Limit xs retention for each claim, with the share placed if not all of it. The retention cannot be below the threshold.")
      ),
      uiOutput("large_stats"),
      bslib::card(
        netsimr_card_header("table-cells", "Gross and net", "Each origin's claims before and after the layers."),
        bslib::card_body(uiOutput("large_table"), div(class = "netsimr-downloads", downloadButton("download_large", "Gross to net (CSV)", class = "btn-outline-dft")))
      ),
      netsimr_result_tabs(
        id = "large_tabs",
        bslib::nav_panel("IBNR", netsimr_plot_output("large_plot")),
        bslib::nav_panel("How it is made", uiOutput("large_parts_table")),
        bslib::nav_panel("Large claims", uiOutput("large_claims_table"))
      )
    )
  )
}

# The report's parts
rsv_large_report_section <- function(r) {
  list(id = "large", title = "Large losses and net reserves", content = tagList(
    netsimr_report_table(rsv_net_cells(r), title = "Gross and net by origin", note = paste(rsv_net_note(r), collapse = " ")),
    netsimr_report_table(rsv_large_parts_cells(r), title = "How the gross ultimate is made"),
    if (nrow(r$claims)) netsimr_report_table(rsv_large_claims_cells(r, 25), text_cols = 1:2, title = "The largest claims",
                                             note = if (nrow(r$claims) > 25) paste("The 25 largest of", nrow(r$claims), "above the threshold.")),
    netsimr_report_chart(function(dark) rsv_net_chart(r, dark), "Gross and net IBNR of each origin", title = "Gross and net IBNR")
  ))
}
