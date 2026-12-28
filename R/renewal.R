##############
#Renewal quotes against technical prices
##############

#' Compare reinsurance quotes with technical prices
#'
#' @description Puts the premiums quoted for the layers of a programme beside the technical
#'   premium of each: the rates on line, the loss on line, the payback, the margin left to the
#'   reinsurer and the change on the expiring premium.
#' @details The technical premium is \code{\link{technical_premium}}'s, with the loading. The
#'   margin of a quote is what is left of its expected premium, with the expected
#'   reinstatement premiums, after the expected loss:
#'   \eqn{1 - EL / (P (1 + r u))}, for the reinstatement rate \eqn{r} and the expected
#'   reinstated share \eqn{u}. The payback is the number of years of the premium that pay one
#'   full limit.
#' @param quotes A data frame with a row for each layer: \code{layer} (its name),
#'   \code{deductible}, \code{limit}, \code{expected_loss} and \code{quoted}, the upfront
#'   premium quoted (NA without a quote). Optional columns: \code{expiring}, the premium that
#'   expires; \code{reinstatements} (\code{Inf} by default) and \code{reinstatement_rate} (1
#'   by default); and \code{used}, the expected reinstated cover as a share of the limit.
#' @param loading The loading of the technical premium, as a share of the premium.
#' @param tolerance The difference from the technical premium that counts as in line with it.
#' @return A data frame of class \code{netsimr_quotes}, a row for each layer: the columns
#'   given and \code{technical} (the technical upfront premium), \code{difference} and
#'   \code{difference_share} (of the quote from it), \code{rol_quoted},
#'   \code{rol_technical}, \code{loss_on_line}, \code{payback}, \code{margin},
#'   \code{change} (on the expiring premium) and \code{view}: \code{"above technical"},
#'   \code{"in line"}, \code{"below technical"} or \code{"no quote"}.
#' @seealso \code{\link{technical_premium}}, \code{\link{burning_cost}}.
#' @export
#' @examples
#' compare_quotes(data.frame(
#'   layer = c("First", "Second"), deductible = c(1e6, 5e6), limit = c(4e6, 5e6),
#'   reinstatements = c(1, 1), expected_loss = c(1.2e6, 3e5),
#'   quoted = c(1.5e6, 5.5e5), expiring = c(1.4e6, 5e5)
#' ), loading = 0.25)
compare_quotes <- function(quotes, loading = 0, tolerance = 0.05) {
  pricing_check_table(quotes, "quotes", c("deductible", "limit", "expected_loss"))
  if (!all(c("layer", "quoted") %in% names(quotes))) stop("quotes needs the columns layer and quoted.", call. = FALSE)
  pricing_check_number(tolerance, "tolerance", min = 0)
  n <- nrow(quotes)
  column <- function(name, default) if (name %in% names(quotes)) quotes[[name]] else rep(default, n)
  quoted <- as.numeric(quotes$quoted)
  expiring <- as.numeric(column("expiring", NA_real_))
  if (any(c(quoted, expiring) <= 0, na.rm = TRUE)) stop("The premiums quoted and expiring must be above 0, or NA.", call. = FALSE)
  reinstatements <- as.numeric(column("reinstatements", Inf))
  rate <- as.numeric(column("reinstatement_rate", 1))
  used <- as.numeric(column("used", NA_real_))
  technical <- lapply(seq_len(n), function(i) {
    technical_premium(quotes$expected_loss[i], quotes$limit[i], loading, reinstatements[i], rate[i], if (!is.na(used[i])) used[i])
  })
  premium <- vapply(technical, function(t) t$upfront_premium, numeric(1))
  share <- ifelse(reinstatements > 0, rate * vapply(technical, function(t) t$used, numeric(1)), 0)
  difference <- quoted / premium - 1
  out <- data.frame(layer = as.character(quotes$layer), deductible = quotes$deductible, limit = quotes$limit, reinstatements = reinstatements,
                    reinstatement_rate = rate, expected_loss = quotes$expected_loss, technical = premium, quoted = quoted, expiring = expiring,
                    difference = quoted - premium, difference_share = difference, rol_quoted = quoted / quotes$limit, rol_technical = premium / quotes$limit,
                    loss_on_line = quotes$expected_loss / quotes$limit, payback = quotes$limit / quoted,
                    margin = 1 - quotes$expected_loss / (quoted * (1 + share)), change = quoted / expiring - 1,
                    view = ifelse(is.na(quoted), "no quote", ifelse(difference > tolerance, "above technical", ifelse(difference < -tolerance, "below technical", "in line"))),
                    stringsAsFactors = FALSE)
  attr(out, "loading") <- loading
  class(out) <- c("netsimr_quotes", "data.frame")
  out
}

#' @export
#' @keywords internal
print.netsimr_quotes <- function(x, ...) {
  # (some of its columns alone are a table like any other)
  if (!all(c("layer", "quoted", "technical", "difference_share", "rol_quoted", "loss_on_line", "margin", "change", "view") %in% names(x))) {
    print(structure(x, class = "data.frame"), ...)
    return(invisible(x))
  }
  money <- function(v) print_amount(v, missing = "")
  percent <- function(v) ifelse(is.na(v), "", netsimr_percent(v))
  print(data.frame(Layer = x$layer, Quoted = money(x$quoted), Technical = money(x$technical), Difference = percent(x$difference_share), `Rate on line` = percent(x$rol_quoted),
                   `Loss on line` = percent(x$loss_on_line), Margin = percent(x$margin), Change = percent(x$change), View = x$view, check.names = FALSE), row.names = FALSE)
  invisible(x)
}

# ---- The Renewal tab of NetTreaty

# The layers of the grid: the tool's example programme, without quotes, as a quote is the user's to give
rnw_few_losses <- 5
rnw_defaults <- data.frame(name = c("First layer", "Second layer", "", "", ""), deductible = c(1e6, 5e6, NA, NA, NA), limit = c(4e6, 5e6, NA, NA, NA),
                           reinstatements = c(1, 1, NA, NA, NA), quoted = NA_real_, expiring = NA_real_, stringsAsFactors = FALSE)
rnw_fields <- names(rnw_defaults)
# the name of each column in a settings file
rnw_keys <- c(name = "rnw_names", deductible = "rnw_deductibles", limit = "rnw_limits", reinstatements = "rnw_reinstatements", quoted = "rnw_quoted", expiring = "rnw_expiring")

# One sentence on each layer, from its figures
rnw_sentence <- function(q) {
  vapply(seq_len(nrow(q)), function(i) {
    x <- q[i, ]
    layer <- paste0(x$layer, " (", netsimr_amount(x$limit), " xs ", netsimr_amount(x$deductible), "): ")
    if (is.na(x$quoted)) return(paste0(layer, "no quote; the technical premium is ", netsimr_amount(x$technical), "."))
    if (x$technical <= 0) return(paste0(layer, "quoted at ", netsimr_amount(x$quoted), "; the technical premium is 0, as the rating expects no loss to the layer."))
    paste0(layer, "quoted at ", netsimr_amount(x$quoted), ", ",
           switch(x$view, `in line` = "in line with", `above technical` = paste(netsimr_percent(x$difference_share), "above"), `below technical` = paste(netsimr_percent(-x$difference_share), "below")),
           " the technical premium of ", netsimr_amount(x$technical),
           if (!is.na(x$change)) paste0("; ", if (abs(x$change) < 5e-4) "unchanged from" else paste(netsimr_percent(abs(x$change)), if (x$change > 0) "up on" else "down on"), " the expiring premium"),
           ". The reinsurer keeps ", netsimr_percent(x$margin), " of its expected premium after the expected loss.")
  }, character(1))
}

# The quotes together against the technical premiums, when there is one to set them against
rnw_from_technical <- function(q) if (sum(q$technical) > 0) paste(netsimr_percent(sum(q$quoted) / sum(q$technical) - 1), "from technical")

rnw_quote_table <- function(q) {
  or_dash <- function(shown, x) ifelse(is.na(x), netsimr_dash, shown)
  rows <- lapply(seq_len(nrow(q)), function(i) {
    x <- q[i, ]
    list(x$layer, paste0(netsimr_amount(x$limit), " xs ", netsimr_amount(x$deductible), ", ", xlp_reinstatement_text(x$reinstatements, x$reinstatement_rate)), or_dash(netsimr_amount(x$quoted), x$quoted), netsimr_amount(x$technical),
         or_dash(netsimr_percent(x$difference_share), x$quoted), or_dash(netsimr_percent(x$rol_quoted, 2), x$quoted), netsimr_percent(x$rol_technical, 2),
         netsimr_percent(x$loss_on_line, 2), or_dash(paste(netsimr_fmt(x$payback, 3), "years"), x$quoted), or_dash(netsimr_percent(x$margin), x$quoted),
         or_dash(netsimr_percent(x$change), x$change))
  })
  total <- if (nrow(q) > 1 && !anyNA(q$quoted)) {
    list("Programme", "", netsimr_amount(sum(q$quoted), scale = q$quoted), netsimr_amount(sum(q$technical), scale = q$technical), netsimr_percent(sum(q$quoted) / sum(q$technical) - 1), "", "", "", "", "",
         if (anyNA(q$expiring)) netsimr_dash else netsimr_percent(sum(q$quoted) / sum(q$expiring) - 1))
  }
  list(header = c("Layer", "Terms", "Quoted", "Technical", "Difference", "Rate on line", "Technical rate on line", "Loss on line", "Payback", "Margin", "Change"),
       rows = rows, total = total,
       note = paste0("Premiums are upfront. Technical: the layer's expected loss with a loading of ", netsimr_percent_typed(attr(q, "loading")), " of the premium. Loss on line: the expected loss over the limit. ",
                     "Margin: the share of the expected premium, with reinstatements, left after the expected loss. Change: on the expiring premium."))
}

rnw_history_table <- function(history) {
  years <- history[[1]]$year
  rows <- lapply(seq_along(years), function(i) c(list(years[i]), lapply(history, function(h) if (h$included[i]) netsimr_amount(h$loss[i]) else netsimr_dash)))
  used <- function(h) h$loss[h$included]
  list(header = c("Year", names(history)), rows = c(rows, list(c(list("Years with a loss"), lapply(history, function(h) paste(sum(used(h) > 0), "of", length(used(h))))))),
       total = c(list("Average"), lapply(history, function(h) netsimr_amount(mean(used(h))))),
       note = "Each past year's losses to the layer, with inflation and development, at the rating year's premium: what the layer would have paid. The average gives every year the same weight.")
}

rnw_chart <- function(q, dark = FALSE) {
  quoted <- !is.na(q$quoted)
  netsimr_category_chart(q$layer, bars = list(name = "Technical premium", values = q$technical, colour = xlp_chart_colours(dark)$accent_soft),
                         lines = if (all(quoted)) list(list(name = "Quoted premium", values = q$quoted, colour = netsimr_palette[1])),
                         x_title = "Layer", y_title = "Upfront premium", dark = dark)
}

xlp_server_renewal <- function(input, output, session, tool) {
  number <- tool$number
  rows <- seq_len(nrow(rnw_defaults))
  rnw_id <- function(field, i) paste0("rnw_", field, "_", i)
  loaded_renewal <- reactiveVal(NULL)
  rnw_value <- function(field, i) {
    x <- input[[rnw_id(field, i)]]
    if (!is.null(x)) return(x)
    saved <- loaded_renewal()
    if (!is.null(saved)) saved[[field]][i] else rnw_defaults[[field]][i]
  }

  output$renewal_inputs <- renderUI({
    columns <- c("Layer", "Deductible", "Limit", "Reinst.", "Quoted premium", "Expiring premium")
    cells <- isolate(lapply(rows, function(i) {
      amount <- function(field, label) netsimr_hidden_label(netsimr_amount_input(rnw_id(field, i), paste(label, "of layer", i), value = rnw_value(field, i), min = 0))
      inputs <- list(
        netsimr_hidden_label(textInput(rnw_id("name", i), paste("Name of layer", i), value = rnw_value("name", i), width = "100%")),
        amount("deductible", "Deductible"), amount("limit", "Limit"),
        netsimr_hidden_label(numericInput(rnw_id("reinstatements", i), paste("Reinstatements of layer", i), value = rnw_value("reinstatements", i), min = 0, step = 1, width = "100%")),
        amount("quoted", "Quoted premium"), amount("expiring", "Expiring premium")
      )
      div(class = "xlp-prog-row", Map(function(cell, label) div(class = "xlp-prog-cell", `data-label` = label, cell), inputs, columns))
    }))
    tagList(
      div(class = "xlp-year-wrap",
          div(class = "xlp-year-grid xlp-prog-grid",
              style = "grid-template-columns: minmax(9rem, 1.4fr) repeat(2, minmax(7rem, 1fr)) minmax(4.5rem, 0.6fr) repeat(2, minmax(7rem, 1fr)); min-width: 760px;",
              lapply(columns, function(x) div(class = "dft-grid-head", x)), cells)),
      netsimr_help("Leave a layer's name empty to leave it out, and a premium empty when there is no quote. Empty reinstatements are unlimited;",
                   "they are paid at the Layer tab's rate. These layers have no annual aggregate deductible, even when the Layer tab's layer has one.")
    )
  })

  layers <- reactive({
    out <- lapply(rows, function(i) {
      name <- trimws(as.character(or_default(rnw_value("name", i), "")))
      if (!nzchar(name)) return(NULL)
      v <- function(field) number(rnw_value(field, i))
      validate(need(is.finite(v("limit")) && v("limit") > 0 && is.finite(v("deductible")) && v("deductible") >= 0,
                    paste0("Enter the deductible of '", name, "', at least 0, and its limit, above 0.")),
               need(!is.finite(v("reinstatements")) || (v("reinstatements") >= 0 && v("reinstatements") == round(v("reinstatements"))),
                    paste0("The reinstatements of '", name, "' must be a whole number of at least 0.")),
               need(all(is.na(c(v("quoted"), v("expiring"))) | c(v("quoted"), v("expiring")) > 0), paste0("The premiums of '", name, "' must be above 0, or empty.")),
               netsimr_need_amount(input, rnw_id("quoted", i), paste0("the premium quoted for '", name, "'")),
               netsimr_need_amount(input, rnw_id("expiring", i), paste0("the expiring premium of '", name, "'")))
      reinstatements <- if (is.finite(v("reinstatements"))) v("reinstatements") else Inf
      list(name = name, deductible = v("deductible"), limit = v("limit"), reinstatements = reinstatements, reinstatement_rate = tool$layer()$reinstatement_rate,
           aggregate_deductible = 0, aggregate_limit = if (is.finite(reinstatements)) (reinstatements + 1) * v("limit") else Inf, quoted = v("quoted"), expiring = v("expiring"))
    })
    out <- Filter(Negate(is.null), out)
    names <- vapply(out, function(l) l$name, character(1))
    validate(need(length(out) > 0, "Name at least one layer."), need(!anyDuplicated(names), "Give each layer its own name."))
    stats::setNames(out, names)
  })

  # each layer priced as the Pricing tab prices the Layer tab's
  renewal <- reactive({
    r <- tool$rating()
    priced <- lapply(layers(), function(lay) {
      m <- tool$method_rates_for(lay)
      validate(need(is.finite(m$Blended$rate), paste0("Neither the experience nor the exposure can rate '", lay$name, "': check their tabs.")))
      burning <- quiet(tool$bc_for(lay))
      el <- m$Blended$rate * r$premium
      list(expected_loss = el, used = m$Blended$used, note = m$Blended$note, weight = m$weight, n = m$experience_n, pareto = identical(m$experience, "Pareto"),
           # (what the layer would have paid of each year's losses at the rating year's premium is at most its cover)
           history = if (!is.null(burning)) with(burning$by_year, data.frame(
             year = year, loss = pmin(developed_losses * r$premium / onlevel_premium, lay$aggregate_limit), included = included)))
    })
    l <- layers()
    field <- function(name) vapply(l, function(x) x[[name]], numeric(1))
    quotes <- data.frame(layer = names(l), deductible = field("deductible"), limit = field("limit"), reinstatements = field("reinstatements"),
                         reinstatement_rate = field("reinstatement_rate"), expected_loss = vapply(priced, function(p) p$expected_loss, numeric(1)),
                         used = vapply(priced, function(p) p$used, numeric(1)), quoted = field("quoted"), expiring = field("expiring"))
    history <- lapply(priced, function(p) p$history)
    # (the layers a note is of are named, when it is not of all of them)
    notes <- vapply(priced, function(p) or_default(p$note, ""), character(1))
    notes <- vapply(unique(notes[nzchar(notes)]), function(note) {
      if (all(notes == note)) note else paste0(paste(names(l)[notes == note], collapse = ", "), ": ", note)
    }, character(1), USE.NAMES = FALSE)
    # (the weight of the experience is one for all layers, also for those it says little of)
    few <- vapply(priced, function(p) p$weight > 0 && length(p$n) == 1 && is.finite(p$n) && p$n < rnw_few_losses, logical(1))
    notes <- c(notes, vapply(names(l)[few], function(name) {
      p <- priced[[name]]
      paste0(name, ": the experience has ", netsimr_percent(p$weight, 0), " of its price, on ", if (p$n == 0) "no losses" else paste(p$n, if (p$n == 1) "loss" else "losses"),
             if (p$pareto) " above the Pareto threshold" else " in the layer", ". A lower weight on the Pricing tab leaves more of it to the exposure rating.")
    }, character(1), USE.NAMES = FALSE))
    list(quotes = netsimr_checked(compare_quotes(quotes, r$loading)),
         history = if (!any(vapply(history, is.null, logical(1)))) history, notes = notes)
  })
  rnw_quoted <- reactive(any(!is.na(renewal()$quotes$quoted)))

  output$renewal_stats <- renderUI({
    q <- renewal()$quotes
    known <- !is.na(q$quoted)
    div(class = "dft-stats",
        netsimr_stat_tile("Technical premium", netsimr_amount(sum(q$technical)), icon_name = "tags", accent = TRUE, note = paste(nrow(q), if (nrow(q) == 1) "layer," else "layers,", "upfront")),
        netsimr_stat_tile("Quoted", if (all(known)) netsimr_amount(sum(q$quoted)) else netsimr_dash, icon_name = "handshake",
                          note = if (all(known)) rnw_from_technical(q) else paste(sum(known), "of", nrow(q), "layers quoted")),
        netsimr_stat_tile("Expected loss", netsimr_amount(sum(q$expected_loss)), icon_name = "coins", note = "Of the layers; reinstatement premiums pay part"),
        netsimr_stat_tile("Above technical", sum(q$view == "above technical"), icon_name = "arrow-up", note = "Layers quoted more than 5% above"))
  })
  output$renewal_table <- renderUI(tagList(do.call(netsimr_table, rnw_quote_table(renewal()$quotes)),
                                           lapply(renewal()$notes, netsimr_help)))
  output$renewal_history <- renderUI({
    h <- renewal()$history
    validate(need(!is.null(h), "The history needs the losses and premiums of the Experience tab."))
    do.call(netsimr_table, rnw_history_table(h))
  })
  tool$add_chart("renewal_plot", function(in_dark) rnw_chart(renewal()$quotes, in_dark), alt = "The technical and quoted premium of each layer")

  output$download_renewal <- downloadHandler(
    filename = function() "reinsurance_renewal_pack.html",
    content = function(file) {
      r <- renewal()
      write_renewal_pack(file, r$quotes, r$history, tool$rating(), trimws(or_default(input$rnw_text, "")), basis = rnw_basis(), sign_off = tool$sign_off$report(), notes = r$notes)
    }
  )
  output$download_renewal_csv <- downloadHandler(
    filename = function() "reinsurance_quotes.csv",
    content = function(file) netsimr_write_csv(as.data.frame(unclass(renewal()$quotes)), file)
  )
  # how the technical prices were made
  rnw_basis <- function() {
    m <- lapply(layers(), tool$method_rates_for)
    r <- tool$rating()
    list(Pricing = list(`Rating year` = format(r$year), `Subject premium` = netsimr_amount(r$premium), Loading = netsimr_percent_typed(r$loading),
                        `Experience rate` = m[[1]]$experience,
                        `Weight of the experience` = rnw_weights_text(vapply(m, function(x) x$weight, numeric(1))),
                        `Claims inflation` = paste0(format(number(input$inflation)), "% a year"),
                        `Exposure rate` = or_default(quiet(tool$exposure_basis()), "Not available")))
  }

  list(rnw_id = rnw_id, rnw_value = rnw_value, loaded_renewal = loaded_renewal, layers = layers, renewal = renewal, rnw_quoted = rnw_quoted)
}

# The weight of the experience in each layer's price, named by the layers: one figure when they are
# the same, as a layer that only one method can rate has all of the weight on it
rnw_weights_text <- function(weights) {
  text <- paste0(round(100 * weights), "%")
  if (length(unique(text)) == 1) text[1] else paste(paste0(names(weights), " ", text), collapse = ", ")
}

# The renewal pack: the recommendation, the quotes against the technical prices and the layers' history
write_renewal_pack <- function(file, quotes, history, rating, text = "", basis = list(), generated = Sys.time(), sign_off = NULL, notes = character(0)) {
  known <- !is.na(quotes$quoted)
  paragraphs <- trimws(strsplit(text, "\n", fixed = TRUE)[[1]])
  sections <- list(
    list(id = "recommendation", title = "Recommendation", content = tagList(
      if (any(nzchar(paragraphs))) div(class = "callout", lapply(paragraphs[nzchar(paragraphs)], tags$p)),
      netsimr_report_tiles(c(list(`Technical premium` = list(value = netsimr_amount(sum(quotes$technical)), note = "Upfront, all layers")),
                             if (all(known)) list(`Quoted premium` = list(value = netsimr_amount(sum(quotes$quoted)), note = rnw_from_technical(quotes))),
                             list(`Expected loss` = list(value = netsimr_amount(sum(quotes$expected_loss)), note = paste("Rating year", rating$year))))),
      tags$ul(lapply(rnw_sentence(quotes), tags$li)))),
    list(id = "quotes", title = "Quotes against technical prices", content = tagList(
      netsimr_report_html_table(rnw_quote_table(quotes), text_cols = 1:2),
      lapply(notes, function(note) tags$p(class = "section-intro", note)),
      netsimr_report_chart(function(dark) rnw_chart(quotes, dark), "The technical and quoted premium of each layer", title = "Premium by layer"))),
    if (!is.null(history)) list(id = "history", title = "History of each layer", content = netsimr_report_html_table(rnw_history_table(history))),
    list(id = "basis", title = "Basis", content = netsimr_report_settings(basis)),
    list(id = "how-to-read", title = "How to read this pack", content = div(class = "callout", tags$ul(
      tags$li("The technical premium is what the losses and exposure say the layer costs, with the loading: a quote above it pays the reinsurer more than that, for its view of the risk, its capital or the market."),
      tags$li("A high layer has few or no losses in its history: its technical price is less certain than a low layer's. How much of each price is from the experience and how much from the exposure rating is under Basis."),
      tags$li("The figures say what a layer costs, not whether it is needed: compare that with the capital it saves."))))
  )
  netsimr_write_report(file, "Reinsurance Renewal Pack", "NetTreaty by NetSimR", Filter(Negate(is.null), sections),
                       accent = c(glow = "rgba(251, 113, 133, 0.32)", dark = "#4c0519", middle = "#881337", bright = "#e11d48", eyebrow = "#fda4af"), generated = generated, sign_off = sign_off)
}
