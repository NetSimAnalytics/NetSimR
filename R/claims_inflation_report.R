##############
#Report of the claims inflation tool
##############

# Writes the claims inflation tool's report: `x` the result of claims_inflation(), `projection` that of project_claims()
# or NULL, the `source` of the claims, the `published` inflation (NA for none), the `columns` read, and `parts` the
# results of netsimr_report_part(), of which those left out are listed.
write_claims_inflation_report <- function(file, x, projection = NULL, source = "", published = NA_real_, columns = character(0), parts = list(),
                                          generated = Sys.time(), sign_off = NULL) {
  p <- x$periods
  table <- function(cells, title, note = NULL, text_cols = 1) netsimr_report_table(cells, text_cols = text_cols, title = title, note = note)
  excluded <- p$period[!p$used & p$claims > 0]
  sections <- list(
    list(id = "key-results", title = "Key results", content = tagList(
      tags$p(class = "section-intro", paste0(netsimr_count(sum(p$claims)), " claims of ", source, ", ", p$period[1], " to ", p$period[nrow(p)], ".")),
      if (!is.null(x$unfinished)) tags$p(inflation_unfinished_words(x)),
      netsimr_report_figures(c(cit_trend_figures(x, published), if (!is.null(projection)) cit_projection_figures(projection)[1])))),
    list(id = "what-changed", title = "What changed the average cost", content = tagList(
      netsimr_report_figures(cit_change_figures(x)),
      netsimr_report_chart(function(dark) cit_steps_chart(x, dark), "The steps from the average cost of the first period to that of the last", title = "From the first period to the last"),
      table(cit_steps_cells(x), "The steps in amounts", cit_steps_note),
      netsimr_report_chart(function(dark) cit_index_chart(x, dark), "The index of inflation and the average cost by period", title = "Inflation and the average cost", note = cit_index_note, height = 3.6),
      table(cit_period_cells(x), "By period", cit_period_note(x)))),
    list(id = "trends", title = "Trends", content = tagList(
      table(cit_trend_cells(x), "The trends", cit_trend_note(x), text_cols = c(1, 3)),
      netsimr_report_chart(function(dark) cit_line_chart(x, "Inflation", dark), "The index of inflation with its trend", title = "Inflation", height = 3.6),
      if (any(is.finite(p$frequency))) netsimr_report_chart(function(dark) cit_line_chart(x, "Frequency", dark), "The frequency with its trend", title = "Frequency", height = 3.6),
      if (nrow(x$types) > 1 && any(is.finite(x$types$trend))) tagList(
        netsimr_report_chart(function(dark) cit_type_chart(x, dark), "The inflation of each type of claim", title = "Inflation by type", height = 3.6),
        table(cit_type_cells(x), "By type", cit_type_note(x), text_cols = c(1, 8))),
      if (any(is.finite(x$sizes$trend))) table(cit_size_cells(x), "By size", cit_size_note, text_cols = c(1, 5)),
      if (!is.null(x$windows)) table(cit_window_cells(x), "On the latest periods", cit_window_note))),
    if (!is.null(projection)) list(id = "projection", title = "Projection", content = tagList(
      netsimr_report_figures(cit_projection_figures(projection)),
      netsimr_report_chart(function(dark) cit_projection_chart(x, projection, dark), "The cost of the claims so far and projected", title = "The cost so far and projected"),
      table(cit_projection_cells(projection), "The periods to come", cit_projection_note(projection)),
      table(cit_parts_cells(projection), "Frequency and average cost", text_cols = 1:2))),
    list(id = "basis", title = "Basis", content = tagList(
      div(class = "two-col",
          netsimr_report_table(data.frame(Setting = c("Length of a period", "Large losses above", "Its change a year", "Periods of the trends", "Periods left out", "Claims left out"),
                                          Value = c(x$period, if (is.null(x$large_loss)) "None" else netsimr_amount(x$large_loss), if (is.null(x$large_loss)) netsimr_dash else netsimr_percent_typed(x$threshold_trend),
                                                    if (is.null(x$trend_periods)) "All" else paste("The latest", x$trend_periods), if (length(excluded)) paste(excluded, collapse = ", ") else "None",
                                                    if (any(x$left_out > 0)) paste(netsimr_count(x$left_out[x$left_out > 0]), names(x$left_out)[x$left_out > 0], collapse = ", ") else "None"),
                                          stringsAsFactors = FALSE), text_cols = 1:2, title = "Settings"),
          if (length(columns)) netsimr_report_table(data.frame(Reads = names(columns), Column = unname(columns)), text_cols = 1:2, title = "Columns of the file")),
      netsimr_report_table(data.frame(Period = p$period, Exposure = netsimr_amount(p$exposure), `Claims so far` = netsimr_count(p$claims),
                                      `Claims factor` = ifelse(p$claims > 0, formatC(p$ultimate_claims / p$claims, format = "f", digits = 3), netsimr_dash), `Cost factor` = formatC(p$amount_factor, format = "f", digits = 3),
                                      check.names = FALSE), title = "Exposure and development"))),
    netsimr_report_omitted(parts),
    list(id = "how-to-read", title = "How to read this report", content = div(class = "callout", tags$ul(
      tags$li("Inflation is the change of the cost of the same claims: each type of claim at a price that is the same in every period. It leaves out the mix of claims and what large losses cost above their amount."),
      tags$li("It is of these claims, by their date. It has everything in it that makes a claim dearer: prices, court awards, repair methods and how claims are handled."),
      tags$li("The latest periods rest on their claims and cost factors: a factor that is too low makes the trend too low."),
      tags$li("The intervals are of the lines and of single periods. They do not allow for a trend that changes.")
    ))))
  netsimr_write_report(file, "Claims Inflation Report", "NetInflation by NetSimR", unname(Filter(Negate(is.null), sections)),
                       accent = c(glow = "rgba(250, 204, 21, 0.28)", dark = "#422006", middle = "#713f12", bright = "#a16207", eyebrow = "#fde047"),
                       generated = generated, sign_off = sign_off)
}
