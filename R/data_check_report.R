##############
#Report of the data check tool
##############

# Writes the data check tool's report: `check` the result of check_claims(), `clean` that of clean_claims(), and the `source` of the claims.
write_data_check_report <- function(file, check, clean, source = "", generated = Sys.time(), sign_off = NULL) {
  table <- function(cells, title, note = NULL) netsimr_report_table(cells, text_cols = union(1, dck_text_of(cells)), title = title, note = note)
  issues <- check$issues
  log <- dck_log_cells(clean)
  settings <- check$settings
  measure <- dck_measure(clean)
  moved <- !is.null(measure) && any(abs(clean$log[[measure]][clean$log$id != "total_row"]) > 0)
  open <- dck_open_cells(clean)
  either <- dck_either_note(check)
  sections <- list(
    list(id = "key-results", title = "Key results", content = tagList(
      tags$p(class = "section-intro", paste0(netsimr_count(check$totals$rows), " rows of ", source, ", as at ", format(settings$as_at), ".")),
      netsimr_report_figures(c(dck_check_figures(check)[1:3], dck_clean_figures(clean))),
      table(dck_total_cells(clean), "The totals", "Difference: the clean total less the control total. Control totals are typed in by the user, such as the ledger's."))),
    list(id = "problems", title = "Problems found", content = tagList(
      if (nrow(issues)) table(dck_issue_cells(issues), "In the claims as read", dck_issue_note) else tags$p("The checks found nothing."),
      if (!is.null(either)) div(class = "callout", either))),
    list(id = "fixes", title = "What was done", content = tagList(
      if (nrow(log)) table(log, "The fixes, in their order", dck_log_note) else tags$p("No fix was made: the clean claims are those read."),
      if (moved) netsimr_report_chart(function(dark) dck_moved_chart(clean, dark), "What each fix added to the total or took away", title = dck_moved_title(clean), height = 3.6),
      if (!is.null(clean$years)) tagList(
        netsimr_report_chart(function(dark) dck_years_chart(clean, dark), "The claims by year of loss, as read and clean", title = "Claims by year of loss", height = 3.6),
        table(dck_year_cells(clean), "By year of loss")),
      if (nrow(clean$changes)) table(dck_change_cells(clean$changes), "Cells changed", paste(c(dck_shown_note(nrow(clean$changes)), dck_written_note), collapse = " ")))),
    list(id = "open", title = "Still open", content = if (nrow(open)) table(open, "What the checks find in the clean claims", "Accepted: looked at and found right, for the reason given above.") else
      tags$p("The checks find nothing in the clean claims.")),
    list(id = "basis", title = "Basis", content = tagList(
      netsimr_report_table(data.frame(Setting = c("Rows of the file", "Date of the extract", "Paid and outstanding may be out by", "Unusually large", "Rare type or class"),
                                      Value = c(if (settings$several_rows) "Several per claim" else "One per claim", format(settings$as_at), netsimr_amount(settings$tolerance),
                                                paste("More than", netsimr_fmt(settings$unusual), "standard deviations of the logarithm above the middle"), paste("Below", netsimr_count(settings$rare), "rows")),
                                      stringsAsFactors = FALSE), text_cols = 1:2, title = "Settings"),
      table(dck_profile_cells(check$profile), "Columns of the file", dck_profile_note))),
    list(id = "how-to-read", title = "How to read this report", content = div(class = "callout", tags$ul(
      tags$li("The checks find what contradicts itself or cannot be. They cannot find a wrong amount or date that looks right, or a claim that is missing from the file: the control totals are for that."),
      tags$li("Claims that are not in the file are not counted anywhere here."),
      tags$li("An unusually large claim is not an error. It is listed so that someone looks at it."),
      tags$li("A fix that sets, clears or works out a value is a judgement: the reasons given are those of the person who made it.")
    ))))
  netsimr_write_report(file, "Data Check Report", "NetDataCheck by NetSimR", unname(sections),
                       accent = c(glow = "rgba(34, 211, 238, 0.28)", dark = "#083344", middle = "#164e63", bright = "#0e7490", eyebrow = "#67e8f9"),
                       generated = generated, sign_off = sign_off)
}
