##############
#Report of the rate change tool
##############

# Writes the rate change tool's report. `rates` is NULL or a list with the result of rate_change(),
# the `source` of the renewals, a `note` on its rows, if any, the tables by `segments` (named by what they
# are by), the `columns` read and the `exchange` rates, if any; `plan` NULL or a list with the result of
# plan_against_actual(), the `index` of its rates, if any, its `source` and a `note` on its units, if any;
# `parts` the results of netsimr_report_part(), of which those left out are listed.
write_rate_change_report <- function(file, rates = NULL, plan = NULL, parts = list(), generated = Sys.time(), sign_off = NULL) {
  most <- 30
  shorten <- function(table, by) rch_largest_rows(table, by, most)
  cut_note <- function(table) if (nrow(table) > most) paste0(" The ", most, " with the most premium, of ", nrow(table), "; the total is of all.")

  sections <- list()
  if (!is.null(rates)) {
    result <- rates$result
    total <- result$total
    policies <- result$policies
    # (a book without a rate change, such as one of new business only, can have a price adequacy)
    changed <- total$assessed > 0
    sections$key <- list(id = "key-results", title = "Key results", content = tagList(
      tags$p(class = "section-intro", paste0(netsimr_count(nrow(policies)), " policies of ", rates$source, ": ", netsimr_count(total$renewed), " renewed, ",
                                             netsimr_count(total$new), " new and ", netsimr_count(total$lapsed), " lapsed.")),
      if (length(rates$note)) div(class = "callout", lapply(rates$note, tags$p)),
      if (changed) netsimr_report_figures(rch_figures(result))))
    sections$steps <- if (changed) list(id = "what-changed", title = "What changed", content = tagList(
      netsimr_report_chart(function(dark) rch_steps_chart(total, dark), "The steps from the expiring to the renewing premium",
                           title = "From the expiring to the renewing premium",
                           note = "Each step as a share of the expiring premium, of the policies renewed with a rate change."),
      netsimr_report_table(rch_steps_cells(total), title = "The steps in amounts"),
      netsimr_report_chart(function(dark) rch_spread_chart(policies, dark), "The policies by their rate change", title = "The spread of the rate changes",
                           note = "The number of policies in each band; those beyond 40% are in the end bands.", height = 3.6)))
    sections$segments <- if (changed && length(rates$segments)) list(id = "rate-change", title = "Rate change by segment", content = lapply(names(rates$segments), function(name) {
      table <- rates$segments[[name]]
      shown <- shorten(table, table$expiring_premium)
      tagList(
        netsimr_report_table(rch_rate_cells(shown, total, name), title = paste("By", name), note = paste0(rch_rate_note, cut_note(table))),
        netsimr_report_chart(function(dark) rch_segment_chart(shown, name, dark), paste("The rate change by", name), height = 3.6))
    }))
    sections$adequacy <- if (is.finite(total$adequacy)) list(id = "price-adequacy", title = "Price adequacy", content = tagList(
      netsimr_report_figures(rch_adequacy_figures(result)),
      lapply(names(rates$segments), function(name) {
        table <- rates$segments[[name]]
        table <- table[is.finite(table$adequacy), , drop = FALSE]
        if (nrow(table) == 0) return(NULL)
        shown <- shorten(table, table$priced_premium)
        tagList(
          netsimr_report_table(rch_adequacy_cells(shown, total, name), title = paste("By", name),
                               note = paste0(rch_adequacy_note, cut_note(table))),
          netsimr_report_chart(function(dark) rch_adequacy_chart(shown, name, dark), paste("The price adequacy by", name), height = 3.6))
      })))
  }
  if (!is.null(plan)) {
    result <- plan$result
    years <- result$all_years
    sections$plan <- list(id = "plan-against-actual", title = "Plan against actual", content = tagList(
      tags$p(class = "section-intro", paste0(plan$source, ", with a claims trend of ", netsimr_percent(result$trend), " a year and a rate change of ",
                                             netsimr_signed_percent(result$next_rate_change), " planned for ", result$next_year, ".")),
      if (!is.null(plan$note)) div(class = "callout", tags$p(plan$note)),
      netsimr_report_figures(rch_plan_figures(result)),
      netsimr_report_chart(function(dark) rch_plan_chart(years, dark), "The planned and actual loss ratios by year", title = "Loss ratios"),
      netsimr_report_table(rch_plan_year_cells(years), title = if (nrow(result$by_class) > 1) "By year, all classes" else "By year", note = rch_plan_note),
      netsimr_report_chart(function(dark) rch_difference_chart(years, dark), "The difference between the actual and the planned loss ratios",
                           title = "Actual less plan", height = 3.6),
      netsimr_report_table(rch_plan_class_cells(result$by_class, result$next_year), title = "By class", note = rch_class_note),
      if (!is.null(plan$index)) tagList(
        netsimr_report_chart(function(dark) rch_index_chart(plan$index, dark), "The index of the rates by year", title = "Rate index", height = 3.6),
        netsimr_report_table(rch_index_cells(plan$index), title = "The index by year", note = rch_index_note))))
  }
  if (!is.null(rates)) {
    result <- rates$result
    problems <- result$problems
    sections$basis <- list(id = "basis", title = "Basis", content = tagList(
      div(class = "two-col",
          netsimr_report_table(data.frame(Class = result$terms$class, `Changes of limit and deductible` = result$terms$valued, check.names = FALSE),
                               text_cols = 1:2, title = "How the cover is valued"),
          netsimr_report_table(data.frame(Reads = names(rates$columns), Column = unname(rates$columns)), text_cols = 1:2, title = "Columns of the file")),
      if (!is.null(rates$exchange)) {
        netsimr_report_table(data.frame(Currency = rates$exchange$currency, `Exchange rate` = format(rates$exchange$exchange_rate, digits = 6), check.names = FALSE),
                             title = "Exchange rates", note = "What one unit is worth in the currency of the results, for both years.")
      },
      if (nrow(problems)) {
        netsimr_report_table(data.frame(Reason = problems$problem, Policies = netsimr_count(problems$policies),
                                        `Expiring premium` = netsimr_amount(problems$expiring_premium), check.names = FALSE),
                             title = "Left out: policies without a rate change")
      }))
  }
  sections$omitted <- netsimr_report_omitted(parts)
  sections$guide <- list(id = "how-to-read", title = "How to read this report", content = div(class = "callout", tags$ul(
    tags$li("The risk-adjusted rate change is the renewing premium over the expiring premium brought to this year's risk (your share and its term, its exposure, limit, deductible and other terms), less 1."),
    tags$li("It is only as good as the value put on the changes of cover, which the Basis section states where there are renewals."),
    tags$li("It leaves claims inflation out: a rate change below inflation is a fall in real terms."),
    tags$li("The price adequacy is the premium over the technical premium: 100% is the technical premium.")
  )))
  netsimr_write_report(file, "Rate Monitoring Report", "NetRateChange by NetSimR", unname(Filter(Negate(is.null), sections)),
                       accent = c(glow = "rgba(232, 121, 249, 0.30)", dark = "#4a044e", middle = "#701a75", bright = "#a21caf",
                                  eyebrow = "#f0abfc"),
                       generated = generated, sign_off = sign_off)
}
