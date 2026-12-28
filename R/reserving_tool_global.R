#' Run the claims reserving application
#'
#' @description Opens NetReserve, a shiny application for claims reserving: it
#'   loads a claims triangle (an example, or a file with a row per origin and
#'   development period or a row per origin), lets the user choose the
#'   development factors (their average, the calendar periods used, link ratios
#'   left out, a tail factor or curve), compares the chain ladder,
#'   Bornhuetter-Ferguson, Benktander and Cape Cod ultimates and loss ratios of
#'   each origin, and measures the uncertainty of the reserves with Mack's
#'   standard errors and a bootstrap. It also rolls the last valuation forward, gives
#'   the discounted reserves and risk adjustment of IFRS 17 and the reserve risk of
#'   Solvency II, projects paid and incurred claims together (Munich chain ladder),
#'   and, from a claims listing, reserves the large claims on their own, gross and net
#'   of excess of loss reinsurance.
#' @return A shiny app object. Printing it, as happens when the function is
#'   called at the console, opens the application; it can also be passed to
#'   \code{shiny::runApp()}.
#' @seealso \code{\link{chain_ladder}}, \code{\link{bornhuetter_ferguson}},
#'   \code{\link{cape_cod}} and \code{\link{bootstrap_chain_ladder}}, the methods
#'   of the application; \code{\link{run_shiny_simulator}}, whose claim histories it
#'   can load, and the package's other applications.
#' @export
#' @examples
#' if (interactive()) {
#'   run_shiny_reserving_tool()
#' }
run_shiny_reserving_tool <- function() {
  shinyApp(ui = reserving_tool_UI, server = reserving_tool_Server, onStart = shiny_tool_on_start)
}

# Internal helpers for the reserving tool.

# The example data sets, by the label the Data tab shows.
rsv_examples <- c(
  "RAA: incurred claims, 1981 to 1990" = "raa",
  "Taylor and Ashe: paid claims" = "taylor_ashe",
  "Simulated motor: paid and incurred claims, premiums" = "motor",
  "Quarg and Mack: paid and incurred claims" = "quarg_mack",
  "Simulated, by quarter: paid, incurred, claim counts, premiums" = "quarterly",
  "Simulated claims listing: payments, case estimates, claims" = "claims"
)

# The methods of the Ultimates tab, by label, and their colours in the charts (none
# of them the orange of the IBNR).
rsv_methods <- c("Chain ladder" = "cl", "Bornhuetter-Ferguson" = "bf", "Benktander" = "bk", "Cape Cod" = "cc")
# their names in claims_development() and reserving_valuation()
rsv_method_names <- c(cl = "chain ladder", bf = "bornhuetter-ferguson", bk = "benktander", cc = "cape cod")
rsv_method_colours <- c("Chain ladder" = "#3b82f6", "Bornhuetter-Ferguson" = "#10b981", "Benktander" = "#ec4899",
                        "Cape Cod" = "#8b5cf6", "A priori" = "empirical")

# An example: its triangle, its premiums and incurred triangle (NULL when it has
# none), its data as a table and a description.
rsv_example_input <- function(id) {
  if (identical(id, "claims")) return(rsv_claims_example())
  if (identical(id, "motor")) {
    data <- NetSimR::simulated_motor_claims
    triangle <- as_triangle(data, "accident_year", "development_year", "paid", cumulative = FALSE)
    incurred <- as_triangle(data, "accident_year", "development_year", "incurred", cumulative = FALSE)
    premium <- data$earned_premium[match(rownames(triangle), as.character(data$accident_year))]
    return(list(triangle = triangle, incurred = incurred, premium = premium, data = data,
                description = paste("Simulated paid claims of a motor portfolio, by accident and development year,",
                                    "with each year's earned premium and incurred claims: incremental amounts, one row each.")))
  }
  if (identical(id, "quarterly")) {
    data <- NetSimR::simulated_quarterly_claims
    triangles <- lapply(c("paid", "incurred", "claims"), function(value) {
      as_triangle(data, "accident_year", "development_quarter", value, cumulative = FALSE)
    })
    return(list(triangle = triangles[[1]], incurred = triangles[[2]], counts = triangles[[3]],
                premium = data$earned_premium[match(rownames(triangles[[1]]), as.character(data$accident_year))], data = data,
                description = paste("Simulated accident years developed by quarter, with incurred claims, claim counts and premiums:",
                                    "incremental amounts, one row each. The reserve that was needed is known: 6,043,904.")))
  }
  if (identical(id, "quarg_mack")) {
    triangle <- NetSimR::quarg_mack_paid
    incurred <- NetSimR::quarg_mack_incurred
    data <- data.frame(origin = rep(rownames(triangle), ncol(triangle)),
                       development = rep(seq_len(ncol(triangle)), each = nrow(triangle)),
                       paid = as.vector(triangle), incurred = as.vector(incurred))
    data <- data[!is.na(data$paid), ]
    rownames(data) <- NULL
    return(list(triangle = triangle, incurred = incurred, premium = NULL, data = data,
                description = paste("Cumulative paid claims of Quarg and Mack (2004), with their incurred claims,",
                                    "the example of the Munich chain ladder.")))
  }
  triangle <- if (identical(id, "taylor_ashe")) NetSimR::taylor_ashe_triangle else NetSimR::raa_triangle
  description <- if (identical(id, "taylor_ashe")) {
    "Cumulative paid claims of Taylor and Ashe (1983), the triangle of Mack's 1993 paper."
  } else {
    "Cumulative incurred claims of the Reinsurance Association of America, in thousands, as in Mack (1994)."
  }
  data <- data.frame(origin = rownames(triangle), triangle, check.names = FALSE, stringsAsFactors = FALSE)
  list(triangle = triangle, incurred = NULL, premium = NULL, data = data, description = description)
}

# The lengths of a development period offered, in years, as the values of their input, and the one of
# a length in years.
rsv_period_lengths <- c(year = "1", `half-year` = "0.5", quarter = "0.25", month = "0.0833333333333333")
rsv_period_choice <- function(years) rsv_period_lengths[[which.min(abs(as.numeric(rsv_period_lengths) - years))]]
rsv_period_name <- function(years) names(rsv_period_lengths)[match(rsv_period_choice(years), rsv_period_lengths)]

# What to say when the length chosen for a development period, in years, makes the triangle's origins
# longer than a year (years developed by quarter discounted as if by year), or is not the one the data
# gives (`known`). NULL when it is fine.
rsv_period_note <- function(triangle, period, known = reserving_label_period(triangle)) {
  if (!is.null(known) && abs(known - period) > 1e-6) {
    return(paste0("Check the length of a development period: by its data it is a ", rsv_period_name(known), ", and the length chosen is a ", rsv_period_name(period), "."))
  }
  step <- reserving_origin_step(rowSums(!is.na(triangle)), ncol(triangle))
  if (step == 1 || step * period <= 1 + 1e-6) return(NULL)
  paste0("Check the length of a development period: each origin of this triangle is ", step, " development periods long, which is ",
         format(round(step * period, 1)), " years with the length chosen", if (step == 4) "; for accident years it is a quarter", ".")
}

# The triangle, premiums and incurred triangle of an uploaded table. Long: a row
# per origin and development period, with the origin, development, value and
# (optionally) incurred, premium and a priori loss ratio columns. Wide: a row per
# origin, the origin column, optional premium and loss ratio columns and every other
# numeric column a development period, in their order (no incurred triangle). The loss
# ratios are returned in percent, as `prior`.
rsv_upload_input <- function(df, layout, origin, development = NULL, value = NULL, premium = NULL, loss_ratio = NULL,
                             cumulative = TRUE, dec = ".", incurred = NULL, listing = NULL, counts = NULL) {
  number <- function(column) netsimr_as_numeric(df[[column]], dec)
  has <- function(column) !is.null(column) && nzchar(column) && column %in% names(df)
  if (identical(layout, "listing")) return(rsv_listing_input(df, value, incurred, listing, dec))
  if (!has(origin)) stop("Choose the origin column.", call. = FALSE)
  premium_column <- if (has(premium)) premium
  prior_column <- if (has(loss_ratio)) loss_ratio
  incurred_triangle <- NULL
  incurred_problem <- NULL
  counts_triangle <- NULL
  counts_problem <- NULL
  unnamed <- NULL
  if (identical(layout, "long")) {
    if (!has(development) || !has(value)) stop("Choose the development period and value columns.", call. = FALSE)
    incurred_column <- if (has(incurred)) incurred
    counts_column <- if (has(counts)) counts
    chosen <- c(origin, development, value, incurred_column, premium_column, prior_column, counts_column)
    if (anyDuplicated(chosen)) {
      stop("Choose a different column for each of the origin, development period, amounts, claim count, premium and loss ratio.", call. = FALSE)
    }
    triangle <- reserving_long_triangle(df[[origin]], df[[development]], df[[value]], cumulative, dec)
    # a problem with the (optional) incurred amounts leaves them out, with the reason, and
    # leaves the paid triangle to the other tabs
    if (!is.null(incurred_column)) {
      incurred_triangle <- tryCatch({
        incurred_triangle <- reserving_long_triangle(df[[origin]], df[[development]], df[[incurred_column]], cumulative, dec)
        if (!identical(dimnames(incurred_triangle), dimnames(triangle)) ||
            !identical(is.na(incurred_triangle), is.na(triangle))) {
          stop("The incurred amounts must cover the same origins and development periods as the paid amounts.", call. = FALSE)
        }
        incurred_triangle
      }, error = function(e) {
        incurred_problem <<- paste0("The incurred column '", incurred_column, "' is left out. ", conditionMessage(e))
        NULL
      })
    }
    # (and so for the number of claims)
    if (!is.null(counts_column)) {
      counts_triangle <- tryCatch({
        n <- reserving_long_triangle(df[[origin]], df[[development]], df[[counts_column]], cumulative, dec)
        if (!identical(dimnames(n), dimnames(triangle)) || !identical(is.na(n), is.na(triangle))) {
          stop("The claim counts must cover the same origins and development periods as the amounts.", call. = FALSE)
        }
        n
      }, error = function(e) {
        counts_problem <<- paste0("The claim count column '", counts_column, "' is left out. ", conditionMessage(e))
        NULL
      })
    }
  } else {
    numbers <- netsimr_numeric_columns(df, dec)
    if (!is.null(premium_column) && identical(premium_column, prior_column)) {
      stop("Choose different columns for the premium and the loss ratio.", call. = FALSE)
    }
    columns <- setdiff(names(df), c(origin, premium_column, prior_column))
    columns <- columns[columns %in% numbers]
    if (length(columns) < 2) stop("The table needs at least two numeric development period columns besides the origin.", call. = FALSE)
    # (a column whose name has no number among some that have one may be no development period: the tool says so)
    numbered <- grepl("[0-9]", columns)
    if (any(numbered)) unnamed <- columns[!numbered]
    values <- vapply(columns, function(column) number(column), numeric(nrow(df)))
    if (!is.matrix(values)) values <- matrix(values, nrow = 1, dimnames = list(NULL, columns))
    keep <- !is.na(df[[origin]]) & nzchar(trimws(as.character(df[[origin]])))
    triangle <- reserving_wide_triangle(values[keep, , drop = FALSE], df[[origin]][keep], columns, cumulative)
  }
  # the one value of each origin in a column
  by_origin <- function(values, what) {
    labels <- as.character(df[[origin]])
    vapply(rownames(triangle), function(o) {
      x <- unique(values[labels == o & !is.na(values)])
      if (length(x) > 1) stop("The ", what, " column has more than one value for origin ", o, ".", call. = FALSE)
      if (length(x) == 0) NA_real_ else x
    }, numeric(1), USE.NAMES = FALSE)
  }
  list(triangle = triangle, incurred = incurred_triangle,
       premium = if (!is.null(premium_column)) by_origin(number(premium_column), "premium"),
       prior = if (!is.null(prior_column)) by_origin(rsv_percentages(df[[prior_column]], dec), "loss ratio"),
       incurred_problem = incurred_problem, counts = counts_triangle, counts_problem = counts_problem, unnamed = if (length(unnamed)) unnamed)
}

# The names of a column of a priori loss ratios.
rsv_loss_ratio_pattern <- "loss.?ratio|a.?priori|expected.?lr|(^|[^a-z])(i?elr|ilr|lr)([^a-z]|$)"

# Loss ratios in percent, from a column that has them as 70, "70%" or shares (0.7, as Excel
# keeps a cell that shows 70%): shares when none has a percent sign and none is above 5. A
# paste from a spreadsheet has the same rule (inst/js/paste-grid.js).
rsv_percentages <- function(x, dec = ".") {
  signed <- if (is.numeric(x)) rep(FALSE, length(x)) else grepl("%\\s*$", x)
  if (!is.numeric(x)) x <- sub("\\s*%\\s*$", "", as.character(x))
  value <- netsimr_as_numeric(x, dec)
  known <- value[is.finite(value)]
  if (length(known) && !any(signed) && all(abs(known) <= 5)) signif(100 * value, 12) else value
}

# The periods of a claims listing's origins and development (claims_triangle()).
rsv_listing_periods <- c("Years" = "year", "Half years" = "half", "Quarters" = "quarter", "Months" = "month")

# The triangles of a claims listing (the layout "A claims listing"): `listing` holds the
# Data tab's choices (origin and transaction date columns, periods, valuation date, the kind
# of amounts, the claim column, the large loss and the rows kept). claims_triangle()'s
# warnings become the triangle's note. As in the long layout, a problem with the incurred
# column leaves it out, with the reason.
rsv_listing_input <- function(df, value, incurred, listing, dec = ".") {
  has <- function(column) !is.null(column) && nzchar(column) && !identical(column, "none") && column %in% names(df)
  if (!has(listing$origin) || !has(listing$date)) stop("Choose the origin date and transaction date columns.", call. = FALSE)
  if (!has(value)) stop("Choose the amount column.", call. = FALSE)
  if (identical(listing$origin, listing$date)) stop("Choose different columns for the origin and transaction dates.", call. = FALSE)
  kept <- ""
  if (has(listing$filter)) {
    if (is.null(listing$filter_value) || !nzchar(listing$filter_value)) stop("Choose the value of ", listing$filter, " to keep.", call. = FALSE)
    rows <- !is.na(df[[listing$filter]]) & as.character(df[[listing$filter]]) == listing$filter_value
    if (!any(rows)) stop("No row has ", listing$filter, " ", listing$filter_value, ".", call. = FALSE)
    df <- df[rows, , drop = FALSE]
    kept <- paste0(" (only the rows where ", listing$filter, " is ", listing$filter_value, ")")
  }
  valuation <- if (!is.null(listing$valuation) && nzchar(trimws(listing$valuation))) trimws(listing$valuation)
  # (without a date, that of the last amount of either column: payments and estimates on rows of their own end on dates of their own,
  # and two triangles as at two dates could not be compared)
  if (is.null(valuation) && has(incurred)) {
    dates <- claims_listing_dates(df[[listing$date]], listing$date)
    amounts <- tryCatch(!is.na(reserving_numbers(df[[value]], "value", dec)) | !is.na(reserving_numbers(df[[incurred]], "incurred", dec)), error = function(e) FALSE)
    with_both <- amounts & !is.na(dates) & !is.na(claims_listing_dates(df[[listing$origin]], listing$origin))
    if (any(with_both)) valuation <- max(dates[with_both])
  }
  large <- listing$large_loss
  large <- if (is.numeric(large) && length(large) == 1 && is.finite(large) && large > 0) large
  whole <- df
  # large claims are left out of every triangle, and of the number of claims, when their paid or their incurred
  # amount is above the large loss: each column's own would leave a claim's payments in without its case reserve
  exclude <- !is.null(large) && identical(listing$large_losses, "exclude")
  left_out <- character(0)
  if (exclude) {
    split <- function(column) {
      suppressWarnings(large_losses(df, listing$origin, listing$date, column, if (has(listing$claim)) listing$claim, large, valuation_date = valuation,
                                    values = or_default(listing$values, "movements"), dec = dec))
    }
    own <- split(value)
    valuation <- attr(own$capped, "valuation_date")
    left_out <- union(own$claims$claim, if (has(incurred)) tryCatch(split(incurred)$claims$claim, error = function(e) NULL))
    df <- df[!(claims_listing_ids(df[[listing$claim]]) %in% left_out), , drop = FALSE]
    if (!nrow(df)) stop("Every claim is above the large loss of ", netsimr_amount(large), ".", call. = FALSE)
  }
  build <- function(column) {
    notes <- character(0)
    tri <- withCallingHandlers(
      claims_triangle(df, listing$origin, listing$date, column, origin_period = or_default(listing$origin_period, "year"),
                      development_period = or_default(listing$development_period, "year"), valuation_date = valuation,
                      values = or_default(listing$values, "movements"), claim = if (has(listing$claim)) listing$claim,
                      large_loss = if (!exclude) large, dec = dec),
      warning = function(w) {
        notes <<- c(notes, conditionMessage(w))
        invokeRestart("muffleWarning")
      },
      message = function(m) {
        notes <<- c(notes, trimws(conditionMessage(m)))
        invokeRestart("muffleMessage")
      })
    list(triangle = tri, notes = notes)
  }
  paid <- build(value)
  tri <- paid$triangle
  incurred_triangle <- NULL
  incurred_problem <- NULL
  if (has(incurred)) {
    incurred_triangle <- tryCatch({
      i <- build(incurred)$triangle
      if (!identical(dimnames(i), dimnames(tri))) stop("The incurred amounts must cover the same origins and development periods as the paid amounts.", call. = FALSE)
      i
    }, error = function(e) {
      incurred_problem <<- paste0("The incurred column '", incurred, "' is left out. ", conditionMessage(e))
      NULL
    })
  }
  label_of <- function(p) tolower(names(rsv_listing_periods)[match(p, rsv_listing_periods)])
  description <- paste0(
    "Built from the claims listing", kept, ": the origins are ", label_of(attr(tri, "origin_period")), " of ", listing$origin,
    ", developed by ", sub("s$", "", label_of(attr(tri, "development_period"))), ", as at ", format(attr(tri, "valuation_date")), ".",
    if (!is.null(large)) paste0(" Claims above ", netsimr_amount(large), if (!exclude) " capped." else
      paste0(if (has(incurred)) ", paid or incurred,", " left out", if (length(left_out)) paste0(": ", length(left_out), " claim", if (length(left_out) > 1) "s"), ".")),
    if (length(paid$notes)) paste0(" ", paste(paid$notes, collapse = " ")))
  # with each claim's identifier: the number of claims, and the listing itself for its large losses
  # (its incurred amounts when it has them)
  claims <- if (has(listing$claim)) {
    list(data = whole, origin_date = listing$origin, transaction_date = listing$date, value = if (!is.null(incurred_triangle)) incurred else value,
         claim = listing$claim, origin_period = attr(tri, "origin_period"), development_period = attr(tri, "development_period"),
         valuation_date = attr(tri, "valuation_date"), values = or_default(listing$values, "movements"), dec = dec)
  }
  plain <- function(x) {
    attributes(x) <- attributes(x)[c("dim", "dimnames")]
    x
  }
  counts_triangle <- if (!is.null(claims)) tryCatch(plain(rsv_listing_counts(replace(claims, "data", list(df)))), error = function(e) NULL)
  if (!identical(dimnames(counts_triangle), dimnames(tri))) counts_triangle <- NULL
  list(triangle = plain(tri), valued = attributes(tri)[c("valuation_date", "development_period")], incurred = if (!is.null(incurred_triangle)) plain(incurred_triangle), premium = NULL, incurred_problem = incurred_problem,
       description = description, counts = counts_triangle, listing = claims,
       # (what the triangle does with large claims, for the Large losses tab, which has them all)
       large_text = if (!is.null(large)) paste0(", with claims above ", netsimr_amount(large), if (exclude) " left out" else " capped"),
       development_period = c(year = 1, half = 1 / 2, quarter = 1 / 4, month = 1 / 12)[[attr(tri, "development_period")]])
}

# A guess at an uploaded file's origin and development period columns from their names
# (`numbers` are its numeric columns). The development column is guessed first, so that
# "development_year" or "dev_period" is not taken for the origin, and "ay" or "uwy" count only
# as words, so that "payments" is not the origin.
# (GWP and the like as words of their own)
rsv_premium_pattern <- "prem|exposure|epi|(^|[^a-z])(e?gnpi|gpi|[gn][wen]p)([^a-z]|$)"
rsv_guess_columns <- function(columns, numbers) {
  development <- netsimr_guess_column(numbers, "dev|lag|delay")
  origin <- or_default(netsimr_guess_column(
    columns, "origin|accident|underwriting|year|period|cohort|(^|[^a-z])(uwy|ay)([^a-z]|$)", development
  ), or_default(setdiff(columns, development)[1], columns[1]))
  if (is.null(development)) development <- netsimr_guess_column(numbers, "age|month", origin)
  c(origin = origin, development = or_default(development, NA_character_))
}

rsv_ratio <- function(x, digits = 3) {
  out <- rep(netsimr_dash, length(x))
  ok <- is.finite(x)
  out[ok] <- formatC(x[ok], format = "f", digits = digits)
  out
}

# A triangle as an HTML table: the origins down the side, the development periods
# across, the observed values as they are and the projected ones (where
# `projected` is TRUE) muted. The table is written as one string, as for
# netsimr_data_preview().
rsv_triangle_table <- function(values, projected = NULL, format = netsimr_amount, note = NULL) {
  if (is.null(projected)) projected <- matrix(FALSE, nrow(values), ncol(values))
  text <- matrix(format(as.vector(values)), nrow(values))
  text[is.na(values)] <- ""
  classes <- ifelse(projected, " class=\"rsv-projected\"", "")
  body <- vapply(seq_len(nrow(values)), function(i) {
    paste0("<tr><td>", netsimr_escape(rownames(values)[i]), "</td>",
           paste0("<td", classes[i, ], ">", text[i, ], "</td>", collapse = ""), "</tr>")
  }, character(1))
  header <- paste0("<th>Origin</th>", paste0("<th>", netsimr_escape(colnames(values)), "</th>", collapse = ""))
  HTML(paste0("<div class=\"dft-table-wrap rsv-triangle\"><table class=\"dft-table\"><thead><tr>", header,
              "</tr></thead><tbody>", paste(body, collapse = ""), "</tbody></table></div>",
              if (!is.null(note)) paste0("<p class=\"dft-table-note\">", netsimr_escape(note), "</p>")))
}

# The link ratios as an HTML table of buttons, one per ratio, that leave it out
# of the development factors or bring it back (the page's script sends the click
# as input$ratio_toggle); under them, the averages of all the ratios, the selected
# factors and the pattern to ultimate. `outside` marks the ratios before the
# calendar periods used.
rsv_link_ratio_table <- function(cl, excluded, outside) {
  ratios <- cl$link_ratios
  d <- ncol(ratios)
  available <- !is.na(ratios)
  # (an origin with no link ratios, such as the latest, has no row)
  body <- vapply(which(rowSums(available) > 0), function(i) {
    cells <- vapply(seq_len(d), function(j) {
      if (!available[i, j]) return("<td></td>")
      left_out <- isTRUE(excluded[i, j])
      state <- if (left_out) "left out" else if (outside[i, j]) "before the periods used" else "used"
      class <- paste0("rsv-ratio", if (left_out) " rsv-excluded" else if (outside[i, j]) " rsv-outside")
      label <- paste0("Link ratio of ", rownames(ratios)[i], " from ", colnames(ratios)[j], ": ",
                      rsv_ratio(ratios[i, j]), ", ", state, ". ", if (left_out) "Include it." else "Leave it out.")
      paste0("<td><button type=\"button\" class=\"", class, "\" data-row=\"", i, "\" data-col=\"", j,
             "\" aria-pressed=\"", if (left_out) "true" else "false", "\" aria-label=\"", netsimr_escape(label), "\">",
             rsv_ratio(ratios[i, j]), "</button></td>")
    }, character(1))
    paste0("<tr><td>", netsimr_escape(rownames(ratios)[i]), "</td>", paste(cells, collapse = ""), "<td></td></tr>")
  }, character(1))
  C <- cl$triangle
  from <- ifelse(available, C[, -ncol(C), drop = FALSE], 0)
  to <- ifelse(available, C[, -1, drop = FALSE], 0)
  volume <- colSums(to) / colSums(from)
  simple <- colSums(ifelse(available, ratios, 0)) / colSums(available)
  footer_row <- function(label, values, class = NULL) {
    paste0("<tr", if (!is.null(class)) paste0(" class=\"", class, "\""), "><td>", label, "</td>",
           paste0("<td>", values, "</td>", collapse = ""), "</tr>")
  }
  developed <- 1 / cl$cdf
  # the factors entered by judgement are underlined, over the averages they replace
  by_hand <- cl$selections$entered[seq_len(d)]
  selected <- rsv_ratio(cl$factors)
  selected[by_hand] <- paste0("<span class=\"rsv-entered\" title=\"Entered\">", selected[by_hand], "</span>")
  footer <- paste0(
    footer_row("Volume-weighted, all", c(rsv_ratio(volume), "")),
    footer_row("Simple average, all", c(rsv_ratio(simple), "")),
    if (any(by_hand)) footer_row("Average used", c(rsv_ratio(cl$selections$average[seq_len(d)]), "")),
    footer_row("Selected", c(selected, rsv_ratio(cl$tail, 4)), "rsv-selected"),
    footer_row("To ultimate", rsv_ratio(cl$cdf, 3)),
    footer_row("Developed", netsimr_percent(developed))
  )
  header <- paste0("<th>Origin</th>", paste0("<th>", netsimr_escape(colnames(ratios)), "</th>", collapse = ""), "<th>Tail</th>")
  HTML(paste0(
    "<div class=\"dft-table-wrap rsv-ratios\"><table class=\"dft-table\"><thead><tr>", header,
    "</tr></thead><tbody>", paste(body, collapse = ""), "</tbody><tfoot>", footer, "</tfoot></table></div>"
  ))
}

# The script of the link ratio buttons: a click sends the ratio's position.
rsv_ratio_js <- "
(function () {
  document.addEventListener('click', function (event) {
    var button = event.target.closest ? event.target.closest('.rsv-ratio') : null;
    if (!button || !window.Shiny || !window.Shiny.setInputValue) return;
    window.Shiny.setInputValue('ratio_toggle',
      {row: Number(button.getAttribute('data-row')), col: Number(button.getAttribute('data-col'))},
      {priority: 'event'});
  });
})();
"

# The colours of the reserving charts, for the light or dark theme.
rsv_chart_colours <- function(dark = FALSE) {
  if (isTRUE(dark)) {
    list(accent = "#fb923c", accent_soft = "#fb923c8c", latest = "#64748b", ibnr = "#f97316",
         oldest = "#fed7aa", newest = "#ea580c")
  } else {
    list(accent = "#ea580c", accent_soft = "#ea580c66", latest = "#94a3b8", ibnr = "#ea580c",
         oldest = "#fdba74", newest = "#9a3412")
  }
}

# The reserving charts return charts as data (netsimr_chart_model()), which the page draws and
# the report shows with the values under the pointer.

# The names of a triangle's origins (its rows) or periods (its columns), or their numbers.
rsv_dim_names <- function(names, n) if (is.null(names)) as.character(seq_len(n)) else names

# The cumulative claims of each origin by development period, the oldest origin
# lightest; solid where observed and dashed where projected.
rsv_development_chart <- function(cl, dark = FALSE) {
  full <- cl$full_triangle[, seq_len(ncol(cl$triangle)), drop = FALSE]
  latest <- cl$latest_period
  colours <- rsv_chart_colours(dark)
  m <- nrow(full)
  d <- ncol(full)
  origins <- rsv_dim_names(rownames(full), m)
  lines_colours <- grDevices::colorRampPalette(c(colours$oldest, colours$newest))(m)
  legend <- list(list(label = "Observed", colour = colours$newest, type = "line"),
                 list(label = "Projected", colour = colours$newest, type = "line", lty = 2))
  layers <- unlist(lapply(seq_len(m), function(i) {
    observed <- seq_len(latest[i])
    list(netsimr_layer_line(observed, full[i, observed], lines_colours[i], name = origins[i], lwd = 2, key = "Observed"),
         if (latest[i] < d) netsimr_layer_line(latest[i]:d, full[i, latest[i]:d], lines_colours[i], name = origins[i],
                                               lwd = 2, lty = 2, key = "Projected"))
  }), recursive = FALSE)
  netsimr_chart_model(c(0.7, d + 0.3), netsimr_zero_range(full), "Development period", "Cumulative claims", layers,
                      legend, dark, x_labels = colnames(full))
}

# The link ratios of each development period: those used as filled markers, those
# left out as open ones, and the selected factor as a line. The axis covers the
# factors and the ratios used, but for outliers beyond Tukey's far fences (three
# interquartile ranges past the quartiles), which would squash the others into a line (a
# ratio of 40 among ratios under 3); ratios beyond it sit at its edge as triangles.
rsv_link_ratio_chart <- function(cl, dark = FALSE) {
  ratios <- cl$link_ratios
  used <- cl$used
  colours <- rsv_chart_colours(dark)
  plot_colours <- netsimr_plot_colours(dark)
  d <- ncol(ratios)
  origins <- rsv_dim_names(rownames(ratios), nrow(ratios))
  used_ratios <- ratios[used & is.finite(ratios)]
  if (length(used_ratios) >= 4) {
    quartiles <- stats::quantile(used_ratios, c(0.25, 0.75), names = FALSE)
    fences <- quartiles + c(-3, 3) * diff(quartiles)
    used_ratios <- used_ratios[used_ratios >= fences[1] & used_ratios <= fences[2]]
  }
  ylim <- netsimr_line_range(c(used_ratios, cl$factors))
  legend <- list(list(label = "Used", colour = colours$accent, type = "marker", pch = 19),
                 list(label = "Left out", colour = plot_colours$muted, type = "marker", pch = 1),
                 list(label = "Selected factor", colour = netsimr_palette[1], type = "point"))
  # each ratio's position: its development period, the ratios of a period spread out a little
  ratio_points <- function(state) {
    cells <- lapply(seq_len(d), function(j) {
      rows <- which(!is.na(ratios[, j]) & (if (state == "used") used[, j] else !used[, j]))
      if (length(rows) == 0) return(NULL)
      data.frame(x = j + (seq_along(rows) - (length(rows) + 1) / 2) * min(0.5 / length(rows), 0.06),
                 y = ratios[rows, j], origin = origins[rows], stringsAsFactors = FALSE)
    })
    do.call(rbind, c(list(data.frame(x = numeric(0), y = numeric(0), origin = character(0))), cells))
  }
  layers <- unlist(lapply(c("left out", "used"), function(state) {
    p <- ratio_points(state)
    colour <- if (state == "used") colours$accent else plot_colours$muted
    name <- if (state == "used") "Used" else "Left out"
    high <- p$y > ylim[2]
    low <- p$y < ylim[1]
    inside <- !high & !low
    list(
      netsimr_layer_points(p$x[inside], p$y[inside], colour, name, pch = if (state == "used") 19 else 1, size = 0.85,
                           labels = p$origin[inside]),
      # beyond the axis: at its edge, drawn over the edge of the plot, with the ratio in the tooltip
      if (any(high)) netsimr_layer_points(p$x[high], rep(ylim[2], sum(high)), colour, name, pch = 2, size = 0.9,
                                          edge = TRUE, values = p$y[high], labels = p$origin[high]),
      if (any(low)) netsimr_layer_points(p$x[low], rep(ylim[1], sum(low)), colour, name, pch = 6, size = 0.9,
                                         edge = TRUE, values = p$y[low], labels = p$origin[low])
    )
  }), recursive = FALSE)
  layers <- c(layers, list(netsimr_layer_line(seq_len(d), cl$factors, netsimr_palette[1], "Selected factor", lwd = 2.2,
                                              markers = TRUE, marker_size = 0.9)))
  netsimr_chart_model(c(0.5, d + 0.5), ylim, "Development factor", "Link ratio", layers, legend, dark,
                      x_labels = colnames(ratios), y_format = list(type = "amount", digits = 3))
}

# Mack's tests (mack_tests()) as a table: each test's statistic, range and result.
rsv_mack_test_rows <- function(t) {
  cal <- t$calendar
  cor <- t$correlation
  list(
    list("Calendar period effects", formatC(cal$z, format = "f", digits = 0),
         paste0(formatC(cal$range[1], format = "f", digits = 2), " to ", formatC(cal$range[2], format = "f", digits = 2),
                " (", 100 * cal$level, "%)"),
         if (cal$passed) "None found" else if (cal$z < cal$range[1]) "Found: some diagonals are mostly high or mostly low" else
           "The diagonals mix high and low factors more evenly than chance does: look for claims smoothed or moved between periods"),
    list("Correlation of the factors", formatC(cor$t, format = "f", digits = 4),
         paste0(formatC(cor$range[1], format = "f", digits = 4), " to ", formatC(cor$range[2], format = "f", digits = 4),
                " (", 100 * cor$level, "%)"),
         if (cor$passed) "None found" else "Found: the factors are correlated")
  )
}

# The averages of the link ratios in words, and the name of a tail curve, as the tool shows them.
rsv_average_words <- c(volume = "volume-weighted averages", simple = "simple averages", regression = "regressions through the origin")
rsv_curve_label <- function(curve) {
  c(exponential = "Exponential", `inverse power` = "Inverse power", bondy = "Bondy")[[curve]]
}

# The development factors and the tail curve fitted to them, continued for ten
# periods beyond the triangle.
rsv_tail_chart <- function(cl, dark = FALSE) {
  curve <- cl$tail_curve
  d <- length(cl$factors)
  colours <- rsv_chart_colours(dark)
  plot_colours <- netsimr_plot_colours(dark)
  periods <- seq_len(d + 10)
  fitted <- curve$fitted(periods)
  used <- seq_len(d) %in% curve$used
  curve_name <- paste0(rsv_curve_label(curve$curve), " curve, tail ", rsv_ratio(cl$tail, 4))
  legend <- list(list(label = "Factors the curve is fitted to", colour = colours$accent, type = "marker", pch = 19),
                 list(label = "Other factors", colour = plot_colours$muted, type = "marker", pch = 1),
                 list(label = curve_name, colour = netsimr_palette[1], type = "line"))
  ylim <- netsimr_line_range(c(cl$factors[used], fitted, 1))
  inside <- cl$factors >= ylim[1] & cl$factors <= ylim[2]
  factor_names <- rsv_dim_names(names(cl$factors), d)
  factors <- function(keep, colour, name, pch, lwd) {
    netsimr_layer_points(which(keep), cl$factors[keep], colour, name, pch = pch, size = 0.95, lwd = lwd,
                         labels = factor_names[keep])
  }
  layers <- list(
    netsimr_layer_vline(d + 0.5, plot_colours$muted),
    netsimr_layer_line(periods, fitted, netsimr_palette[1], curve_name, lwd = 2.2),
    factors(used & inside, colours$accent, "Factors the curve is fitted to", 19, 1),
    factors(!used & inside, plot_colours$muted, "Other factors", 1, 1.5)
  )
  netsimr_chart_model(c(0.5, d + 10.5), ylim, "Development factor (period)", "Factor", layers, legend, dark,
                      y_format = list(type = "amount", digits = 4))
}

# The selected ultimate of each origin, as the latest claims with the IBNR above
# them, and the ultimates of the methods as markers.
rsv_ultimate_chart <- function(origins, latest, ibnr, methods, dark = FALSE) {
  colours <- rsv_chart_colours(dark)
  n <- length(origins)
  total <- latest + ibnr
  ylim <- netsimr_zero_range(c(latest, total, unlist(methods)))
  legend <- c(list(list(label = "Latest", colour = colours$latest, type = "bar"),
                   list(label = "IBNR (selected)", colour = colours$ibnr, type = "bar")),
              unname(Map(function(name, colour) list(label = name, colour = colour, type = "point"),
                         names(methods), rsv_method_colours[names(methods)])))
  x <- seq_len(n)
  ok <- is.finite(total)
  layers <- c(
    list(netsimr_layer_rects(x[ok] - 0.38, x[ok] + 0.38, 0, latest[ok], colours$latest, "Latest", values = latest[ok]),
         netsimr_layer_rects(x[ok] - 0.38, x[ok] + 0.38, latest[ok], total[ok], colours$ibnr, "IBNR (selected)",
                             values = ibnr[ok])),
    unname(lapply(names(methods), function(name) {
      netsimr_layer_line(x, methods[[name]], rsv_method_colours[[name]], name, lwd = 1.6, markers = TRUE,
                         marker_size = if (n > 20) 0.6 else 0.85)
    }))
  )
  netsimr_chart_model(c(0.4, n + 0.6), ylim, "Origin", "Claims", layers, legend, dark, x_labels = origins)
}

# The distribution of the simulated total IBNR, with its mean and percentiles.
rsv_bootstrap_chart <- function(totals, mean_ibnr, percentiles, dark = FALSE) {
  colours <- rsv_chart_colours(dark)
  plot_colours <- netsimr_plot_colours(dark)
  h <- graphics::hist(totals, breaks = min(60, max(10, round(sqrt(length(totals))))), plot = FALSE)
  share <- h$counts / sum(h$counts)
  marks <- c(Mean = mean_ibnr, percentiles)
  marker_colours <- c(netsimr_palette[1], netsimr_palette[c(3, 4, 2, 5, 6)])[seq_along(marks)]
  mark_keys <- paste0(names(marks), " ", netsimr_amount(marks))
  legend <- c(list(list(label = "Simulated total IBNR", colour = colours$accent_soft, type = "bar")),
              unname(Map(function(key, name, colour) {
                list(label = key, colour = colour, type = "line", lty = if (name == "Mean") 1 else 2)
              }, mark_keys, names(marks), marker_colours)))
  k <- length(h$breaks)
  layers <- c(
    list(netsimr_layer_rects(h$breaks[-k], h$breaks[-1], 0, share, colours$accent_soft, "Simulations",
                             border = plot_colours$bar_border, key = "Simulated total IBNR")),
    lapply(seq_along(marks), function(i) {
      netsimr_layer_vline(marks[i], marker_colours[i], lty = if (i == 1) 1 else 2, lwd = 2, key = mark_keys[i])
    })
  )
  netsimr_chart_model(range(h$breaks), netsimr_zero_range(share), "Total IBNR", "Share of simulations", layers, legend,
                      dark, y_percent = TRUE)
}

# The scaled Pearson residuals of the bootstrap's chain ladder against the origin,
# the development period or the calendar period, with their mean at each.
rsv_residual_chart <- function(residuals, by = c("origin", "development", "calendar"), dark = FALSE) {
  by <- match.arg(by)
  colours <- rsv_chart_colours(dark)
  plot_colours <- netsimr_plot_colours(dark)
  observed <- which(!is.na(residuals), arr.ind = TRUE)
  values <- residuals[observed]
  calendar <- reserving_calendar(apply(!is.na(residuals), 1, function(x) max(0, which(x))), ncol(residuals))
  position <- switch(by, origin = observed[, 1], development = observed[, 2], calendar = calendar$cell[observed])
  labels <- switch(by,
    origin = rownames(residuals),
    development = colnames(residuals),
    calendar = {
      first <- suppressWarnings(as.numeric(rownames(residuals)[1]))
      steps <- seq_len(max(position))
      # (named by the origins when a development period is as long as one)
      years <- calendar$step == 1 && is.finite(first) && !anyNA(suppressWarnings(as.numeric(rownames(residuals))))
      if (years) format(first + steps - 1) else format(steps)
    }
  )
  groups <- seq_along(labels)
  means <- vapply(groups, function(g) if (any(position == g)) mean(values[position == g]) else NA_real_, numeric(1))
  limit <- max(abs(values), 1) * 1.08
  legend <- list(list(label = "Residual", colour = colours$accent, type = "marker", pch = 19),
                 list(label = "Mean", colour = netsimr_palette[1], type = "point"))
  title <- switch(by, origin = "Origin", development = "Development period", calendar = "Calendar period")
  # each residual named by its origin and development period
  cell_names <- paste0(rsv_dim_names(rownames(residuals), nrow(residuals))[observed[, 1]], ", ",
                       rsv_dim_names(colnames(residuals), ncol(residuals))[observed[, 2]])
  layers <- list(
    netsimr_layer_hline(0, plot_colours$muted, lty = 1),
    netsimr_layer_points(position, values, colours$accent, "Residual", pch = 19, size = 0.8, lwd = 1, labels = cell_names),
    netsimr_layer_line(groups, means, netsimr_palette[1], "Mean", lwd = 2, markers = TRUE, marker_size = 0.75)
  )
  netsimr_chart_model(c(0.4, length(labels) + 0.6), c(-limit, limit), title, "Scaled Pearson residual", layers, legend,
                      dark, x_labels = labels, y_format = list(type = "amount", digits = 2))
}

# The ultimates of every method for each origin, and the selected one. `premium`
# and `prior` have NA where they are not given; a method that needs a premium
# gives NA for an origin without one, and the Cape Cod needs every origin's.
rsv_method_results <- function(cl, premium, prior, decay, selected, share = 1) {
  m <- nrow(cl$triangle)
  # (`share` of the last origin has passed, and only its claims are wanted: the pattern and the premium are those of that part)
  if (share < 1) {
    cl$cdf[cl$latest_period[m]] <- cl$cdf[cl$latest_period[m]] * share
    cl$by_origin$ultimate[m] <- cl$by_origin$ultimate[m] * share
    cl$by_origin$se[m] <- cl$by_origin$se[m] * share
    premium[m] <- premium[m] * share
  }
  latest <- cl$by_origin$latest
  developed <- 1 / cl$cdf[cl$latest_period]
  has_premium <- is.finite(premium) & premium > 0
  has_prior <- has_premium & is.finite(prior) & prior >= 0
  expected <- ifelse(has_prior, premium * prior, NA_real_)
  bf <- latest + (1 - developed) * expected
  bk <- latest + (1 - developed) * bf
  cc <- rep(NA_real_, m)
  cc_ratio <- NA_real_
  cc_note <- NULL
  if (all(has_premium)) {
    fit <- tryCatch(cape_cod(cl, premium, decay = decay), error = function(e) e)
    if (inherits(fit, "error")) {
      cc_note <- conditionMessage(fit)
    } else {
      cc <- fit$by_origin$ultimate
      cc_ratio <- fit$total[["loss_ratio"]]
    }
  }
  ultimates <- cbind(cl = cl$by_origin$ultimate, bf = bf, bk = bk, cc = cc)
  method <- ifelse(selected %in% colnames(ultimates), selected, "cl")
  chosen <- ultimates[cbind(seq_len(m), match(method, colnames(ultimates)))]
  results <- data.frame(
    origin = cl$by_origin$origin, latest = latest, developed = unname(developed), premium = ifelse(has_premium, premium, NA_real_),
    prior_loss_ratio = ifelse(has_prior, prior, NA_real_), chain_ladder = ultimates[, "cl"],
    bornhuetter_ferguson = bf, benktander = bk, cape_cod = cc, method = names(rsv_methods)[match(method, rsv_methods)],
    ultimate = chosen, ibnr = chosen - latest, ultimate_loss_ratio = ifelse(has_premium, chosen / premium, NA_real_),
    mack_se = ifelse(method == "cl", cl$by_origin$se, NA_real_),
    stringsAsFactors = FALSE, row.names = NULL
  )
  attr(results, "cape_cod_loss_ratio") <- cc_ratio
  attr(results, "cape_cod_note") <- cc_note
  results
}

# The last origin of a triangle when it has only begun: its name, the development periods it has `run` and those it is long (`of`).
# NULL when it is complete, or its origins are as long as the development periods.
rsv_begun_origin <- function(triangle) {
  latest <- rowSums(!is.na(triangle))
  step <- reserving_origin_step(latest, ncol(triangle))
  run <- latest[length(latest)]
  if (step == 1 || run >= step) return(NULL)
  list(origin = or_default(rownames(triangle)[length(latest)], format(length(latest))), run = unname(run), of = step)
}

# What to say of figures at a valuation date within a period: the latest diagonal has part of a development period, which the factors
# of whole ones bring to too little, and the last origin may have only begun. `to_date`: only its claims so far are counted. `valued`: the valuation date and the development
# period of a claims listing's triangle.
rsv_part_notes <- function(triangle, to_date = FALSE, valued = NULL) {
  valuation <- valued$valuation_date
  period <- valued$development_period
  begun <- rsv_begun_origin(triangle)
  months <- c(year = 12L, half = 6L, quarter = 3L, month = 1L)
  c(if (inherits(valuation, "Date") && length(period) == 1 && period %in% names(months) &&
        valuation != claims_period_end(claims_period_index(valuation, months[[period]]), months[[period]])) {
      shorter <- names(months)[months < months[[period]] & vapply(months, function(m) valuation == claims_period_end(claims_period_index(valuation, m), m), logical(1))]
      paste0("The valuation date, ", format(valuation), ", is within a development period, so the latest claims have part of one while the factors are of whole ones: ",
             "the IBNR is too low", if (length(shorter)) paste0(". Choose development by ", if (shorter[1] == "half") "half year" else shorter[1], " on the Data tab"), ".")
    },
    if (!is.null(begun)) {
      paste0(begun$origin, " has run for ", begun$run, " of its ", begun$of, " development periods. ",
             if (to_date) "Its ultimate and its premium are those of this part, for claims that come evenly over the period." else
               "Its ultimate is of the whole period: its IBNR has the claims that are still to happen, too.")
    })
}

# The increments of a cumulative triangle.
rsv_increments <- function(triangle) {
  out <- triangle
  out[, -1] <- triangle[, -1, drop = FALSE] - triangle[, -ncol(triangle), drop = FALSE]
  out
}

# The settings file of the reserving tool (see write_settings_file()): the tool, the
# version, and the inputs it keeps with their kind. "column" inputs refer to columns of
# an uploaded file and are applied once a file with that column is read; the link
# ratios left out and each origin's premium, a priori loss ratio and method are kept by
# origin and applied to a triangle with those origins.
rsv_settings_tool <- "Reserving tool"
rsv_settings_version <- 1L
rsv_settings_inputs <- c(
  data_source = "radio", example = "select", data_includes_header = "switch", sep = "radio", dec = "radio",
  quote = "radio", layout = "radio", origin_col = "column", development_col = "column", value_col = "column",
  incurred_col = "column", counts_col = "column", premium_col = "column", loss_ratio_col = "column", cumulative = "radio",
  listing_origin_col = "column", listing_date_col = "column", listing_origin_period = "select", listing_development_period = "select",
  listing_valuation = "text", listing_values = "radio", listing_claim_col = "column", listing_large_loss = "numeric",
  listing_large_losses = "radio", listing_filter_col = "column", listing_filter_value = "column",
  backtest_diagonals = "select", tail_reason = "text", exclusion_reason = "text", method_reason = "textarea", cd_years = "numeric",
  average = "radio", periods = "select", tail_method = "select", tail_from = "select", tail_factor = "numeric", tail_periods = "numeric",
  tail_payment = "select", tail_payment_periods = "numeric",
  yield_curve = "text", period_length = "select", payment_timing = "radio", ra_method = "radio", ra_level = "numeric",
  coc_regime = "select", coc_rate = "numeric", coc_taper = "numeric", coc_taper_floor = "numeric", ra_capital = "radio",
  sii_segment = "select",
  sigma = "radio", prior_loss_ratio = "numeric", claims_to_date = "switch", decay = "slider", method_all = "select",
  boot_n = "numeric", boot_process = "radio", boot_tail = "switch", boot_factors = "switch", boot_seed = "numeric",
  clark_curve = "select", clark_method = "radio", clark_origins = "radio", clark_truncation = "numeric",
  inflation_past = "numeric", inflation_future = "numeric", cost_method = "radio",
  large_threshold = "numeric", large_method = "select", large_alpha = "numeric", large_severity_cap = "numeric", large_layers = "textarea",
  roll_source = "radio", roll_back = "numeric"
)

# The link ratios left out, as "origin | factor" labels, and back.
rsv_exclusion_labels <- function(excluded) {
  if (is.null(excluded) || !any(excluded)) return(character(0))
  at <- which(excluded, arr.ind = TRUE)
  paste(rownames(excluded)[at[, 1]], colnames(excluded)[at[, 2]], sep = " | ")
}

rsv_exclusion_matrix <- function(labels, ratios) {
  excluded <- matrix(FALSE, nrow(ratios), ncol(ratios), dimnames = dimnames(ratios))
  for (p in strsplit(labels, " | ", fixed = TRUE)) {
    if (length(p) == 2 && p[1] %in% rownames(ratios) && p[2] %in% colnames(ratios) && !is.na(ratios[p[1], p[2]])) {
      excluded[p[1], p[2]] <- TRUE
    }
  }
  excluded
}

# Whether anything was chosen or typed for the triangle showing: `showing` as the tool keeps it.
rsv_has_choices <- function(showing) {
  isTRUE(showing$typed) || any(lengths(showing$development[c("exclusions", "entered")]) > 0)
}

# The factors entered by judgement and their reasons from a settings file, each named by its
# factor, without what is not a factor or a reason.
rsv_entered_settings <- function(factors, reasons) {
  named <- function(x) !is.null(names(x)) & !duplicated(or_default(names(x), character(0)))
  if (!is.numeric(factors) || is.null(names(factors))) factors <- numeric(0)
  if (!is.character(reasons) || is.null(names(reasons))) reasons <- character(0)
  factors <- factors[named(factors) & is.finite(factors) & factors > 0]
  reasons <- reasons[named(reasons) & !is.na(reasons)]
  list(factors = factors, reasons = reasons)
}

# What to say beside the chain ladder with claims inflation when factors were entered by judgement.
rsv_inflation_factor_note <- function(cl) {
  if (any(cl$selections$entered & cl$selections$factor != "tail")) {
    "The factors entered on the Development tab are of nominal claims, so they are not used with claims inflation: its factors are the averages."
  }
}

# What to say beside it of its tail: a curve fitted to the factors in today's money, and when it is paid.
rsv_inflation_tail_note <- function(f) {
  c(if (!is.null(f$chain_ladder$tail_curve)) {
      paste0("With claims inflation the tail curve is fitted to the factors in today's money: a tail factor of ", rsv_ratio(f$chain_ladder$tail, 4), ".")
    },
    if (f$chain_ladder$tail != 1 && any(f$future != 0)) rsv_tail_payments_note(f$tail_payments))
}

# Whether inflation makes the payments of its tail grow, with the curve followed all the same.
rsv_growing_tail <- function(f) length(f$notes) > 0 && length(f$tail_payments) > 1

# The warning over a table of future inflation whose tail's payments grow with time, or would, or NULL.
rsv_tail_warning <- function(notes) {
  if (length(notes)) div(class = "alert alert-warning", role = "alert", icon("triangle-exclamation"), " ", notes)
}

# When a tail is paid, from the shares of it paid in each period after the triangle's last.
rsv_tail_payments_note <- function(shares) {
  k <- length(shares)
  if (k == 1) return("The tail is taken to be paid in the period after the triangle's last.")
  if (diff(range(shares)) < 1e-12) return(paste("The tail is taken to be paid evenly over the", k, "periods after the triangle's last."))
  paste0("The tail is paid over ", k, " periods after the triangle's last as its curve falls, on average ",
         netsimr_fmt(sum(shares * seq_len(k)), 3), " periods after it.")
}

# The rows of a table by future period for a page: the first `keep`, and one for all later ones, with the
# sums of the columns `sums` and a dash elsewhere (a long tail has a hundred).
rsv_first_periods <- function(d, sums, keep = 30) {
  if (nrow(d) <= keep + 1) return(d)
  rest <- d[keep + 1, ]
  rest[] <- NA
  rest[sums] <- colSums(d[-seq_len(keep), sums, drop = FALSE])
  out <- rbind(d[seq_len(keep), ], rest)
  out$period <- c(d$period[seq_len(keep)], paste(d$period[keep + 1], "to", d$period[nrow(d)]))
  out
}

# Whether a bootstrap is centred on other factors than its model's volume-weighted ones.
rsv_boot_centred <- function(b) !isTRUE(all.equal(b$selected_factors, b$factors))

# The claims development table (claims_development()) as text, blank where a figure does not
# apply, and the note under it, in the tool and the report. The reconciliation, of the total
# alone, is a table of its own beside it: under a wide table it would be far to the right.
rsv_claims_development_cells <- function(cd) {
  t <- cd$table[!is.na(cd$table[[2]]) | seq_len(nrow(cd$table)) <= ncol(cd$ultimates), ]
  numbers <- t[-1]
  scale <- unlist(numbers)
  scale <- scale[is.finite(scale)]
  text <- vapply(numbers, function(v) {
    out <- rep("", length(v))
    out[!is.na(v)] <- netsimr_amount(v[!is.na(v)], scale = scale)
    out
  }, character(nrow(t)))
  out <- cbind(t$item, matrix(text, nrow(t)))
  colnames(out) <- names(t)
  out
}
rsv_claims_reconciliation_cells <- function(cd) {
  r <- cd$reconciliation
  cbind(names(r), netsimr_amount(unname(r), scale = r))
}
rsv_claims_development_note <- paste(
  "IFRS 17's claims development (paragraph 130), rebuilt: the methods, premiums and loss ratios selected now, applied to the",
  "triangle as it stood at the end of each earlier period. It is not what was estimated at the time: for the disclosure, use the",
  "estimates on record (claims_development() in R takes them). Development beyond an earlier triangle is the latest triangle's."
)

# Why origins have no ultimate (rsv_method_results()), by what each one's method needs: Cape
# Cod every origin's premium, Bornhuetter-Ferguson and Benktander the origin's premium and an
# a priori loss ratio.
rsv_missing_ultimate_note <- function(r) {
  missing <- !is.finite(r$ultimate)
  premium <- is.finite(r$premium) & r$premium > 0
  prior <- is.finite(r$prior_loss_ratio)
  no_premium <- r$origin[!premium]
  cape_cod <- missing & r$method == "Cape Cod"
  others <- missing & !cape_cod
  list_of <- function(x) paste(x, collapse = ", ")
  c(
    if (any(cape_cod)) paste0("No ultimate for ", list_of(r$origin[cape_cod]), ": Cape Cod needs every origin's premium, and ",
                              list_of(no_premium), if (length(no_premium) == 1) " has none." else " have none."),
    if (any(others & !premium)) paste0("No ultimate for ", list_of(r$origin[others & !premium]),
                                       ": its method needs the origin's premium."),
    if (any(others & premium & !prior)) paste0("No ultimate for ", list_of(r$origin[others & premium & !prior]),
                                               ": its method needs an a priori loss ratio."),
    if (any(others & premium & prior)) paste0("No ultimate for ", list_of(r$origin[others & premium & prior]), ".")
  )
}

# The cost of capital regimes the risk adjustment offers (cost_of_capital_regimes, but Solvency UK's
# general business only: the tool's triangles are of general business), with their rates.
rsv_coc_regime_choices <- c(
  "Solvency II to 29 Jan 2027 (6%)" = "solvency_ii",
  "Solvency II from 30 Jan 2027 (4.75%)" = "solvency_ii_2027",
  "Solvency UK (4%)" = "solvency_uk",
  "Custom" = "custom"
)

# The regime in force on a date: Solvency II's rules from 30 January 2027 once they apply.
rsv_default_coc_regime <- function(today = Sys.Date()) {
  if (today >= as.Date("2027-01-30")) "solvency_ii_2027" else "solvency_ii"
}

# Whether a rate is a whole percentage, such as 6%, to show it without decimals.
rsv_whole_percent <- function(x) is.finite(x) && abs(100 * x - round(100 * x)) < 1e-9

# A valuation (reserving_valuation()) as fields of a settings file, their names after `prefix`:
# "valuation" for the one of the session that saved the file, "previous" for the one that was
# compared with. It has what the next valuation needs, not the triangle.
rsv_valuation_values <- function(v, prefix, saved = Sys.Date()) {
  b <- v$by_origin
  k <- v$choices
  values <- list(
    saved = format(saved), origins = b$origin, ages = b$periods, latest = b$latest, ultimate = b$ultimate, method = b$method,
    premium = b$premium, loss_ratio = b$loss_ratio, decay = v$decay, periods = v$periods, factors = unname(v$factors), tail = v$tail,
    later = v$later, sigma = v$sigma, factor_se = v$factor_se, average = k$average, calendar_periods = k$periods,
    excluded = if (length(k$excluded)) k$excluded, tail_choice = k$tail, tail_from = k$tail_from, tail_periods = k$tail_periods,
    sigma_rule = k$sigma, entered = k$factors
  )
  values <- values[!vapply(values, is.null, logical(1))]
  stats::setNames(values, paste0(prefix, "_", names(values)))
}

# The valuation of a settings file's fields named after `prefix`, or NULL when it has none, or
# one that is not whole (the file is text, which people can change).
rsv_read_valuation <- function(values, prefix) {
  g <- function(name) values[[paste0(prefix, "_", name)]]
  m <- length(g("origins"))
  n <- length(g("periods"))
  numbers <- function(name, length_wanted, finite = TRUE) {
    x <- g(name)
    if (is.logical(x) && all(is.na(x)) && !finite) x <- as.numeric(x)
    is.numeric(x) && length(x) == length_wanted && (!finite || all(is.finite(x)))
  }
  one_of <- function(name, choices) is.character(g(name)) && length(g(name)) == 1 && g(name) %in% choices
  whole <- m >= 1 && n >= 2 && is.character(g("origins")) && !anyDuplicated(g("origins")) && is.character(g("periods")) &&
    numbers("ages", m) && all(g("ages") >= 1 & g("ages") <= n & g("ages") == round(g("ages"))) &&
    numbers("latest", m) && numbers("ultimate", m) && numbers("premium", m, FALSE) && numbers("loss_ratio", m, FALSE) &&
    is.character(g("method")) && length(g("method")) == m && all(g("method") %in% rsv_method_names) && numbers("decay", 1) &&
    numbers("factors", n - 1) && all(g("factors") > 0) && numbers("tail", 1) && g("tail") > 0 &&
    numbers("sigma", n - 1, FALSE) && numbers("factor_se", n - 1, FALSE) && one_of("average", c("volume", "simple", "regression")) &&
    one_of("sigma_rule", c("log-linear", "Mack")) && numbers("tail_from", 1) && numbers("tail_periods", 1) &&
    (numbers("tail_choice", 1) || one_of("tail_choice", c("exponential", "inverse power", "bondy"))) &&
    (is.null(g("later")) || (is.numeric(g("later")) && all(is.finite(g("later")) & g("later") > 0))) &&
    (is.null(g("calendar_periods")) || numbers("calendar_periods", 1))
  if (!isTRUE(whole)) return(NULL)
  labels <- paste(g("periods")[-n], g("periods")[-1], sep = "-")
  entered <- rsv_entered_settings(g("entered"), NULL)$factors
  v <- reserving_new_valuation(
    origin = g("origins"), age = g("ages"), latest = g("latest"), ultimate = g("ultimate"), method = g("method"),
    premium = as.numeric(g("premium")), loss_ratio = as.numeric(g("loss_ratio")), decay = g("decay"), periods = g("periods"),
    factors = stats::setNames(g("factors"), labels), tail = g("tail"), later = g("later"), sigma = as.numeric(g("sigma")),
    factor_se = as.numeric(g("factor_se")),
    choices = list(average = g("average"), periods = g("calendar_periods"),
                   excluded = if (is.character(g("excluded"))) g("excluded") else character(0), tail = g("tail_choice"),
                   tail_from = g("tail_from"), tail_periods = g("tail_periods"), sigma = g("sigma_rule"),
                   factors = if (length(entered)) entered))
  v$saved <- if (is.character(g("saved")) && length(g("saved")) == 1) g("saved")
  v
}

# The valuations of a settings file: the one it was saved from, then the one that was compared with.
rsv_recorded_valuations <- function(values) {
  found <- list(rsv_read_valuation(values, "valuation"), rsv_read_valuation(values, "previous"))
  found[!vapply(found, is.null, logical(1))]
}

# What a valuation is of, in a line.
rsv_valuation_label <- function(v) {
  b <- v$by_origin
  date <- suppressWarnings(tryCatch(as.Date(or_default(v$saved, "")), error = function(e) NA))
  paste0(b$origin[1], " to ", b$origin[nrow(b)], ", claims of ", netsimr_amount(v$total[["latest"]]), ", IBNR of ",
         netsimr_amount(v$total[["ibnr"]]), if (!is.na(date)) paste0(", saved on ", format(date)))
}

# The walk of a roll_forward() as text: a row per step, its claims, IBNR and ultimate. The steps
# of changed choices are left out of a rebuilt valuation, which has this one's choices.
rsv_roll_walk_cells <- function(r) {
  w <- r$walk
  if (r$rebuilt) w <- w[!grepl("^Changed", w$item), ]
  numbers <- unlist(w[-1])
  text <- function(v) netsimr_amount(v, scale = numbers)
  data.frame(Step = w$item, Claims = text(w$claims), IBNR = text(w$ibnr), Ultimate = text(w$ultimate), check.names = FALSE,
             stringsAsFactors = FALSE)
}

# The origins of a roll_forward() as text, with their total (of the origins of both valuations).
rsv_roll_origin_cells <- function(r) {
  b <- r$by_origin
  t <- as.list(r$total)
  column <- function(name, format = netsimr_amount) c(format(b[[name]]), format(t[[name]]))
  amount <- function(name) c(netsimr_amount(b[[name]]), netsimr_amount(t[[name]], scale = b[[name]]))
  changed <- c("changed_factors", "changed_premiums", "changed_methods")
  yours <- rowSums(b[changed])
  cells <- data.frame(
    Origin = c(b$origin, "Total"), `Claims then` = amount("previous_latest"), Expected = amount("expected"), Actual = amount("actual"),
    `Actual / expected` = column("actual_to_expected", function(x) netsimr_percent(x, 0)), z = column("z", function(x) netsimr_fmt(x, 2)),
    `Ultimate then` = amount("previous_ultimate"), Experience = amount("experience"), `Factors updated` = amount("updated_factors"),
    `Your changes` = c(netsimr_amount(yours), netsimr_amount(sum(unlist(t[changed])), scale = yours)),
    `Ultimate now` = c(netsimr_amount(b$ultimate), netsimr_amount(t$ultimate, scale = b$ultimate)),
    Change = column("change_ratio", netsimr_percent), check.names = FALSE, stringsAsFactors = FALSE)
  if (r$rebuilt) cells$`Your changes` <- NULL
  cells
}

rsv_roll_origin_note <- function(r) {
  c("Expected: what the previous valuation's ultimates and factors have developing since. z is the difference over Mack's standard",
    "error: beyond about 2 either way is worth a look. Experience: the previous factors and methods on the claims as they are now.",
    "Factors updated: the previous choices made again on the new triangle.", if (!r$rebuilt) "Your changes: factors, premiums, loss ratios and methods.",
    if (length(r$new_origins)) paste0("The total is of the origins of both valuations, so without ", paste(r$new_origins, collapse = ", "), "."),
    r$notes)
}

# The IBNR from the previous valuation to this one, as a waterfall: the two valuations from
# zero, and each step from where the one before it ended.
rsv_roll_walk_chart <- function(r, dark = FALSE) {
  colours <- rsv_chart_colours(dark)
  w <- r$walk
  ends <- w$item %in% c("Previous valuation", "This valuation")
  w <- w[ends | w$ibnr != 0, ]
  ends <- w$item %in% c("Previous valuation", "This valuation")
  short <- c("Previous valuation" = "Previous", "Origins no longer in the triangle" = "Left out", "Expected development" = "Expected",
             "Actual less expected development" = "Experience", "Factors updated with the new claims" = "Factors updated",
             "Factors updated and changed" = "Factors", "Changed factors and tail" = "Factors changed",
             "Changed premiums and loss ratios" = "Premiums, LRs", "Changed methods" = "Methods", "New origins" = "New origins",
             "This valuation" = "Now")
  n <- nrow(w)
  after <- cumsum(ifelse(seq_len(n) == n, 0, w$ibnr))
  low <- ifelse(ends, 0, c(0, after[-n]))
  high <- ifelse(ends, w$ibnr, after)
  x <- seq_len(n)
  bars <- function(rows, colour, name) {
    if (any(rows)) netsimr_layer_rects(x[rows] - 0.38, x[rows] + 0.38, pmin(low, high)[rows], pmax(low, high)[rows], colour, name, values = w$ibnr[rows])
  }
  up <- !ends & w$ibnr > 0
  down <- !ends & w$ibnr < 0
  increase <- rsv_method_colours[["Benktander"]]
  decrease <- rsv_method_colours[["Bornhuetter-Ferguson"]]
  entry <- function(label, colour) list(label = label, colour = colour, type = "bar")
  netsimr_chart_model(c(0.4, n + 0.6), netsimr_zero_range(c(low, high)), "", "IBNR",
                      list(bars(ends, colours$latest, "IBNR"), bars(up, increase, "Increase"), bars(down, decrease, "Decrease")),
                      c(list(entry("IBNR", colours$latest)), if (any(up)) list(entry("Increase", increase)),
                        if (any(down)) list(entry("Decrease", decrease))), dark, x_labels = unname(short[w$item]))
}

# The expected and the actual development of each origin since the previous valuation.
rsv_roll_development_chart <- function(r, dark = FALSE) {
  b <- r$by_origin[is.finite(r$by_origin$expected), ]
  netsimr_category_chart(b$origin, lines = list(list(name = "Expected", values = b$expected, colour = rsv_method_colours[["Chain ladder"]]),
                                                list(name = "Actual", values = b$actual, colour = "empirical")),
                         x_title = "Origin", y_title = "Development since the previous valuation", dark = dark)
}

# The ultimate of each origin at the previous valuation and at this one.
rsv_roll_ultimate_chart <- function(r, dark = FALSE) {
  b <- r$by_origin
  netsimr_category_chart(b$origin, bars = list(name = "Previous valuation", values = b$previous_ultimate, colour = rsv_chart_colours(dark)$latest),
                         lines = list(list(name = "This valuation", values = b$ultimate, colour = rsv_chart_colours(dark)$accent)),
                         x_title = "Origin", y_title = "Ultimate claims", dark = dark)
}

# Which reserves are discounted, and the notes on them.
rsv_discount_basis <- function(d) {
  c(if (identical(d$basis, "selected")) "The reserves are the selected IBNR, paid as the chain ladder pays it." else
      "The reserves are the chain ladder's IBNR: not every origin has a selected ultimate.", d$notes)
}

# What to say beside Clark's figures, on the page, in the report and in the workbook.
rsv_clark_notes <- function(k) {
  c(if (k$origins == "underwriting") "Clark's ultimates and IBNR include the claims still to happen on the policies written.", k$notes)
}
