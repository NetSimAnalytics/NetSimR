##############
#Numbers, tables and tiles of the tools
##############

# How the tools write numbers, and the HTML tables and result tiles they show them in.

# Formats numbers for the result tables and tiles: `digits` significant digits
# with thousands separators, and a dash for missing or infinite values. Values
# from 1e15 up, or below 1e-6 (but not zero), are written as 1.234e+20: in full
# they would be long runs of digits, some of them spurious.
netsimr_dash <- intToUtf8(8212)

netsimr_fmt <- function(x, digits = 4) {
  out <- rep(netsimr_dash, length(x))
  ok <- is.finite(x)
  scientific <- ok & x != 0 & (abs(x) >= 1e15 | abs(x) < 1e-6)
  plain <- ok & !scientific
  out[plain] <- formatC(signif(x[plain], digits), digits = digits, format = "fg", big.mark = ",")
  out[scientific] <- formatC(x[scientific], digits = digits, format = "g")
  trimws(out)
}

# A factor with three decimals, 1.850, a dash when it is missing
netsimr_fmt_fixed <- function(x) ifelse(is.finite(x), formatC(x, format = "f", digits = 3, big.mark = ","), netsimr_dash)

# Formats a count or total weight in full with thousands separators (format()
# switches to 1.61e+09 for large doubles); very large values as netsimr_fmt().
netsimr_fmt_count <- function(x) {
  # (adding zero writes -0 as 0)
  if (is.finite(x) && abs(x) < 1e15) formatC(round(x) + 0, format = "f", digits = 0, big.mark = ",") else netsimr_fmt(x)
}

# Formats amounts (claims, premiums, reserves, capital) with thousands separators, as whole
# amounts unless they are small: the amounts of `scale` (by default `x` itself, so a column is
# written alike) set the decimals, none for whole numbers or from 1,000 up, otherwise those of
# display_digits() (two from 0.1, more below, so amounts in millions do not show as zero). A
# dash for a missing or infinite value; from 1e15 up in scientific notation.
netsimr_amount <- function(x, scale = x) {
  out <- rep(netsimr_dash, length(x))
  ok <- is.finite(x)
  huge <- ok & abs(x) >= 1e15
  digits <- netsimr_amount_digits(scale)
  plain <- ok & !huge
  # adding zero writes -0 as 0
  out[plain] <- formatC(round(x[plain], digits) + 0, format = "f", digits = digits, big.mark = ",")
  out[huge] <- formatC(x[huge], format = "e", digits = 3)
  out
}

# The decimals of amounts written like `scale` (see netsimr_amount()).
netsimr_amount_digits <- function(scale) {
  scale <- suppressWarnings(as.numeric(scale))
  scale <- scale[is.finite(scale)]
  if (length(scale) == 0 || all(scale == round(scale))) return(0)
  display_digits(scale)
}

netsimr_percent <- function(x, digits = 1) {
  out <- rep(netsimr_dash, length(x))
  ok <- is.finite(x)
  # (a small fall that rounds to zero has no minus)
  out[ok] <- sub("^-(0[.]?0*)$", "\\1", formatC(100 * x[ok], format = "f", digits = digits))
  out[ok] <- paste0(out[ok], "%")
  out
}

# A percentage as it was typed, without trailing zeros: "22.5%", "100%". For a setting, whose rounded
# value would not give the figures shown beside it.
netsimr_percent_typed <- function(x) ifelse(is.finite(x), paste0(netsimr_fmt(100 * x, 10), "%"), netsimr_dash)

# A change with its sign: "+4.2%", "-1.0%", "0.0%".
netsimr_signed_percent <- function(x, digits = 1) {
  text <- netsimr_percent(x, digits)
  ifelse(is.finite(x) & round(100 * x, digits) > 0, paste0("+", text), text)
}

# Whole numbers, such as counts of policies or claims, with thousands separators.
netsimr_count <- function(x) format(round(x), big.mark = ",", scientific = FALSE, trim = TRUE)

# Escapes text for HTML (htmltools::htmlEscape() is not re-exported by shiny).
netsimr_escape <- function(x) {
  x <- gsub("&", "&amp;", x, fixed = TRUE)
  x <- gsub("<", "&lt;", x, fixed = TRUE)
  x <- gsub(">", "&gt;", x, fixed = TRUE)
  x <- gsub("\"", "&quot;", x, fixed = TRUE)
  gsub("'", "&#39;", x, fixed = TRUE)
}

# Builds an HTML table for a tool's results. `rows` is a list of lists of
# cells (strings or tags), `header` a character vector, `best` the index of a
# row to mark with a badge. `align` gives "left" for the columns to align left
# (text); the others are aligned right, except the first. `class` is added to
# the scrolling container. With `stack`, a phone shows each row as a card, a line
# per column under the column's name, instead of a table to scroll sideways. A
# line break in a column's name breaks its heading there (a long name over a
# narrow column).
netsimr_html_table <- function(header, rows, best = NULL, best_label = "Best fit", note = NULL,
                           align = NULL, class = NULL, stack = FALSE) {
  if (stack) class <- c(class, "dft-table-stack")
  cell_class <- function(j) if (isTRUE(unname(align[j]) == "left")) "dft-left"
  heading <- function(name) {
    lines <- strsplit(name, "\n", fixed = TRUE)[[1]]
    if (length(lines) < 2) return(name)
    tagList(lines[1], lapply(lines[-1], function(line) tagList(tags$br(), line)))
  }
  header_labels <- gsub("\n", " ", header, fixed = TRUE)
  body <- lapply(seq_along(rows), function(i) {
    cells <- rows[[i]]
    if (!is.null(best) && length(best) == 1 && !is.na(best) && i == best) {
      cells[[1]] <- tagList(cells[[1]], tags$span(class = "dft-badge", best_label))
    }
    tags$tr(lapply(seq_along(cells), function(j) {
      tags$td(class = cell_class(j), `data-label` = if (stack && j <= length(header)) header_labels[[j]], cells[[j]])
    }))
  })
  tagList(
    div(
      class = paste(c("dft-table-wrap", class), collapse = " "),
      tags$table(
        class = "dft-table",
        tags$thead(tags$tr(lapply(seq_along(header), function(j) tags$th(class = cell_class(j), heading(header[[j]]))))),
        tags$tbody(body)
      )
    ),
    if (!is.null(note)) p(class = "dft-table-note", note)
  )
}

# A results table: `rows` and `total` are lists of cells (the first is the row's
# name), the total row set apart at the bottom. With `stack`, a phone shows each
# row as a card, a line per column under the column's name.
netsimr_table <- function(header, rows, total = NULL, note = NULL, stack = FALSE) {
  row <- function(cells, class = NULL) {
    tags$tr(class = class, lapply(seq_along(cells), function(j) {
      tags$td(`data-label` = if (stack && j <= length(header)) header[[j]], cells[[j]])
    }))
  }
  tagList(
    div(
      class = paste(c("dft-table-wrap", if (stack) "dft-table-stack"), collapse = " "),
      tags$table(
        class = "dft-table",
        tags$thead(tags$tr(lapply(header, tags$th))),
        tags$tbody(lapply(rows, row), if (!is.null(total)) row(total, "dft-total"))
      )
    ),
    if (!is.null(note) && length(note) > 0 && any(nzchar(note))) p(class = "dft-table-note", paste(note[nzchar(note)], collapse = " "))
  )
}

# The rows of a data frame of text, as the tables above take them.
netsimr_cell_rows <- function(cells) lapply(seq_len(nrow(cells)), function(i) unname(as.list(cells[i, , drop = FALSE])))

# A results table from a data frame of text, whose names are the headings; with `total`, its last
# row is the total.
netsimr_cells_table <- function(cells, note = NULL, total = FALSE, header = names(cells), stack = FALSE) {
  rows <- netsimr_cell_rows(cells)
  n <- length(rows)
  if (total && n > 0) netsimr_table(header, rows[-n], rows[[n]], note, stack) else
    netsimr_table(header, rows, note = note, stack = stack)
}

# Headline figures, lists of a label, a value, a note and an icon, as the page's tiles: the first
# stands out. A report shows the same ones (netsimr_report_figures()).
netsimr_figure_tiles <- function(figures) {
  div(class = "dft-stats", lapply(seq_along(figures), function(i) {
    f <- figures[[i]]
    netsimr_stat_tile(f$label, f$value, note = f$note, icon_name = f$icon, accent = i == 1)
  }))
}

# Summary tile for the results area.
netsimr_stat_tile <- function(label, value, note = NULL, icon_name = NULL, accent = FALSE) {
  div(
    class = paste("dft-stat", if (accent) "dft-stat-accent"),
    div(class = "dft-stat-label", if (!is.null(icon_name)) icon(icon_name), label),
    div(class = "dft-stat-value", value),
    if (!is.null(note)) div(class = "dft-stat-note", note)
  )
}

# A table of cells whose last row can be the total, for the page.
netsimr_page_table <- function(cells, note = NULL) {
  netsimr_cells_table(cells, note, total = nrow(cells) > 0 && identical(cells[[1]][nrow(cells)], "Total"))
}
