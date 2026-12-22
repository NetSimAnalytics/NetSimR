##############
#Tables of inputs that take a paste from a spreadsheet
##############

# The By origin and Your factors cards of the reserving tool, the By year card of the
# reinsurance pricing tool and the correlation matrix of the portfolio tool have a box for each
# number. A browser pastes a copied column into the one box clicked; the script
# inst/js/paste-grid.js (in the head of these tools' pages) spreads it over the table instead,
# from what the functions below write on it.

# An input as a cell of such a table: its row and column (from 1), what it holds ("amount",
# "ratio", "percent", "text" or "choice"), the plural name of its column and the name of its row,
# which the message after a paste uses.
netsimr_paste_cell <- function(input, row, col, kind, name, label) {
  controls <- c("input", "select", "textarea")
  mark <- function(tag) {
    if (inherits(tag, "shiny.tag")) {
      if (tag$name %in% controls) {
        return(tagAppendAttributes(tag, `data-paste-row` = row - 1, `data-paste-col` = col - 1, `data-paste-kind` = kind,
                                   `data-paste-name` = name, `data-paste-label` = label))
      }
      tag$children <- lapply(tag$children, mark)
    } else if (is.list(tag)) {
      tag[] <- lapply(tag, mark)
    }
    tag
  }
  mark(input)
}

# The table with its cells, and the line over it that says how to paste and what a paste did.
# `one` and `many` name its rows ("origin", "origins"); `matrix` is TRUE for a correlation
# matrix, which can be pasted whole.
netsimr_paste_grid <- function(table, one, many, tip, matrix = FALSE) {
  div(class = "netsimr-paste", `data-paste-one` = one, `data-paste-many` = many, `data-paste-matrix` = if (matrix) "true",
      p(class = "dft-table-note netsimr-paste-note", role = "status", tip), table)
}

# The script of the tables, for the head of a tool's page (their styles are in inst/css/analysis.css).
netsimr_paste_script <- function() tags$script(HTML(netsimr_js("paste-grid")))
