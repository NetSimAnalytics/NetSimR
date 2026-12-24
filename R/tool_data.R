##############
#Reading the tools' data files
##############

# The data files the tools read (delimited text or Excel), their numeric columns, a preview
# of the first rows, and a guess at which column holds what.

# Converts a data column to numbers. Text is trimmed; a currency symbol or code before or
# after the number ("$1,200", "1.200 EUR") is dropped; thousands separators are
# removed ("1,234.5", or "1.234,5" with a decimal comma; also spaces and apostrophes) and
# a decimal comma becomes a point. Brackets are a negative, as in accounts. Anything else
# that is not a number becomes NA: "0,653" with a decimal point is not 653.
netsimr_as_numeric <- function(x, dec = ".") {
  if (is.numeric(x) || is.logical(x)) return(as.numeric(x))
  x <- as.character(x)
  # text that is not valid in the session's encoding is not a number, and would
  # stop the text functions below (an error in an observer ends the session)
  x[!validUTF8(x)] <- NA
  x <- trimws(x)
  x <- sub("^\\((.*[0-9].*)\\)$", "-\\1", x)
  # (the symbols written as escapes, to keep the code ASCII: pound, euro, yen)
  currency <- paste0("^([-+]?)\\s*(\\$|", intToUtf8(163), "|", intToUtf8(8364), "|", intToUtf8(165),
                     "|USD|EUR|GBP|CHF|JPY)\\s*|\\s*(\\$|", intToUtf8(163), "|", intToUtf8(8364), "|", intToUtf8(165),
                     "|USD|EUR|GBP|CHF|JPY)$")
  x <- gsub(currency, "\\1", x, perl = TRUE)
  # (a space, a no-break or thin one, or an apostrophe between the thousands)
  marks <- paste0("[ '", intToUtf8(c(160, 8201, 8239, 8217)), "]")
  spaced <- grepl(paste0("^[-+]?[1-9][0-9]{0,2}(", marks, "[0-9]{3})+([.,][0-9]*)?$"), x)
  x[spaced] <- gsub(marks, "", x[spaced])
  if (identical(dec, ",")) {
    grouped <- grepl("^[-+]?[1-9][0-9]{0,2}([.][0-9]{3})+(,[0-9]*)?$", x)
    x[grouped] <- gsub(".", "", x[grouped], fixed = TRUE)
    x <- sub(",", ".", x, fixed = TRUE)
  } else {
    grouped <- grepl("^[-+]?[1-9][0-9]{0,2}(,[0-9]{3})+([.][0-9]*)?$", x)
    x[grouped] <- gsub(",", "", x[grouped], fixed = TRUE)
  }
  suppressWarnings(as.numeric(x))
}

# Names of the columns of df that are mostly numbers (at least 90% of the
# non-blank values convert), in their original order.
netsimr_numeric_columns <- function(df, dec = ".") {
  is_numeric <- vapply(df, function(column) {
    values <- netsimr_as_numeric(column, dec)
    # (bytes, not characters: a value need not be valid text)
    present <- !is.na(column) & !grepl("^[[:space:]]*$", as.character(column), useBytes = TRUE)
    any(present) && mean(!is.na(values[present])) >= 0.9
  }, logical(1))
  names(df)[is_numeric]
}

# Whether a suggested package can be used. When it is not installed and the R session
# has a way to install packages in option netsimr.install_package (a function of the
# package's name), it is installed first: the website's tools, which run in webR, set it
# so that readxl is downloaded only when a visitor first uploads an Excel file.
netsimr_use_package <- function(package) {
  if (requireNamespace(package, quietly = TRUE)) return(TRUE)
  install <- getOption("netsimr.install_package")
  if (!is.function(install)) return(FALSE)
  try(install(package), silent = TRUE)
  requireNamespace(package, quietly = TRUE)
}

# The first sheet of an Excel workbook (.xlsx or .xls) as a data frame, with readxl, a
# suggested package: its column names as in the file (blanks get a V name, duplicates are
# made unique, as for a text file), dates as dates and empty cells as NA. Without
# readxl, the message says how to read the file.
netsimr_read_excel <- function(path, header = TRUE) {
  if (!netsimr_use_package("readxl")) {
    stop(if (netsimr_in_browser()) "an Excel file could not be read here: save the sheet as a CSV file" else
      "an Excel file needs the readxl package: install.packages(\"readxl\"), or save the sheet as a CSV file",
      call. = FALSE)
  }
  # readxl's error on a damaged file names the file's path on the server, which a message
  # must not show: the condition has a class, so that the tools give it without advice on
  # separators, which do not apply to a workbook
  df <- tryCatch(readxl::read_excel(path, sheet = 1, col_names = isTRUE(header), .name_repair = "minimal",
                                    # (the type of a column is guessed from all its rows: one that is blank for the
                                    # first thousand would be read as TRUE and FALSE)
                                    guess_max = 1048576),
                 error = function(e) stop(structure(class = c("netsimr_excel_error", "error", "condition"), list(
                   message = "This Excel file could not be opened: it may be damaged or not a real workbook. Save it again from Excel, or as a CSV file.",
                   call = NULL))))
  df <- as.data.frame(df, stringsAsFactors = FALSE)
  column_names <- names(df)
  blank <- is.na(column_names) | column_names == ""
  column_names[blank] <- paste0("V", which(blank))
  names(df) <- make.unique(column_names, sep = "_")
  # date-times without a time of day are dates
  for (column in names(df)) {
    x <- df[[column]]
    if (inherits(x, "POSIXct") && all(is.na(x) | format(x, "%H:%M:%S", tz = "UTC") == "00:00:00")) {
      df[[column]] <- as.Date(x, tz = "UTC")
    }
  }
  df
}

# Whether a file is UTF-8 text, judged on its bytes: reading its lines to judge them took longer,
# on a file of a million rows, than reading the data. A file with nul bytes (UTF-16, as Excel's
# "Unicode text") is judged on its lines, as before.
netsimr_is_utf8 <- function(path) {
  bytes <- readBin(path, "raw", file.size(path))
  if (any(bytes == as.raw(0))) return(all(validUTF8(readLines(path, warn = FALSE))))
  validUTF8(rawToChar(bytes))
}

# A UTF-8 copy of a file of UTF-16 text with a byte order mark (FF FE or FE FF), in a temporary
# file, or NULL for any other file.
netsimr_utf16_copy <- function(path) {
  bom <- readBin(path, "raw", 2L)
  from <- if (identical(bom, as.raw(c(0xff, 0xfe)))) "UTF-16LE" else if (identical(bom, as.raw(c(0xfe, 0xff)))) "UTF-16BE"
  if (is.null(from)) return(NULL)
  bytes <- readBin(path, "raw", file.size(path))[-(1:2)]
  text <- iconv(list(bytes), from = from, to = "UTF-8")
  if (is.na(text)) stop("the file looks like UTF-16 text but could not be read: save it from Excel as 'CSV UTF-8'.", call. = FALSE)
  copy <- tempfile(fileext = ".csv")
  writeBin(charToRaw(text), copy)
  copy
}

# The number of blank lines at the start of a file, read a thousand lines at a time (none when
# the whole file is blank).
netsimr_leading_blank_lines <- function(path) {
  con <- file(path, "r")
  on.exit(close(con))
  count <- 0L
  repeat {
    lines <- readLines(con, n = 1000L, warn = FALSE)
    if (!length(lines)) return(0L)
    filled <- match(TRUE, grepl("[^[:space:]]", lines, useBytes = TRUE), nomatch = 0L)
    if (filled > 0L) return(count + filled - 1L)
    count <- count + length(lines)
  }
}

# Reads an uploaded delimited text file. A UTF-8 byte order mark is skipped, so
# it does not end up in the first column name, and a file that is not UTF-8 is
# read as Latin-1 (Excel on a German or French Windows writes CSV files in the
# Windows-1252 code page): read as UTF-8, an accented character makes a string
# that is not valid text, on which the text functions stop. Column names are
# kept as they are (spaces allowed), with blanks and duplicates made unique.
# The header line is read on its own: given one, read.csv() takes the first
# column as row names when the data rows have one more field than the header
# (a separator at the end of each row), which shifts every column onto the
# next one's values. The columns are sized by the widest line, not by the first
# five as read.table() sizes them without a header: a later row with an extra
# field then keeps it in its own column, where its surplus started a new row
# in the first column, a claim that was never in the file.
netsimr_read_data <- function(path, header = TRUE, sep = ",", quote = "\"", dec = ".") {
  # an Excel workbook (an .xlsx file is a zip file; an .xls file an OLE2 compound file)
  magic <- readBin(path, "raw", 4L)
  if (identical(magic, as.raw(c(0x50, 0x4b, 0x03, 0x04))) || identical(magic, as.raw(c(0xd0, 0xcf, 0x11, 0xe0)))) {
    return(netsimr_read_excel(path, header))
  }
  # UTF-16 text (Excel's "Unicode Text", tab-separated) is read as UTF-8 from a copy; its tab
  # separator is used when the header line has tabs and not the separator chosen
  utf16 <- netsimr_utf16_copy(path)
  if (!is.null(utf16)) {
    path <- utf16
    on.exit(unlink(utf16), add = TRUE)
    first <- readLines(path, n = 1L, warn = FALSE, encoding = "UTF-8")
    if (length(first) && grepl("\t", first) && !grepl(sep, first, fixed = TRUE)) sep <- "\t"
  }
  has_bom <- identical(readBin(path, "raw", 3L), as.raw(c(0xef, 0xbb, 0xbf)))
  encoding <- if (has_bom) "UTF-8-BOM" else if (netsimr_is_utf8(path)) "" else "latin1"
  # the number of fields in the widest line from `skip` lines on (NA for a line
  # that ends inside a quoted field)
  widest <- function(skip) {
    fields <- utils::count.fields(path, sep = sep, quote = quote, skip = skip, comment.char = "")
    max(0L, fields, na.rm = TRUE)
  }
  read <- function(skip = 0L, columns, ...) {
    # a last line without a line ending is read whole: R's warning about it is not news to the user
    withCallingHandlers(utils::read.csv(
      path, header = FALSE, sep = sep, quote = quote, dec = dec, skip = skip,
      col.names = paste0("V", seq_len(columns)), fill = TRUE,
      check.names = FALSE, stringsAsFactors = FALSE, strip.white = TRUE,
      fileEncoding = encoding, ...
    ), warning = function(w) if (grepl("incomplete final line", conditionMessage(w))) invokeRestart("muffleWarning"))
  }
  # whether lines hold anything (bytes, not characters: the file need not be UTF-8)
  not_blank <- function(lines) grepl("[^[:space:]]", lines, useBytes = TRUE)
  # A quote mark that is never closed (5" in a description) makes the rest of the file one
  # value, and the rows in it are lost without a word. count.fields() gives NA for each line
  # of a quoted value but its last; a run of them up to the end of the file, whose record
  # then has fewer fields than the others, is such a quote (a value over two lines, closed,
  # has as many fields as the rest).
  if (nzchar(quote)) {
    fields <- tryCatch(utils::count.fields(path, sep = sep, quote = quote, comment.char = "", blank.lines.skip = FALSE),
                       error = function(e) NULL)
    last <- length(fields)
    if (last >= 2 && is.na(fields[last - 1]) && !is.na(fields[last])) {
      start <- last - 1
      while (start > 1 && is.na(fields[start - 1])) start <- start - 1
      others <- fields[-(start:last)]
      if (length(others) > 0 && any(!is.na(others)) && fields[last] != max(others, na.rm = TRUE)) {
        stop("Line ", start, " has a quote mark (", quote, ") that is never closed, so the rows after it would be read as ",
             "one value and lost. Choose Quote: None, or remove the quote mark from that line.", call. = FALSE)
      }
    }
  }
  if (header) {
    # blank lines before the header are skipped, as read.csv() skips them
    blank_lines <- netsimr_leading_blank_lines(path)
    # a header shorter than the data rows leaves blank names, which get a V
    # name below; a header longer than them gives empty columns
    columns <- widest(blank_lines)
    column_names <- unlist(read(blank_lines, columns, nrows = 1, colClasses = "character", na.strings = character(0)),
                           use.names = FALSE)
    df <- tryCatch(read(blank_lines + 1L, columns), error = function(e) {
      # a file with only the header has no data rows, which the tools report
      if (any(not_blank(readLines(path, warn = FALSE)[-seq_len(blank_lines + 1L)]))) stop(e)
      as.data.frame(matrix(logical(0), 0, columns))
    })
  } else {
    df <- read(columns = widest(0L))
    column_names <- names(df)
  }
  blank <- is.na(column_names) | column_names == ""
  column_names[blank] <- paste0("V", which(blank))
  names(df) <- make.unique(column_names, sep = "_")
  df
}

# Preview of a data frame: its first max_rows rows and max_cols columns,
# numbered, in a container that scrolls both ways, so that long and wide files
# stay usable. Numbers are aligned right and missing values shown as a dash.
# The table is the markup of netsimr_html_table(), written as one string: built as
# tags, a file of 1,000 columns took 20 seconds.
netsimr_data_preview <- function(df, max_rows = 100, max_cols = 50) {
  rows <- min(nrow(df), max_rows)
  cols <- min(ncol(df), max_cols)
  shown <- df[seq_len(rows), seq_len(cols), drop = FALSE]
  left <- c(TRUE, !vapply(shown, function(column) is.numeric(column) || is.logical(column), logical(1)))
  opening <- function(tag) ifelse(left, paste0("<", tag, " class=\"dft-left\">"), paste0("<", tag, ">"))
  td <- opening("td")
  missing <- paste0("<span class=\"dft-na\">", netsimr_dash, "</span>")
  cells <- lapply(seq_len(cols), function(j) {
    column <- shown[[j]]
    text <- netsimr_escape(as.character(column))
    if (is.numeric(column)) {
      # 4900000, not 4.9e+06
      whole <- which(is.finite(column) & abs(column) < 1e15 & grepl("e+", text, fixed = TRUE))
      text[whole] <- formatC(as.numeric(column[whole]), format = "f", digits = 0)
    }
    text[is.na(column)] <- missing
    paste0(td[j + 1], text, "</td>")
  })
  numbers <- paste0(td[1], formatC(seq_len(rows), format = "d", big.mark = ","), "</td>")
  body <- if (rows > 0) paste0(do.call(paste0, c(list("<tr>", numbers), cells, list("</tr>"))), collapse = "") else ""
  header <- paste0(opening("th"), netsimr_escape(c("#", names(shown))), "</th>", collapse = "")
  count <- function(x) format(x, big.mark = ",", scientific = FALSE)
  columns_note <- if (ncol(df) > max_cols) paste(count(max_cols), "of", count(ncol(df)), "columns")
  note <- if (nrow(df) > max_rows) {
    paste0("Showing the first ", count(max_rows), " of ", count(nrow(df)), " rows",
           if (!is.null(columns_note)) paste(" and", columns_note), ".")
  } else {
    paste0(if (nrow(df) == 1) "1 row" else paste("All", count(nrow(df)), "rows"),
           if (!is.null(columns_note)) paste(" and the first", columns_note), ".")
  }
  HTML(paste0(
    "<div class=\"dft-table-wrap dft-table-preview\"><table class=\"dft-table\"><thead><tr>", header,
    "</tr></thead><tbody>", body, "</tbody></table></div><p class=\"dft-table-note\">", netsimr_escape(note), "</p>"
  ))
}

# The lines of a box of text that have something in them.
netsimr_text_lines <- function(text) {
  lines <- trimws(strsplit(or_default(text, ""), "\n", fixed = TRUE)[[1]])
  lines[nzchar(lines)]
}

# The columns of a data set that put its rows in groups: more than one value, but not a value for
# each row or nearly.
netsimr_grouping_columns <- function(df) {
  usable <- vapply(df, function(x) {
    (is.numeric(x) || is.character(x) || is.factor(x) || is.logical(x)) && !glm_id_like(x) && !glm_many_values(x) &&
      length(unique(x[!is.na(x)])) > 1
  }, logical(1))
  names(df)[usable]
}

# A user's data with the tool's columns after it, renamed where the data has one of the name.
netsimr_add_columns <- function(data, added) {
  names(added) <- make.unique(c(names(data), names(added)))[ncol(data) + seq_along(added)]
  cbind(data, added)
}

# The column a pattern names first among `columns`, or NULL.
netsimr_guess_column <- function(columns, pattern, exclude = NULL) {
  hits <- setdiff(columns[grepl(pattern, columns, ignore.case = TRUE)], exclude)
  if (length(hits) > 0) hits[1]
}

# A data frame with its text columns that are mostly numbers (netsimr_numeric_columns(), such as
# "1,200" with a thousands separator) converted to numbers.
netsimr_convert_number_columns <- function(df, dec = ".") {
  text_columns <- names(df)[vapply(df, is.character, logical(1))]
  for (column in netsimr_numeric_columns(df[text_columns], dec)) df[[column]] <- netsimr_as_numeric(df[[column]], dec)
  df
}
