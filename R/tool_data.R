##############
#Reading the tools' data files
##############

# The data files the tools read (delimited text or Excel), their numeric columns, a preview
# of the first rows, and a guess at which column holds what.

# Converts a data column to numbers. Text is trimmed; a currency symbol or code before or
# after the number ("$1,200", "1.200 EUR") is dropped; thousands separators are
# removed ("1,234.5", or "1.234,5" with a decimal comma; also spaces and apostrophes) and
# a decimal comma becomes a point. Brackets are a negative, as in accounts, and so is a minus
# sign after the number. Anything else that is not a number becomes NA: "0,653" with a decimal
# point is not 653.
netsimr_as_numeric <- function(x, dec = ".") {
  if (is.numeric(x) || is.logical(x)) return(as.numeric(x))
  x <- as.character(x)
  # text that is not valid in the session's encoding is not a number, and would
  # stop the text functions below (an error in an observer ends the session)
  x[!validUTF8(x)] <- NA
  # each different text once: the text functions below are slow on a column of a large file
  different <- unique(x)
  if (length(different) < length(x)) return(netsimr_as_numeric(different, dec)[match(x, different)])
  if (!identical(dec, ",")) {
    # what is a number as it stands needs none of them, nor does text without a digit or a dash
    out <- suppressWarnings(as.numeric(x))
    rest <- is.na(out) & grepl("[0-9]|-\\s*$", x, useBytes = TRUE)
    if (any(rest)) out[rest] <- netsimr_text_number(x[rest], dec)
    return(out)
  }
  netsimr_text_number(x, dec)
}

# The numbers of text, for netsimr_as_numeric()
netsimr_text_number <- function(x, dec) {
  x <- trimws(x)
  marked <- grepl("[^-+0-9.,]|-$", x, perl = TRUE)
  if (any(marked)) x[marked] <- netsimr_unmarked_number(x[marked])
  if (identical(dec, ",")) {
    grouped <- grepl("^[-+]?[1-9][0-9]{0,2}([.][0-9]{3})+(,[0-9]*)?$", x, perl = TRUE)
    x[grouped] <- gsub(".", "", x[grouped], fixed = TRUE)
    x <- sub(",", ".", x, fixed = TRUE)
  } else {
    grouped <- grepl("^[-+]?[1-9][0-9]{0,2}(,[0-9]{3})+([.][0-9]*)?$", x, perl = TRUE)
    x[grouped] <- gsub(",", "", x[grouped], fixed = TRUE)
  }
  suppressWarnings(as.numeric(x))
}

# Text without the marks that come with a number: brackets or a minus sign after it for a negative,
# currency signs and codes, and spaces or apostrophes between the thousands.
netsimr_unmarked_number <- function(x) {
  # (a minus sign as Word writes it, and one after the number, as in mainframe extracts)
  x <- sub(paste0("^", intToUtf8(8722)), "-", x)
  x <- sub("^([0-9][0-9.,]*)-$", "-\\1", x)
  x <- sub("^\\((.*[0-9].*)\\)$", "-\\1", x)
  # (the symbols written as escapes, to keep the code ASCII: pound, euro, yen)
  symbols <- paste0("\\$|", intToUtf8(163), "|", intToUtf8(8364), "|", intToUtf8(165))
  codes <- "USD|EUR|GBP|CHF|JPY|AUD|CAD|NZD|SEK|NOK|DKK|PLN|CZK|HUF|RON|TRY|ZAR|INR|SGD|HKD|CNY|AED|SAR|BRL|MXN"
  # (Excel's accounting format writes a negative as "$(1,200)" and zero as "$-")
  x[grepl(paste0("^(", symbols, ")\\s*-$"), x)] <- "0"
  x <- gsub(paste0("^([-+]?)\\s*(", symbols, "|", codes, ")\\s*|\\s*(", symbols, "|", codes, ")$"), "\\1", x, perl = TRUE)
  x <- sub("^\\((.*[0-9].*)\\)$", "-\\1", x)
  # (a space, a no-break or thin one, or an apostrophe between the thousands)
  marks <- paste0("[ '", intToUtf8(c(160, 8201, 8239, 8217)), "]")
  spaced <- grepl(paste0("^[-+]?[1-9][0-9]{0,2}(", marks, "[0-9]{3})+([.,][0-9]*)?$"), x)
  x[spaced] <- gsub(marks, "", x[spaced])
  x
}

# Names of the columns of df that are mostly numbers (at least 90% of the
# values convert, of those that are not blank, a dash or "n/a"), in their original order.
netsimr_numeric_columns <- function(df, dec = ".") {
  is_numeric <- vapply(df, function(column) {
    if (is.numeric(column) || is.logical(column)) return(!all(is.na(column)))
    values <- netsimr_as_numeric(column, dec)
    # (bytes, not characters: a value need not be valid text)
    present <- !is.na(column) & !grepl("^[[:space:]]*(-|n/?a)?[[:space:]]*$", as.character(column), ignore.case = TRUE, useBytes = TRUE)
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
  # (a title over the table is alone in its row, so most of the names are blank)
  title <- if (isTRUE(header) && ncol(df) > 1 && sum(nzchar(names(df))) <= max(1, ncol(df) / 2)) quiet({
    top <- as.matrix(readxl::read_excel(path, sheet = 1, col_names = FALSE, col_types = "text", .name_repair = "minimal",
                                        range = readxl::cell_rows(c(1, 30))))
    top[is.na(top)] <- ""
    netsimr_title_rows(unname(top))
  })
  if (length(title) && title > 0) {
    df <- readxl::read_excel(path, sheet = 1, skip = title, .name_repair = "minimal", guess_max = 1048576)
  }
  df <- as.data.frame(df, stringsAsFactors = FALSE)
  names(df) <- netsimr_column_names(names(df))
  # date-times without a time of day are dates, and whole numbers are whole numbers, as from a text
  # file (as text, the number 100000 of a workbook would be "1e+05")
  for (column in names(df)) {
    x <- df[[column]]
    # (amounts whose total is too large for a whole number stay as they are, as their sum would be missing)
    if (is.double(x) && !is.object(x) && all(is.na(x) | x == round(x)) && sum(abs(x), na.rm = TRUE) <= .Machine$integer.max) {
      df[[column]] <- as.integer(x)
    }
    if (inherits(x, "POSIXct") && all(is.na(x) | format(x, "%H:%M:%S", tz = "UTC") == "00:00:00")) {
      df[[column]] <- as.Date(x, tz = "UTC")
    }
  }
  sheets <- or_default(quiet(readxl::excel_sheets(path)), "")
  netsimr_read_result(df, title, if (length(sheets) > 1) {
    paste0("The workbook has ", length(sheets), " sheets: the first, '", sheets[1], "', was read.")
  })
}

# The names of a file's columns: a blank one gets a V name, and those the same are made different.
netsimr_column_names <- function(x) {
  blank <- is.na(x) | x == ""
  x[blank] <- paste0("V", which(blank))
  make.unique(x, sep = "_")
}

# The number of rows of titles over the column names at the top of a file ("Claims at 31 December",
# then an empty row), 0 for none: `top` is a matrix of the text of its first rows, "" for an empty
# cell. The column names are the first row that fills most of the columns. It is only taken for them
# when it looks like it: all text over a row with a number, or a name and then evenly spaced numbers
# (the development periods of a triangle).
netsimr_title_rows <- function(top) {
  filled <- rowSums(top != "")
  widest <- max(0, filled)
  if (widest < 2) return(0L)
  head <- which(filled >= 0.75 * widest)[1]
  if (head == 1 || head == nrow(top) || !any(filled[seq_len(head - 1)] > 0) || any(filled[seq_len(head - 1)] > max(1, widest / 2))) return(0L)
  numbers <- netsimr_as_numeric(top[head, ])
  below <- top[(head + 1):nrow(top), , drop = FALSE]
  below <- below[rowSums(below != "") > 0, , drop = FALSE]
  if (!nrow(below)) return(0L)
  named <- !any(grepl("^[^A-Za-z]*[0-9]", top[head, ])) && any(!is.na(netsimr_as_numeric(below[1, ])))
  periods <- is.na(numbers[1]) && length(numbers) >= 4 && !anyNA(numbers[-1]) && all(diff(numbers[-1]) > 0) &&
    length(unique(round(diff(numbers[-1]), 8))) == 1
  if (named || periods) as.integer(head - 1) else 0L
}

# A file's data as the tools take it: without the empty rows at its end (which Excel leaves where
# cells were cleared), and with what the user should know of how it was read as its attribute
# "netsimr_notes", which netsimr_read_upload() shows. `title` is the number of rows above the column
# names, when there is a title in them.
netsimr_read_result <- function(df, title = 0L, notes = NULL) {
  n <- max(0L, vapply(df, function(x) max(0L, which(if (is.character(x)) !is.na(x) & grepl("[^[:space:]]", x, useBytes = TRUE) else !is.na(x))),
                      integer(1)))
  if (n > 0 && n < nrow(df)) df <- df[seq_len(n), , drop = FALSE]
  if (length(title) && title > 0) {
    notes <- c(notes, paste0("Row ", title + 1, " was read as the column names: ", if (title == 1) "the row" else paste("the", title, "rows"),
                             " above it looked like a title."))
  }
  last <- if (n > 1) vapply(df, function(x) if (is.character(x)) x[n] else NA_character_, character(1), USE.NAMES = FALSE)
  total <- last[netsimr_is_total(last)]
  if (length(total)) {
    notes <- c(notes, paste0("The last row looks like a total ('", trimws(total[1]), "'). It is read as data, as the other rows are: ",
                             "delete it from the file if it is one."))
  }
  if (length(notes)) attr(df, "netsimr_notes") <- notes
  df
}

# Whether text is what a row of totals has in the place of a name.
netsimr_is_total <- function(x) {
  !is.na(x) & grepl("^\\s*((grand|sub|overall)[ -]?)?(totals?|gesamt|gesamtsumme|summe)\\s*:?\\s*$", x, ignore.case = TRUE, useBytes = TRUE)
}

# A column of text as read.csv() types it, except that numbers which are names stay as text: policy
# and claim numbers with leading zeros, or with more digits than a number holds (two of them of 17
# digits could become one).
netsimr_typed_column <- function(x, dec, missing = "NA") {
  out <- utils::type.convert(x, na.strings = missing, as.is = TRUE, dec = dec)
  if (!is.numeric(out)) {
    # (an empty cell is missing among text as it is among numbers, and as in a workbook)
    if (is.character(out)) out[!is.na(out) & out == ""] <- NA
    return(out)
  }
  zeros <- startsWith(x, "0") & !is.na(x)
  long <- !is.na(out) & abs(out) >= 1e15
  if ((any(zeros) && any(grepl("^0[0-9]+$", x[zeros]))) || (any(long) && any(grepl("^[0-9]{16,}$", x[long])))) x else out
}

# Whether a column of text says the same once typed: each number or logical is written as the text was.
netsimr_typed_whole <- function(typed, text, missing) {
  if (is.character(typed)) return(TRUE)
  one <- !duplicated(text)
  text <- text[one]
  all(text %in% missing | as.character(typed[one]) == text, na.rm = TRUE)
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

# The separator a file names in its first line ("sep=;", a line that Excel reads and does not show),
# or NULL.
netsimr_named_separator <- function(path) {
  first <- readLines(path, n = 1L, warn = FALSE)
  if (length(first) != 1) return(NULL)
  pattern <- "^(\xef\xbb\xbf)?\"?sep=(.)\"?\\s*$"
  if (grepl(pattern, first, useBytes = TRUE, ignore.case = TRUE)) sub(pattern, "\\2", first, useBytes = TRUE, ignore.case = TRUE)
}

# The number of blank lines at the start of a file, read a thousand lines at a time (none when
# the whole file is blank).
# `after` lines at the start are skipped whatever they hold, and counted.
netsimr_leading_blank_lines <- function(path, after = 0L) {
  con <- file(path, "r")
  on.exit(close(con))
  if (after > 0) readLines(con, n = after, warn = FALSE)
  count <- after
  repeat {
    lines <- readLines(con, n = 1000L, warn = FALSE)
    if (!length(lines)) return(after)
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
# `missing` is the text that stands for a missing value, character(0) for none.
# The columns named in `as_text` stay text, as they are written in the file; with TRUE, every column of which
# something would be lost as numbers or as TRUE and FALSE: 2024.10 is not 2024.1, nor the type F FALSE.
netsimr_read_data <- function(path, header = TRUE, sep = ",", quote = "\"", dec = ".", missing = "NA", as_text = character(0)) {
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
  # (a line that names the separator is not data)
  named_sep <- netsimr_named_separator(path)
  if (!is.null(named_sep)) sep <- named_sep
  skipped <- if (is.null(named_sep)) 0L else 1L
  # the number of fields of each line (NA for a line that ends inside a quoted field), and in the
  # widest line from `skip` lines on
  fields <- utils::count.fields(path, sep = sep, quote = quote, comment.char = "", blank.lines.skip = FALSE)
  widest <- function(skip) max(0L, fields[seq_along(fields) > skip], na.rm = TRUE)
  read <- function(skip = 0L, columns, ...) {
    # a last line without a line ending is read whole: R's warning about it is not news to the user
    withCallingHandlers(utils::read.csv(
      path, header = FALSE, sep = sep, quote = quote, dec = dec, skip = skip,
      col.names = paste0("V", seq_len(columns)), fill = TRUE,
      check.names = FALSE, stringsAsFactors = FALSE, strip.white = TRUE,
      fileEncoding = encoding, colClasses = "character", na.strings = character(0), ...
    ), warning = function(w) if (grepl("incomplete final line", conditionMessage(w))) invokeRestart("muffleWarning"))
  }
  # whether lines hold anything (bytes, not characters: the file need not be UTF-8)
  not_blank <- function(lines) grepl("[^[:space:]]", lines, useBytes = TRUE)
  # A quote mark that is never closed (5" in a description) makes the rest of the file one
  # value, and rows are lost without a word: those after it, or its own and those before it.
  # count.fields() gives NA for each line of a quoted value but its last; a run of them up to
  # the end of the file is such a quote when its record has fewer fields than the others, or
  # when it holds an odd number of quote marks (in the last column the fields are as many as
  # in the rest). A value over two lines, closed, has neither.
  if (nzchar(quote)) {
    last <- length(fields)
    file_lines <- if (anyNA(fields)) readLines(path, warn = FALSE)
    # (count.fields() has one line more than the file when a quote mark is open at its end)
    quote_count <- function(lines) {
      lines <- lines[!is.na(lines)]
      sum(nchar(lines, "bytes") - nchar(gsub(quote, "", lines, fixed = TRUE, useBytes = TRUE), "bytes"))
    }
    if (last >= 2 && is.na(fields[last - 1]) && !is.na(fields[last])) {
      start <- last - 1
      while (start > 1 && is.na(fields[start - 1])) start <- start - 1
      others <- fields[-(start:last)]
      if ((length(others) > 0 && any(!is.na(others)) && fields[last] != max(others, na.rm = TRUE)) || quote_count(file_lines[start:last]) %% 2 == 1) {
        stop("Line ", start, " has a quote mark (", quote, ") that is never closed, so the lines from there to the end of the file would be ",
             "read as one value and rows lost. Choose Quote: None, or remove the quote mark from that line.", call. = FALSE)
      }
    }
    # two such quotes (5" in one row and 6" in a later one) close each other, over the rows between
    # them: a quote that opens a value over several lines is at the value's start, and the one that
    # closes it is not at the start of a value
    opens <- which(is.na(fields) & !c(FALSE, is.na(fields[-last])))
    closes <- which(!is.na(fields) & c(FALSE, is.na(fields[-last])))
    if (length(opens)) {
      separator <- if (sep == "\t") "\t" else paste0("[", sep, "]")
      lines <- file_lines[opens]
      for (pair in c(paste0(quote, quote), paste0(quote, "[^", quote, "]*", quote))) lines <- gsub(pair, "", lines, useBytes = TRUE)
      at_start <- paste0("(^|", separator, ")[^[:alnum:]", quote, "]*", quote)
      inside <- opens[grepl(quote, lines, fixed = TRUE, useBytes = TRUE) & !grepl(at_start, lines, useBytes = TRUE)]
      ends <- gsub(paste0(quote, quote), "", file_lines[closes], fixed = TRUE, useBytes = TRUE)
      again <- closes[grepl(paste0("^([^", quote, "]*", separator, ")? *", quote, "[[:alnum:]]"), ends, useBytes = TRUE)]
      if (length(inside)) {
        stop("Line ", inside[1], " has a quote mark (", quote, ") inside a value, which would be read together with the rows after it. ",
             "Choose Quote: None, or remove the quote mark from that line.", call. = FALSE)
      }
      if (length(again)) {
        stop("Line ", max(opens[opens < again[1]]), " has a quote mark (", quote, ") that is not closed before the one that starts a value in line ",
             again[1], ", so the rows between them would be read as one value and lost. Choose Quote: None, or remove the quote mark from the first line.",
             call. = FALSE)
      }
    }
  }
  title <- 0L
  if (header) {
    # blank lines before the header are skipped, as read.csv() skips them
    skipped <- netsimr_leading_blank_lines(path, skipped)
    # and so are rows of titles over it (not where a quoted value runs over lines, whose rows are not lines)
    if (length(fields) - skipped > 2 && !anyNA(fields[seq_len(min(skipped + 30L, length(fields)))])) {
      lines <- readLines(path, n = skipped + 30L, warn = FALSE)
      title <- netsimr_title_rows(netsimr_split_lines(lines[seq_along(lines) > skipped], sep, quote, encoding))
    }
    skipped <- skipped + title
    # a header shorter than the data rows leaves blank names, which get a V
    # name below; a header longer than them gives empty columns
    columns <- widest(skipped)
    column_names <- unlist(read(skipped, columns, nrows = 1), use.names = FALSE)
    df <- tryCatch(read(skipped + 1L, columns), error = function(e) {
      # a file with only the header has no data rows, which the tools report
      if (any(not_blank(readLines(path, warn = FALSE)[-seq_len(skipped + 1L)]))) stop(e)
      as.data.frame(matrix(logical(0), 0, columns))
    })
  } else {
    df <- read(skipped, columns = widest(skipped))
    column_names <- names(df)
  }
  names(df) <- netsimr_column_names(column_names)
  notes <- NULL
  for (i in seq_along(df)) if (is.character(df[[i]])) {
    typed <- if (!names(df)[i] %in% as_text) netsimr_typed_column(df[[i]], dec, missing)
    if (is.null(typed) || (isTRUE(as_text) && !netsimr_typed_whole(typed, df[[i]], c("", missing)))) typed <- replace(df[[i]], df[[i]] %in% c("", missing), NA)
    # (among text NA may be a name: North America, Namibia)
    taken <- if (is.character(typed)) sum(df[[i]] %in% missing) else 0
    if (taken > 0) notes <- c(notes, paste0("'NA' in the column '", names(df)[i], "' was read as a missing value, in ", format(taken, big.mark = ","),
                                            if (taken == 1) " row" else " rows", ": write it differently in the file if it is a name."))
    df[[i]] <- typed
  }
  netsimr_read_result(df, if (title > 0) skipped else 0L, notes)
}

# Lines of a delimited file as a matrix of the text of their cells, "" for an empty one.
netsimr_split_lines <- function(lines, sep, quote, encoding) {
  if (encoding == "latin1") lines <- iconv(lines, "latin1", "UTF-8") else lines <- sub("^\xef\xbb\xbf", "", lines, useBytes = TRUE)
  cells <- lapply(lines, function(line) {
    if (!nzchar(trimws(line))) return("")
    trimws(scan(text = line, what = "", sep = sep, quote = quote, quiet = TRUE, comment.char = "", na.strings = character(0), encoding = "UTF-8"))
  })
  width <- max(1L, lengths(cells))
  do.call(rbind, lapply(cells, function(x) c(x, rep("", width - length(x)))))
}

# Preview of a data frame: its first max_rows rows and max_cols columns,
# numbered, in a container that scrolls both ways, so that long and wide files
# stay usable. Numbers are aligned right and missing values shown as a dash.
# The table is the markup of netsimr_html_table(), written as one string: built as
# tags, a file of 1,000 columns took 20 seconds. `numbers` are the rows' numbers in the file, when
# the data frame has some of its rows.
netsimr_data_preview <- function(df, max_rows = 100, max_cols = 50, numbers = seq_len(nrow(df))) {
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
  numbers <- paste0(td[1], formatC(numbers[seq_len(rows)], format = "d", big.mark = ","), "</td>")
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

# The columns of a file that hold dates (Date or date-time values, or text that reads as
# dates of one form), judged on their first 500 values.
netsimr_date_columns <- function(df) {
  names(df)[vapply(df, function(x) {
    if (inherits(x, c("Date", "POSIXt"))) return(TRUE)
    if (is.numeric(x) || is.logical(x)) return(FALSE)
    sample <- utils::head(x[!is.na(x) & nzchar(trimws(as.character(x)))], 500)
    length(sample) > 0 && isTRUE(tryCatch(!anyNA(claims_listing_dates(sample, "x")), error = function(e) FALSE))
  }, logical(1))]
}

# The shares of a column of percentages: 0.05 for "5%", as a workbook keeps a cell that shows 5%. NULL for
# another column: one with a number that has no percent sign (but 0), whose unit is not known, or with
# under 90% numbers.
netsimr_percent_shares <- function(x, dec = ".") {
  # (bytes, not characters: a value need not be valid text)
  has <- function(pattern) grepl(pattern, x, useBytes = TRUE)
  if (!any(has("%"))) return(NULL)
  signed <- has("^[^%]*[0-9][^0-9A-Za-z%]*%[[:space:])]*$")
  zero <- has("^[[:space:]]*[-+]?0+([.,]0*)?[[:space:]]*$")
  if (!any(signed) || any(has("[0-9]") & !signed & !zero)) return(NULL)
  x[signed] <- sub("[^0-9A-Za-z)%]*%", "", x[signed], useBytes = TRUE)
  if (!length(netsimr_numeric_columns(list(x = x), dec))) return(NULL)
  signif(netsimr_as_numeric(x, dec) / 100, 12)
}

# A data frame with its text columns that are mostly numbers (netsimr_numeric_columns(), such as
# "1,200" with a thousands separator) converted to numbers, and percentages to shares, which its notes say.
netsimr_convert_number_columns <- function(df, dec = ".") {
  text_columns <- names(df)[vapply(df, is.character, logical(1))]
  shares <- Filter(Negate(is.null), lapply(df[text_columns], netsimr_percent_shares, dec = dec))
  df[names(shares)] <- shares
  if (length(shares)) {
    attr(df, "netsimr_notes") <- c(attr(df, "netsimr_notes"), paste0(
      "Percentages are read as shares, 5% as 0.05: ", paste(utils::head(names(shares), 5), collapse = ", "),
      if (length(shares) > 5) paste(" and", length(shares) - 5, "more"), "."))
  }
  text_columns <- setdiff(text_columns, names(shares))
  for (column in netsimr_numeric_columns(df[text_columns], dec)) {
    # (whole numbers stay whole: read as a group, 100000 would be "1e+05")
    typed <- utils::type.convert(df[[column]], as.is = TRUE, dec = dec)
    df[[column]] <- if (is.integer(typed)) typed else netsimr_as_numeric(df[[column]], dec)
  }
  df
}

# The numbers of a text field that takes several, separated by commas or semicolons, each with or
# without a % sign: list(parts, values), the values NA where a part is not a number. In "2,5; 3,0" the
# commas are decimal marks: with semicolons between the numbers, one within them is. A part left empty
# between two others is kept, so that the later numbers keep their places; one at the end is not.
netsimr_number_list <- function(text) {
  text <- paste(or_default(text, ""), collapse = ",")
  parts <- trimws(strsplit(text, ";", fixed = TRUE)[[1]])
  if (length(parts) > 1 && all(grepl("^([-+]?[0-9]*([.,][0-9]+)?\\s*%?)?$", parts))) {
    parts <- sub(",", ".", parts, fixed = TRUE)
  } else parts <- trimws(strsplit(gsub(";", ",", text), ",", fixed = TRUE)[[1]])
  while (length(parts) > 0 && (is.na(parts[length(parts)]) || !nzchar(parts[length(parts)]))) parts <- parts[-length(parts)]
  # ("2,5" alone is two and a half in much of Europe, or 2 and 5, which a space tells: "2, 5")
  written <- trimws(text)
  list(parts = parts, values = suppressWarnings(as.numeric(sub("\\s*%$", "", parts))),
       unclear = if (grepl("^[0-9]{1,2},[0-9]{1,2}\\s*%?$", written)) written)
}

# The validate() check of a list of percentages that could be one with a decimal comma
netsimr_need_clear <- function(list, what) {
  x <- list$unclear
  need(is.null(x), paste0(what, " '", x, "' could be one number or two: enter ", sub(",", ".", x, fixed = TRUE), ", or ", sub(",", ", ", x, fixed = TRUE), " with a space."))
}

# Whether an amount is written so that its point could be between thousands: 250.000
netsimr_amount_unclear <- function(x) grepl("^[1-9][0-9]{0,2}[.][0-9]{2}0$", x)

# The amounts of a text field that takes several, in increasing order: "250,000, 500,000, 1,000,000",
# "250000; 500000" or one a line. A comma between groups of three digits is a thousands separator.
# `bad` has the parts that are not amounts above 0, or could be two: 250.000 is 250,000 in much of Europe.
netsimr_amount_list <- function(text) {
  parts <- strsplit(paste(or_default(text, ""), collapse = ";"), ";|,\\s+|\\s+")[[1]]
  grouped <- grepl("^[0-9]{1,3}(,[0-9]{3})+([.][0-9]+)?,?$", parts)
  parts <- unlist(ifelse(grouped, gsub(",", "", parts), strsplit(parts, ",", fixed = TRUE)))
  parts <- parts[!is.na(parts) & nzchar(parts)]
  values <- suppressWarnings(as.numeric(parts))
  ok <- is.finite(values) & values > 0 & !netsimr_amount_unclear(parts)
  list(values = sort(unique(values[ok])), bad = parts[!ok])
}

# A function that says which of a file's `names` have a pattern, in plain letters: "expiring_limit" for
# "Expiring limit", and for "ExpiringLimit", which is read as one word too ("LoB" is "lob").
netsimr_name_finder <- function(names) {
  plain <- function(x) tolower(gsub("[^A-Za-z0-9]+", "_", x))
  whole <- plain(names)
  words <- plain(gsub("([a-z0-9])([A-Z])", "\\1_\\2", names))
  function(pattern) grepl(pattern, whole) | grepl(pattern, words)
}
# The names that fit best where there are any, else the others that could do.
netsimr_best_fits <- function(best, others) if (any(best)) best else others
