################
#CSV downloads
################

# Spreadsheet programs read a text cell that starts with =, +, -, @, a tab or a carriage
# return as a formula, so a crafted value in uploaded data (e.g. =HYPERLINK(...)) would run
# when a colleague opens a downloaded CSV. A leading ' keeps such cells, and such column
# names, as text. Only text columns are changed: numbers are written as numbers (a negative
# number is not a formula).
csv_safe <- function(df) {
  # (a plain number held as text, such as "-0.2" or "-1,200", is no formula, nor is a dash alone)
  plain <- "^[-+]?([0-9]+[.]?[0-9]*|[0-9]{1,3}(,[0-9]{3})+([.][0-9]*)?|[.][0-9]+)([eE][-+]?[0-9]+)?%?$|^-+$"
  # (bytes: text from a database need not be valid in the session's encoding)
  risky <- function(x) !is.na(x) & grepl("^[-=+@\t\r\n]", x, useBytes = TRUE) & !grepl(plain, x, useBytes = TRUE)
  names(df) <- ifelse(risky(names(df)), paste0("'", names(df)), names(df))
  for (i in seq_along(df)) {
    if (is.character(df[[i]]) || is.factor(df[[i]])) {
      x <- as.character(df[[i]])
      hit <- risky(x)
      x[hit] <- paste0("'", x[hit])
      df[[i]] <- x
    }
  }
  df
}

# Writes a downloaded CSV file, its text safe for a spreadsheet. A file with other letters than those of
# English has a UTF-8 byte order mark, without which Excel reads them wrong; one without needs none, and
# is read by any program as it is.
netsimr_write_csv <- function(data, file, na = "NA") {
  utils::write.csv(csv_safe(data), file, row.names = FALSE, na = na, fileEncoding = "UTF-8")
  bytes <- readBin(file, "raw", file.size(file))
  if (any(bytes > as.raw(0x7f))) writeBin(c(as.raw(c(0xef, 0xbb, 0xbf)), bytes), file)
}
