################
#Excel downloads
################

# Whether the tools can write Excel workbooks: writexl, a suggested package, is installed.
netsimr_can_write_excel <- function() requireNamespace("writexl", quietly = TRUE)

# The button of a tool's Excel download, or nothing without writexl (the CSV downloads
# beside it still work).
netsimr_excel_button <- function(id, label = "All results (Excel)", class = NULL) {
  if (netsimr_can_write_excel()) downloadButton(id, label, class = class)
}

# Writes data frames to an Excel workbook, one sheet each, named by the list's names
# (Excel allows at most 31 characters, and not : \ / ? * [ ]). writexl writes text as text,
# never as a formula, so uploaded values need no escaping, unlike in a CSV file.
netsimr_write_excel <- function(sheets, file) {
  if (!netsimr_can_write_excel()) {
    stop("Excel downloads need the writexl package: install.packages(\"writexl\")", call. = FALSE)
  }
  sheets <- Filter(function(x) is.data.frame(x) && ncol(x) > 0, sheets)
  names(sheets) <- netsimr_sheet_names(names(sheets))
  # matrices and row names are columns, factors text
  sheets <- lapply(sheets, function(df) {
    df[] <- lapply(df, function(x) if (is.factor(x)) as.character(x) else x)
    df
  })
  writexl::write_xlsx(sheets, file)
  invisible(file)
}

# Sheet names Excel takes: without : \ / ? * [ ], at most 31 characters, and different from
# each other ignoring case, as Excel compares them. A long name is cut in the middle, keeping
# its end, so that "age:region" and "age:vehicle" stay apart; a name that is still the same
# as an earlier one gets " (2)", " (3)", ...
netsimr_sheet_names <- function(names) {
  names <- gsub("[]/\\\\?*:[]", " ", names)
  fit <- function(x, room = 31) {
    if (nchar(x) <= room) return(x)
    keep <- room - 3
    paste0(substr(x, 1, ceiling(keep / 2)), "...", substr(x, nchar(x) - floor(keep / 2) + 1, nchar(x)))
  }
  out <- vapply(names, fit, character(1), USE.NAMES = FALSE)
  for (i in seq_along(out)) {
    k <- 1
    base <- out[i]
    while (tolower(out[i]) %in% tolower(out[seq_len(i - 1)])) {
      k <- k + 1
      suffix <- paste0(" (", k, ")")
      out[i] <- paste0(fit(base, 31 - nchar(suffix)), suffix)
    }
  }
  out
}
