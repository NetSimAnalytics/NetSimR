#reading uploaded files in the distribution fitting tool: encodings, ragged rows, line endings and
#blank lines before the header

#writes the bytes of a file as they are (no re-encoding, no line ending conversion)
read_fix_bytes <- function(bytes) {
  path <- tempfile(fileext = ".csv")
  con <- file(path, "wb")
  writeBin(bytes, con)
  close(con)
  path
}

read_fix_lines <- function(lines) {
  path <- tempfile(fileext = ".csv")
  writeLines(lines, path)
  path
}

read_fix_upload <- function(session, path, sep = ",", dec = ".") {
  session$setInputs(file1 = list(datapath = path, name = basename(path)), data_includes_header = TRUE, sep = sep,
                    quote = intToUtf8(34), dec = dec)
}

test_that("a Windows-1252 file with accented characters is read, and the session survives it", {
  skip_server_on_cran()
  #the CSV that Excel writes on a German or French Windows: read as UTF-8, the byte of an o-umlaut
  #made a string that is not valid text, and trimws() in the numeric detection stopped with "input
  #string 1 is invalid UTF-8" inside an observer, which ended the session
  o_umlaut <- as.raw(0xf6)
  path <- read_fix_bytes(c(charToRaw("Schadenh"), o_umlaut, charToRaw("he;Anzahl;Region\n1.234,5;2;K"), o_umlaut,
                           charToRaw("ln\n2.500;3;Bonn\n800;4;K"), o_umlaut, charToRaw("ln\n")))
  expect_false(all(validUTF8(readLines(path, warn = FALSE))))
  amount <- paste0("Schadenh", intToUtf8(246), "he")
  df <- netsimr_read_data(path, sep = ";", dec = ",")
  expect_true(all(validUTF8(names(df))))
  expect_equal(names(df), c(amount, "Anzahl", "Region"))
  expect_equal(df$Region, c(paste0("K", intToUtf8(246), "ln"), "Bonn", paste0("K", intToUtf8(246), "ln")))
  shiny::testServer(distribution_fitting_tool_Server, {
    read_fix_upload(session, path, sep = ";", dec = ",")
    expect_equal(numeric_columns(), c(amount, "Anzahl"))
    expect_equal(column_choices()$selected$severity_var, amount)
    expect_match(output$data_table$html, paste0("K", intToUtf8(246), "ln"), fixed = TRUE)
    session$setInputs(severity_var = amount, execute_sev_analysis = 1)
    expect_equal(severity_data(), c(1234.5, 2500, 800), tolerance = 1e-10)
  })
  #a file that is valid UTF-8 is still read as UTF-8
  path <- read_fix_bytes(charToRaw(paste0("sev,ort\n100,K", intToUtf8(246), "ln\n")))
  expect_equal(netsimr_read_data(path)$ort, paste0("K", intToUtf8(246), "ln"))
  #the numeric detection does not depend on the text being valid: whatever the encoding, such a value
  #is not a number
  invalid <- rawToChar(c(charToRaw("1"), o_umlaut))
  expect_equal(netsimr_as_numeric(c(" 12 ", invalid, "1,5"), dec = ","), c(12, NA, 1.5))
  expect_equal(netsimr_numeric_columns(data.frame(a = c("1", "2", "3"), b = c("1", invalid, "3"), c = c(invalid, "", NA))), "a")
})

test_that("a row with more fields than the first rows keeps them in its own columns", {
  skip_server_on_cran()
  #read without a header (the header is read on its own), read.table() sized the columns from the
  #first five rows; a later row with an extra field was split, and the surplus became a new row in
  #the first column: 11 rows instead of 8, and three claims (7, 12 and 900) that were never in the file
  path <- read_fix_lines(c("sev,n,recovery", "100,1", "250,2", "300,3", "80,4", "90,5", "500,6,7", "700,8,12", "1200,9,900"))
  df <- netsimr_read_data(path)
  expect_equal(names(df), c("sev", "n", "recovery"))
  expect_equal(nrow(df), 8)
  expect_equal(df$sev, c(100, 250, 300, 80, 90, 500, 700, 1200))
  expect_equal(df$n, c(1, 2, 3, 4, 5, 6, 8, 9))
  expect_equal(df$recovery, c(NA, NA, NA, NA, NA, 7, 12, 900))
  expect_equal(df, utils::read.csv(path), ignore_attr = TRUE)
  shiny::testServer(distribution_fitting_tool_Server, {
    read_fix_upload(session, path)
    expect_equal(nrow(data()), 8)
    session$setInputs(severity_var = "sev", execute_sev_analysis = 1)
    expect_equal(severity_data(), c(100, 250, 300, 80, 90, 500, 700, 1200))
  })
  #more fields than the header names: the extra column gets a V name
  path <- read_fix_lines(c("sev,n", "100,1", "250,2", "300,3", "80,4", "90,5", "500,6,7,8"))
  df <- netsimr_read_data(path)
  expect_equal(names(df), c("sev", "n", "V3", "V4"))
  expect_equal(dim(df), c(6, 4))
  expect_equal(df$V4, c(rep(NA, 5), 8))
  #and without a header
  path <- read_fix_lines(c("100,1", "250,2", "300,3", "80,4", "90,5", "500,6,7"))
  df <- netsimr_read_data(path, header = FALSE)
  expect_equal(names(df), c("V1", "V2", "V3"))
  expect_equal(df$V1, c(100, 250, 300, 80, 90, 500))
  #a separator at the end of each row still gives an empty last column, not row names
  path <- read_fix_lines(c("sev,n", "100,1,", "100,2,", "250,3,"))
  df <- netsimr_read_data(path)
  expect_equal(names(df), c("sev", "n", "V3"))
  expect_equal(df$sev, c(100, 100, 250))
  #quoted separators do not count as fields
  path <- read_fix_lines(c("name,sev", "\"Smith, J\",100", "\"Jones, A\",250"))
  df <- netsimr_read_data(path)
  expect_equal(names(df), c("name", "sev"))
  expect_equal(df$name, c("Smith, J", "Jones, A"))
  expect_equal(df$sev, c(100, 250))
})

test_that("the header is found after more than 100 blank lines", {
  #only the first 100 lines were searched: with 120 blank lines the header was read as a data row
  #("sev" and "n" the first row, and three rows instead of two)
  path <- read_fix_lines(c(rep("", 120), "sev,n", "1,2", "3,4"))
  df <- netsimr_read_data(path)
  expect_equal(names(df), c("sev", "n"))
  expect_equal(df$sev, c(1, 3))
  expect_equal(df$n, c(2, 4))
  #blank lines, then the header only
  expect_equal(dim(netsimr_read_data(read_fix_lines(c(rep("", 120), "sev,n")))), c(0, 2))
})

test_that("files with Windows, old Mac and Unix line endings, a byte order mark, or nothing in them read alike", {
  skip_server_on_cran()
  expected <- data.frame(sev = c(100, 250, 300), n = 1:3)
  text <- "sev,n\n100,1\n250,2\n300,3\n"
  for (eol in c("\n", "\r\n", "\r")) {
    df <- netsimr_read_data(read_fix_bytes(charToRaw(gsub("\n", eol, text, fixed = TRUE))))
    expect_equal(df, expected, ignore_attr = TRUE, info = deparse(eol))
    #with a byte order mark
    df <- netsimr_read_data(read_fix_bytes(c(as.raw(c(0xef, 0xbb, 0xbf)), charToRaw(gsub("\n", eol, text, fixed = TRUE)))))
    expect_equal(df, expected, ignore_attr = TRUE, info = deparse(eol))
  }
  #no final line ending
  expect_equal(netsimr_read_data(read_fix_bytes(charToRaw("sev,n\n100,1\n250,2\n300,3"))), expected, ignore_attr = TRUE)
  #a file with nothing in it has no rows, which the tool reports
  path <- read_fix_bytes(raw(0))
  expect_equal(nrow(netsimr_read_data(path)), 0)
  shiny::testServer(distribution_fitting_tool_Server, {
    read_fix_upload(session, path)
    expect_error(data(), "no data rows")
  })
})

test_that("a file too large for the memory says so, not that its separator is wrong", {
  input <- list(h = TRUE, s = ",", d = ".")
  file <- list(datapath = "unused.csv")
  local_mocked_bindings(netsimr_read_data = function(...) stop("cannot allocate vector of size 2.1 Gb"))
  expect_error(netsimr_read_upload(input, file, list(header = "h", sep = "s", dec = "d"), "Upload a file"),
               "too large for the memory available", class = "shiny.silent.error")
  local_mocked_bindings(netsimr_read_data = function(...) stop("more columns than column names"))
  expect_error(netsimr_read_upload(input, file, list(header = "h", sep = "s", dec = "d"), "Upload a file"),
               "Check the separator.", fixed = TRUE, class = "shiny.silent.error")
})

test_that("an unclosed quote mark stops the read instead of losing rows, and a closed one over two lines is read", {
  q <- "\""
  lines <- c("id,desc,loss", sprintf("%d,claim %d,%d", 1:10, 1:10, (1:10) * 100))
  lines[4] <- paste0("3,pipe 5", q, " burst,300")
  path <- tempfile(fileext = ".csv")
  writeLines(lines, path)
  expect_error(netsimr_read_data(path), "Line 4 has a quote mark")
  expect_equal(nrow(netsimr_read_data(path, quote = "")), 10)
  two_lines <- tempfile(fileext = ".csv")
  writeLines(c("id,desc,loss", paste0("1,", q, "two"), paste0("lines", q, ",100"), "2,b,200"), two_lines)
  expect_equal(nrow(netsimr_read_data(two_lines)), 2)
})

test_that("the distribution tool refuses a threshold it cannot read, and leaves analyses of replaced data out of the report", {
  skip_server_on_cran()
  path <- tempfile(fileext = ".csv")
  utils::write.csv(data.frame(amount = c(120, 250, 900, 1500, 4000, 7000, 12000), limit = 1e6), path, row.names = FALSE)
  shiny::testServer(distribution_fitting_tool_Server, {
    session$setInputs(data_source = "example", example = "liability", dec = ".", sev_limit_source = "none", severity_var = "amount")
    session$setInputs(sev_threshold = NA, sev_threshold_unread = TRUE, execute_sev_analysis = 1)
    expect_error(sev_input(), "cannot read what is typed")
    session$setInputs(sev_threshold_unread = FALSE, execute_sev_analysis = 2)
    expect_gt(length(sev_input()$claims), 2)
    expect_true(current_run("execute_sev_analysis"))
    session$setInputs(file1 = list(datapath = path, name = "other.csv"), data_source = "upload", data_includes_header = TRUE,
                      sep = ",", quote = "\"")
    expect_false(current_run("execute_sev_analysis"))
  })
})

test_that("an analysis of replaced data asks to be run again, and the sign-off keeps no result of it", {
  skip_server_on_cran()
  first <- read_fix_lines(c("n,amount", "0,120", "1,250", "2,900", "0,1500", "1,4000", "4,7000", "0,12000"))
  second <- read_fix_lines(c("n,amount", "1,12", "1,25", "0,90", "0,150", "1,400"))
  shiny::testServer(distribution_fitting_tool_Server, {
    results <- function() read_settings_file(output$save_settings, dft_settings_tool)$values$sign_results
    read_fix_upload(session, first)
    session$setInputs(counts_var = "n", execute_freq_analysis = 1, severity_var = "amount", sev_limit_source = "none", execute_sev_analysis = 1)
    expect_match(output$sev_param_summary$html, "LogNormal")
    expect_match(output$sev_stats$html, "Claims")
    expect_equal(results()[["Mean claim size"]], mean(c(120, 250, 900, 1500, 4000, 7000, 12000)))
    expect_equal(results()[["Mean claim count"]], 8 / 7)
    #the page kept showing the fits of the first file, and the settings file its mean with the second file's fingerprint
    read_fix_upload(session, second)
    expect_error(output$sev_param_summary, "The data has changed since the analysis was run: run it again.", fixed = TRUE)
    expect_error(output$sev_fit_plot, "data has changed")
    expect_error(output$selected_freq_params, "data has changed")
    expect_error(output$sev_stats)
    expect_error(output$freq_stats)
    expect_null(results())
    session$setInputs(execute_sev_analysis = 2)
    expect_match(output$sev_param_summary$html, "LogNormal")
    expect_equal(names(results()), "Mean claim size")
    expect_equal(results()[["Mean claim size"]], mean(c(12, 25, 90, 150, 400)))
  })
})

test_that("policy and claim numbers keep their leading zeros and all their digits", {
  path <- read_fix_lines(c("claim,policy,paid", "12345678901234567,00123,100", "12345678901234568,00124,200"))
  df <- netsimr_read_data(path)
  #as numbers, both claims were 12345678901234568
  expect_equal(df$claim, c("12345678901234567", "12345678901234568"))
  expect_equal(df$policy, c("00123", "00124"))
  expect_equal(df$paid, c(100, 200))
  #they are still numbers to the tools that want one, whole ones where they were
  expect_equal(netsimr_numeric_columns(df), c("claim", "policy", "paid"))
  expect_identical(netsimr_convert_number_columns(df["policy"])$policy, c(123L, 124L))
  #a zero, a decimal and a large amount are not names
  expect_equal(netsimr_read_data(read_fix_lines(c("a,b", "0,0.5", "10,1e18")))$b, c(0.5, 1e18))
})

test_that("a title over the column names, a line that names the separator and empty last rows are not data", {
  table <- c("Year,Premium,Claims", "2023,100,50", "2024,200,60")
  expected <- netsimr_read_data(read_fix_lines(table))
  expect_null(attr(expected, "netsimr_notes"))
  for (top in list("Claims at 31 December 2024", c("Claims at 31 December 2024,,", ",,", ""), c("", "Motor", "Claims at 2024", ""))) {
    df <- netsimr_read_data(read_fix_lines(c(top, table)))
    expect_equal(df, expected, ignore_attr = "netsimr_notes")
    expect_match(attr(df, "netsimr_notes"), paste("Row", length(top) + 1, "was read as the column names"))
  }
  #a triangle's periods are its column names, also without a name for the origins
  for (names in c("Origin,12,24,36", ",12,24,36")) {
    df <- netsimr_read_data(read_fix_lines(c("Paid claims", names, "2023,1,2,3", "2024,4,5")))
    expect_equal(names(df)[-1], c("12", "24", "36"))
    expect_equal(df[["24"]], c(2, 5))
  }
  #not a title: one name over columns without any, or a file of one column
  df <- netsimr_read_data(read_fix_lines(c("Region,,,", "EU,1,2,5", "UK,10,20,30")))
  expect_equal(names(df), c("Region", "V2", "V3", "V4"))
  expect_equal(nrow(netsimr_read_data(read_fix_lines(c("loss", "1", "2,5", "3")))), 3)
  #sep=; as Excel reads it, whatever separator is chosen
  expect_equal(netsimr_read_data(read_fix_lines(c("sep=;", gsub(",", ";", table)))), expected)
  #rows of separators only, as Excel writes cleared cells
  expect_equal(netsimr_read_data(read_fix_lines(c(table, ",,", ", ,"))), expected)
  #a row of totals is said to be one
  expect_match(attr(netsimr_read_data(read_fix_lines(c(table, "Total,300,110"))), "netsimr_notes"), "looks like a total")
})

test_that("two quote marks that are not closed do not swallow the rows between them", {
  q <- "\""
  path <- read_fix_lines(c("id,desc,loss", paste0("1,pipe 5", q, ",100"), "2,fire,200", paste0("3,pipe 6", q, ",300")))
  #two rows were read: the first with the text of the next two in its description, and a loss of 300
  expect_error(netsimr_read_data(path), "Line 2 has a quote mark")
  expect_equal(netsimr_read_data(path, quote = "")$loss, c(100, 200, 300))
  #values over several lines, also with quotes in them
  path <- read_fix_lines(c("id,desc,loss", paste0("1,", q, "pipe 5", q, q, " wide"), paste0("and long", q, ",100"), paste0(q, "2"), paste0("b", q, ",c,5")))
  expect_equal(netsimr_read_data(path)$loss, c(100, 5))
})

test_that("a workbook is read from its column names, its whole numbers are whole and its other sheets are mentioned", {
  skip_if_not_installed("readxl")
  skip_if_not_installed("writexl")
  file <- tempfile(fileext = ".xlsx")
  on.exit(unlink(file))
  writexl::write_xlsx(list(Claims = data.frame(claim = c(100000, 200000), paid = c(1.5, 2)), Notes = data.frame(a = 1)), file)
  df <- netsimr_read_data(file)
  expect_equal(as.character(df$claim), c("100000", "200000"))
  expect_equal(df$paid, c(1.5, 2))
  expect_match(attr(df, "netsimr_notes"), "2 sheets: the first, 'Claims', was read")
  #amounts too large to add up as whole numbers have a total
  writexl::write_xlsx(data.frame(paid = c(2e9, 2e9), year = 1:2), file)
  expect_equal(sum(netsimr_read_data(file)$paid), 4e9)
  writexl::write_xlsx(as.data.frame(rbind(c("Claims at 2024", NA, NA), NA, c("Year", "Premium", "Claims"), c("2023", "100", "50"))), file, col_names = FALSE)
  df <- netsimr_read_data(file)
  expect_equal(names(df), c("Year", "Premium", "Claims"))
  expect_equal(nrow(df), 1)
})

test_that("numbers written as accounts and extracts write them are read", {
  expect_equal(netsimr_as_numeric(c("$(1,200)", "$ -", "1,200.50-", paste0(intToUtf8(8722), "5"), "SEK 1,000", "-", "abc-", "$")),
               c(-1200, 0, -1200.5, -5, 1000, NA, NA, NA))
  #a dash is an empty cell, and does not make a column of amounts text
  expect_equal(netsimr_numeric_columns(data.frame(a = c("1,000", "-", "-", "2,000"), b = c("-", "n/a", "", NA), c = c("x", "1", "-", "2"))), "a")
})

test_that("the notes on how a file was read are shown after its upload", {
  shown <- NULL
  local_mocked_bindings(showNotification = function(ui, ...) shown <<- as.character(ui))
  path <- read_fix_lines(c("Year,Premium", "2023,100", "Total,100"))
  shiny::withReactiveDomain(shiny::MockShinySession$new(), {
    netsimr_read_upload(list(h = TRUE, s = ",", d = "."), list(datapath = path), list(header = "h", sep = "s", dec = "d"), "Upload a file")
  })
  expect_match(shown, "looks like a total")
})

test_that("a quote mark opened in the last column and never closed does not lose rows", {
  rows <- sprintf("P%03d,%d,text", 1:300, 1:300)
  for (at in c(5, 150)) {
    lines <- rows
    lines[at] <- sprintf("P%03d,%d,\"pipe", at, at)
    for (end in list(NULL, "")) {
      path <- read_fix_lines(c("id,x,item", lines, end))
      expect_error(netsimr_read_data(path), paste("Line", at + 1, "has a quote mark (\") that is never closed"), fixed = TRUE)
      expect_equal(netsimr_read_data(path, quote = "")$x, 1:300)
    }
    #two of them close each other
    lines[at + 90] <- sprintf("P%03d,%d,\"valve", at + 90, at + 90)
    expect_error(netsimr_read_data(read_fix_lines(c("id,x,item", lines))), paste0("Line ", at + 1, " .*in line ", at + 91))
  }
  #values over several lines in the last column, the last of them at the end of the file
  df <- netsimr_read_data(read_fix_lines(c("id,x,item", "1,10,\"a", "b\"", "2,20,\"a \"\"b\"\"", "c", ", d \"\"e\"\"\"", "3,30,\"f", "\"")))
  expect_equal(df$x, c(10, 20, 30))
  expect_equal(df$item[2], "a \"b\"\nc\n, d \"e\"")
})

test_that("empty cells of text are missing, and NA read as missing is said", {
  path <- tempfile(fileext = ".csv")
  on.exit(unlink(path))
  writeLines(c("region,claims", "NA,1", ",2", "\"\",3", "EU,", "NA,5"), path)
  df <- netsimr_read_data(path)
  expect_identical(df$region, c(NA, NA, NA, "EU", NA))
  expect_identical(df$claims, c(1L, 2L, 3L, NA, 5L))
  expect_match(attr(df, "netsimr_notes"), "'NA' in the column 'region' was read as a missing value, in 2 rows", fixed = TRUE)
  # a rate table's level can be NA
  expect_identical(netsimr_read_data(path, missing = character(0))$region, c("NA", NA, NA, "EU", "NA"))
})

test_that("a column of percentages becomes shares in NetGLM, and one of mixed units stays as it is", {
  expect_equal(netsimr_percent_shares(c("5%", "12.5 %", "-3%", "(2%)", "1,250%", "0", "", NA, "-")),
               c(0.05, 0.125, -0.03, -0.02, 12.5, 0, NA, NA, NA))
  expect_equal(netsimr_percent_shares(c("5,5%", paste0("7", intToUtf8(160), "%")), dec = ","), c(0.055, 0.07))
  # a number without the sign may be 7% or 700%, and words with one are not numbers
  for (x in list(c("5%", "7"), c("5% off", "10% off"), c("10-20%", "20-30%"), c("a", "%"), c("over 5%", "under 5%"), character(0))) {
    expect_null(netsimr_percent_shares(x))
  }
  invalid <- "caf\xe9 5%"
  expect_null(netsimr_percent_shares(c("5%", invalid)))
  df <- netsimr_convert_number_columns(data.frame(discount = c("5%", "10%"), paid = c("1,200", "3"), code = c("a", "b"), stringsAsFactors = FALSE))
  expect_equal(df$discount, c(0.05, 0.1))
  expect_equal(df$paid, c(1200, 3))
  expect_identical(attr(df, "netsimr_notes"), "Percentages are read as shares, 5% as 0.05: discount.")
  expect_null(attr(netsimr_convert_number_columns(df["code"]), "netsimr_notes"))
})
