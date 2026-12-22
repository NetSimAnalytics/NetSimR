#Tables of inputs that take a paste from a spreadsheet (R/paste_grid.R; the script itself is tested
#in the browser, in the test-app files), the loss ratio column of the reserving data, and the
#values typed for the origins

test_that("a cell's place and kind are written on its input, and the tools' pages have the script", {
  cell <- netsimr_paste_cell(netsimr_hidden_label(netsimr_amount_input("x", "Premium of 2020", value = 5)), 3, 2, "amount", "premiums", 2020)
  html <- as.character(cell)
  expect_match(html, "<input[^>]*data-paste-row=\"2\" data-paste-col=\"1\" data-paste-kind=\"amount\"")
  expect_match(html, "data-paste-label=\"2020\"", fixed = TRUE)
  choice <- as.character(netsimr_paste_cell(shiny::selectInput("m", "Method", c(A = "a", B = "b"), selectize = FALSE), 1, 3, "choice", "methods", "2020"))
  expect_match(choice, "<select[^>]*data-paste-kind=\"choice\"")
  expect_match(as.character(netsimr_paste_grid(shiny::div(), "line", "lines", "tip", matrix = TRUE)), "data-paste-matrix=\"true\"", fixed = TRUE)
  expect_no_match(as.character(netsimr_paste_grid(shiny::div(), "line", "lines", "tip")), "data-paste-matrix", fixed = TRUE)
  expect_match(as.character(netsimr_paste_script()), "netsimr-paste", fixed = TRUE)
})

test_that("loss ratios are read as percentages or shares", {
  expect_equal(rsv_percentages(c(0.7, 0.655, NA)), c(70, 65.5, NA))
  expect_equal(rsv_percentages(c(70, 65.5)), c(70, 65.5))
  expect_equal(rsv_percentages(c("70%", "65.5 %", "")), c(70, 65.5, NA))
  expect_equal(rsv_percentages(c("0,7", "0,655"), dec = ","), c(70, 65.5))
  #a percent sign settles it, however small
  expect_equal(rsv_percentages(c("0.7%", "2%")), c(0.7, 2))
})

test_that("an uploaded table can have a column of loss ratios, long or wide", {
  long <- data.frame(ay = c(2020, 2020, 2021), dev = c(1, 2, 1), paid = c(10, 15, 12), lr = c("60%", "60%", "65%"))
  x <- rsv_upload_input(long, "long", "ay", "dev", "paid", loss_ratio = "lr")
  expect_equal(x$prior, c(60, 65))
  expect_null(x$premium)
  long$lr[2] <- "61%"
  expect_error(rsv_upload_input(long, "long", "ay", "dev", "paid", loss_ratio = "lr"), "loss ratio column has more than one value for origin 2020")
  expect_error(rsv_upload_input(long, "long", "ay", "dev", "paid", premium = "lr", loss_ratio = "lr"), "different column")
  wide <- data.frame(ay = 2020:2021, premium = c(100, 110), loss_ratio = c(0.6, 0.65), `1` = c(10, 12), `2` = c(15, NA), check.names = FALSE)
  x <- rsv_upload_input(wide, "wide", "ay", premium = "premium", loss_ratio = "loss_ratio")
  expect_equal(x$prior, c(60, 65))
  expect_equal(x$premium, c(100, 110))
  expect_equal(dim(x$triangle), c(2, 2))
  expect_error(rsv_upload_input(wide, "wide", "ay", premium = "premium", loss_ratio = "premium"), "different columns")
  for (name in c("Loss ratio", "loss_ratio", "A priori LR", "ELR", "IELR")) expect_match(name, rsv_loss_ratio_pattern, ignore.case = TRUE)
  for (name in c("paid_loss", "Latest", "incurred", "all_risks")) expect_no_match(name, rsv_loss_ratio_pattern, ignore.case = TRUE)
})

test_that("the data's loss ratios are the origins' defaults, until one is set for all", {
  skip_server_on_cran()
  tri <- raa_triangle
  data <- data.frame(origin = rownames(tri), premium = seq(50000, 68000, 2000), loss_ratio = seq(0.6, 0.69, 0.01), unclass(tri), check.names = FALSE)
  file <- tempfile(fileext = ".csv")
  on.exit(unlink(file))
  utils::write.csv(data, file, row.names = FALSE, na = "")
  shiny::testServer(reserving_tool_Server, {
    session$setInputs(data_source = "upload", data_includes_header = TRUE, sep = ",", dec = ".", quote = "\"", layout = "wide", cumulative = "cumulative",
                      file1 = list(datapath = file, name = "raa.csv"), origin_col = "origin", premium_col = "premium", loss_ratio_col = "loss_ratio",
                      prior_loss_ratio = 70, method_all = "bf")
    expect_equal(dim(triangle()), c(10, 10))
    expect_equal(origin_values()$prior, seq(0.6, 0.69, 0.01))
    expect_false(anyNA(results()$ultimate))
    session$setInputs(prior_loss_ratio = 75)
    expect_equal(origin_values()$prior, rep(0.75, 10))
    #another column of the data is read afresh
    session$setInputs(loss_ratio_col = "none")
    expect_equal(origin_values()$prior, rep(0.75, 10))
    session$setInputs(loss_ratio_col = "loss_ratio")
    expect_equal(origin_values()$prior, seq(0.6, 0.69, 0.01))
  })
})

test_that("what is typed for an origin stays when its card is drawn again", {
  skip_server_on_cran()
  shiny::testServer(reserving_tool_Server, {
    session$setInputs(data_source = "example", example = "raa", prior_loss_ratio = 70, method_all = "cl", average = "volume")
    shown <- function(kind, i) {
      html <- as.character(output$origin_inputs$html)
      tag <- regmatches(html, regexpr(paste0("<input id=\"", origin_id(kind, i), "\"[^>]*>"), html))
      sub(".* value=\"([^\"]*)\".*", "\\1", tag)
    }
    expect_identical(shown("premium", 5), "")
    do.call(session$setInputs, stats::setNames(list(58000, 64), c(origin_id("premium", 5), origin_id("prior", 5))))
    #the card is drawn again when its triangle is read again
    session$setInputs(average = "simple")
    expect_equal(origin_values()$premium[5], 58000)
    session$setInputs(data_source = "upload")
    session$setInputs(data_source = "example")
    expect_identical(shown("premium", 5), "58,000")
    #a loss ratio for all then takes the place of the one typed, and leaves the premium
    session$setInputs(prior_loss_ratio = 80)
    session$setInputs(data_source = "upload")
    session$setInputs(data_source = "example")
    expect_identical(shown("premium", 5), "58,000")
  })
})
