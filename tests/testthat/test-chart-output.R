#the interactive charts of the tools (R/chart_output.R): the server sends a chart's spec as
#JSON, and the page draws it with the reports' chart script

test_that("a chart output brings the chart script and styles with it, once", {
  html <- as.character(htmltools::renderTags(tagList(
    netsimr_chart_output("a", "The first chart"),
    netsimr_chart_output("b")
  ))$html)
  expect_match(html, "<div id=\"a\" class=\"netsimr-chart\" data-alt=\"The first chart\"></div>", fixed = TRUE)
  expect_match(html, "<div id=\"b\" class=\"netsimr-chart\"></div>", fixed = TRUE)
  head <- htmltools::renderTags(tagList(netsimr_chart_output("a"), netsimr_chart_output("b")))$head
  expect_identical(lengths(regmatches(head, gregexpr("outputBindings.register", head, fixed = TRUE))), 1L)
  expect_match(head, ".ichart-tip", fixed = TRUE)
})

test_that("the render function sends the spec as JSON, and validate() as an error", {
  server <- function(input, output, session) {
    output$chart <- netsimr_render_chart({
      validate(need(input$n > 0, "Nothing to draw."))
      if (input$n > 1) list(height = 300, xlog = TRUE, xticks = list(at = I(c(1, 10))))
    })
  }
  shiny::testServer(server, {
    session$setInputs(n = 2)
    expect_identical(output$chart, "{\"height\":300,\"xlog\":true,\"xticks\":{\"at\":[1,10]}}")
    #NULL draws nothing
    session$setInputs(n = 1)
    expect_null(output$chart)
    session$setInputs(n = 0)
    expect_error(output$chart, "Nothing to draw.")
  })
})
