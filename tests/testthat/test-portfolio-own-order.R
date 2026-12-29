#lines whose losses keep the order they were simulated in, and lines uploaded as a file each

#two lines simulated together, with a correlation of 0.6 between their ranks, and one of its own
own_order_losses <- function(n = 4000) {
  set.seed(8)
  shock <- stats::rnorm(n)
  data.frame(motor = exp(10 + 0.5 * (sqrt(0.6) * shock + sqrt(0.4) * stats::rnorm(n))), fire = exp(9 + sqrt(0.6) * shock + sqrt(0.4) * stats::rnorm(n)),
             marine = stats::rexp(n, 1e-4))
}
own_order_file <- function(x, name) {
  dir.create(folder <- tempfile("own"))
  path <- file.path(folder, name)
  utils::write.csv(x, path, row.names = FALSE)
  path
}
own_order_page <- list(line_source = "upload", upload_header = TRUE, upload_sep = ",", upload_dec = ".", cat_source = "none", copula = "gaussian", copula_df = 4,
                       corr_mode = "all", corr_all = 0.2, level = "0.99", seed = 1, upload_order = "copula")

test_that("losses as given keep their order, and their dependence is measured", {
  x <- own_order_losses()
  p <- simulate_portfolio(as.list(x), copula = "as given", n = nrow(x), level = 0.99)
  expect_identical(p$losses$fire, x$fire)
  expect_equal(p$losses$total, rowSums(x))
  expect_equal(p$correlation["motor", "fire"], 0.6, tolerance = 0.05)
  expect_lt(abs(p$correlation["motor", "marine"]), 0.05)
  expect_true(all(is.na(p$dependence$tau)))
  expect_equal(p$dependence$shared_95[1], mean(rank(x$motor) > 3800 & rank(x$fire) > 3800) / 0.05)
  #a copula of that correlation gives about the same capital, and one without it less
  joined <- function(r) simulate_portfolio(as.list(x), r, n = nrow(x), level = 0.99, seed = 1)$summary$tvar[4]
  expect_equal(p$summary$tvar[4], joined(p$correlation), tolerance = 0.05)
  expect_gt(p$summary$tvar[4], joined(0))
  expect_error(simulate_portfolio(as.list(x), 0.3, copula = "as given", n = nrow(x)), "not used")
  expect_output(print(p), "in the order given")
  #a line that is the same every year goes with none
  expect_equal(unname(portfolio_rank_correlation(data.frame(a = 1:9, b = 2, c = 9:1))), rbind(c(1, 0, -1), c(0, 1, 0), c(-1, 0, 1)))
})

test_that("files are joined side by side, a line named after each", {
  x <- own_order_losses(1200)
  simulator <- function(y) data.frame(sim = seq_along(y), gross_claims = 2 * y, total_claims = y, net_claims = y)
  j <- pfo_join_files(list(simulator(x$motor), simulator(x$fire), x["marine"]), c("Motor.csv", "Fire.v2.csv", "Marine.csv"))
  expect_identical(attr(j, "lines"), c("Motor", "Fire.v2", "Marine"))
  expect_equal(j$Fire.v2, x$fire)
  expect_true(all(c("Motor: gross_claims", "Fire.v2: sim") %in% names(j)))
  expect_identical(attr(j, "files")[["Fire.v2: sim"]], "Fire.v2.csv")
  #a file with several lines keeps their names, after its own
  j <- pfo_join_files(list(x[1:2], x["marine"]), c("a.csv", "b.csv"))
  expect_identical(attr(j, "lines"), c("a: motor", "a: fire", "b"))
  #files of one name are told apart
  expect_identical(attr(pfo_join_files(list(x["fire"], x["motor"]), c("a.csv", "a.xlsx")), "lines"), c("a", "a 1"))
  expect_error(pfo_join_files(list(x, x[1:1100, ]), c("a.csv", "b.csv")), "a.csv has 1,200, b.csv has 1,100")
})

test_that("the tool keeps the uploaded years in their order, and says when a copula replaces their dependence", {
  skip_server_on_cran()
  x <- own_order_losses()
  path <- own_order_file(x, "scenarios.csv")
  settings <- tempfile()
  testServer(portfolio_tool_Server, {
    do.call(session$setInputs, own_order_page)
    session$setInputs(upload_file = list(datapath = path, name = "scenarios.csv"))
    session$setInputs(upload_columns = names(x), run = 1)
    expect_match(output$lines_table$html, "motor and fire have a correlation of 0.6")
    expect_match(output$dependence_stats$html, "A copula replaces that dependence")
    expect_no_match(output$lines_table$html, "same seed")
    before <- sign_off$now()
    session$setInputs(upload_order = "file", corr_all = NA)
    expect_true(stale())
    expect_match(output$dependence_stats$html, "motor and fire")
    expect_no_match(output$lines_table$html, "replaces")
    session$setInputs(run = 2)
    expect_false(stale())
    p <- current()$portfolio
    expect_equal(p$losses$fire, x$fire)
    expect_match(output$capital_stats$html, "In the order uploaded")
    #compared with the copulas of the same rank correlations
    session$setInputs(compare_copulas = 1)
    s <- copulas_compared()$summary
    expect_identical(s$copula, c("as given", "gaussian", "t"))
    expect_equal(s$tvar[1], p$summary$tvar[4])
    expect_match(output$copula_table$html, "None, the years as uploaded")
    html <- paste(readLines(output$download_report, warn = FALSE), collapse = "\n")
    expect_match(html, "in the order they were uploaded in", fixed = TRUE)
    expect_match(html, "Correlations of the lines", fixed = TRUE)
    file.copy(output$save_settings, settings)
    #without a dependence there is nothing to say
    session$setInputs(upload_columns = c("motor", "marine"), upload_order = "copula", corr_all = 0.2)
    expect_null(file_dependence())
  })
  testServer(portfolio_tool_Server, {
    chosen <- character()
    session$sendInputMessage <- function(inputId, message) if (inputId == "upload_order") chosen <<- c(chosen, message$value)
    do.call(session$setInputs, own_order_page)
    session$setInputs(load_settings = list(datapath = settings, name = "s.txt"))
    #a file from before there was a choice has the copula
    old <- tempfile()
    writeLines(grep("^upload_order", readLines(settings), value = TRUE, invert = TRUE), old)
    session$setInputs(load_settings = list(datapath = old, name = "old.txt"))
    expect_identical(chosen, c("file", "copula"))
  })
})

test_that("a work approved before the order of the years could be chosen is still the work approved", {
  skip_server_on_cran()
  testServer(portfolio_tool_Server, {
    do.call(session$setInputs, own_order_page)
    values <- sign_off$now()$settings
    about <- environment(sign_off$setup)$about
    print_of <- function(v) netsimr_settings_fingerprint(about$compared(v))
    expect_identical(print_of(values), print_of(values[names(values) != "upload_order"]))
    expect_false(identical(print_of(utils::modifyList(values, list(upload_order = "file"))), print_of(values)))
  })
})

test_that("several uploaded files are a line each, with their own fingerprints", {
  skip_server_on_cran()
  x <- own_order_losses(1500)
  paths <- vapply(names(x), function(line) own_order_file(data.frame(sim = 1:1500, total_claims = 0, net_claims = x[[line]]), paste0(line, ".csv")), "")
  short <- own_order_file(data.frame(net_claims = 1:1200), "short.csv")
  testServer(portfolio_tool_Server, {
    do.call(session$setInputs, own_order_page)
    session$setInputs(upload_file = list(name = basename(paths), datapath = unname(paths)))
    expect_identical(attr(upload_data(), "lines"), names(x))
    session$setInputs(upload_columns = names(x), upload_order = "file", run = 1)
    expect_equal(current()$portfolio$losses$marine, x$marine)
    data <- sign_off$now()$data
    expect_identical(unname(data$files), c("motor.csv", "fire.csv", "marine.csv"))
    expect_length(unique(data$fingerprints), 3)
    rows <- pfo_line_rows(current()$spec, names(x))
    expect_identical(rows$Source, basename(unname(paths)))
    expect_match(output$lines_stats$html, "motor.csv, fire.csv, marine.csv")
    session$setInputs(upload_order = "copula")
    expect_match(output$lines_table$html, "it comes from the same seed")
    session$setInputs(upload_file = list(name = c("motor.csv", "short.csv"), datapath = c(paths[[1]], short)))
    expect_error(upload_data(), "short.csv has 1,200")
    session$setInputs(upload_file = list(name = c("motor.csv", "absent.csv"), datapath = c(paths[[1]], tempfile())))
    expect_error(upload_data(), "absent.csv: The file could not be read")
  })
})

test_that("the catastrophe line has a seed of its own, and its years are mixed where they come by size", {
  skip_server_on_cran()
  x <- own_order_losses(1500)
  path <- own_order_file(x, "s.csv")
  table <- own_order_file(data.frame(year = 1:3000, loss = 1:3000), "ylt.csv")
  testServer(portfolio_tool_Server, {
    do.call(session$setInputs, utils::modifyList(own_order_page, list(cat_source = "example", cat_type = "elt", cat_name = "Storm", cat_seed = 5, upload_order = "file")))
    session$setInputs(upload_file = list(datapath = path, name = "s.csv"))
    session$setInputs(upload_columns = names(x), run = 1)
    storm <- current()$portfolio$losses$Storm
    html <- paste(readLines(output$download_report, warn = FALSE), collapse = "\n")
    expect_match(html, "Seed of the catastrophe events", fixed = TRUE)
    session$setInputs(seed = 9, run = 2)
    expect_identical(current()$portfolio$losses$Storm, storm)
    #a table of more years than the file is not in order of size beside it
    session$setInputs(cat_source = "upload", cat_type = "ylt", cat_header = TRUE, cat_sep = ",", cat_dec = ".", cat_model_years = NA,
                      cat_file = list(datapath = table, name = "ylt.csv"))
    session$setInputs(cat_loss_col = "loss", cat_year_col = "year", cat_event_col = "none")
    years <- cat_losses()$losses
    expect_false(is.unsorted(sort(years)) || !is.unsorted(years))
    expect_equal(mean(years), 1500.5)
    expect_null(cat_losses()$seed)
  })
})
