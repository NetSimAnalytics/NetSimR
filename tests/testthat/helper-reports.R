#the reports' HTML in the tests

#the HTML of a report without its scripts: the chart script's code and the charts' data hold
#words of their own (isNaN, the names of the series)
report_words <- function(html) gsub("(?s)<script[^>]*>.*?</script>", "", html, perl = TRUE)

#the HTML of the simulator's report of a run, written to a temporary file, without its scripts
simulation_report_words <- function(settings, results = do.call(simulate_function, settings)) {
  file <- tempfile(fileext = ".html")
  on.exit(unlink(file), add = TRUE)
  write_simulation_report(file, settings, results)
  report_words(paste(readLines(file, warn = FALSE, encoding = "UTF-8"), collapse = "\n"))
}
