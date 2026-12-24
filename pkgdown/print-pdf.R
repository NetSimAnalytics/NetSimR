# Prints an article as a PDF with the website's logo and colours; used by fact-sheet-pdf.R and
# validation-pack-pdf.R. It needs rmarkdown (with pandoc) and chromote (with Chrome).
#   markdown   the article's lines, after its header and with its code already run
#   pdf        the file to write
#   small      TRUE for the fact sheet's smaller print, which keeps it to two pages
print_article <- function(markdown, pdf, title, subtitle, small = FALSE) {
  source <- tempfile(fileext = ".md")
  writeLines(markdown, source, useBytes = TRUE)
  html <- tempfile(fileext = ".html")
  rmarkdown::pandoc_convert(source, to = "html5", from = "markdown", output = html)
  logo <- paste0("data:image/png;base64,", jsonlite::base64_enc(readBin("man/figures/logo.png", "raw", file.size("man/figures/logo.png"))))
  css <- "
@page { size: A4; margin: 12mm 14mm; }
body { font: 9pt/1.36 'Segoe UI', Arial, sans-serif; color: #1b2430; margin: 0; }
header { display: flex; align-items: center; gap: 12px; border-bottom: 2px solid #305595; padding-bottom: 6px; margin-bottom: 8px; }
header img { height: 50px; } h1 { font-size: 17pt; margin: 0; color: #1d3a6b; } header p { margin: 1px 0 0; color: #51607a; }
h2 { font-size: 11pt; color: #305595; margin: 9px 0 3px; break-after: avoid; }
p { margin: 3px 0; } ul { margin: 2px 0; padding-left: 15px; } li { margin: 1.5px 0; break-inside: avoid; }
table { border-collapse: collapse; width: 100%; margin: 4px 0; } th, td { text-align: left; padding: 3px 7px; border: 1px solid #c9d3e3; vertical-align: top; }
th { background: #e9eef7; } colgroup { display: none; } a { color: #305595; text-decoration: none; } code { font: 8.3pt Consolas, monospace; }
.web-only { display: none; } .checked { margin-top: 8px; padding-top: 5px; border-top: 1px solid #c9d3e3; color: #51607a; font-size: 8.3pt; }"
  if (!small) css <- paste0(css, "
@page { margin: 15mm 15mm 16mm; }
body { font-size: 9.5pt; line-height: 1.42; }
h2 { font-size: 13pt; margin: 16px 0 5px; } h3 { font-size: 10.5pt; color: #1d3a6b; margin: 11px 0 3px; break-after: avoid; }
p { margin: 5px 0; } table { margin: 7px 0; } tr { break-inside: avoid; } h2 + p, h3 + p { break-after: avoid; } thead { display: table-header-group; }
pre { font: 7.6pt/1.35 Consolas, monospace; background: #f4f6fa; padding: 6px 8px; break-inside: avoid; white-space: pre-wrap; } pre code { font: inherit; }")
  page <- tempfile(fileext = ".html")
  writeLines(c(sprintf("<!doctype html><html lang='en'><head><meta charset='utf-8'><title>%s</title>", title),
               "<style>", css, "</style></head><body><header>", sprintf("<img src='%s' alt=''>", gsub("\n", "", logo)),
               sprintf("<div><h1>%s</h1><p>%s</p></div></header>", title, subtitle),
               readLines(html, encoding = "UTF-8"), "</body></html>"), page, useBytes = TRUE)
  b <- chromote::ChromoteSession$new()
  on.exit(b$close())
  b$Page$navigate(paste0("file:///", sub("^/", "", normalizePath(page, "/"))))
  Sys.sleep(1)
  numbers <- "<div style='width:100%;font-size:7pt;color:#51607a;text-align:center'><span class='pageNumber'></span> / <span class='totalPages'></span></div>"
  data <- b$Page$printToPDF(printBackground = TRUE, preferCSSPageSize = TRUE, generateTaggedPDF = TRUE,
                            displayHeaderFooter = !small, headerTemplate = "<span></span>", footerTemplate = numbers)$data
  writeBin(jsonlite::base64_dec(data), pdf)
  cat("Wrote", pdf, "\n")
  invisible(pdf)
}

# the lines of an article after its YAML header
article_body <- function(lines) lines[-seq_len(which(lines == "---")[2])]
