# Writes the PDF of the IT and security fact sheet from its article, so that the two never
# differ. Run it from the package's folder after changing vignettes/articles/it-security.Rmd,
# and commit the PDF, which the website serves from its root:
#   Rscript pkgdown/fact-sheet-pdf.R
# It needs rmarkdown (with pandoc) and chromote (with Chrome).
article <- "vignettes/articles/it-security.Rmd"
pdf <- "pkgdown/assets/netsimr-it-security-fact-sheet.pdf"
lines <- readLines(article, encoding = "UTF-8")
body <- lines[-seq_len(which(lines == "---")[2])]
markdown <- tempfile(fileext = ".md")
writeLines(body, markdown, useBytes = TRUE)
html <- tempfile(fileext = ".html")
rmarkdown::pandoc_convert(markdown, to = "html5", from = "markdown", output = html)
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
page <- tempfile(fileext = ".html")
writeLines(c("<!doctype html><html lang='en'><head><meta charset='utf-8'><title>NetSimR: IT and security fact sheet</title>",
             "<style>", css, "</style></head><body><header>", sprintf("<img src='%s' alt=''>", gsub("\n", "", logo)),
             "<div><h1>NetSimR: IT and security fact sheet</h1><p>For the IT, security and legal teams of insurers</p></div></header>",
             readLines(html, encoding = "UTF-8"), "</body></html>"), page, useBytes = TRUE)
b <- chromote::ChromoteSession$new()
b$Page$navigate(paste0("file:///", normalizePath(page, "/")))
Sys.sleep(1)
data <- b$Page$printToPDF(printBackground = TRUE, preferCSSPageSize = TRUE, generateTaggedPDF = TRUE)$data
writeBin(jsonlite::base64_dec(data), pdf)
invisible(b$close())
cat("Wrote", pdf, "\n")
