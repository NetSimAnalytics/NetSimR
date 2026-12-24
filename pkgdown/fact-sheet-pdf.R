# Writes the PDF of the IT and security fact sheet from its article, so that the two never
# differ. Run it from the package's folder after changing vignettes/articles/it-security.Rmd,
# and commit the PDF, which the website serves from its root:
#   Rscript pkgdown/fact-sheet-pdf.R
source("pkgdown/print-pdf.R")
print_article(article_body(readLines("vignettes/articles/it-security.Rmd", encoding = "UTF-8")),
              "pkgdown/assets/netsimr-it-security-fact-sheet.pdf",
              "NetSimR: IT and security fact sheet", "For the IT, security and legal teams of insurers", small = TRUE)
