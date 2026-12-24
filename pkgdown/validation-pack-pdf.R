# Writes the PDF of the validation evidence pack from its article, with the comparisons run again:
#   Rscript pkgdown/validation-pack-pdf.R docs
# The website's workflow runs it at each build. The version is in the file's name, and the
# deployment keeps the files of earlier builds, so each release's pack stays on the website.
# It needs NetSimR installed, with the packages of the validation article (Config/Needs/website).
source("pkgdown/print-pdf.R")
folder <- normalizePath(commandArgs(TRUE)[1], "/", mustWork = TRUE)
version <- as.character(utils::packageVersion("NetSimR"))
site <- "https://netsimr.netsimanalytics.com/"
knitted <- tempfile(fileext = ".md")
knitr::opts_knit$set(root.dir = normalizePath("vignettes/articles"))
knitr::knit("vignettes/articles/validation-pack.Rmd", knitted, quiet = TRUE)
body <- article_body(readLines(knitted, encoding = "UTF-8"))
# the links between the website's pages become full addresses
body <- gsub("](../", paste0("](", site), body, fixed = TRUE)
body <- gsub("\\]\\(([a-z0-9-]+\\.html)", paste0("](", site, "articles/\\1"), body)
print_article(body, file.path(folder, paste0("netsimr-validation-pack-", version, ".pdf")),
              paste("NetSimR", version, "validation evidence pack"), "For the model inventory and the validation file")
