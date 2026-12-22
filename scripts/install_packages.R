# Installs the R packages Precedent needs. The draft was built and tested with R 4.6.1
# and the versions listed; later versions are expected to work.
# Usage (from the project folder): Rscript scripts/install_packages.R
built_with <- c(shiny = "1.16.1", bslib = "0.12.0", DT = "0.34.0", htmltools = "0.5.9", httr2 = "1.3.0",
                jsonlite = "2.0.0", DBI = "1.3.0", duckdb = "2.0.1", digest = "0.6.39",
                xml2 = "1.6.0", pdftools = "3.9.1",   # text from uploaded Word and PDF files
                testthat = "3.3.2")
need <- names(built_with)[!vapply(names(built_with), requireNamespace, TRUE, quietly = TRUE)]
if (length(need)) install.packages(need, repos = "https://cloud.r-project.org")
for (p in names(built_with))
  message(sprintf("%-10s installed %-8s built with %s", p, as.character(utils::packageVersion(p)), built_with[[p]]))
