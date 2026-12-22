# Sources the app's code for scripts and tests. Run from the project folder.
suppressPackageStartupMessages({
  library(httr2); library(jsonlite); library(DBI); library(duckdb); library(digest)
})
for (f in sort(list.files("R", pattern = "[.]R$", full.names = TRUE))) source(f, encoding = "UTF-8")
