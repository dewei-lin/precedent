# Sources the app's code for scripts and tests. Run from the project folder.
suppressPackageStartupMessages({
  library(httr2); library(jsonlite); library(digest)
})
for (f in sort(list.files("R", pattern = "[.]R$", full.names = TRUE))) source(f, encoding = "UTF-8")
# Scripts of the model tests, kept outside the repository, read a registry stored as a file.
if (file.exists("scripts/registry_file.R")) source("scripts/registry_file.R", encoding = "UTF-8")
