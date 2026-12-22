# Run from the project folder: Rscript tests/testthat.R
source("scripts/load.R")
testthat::test_dir("tests/testthat", reporter = "summary")
