# The three ways to install the packages (the conda file, the install script, the README's line) must agree:
# a package added to one list only would break the start for the readers of the others.
root <- file.path(testthat::test_path(), "..", "..")
lines_of <- function(...) readLines(file.path(root, ...), encoding = "UTF-8", warn = FALSE)
script_packages <- names(eval(parse(file.path(root, "scripts", "install_packages.R"))[[1]][[3]]))

test_that("the conda file lists the packages of the install script, and R itself", {
  conda <- sub("^\\s*- r-([a-z0-9.]+).*$", "\\1", grep("^\\s*- r-", lines_of("environment.yml"), value = TRUE))
  expect_true("base" %in% conda)
  expect_setequal(setdiff(conda, "base"), tolower(script_packages))
})

test_that("the README installs what the app needs, and the app needs nothing that no list names", {
  readme <- eval(str2lang(sub("^install.packages\\((.*)\\)$", "\\1", grep("^install.packages\\(", lines_of("README.md"), value = TRUE))))
  expect_setequal(readme, setdiff(script_packages, c("htmltools", "testthat")))   # htmltools comes with shiny, testthat is for the tests
  code <- unlist(lapply(c("app.R", file.path("R", list.files(file.path(root, "R"), pattern = "[.]R$"))), lines_of))
  code <- sub("#.*$", "", code)
  used <- unique(c(sub("::$", "", unlist(regmatches(code, gregexpr("\\b[A-Za-z][A-Za-z0-9.]+::", code)))),
                   sub("^\\s*library\\(([A-Za-z0-9.]+)\\).*$", "\\1", grep("^\\s*library\\(", code, value = TRUE))))
  installed <- used[nzchar(vapply(used, function(p) system.file(package = p), ""))]
  with_r <- rownames(installed.packages(priority = "base"))
  expect_setequal(setdiff(installed, c(with_r, "rlang")), setdiff(script_packages, "testthat"))   # rlang comes with shiny
})

test_that("the start script asks for a key only when none is set, and never stores one", {
  s <- lines_of("start.R"); s <- s[!grepl("^#", s)]
  expect_true(any(grepl('if (!nzchar(Sys.getenv("ANTHROPIC_API_KEY")))', s, fixed = TRUE)))
  expect_false(any(grepl("writeLines|saveRDS|cat\\(key|message\\(key|file\\.append", s)))
})
