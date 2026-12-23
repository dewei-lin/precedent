# Opens Precedent from a terminal. From this folder:  Rscript start.R
# Asks for the Anthropic API key when none is set. The key is used until the app closes and is not saved.

if (!file.exists("app.R")) stop("Go to the folder that holds app.R first (cd precedent), then run Rscript start.R.", call. = FALSE)

# Inside a conda environment, use its packages only and not the library of another R on the computer.
conda <- Sys.getenv("CONDA_PREFIX")
if (nzchar(conda) && startsWith(tolower(normalizePath(R.home(), "/")), tolower(normalizePath(conda, "/")))) .libPaths(character())

if (!requireNamespace("shiny", quietly = TRUE))
  stop("The R packages are missing. Run conda activate precedent first or, with your own R, Rscript scripts/install_packages.R.", call. = FALSE)

if (!nzchar(Sys.getenv("ANTHROPIC_API_KEY"))) {
  cat("Paste your Anthropic API key and press Enter, or press Enter alone to see the example only:\n")
  flush(stdout())
  key <- trimws(readLines(file("stdin"), n = 1))
  if (length(key) && nzchar(key)) Sys.setenv(ANTHROPIC_API_KEY = key)
}

# Conda's R on Mac and Linux does not know the computer's browser, so the program that opens a page is named here.
opener <- switch(Sys.info()[["sysname"]], Darwin = "/usr/bin/open", Linux = "xdg-open", getOption("browser"))
shiny::runApp(launch.browser = function(url) {
  message("Precedent is open at ", url, "\nIf no page appears, copy the address into your browser. Press Ctrl+C here to close the app.")
  try(utils::browseURL(url, browser = opener), silent = TRUE)
})
