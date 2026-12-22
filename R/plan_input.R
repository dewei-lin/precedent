# Plan text from an uploaded document (2026-12-20). Accepted: PDF with a text layer,
# Word (.docx), plain text (.txt) and Markdown (.md). The text goes into the plan box for
# the user to check before anything is sent to a model. Scanned PDFs, legacy Word (.doc),
# RTF and OpenDocument files are refused with a message that says what to do instead.

PLAN_FILE_TYPES <- c(".pdf", ".docx", ".txt", ".md")
PLAN_FILE_WORDS <- "PDF, Word (.docx), text (.txt) or Markdown (.md)"
PLAN_LONG_WORDS <- 20000   # above this, the plan page suggests cutting the text to the plan's sections

# Squeezes runs of spaces, trims lines and keeps at most one blank line between paragraphs.
.tidy_plan_text <- function(lines) {
  lines <- trimws(gsub("[ \t\u00a0]+", " ", lines))
  txt <- paste(lines, collapse = "\n")
  txt <- gsub("\n{3,}", "\n\n", txt)
  trimws(txt)
}

.pdf_plan_text <- function(path) {
  pages <- tryCatch(pdftools::pdf_text(path), error = function(e)
    stop("The PDF could not be read. It may be damaged or protected by a password; save it again without protection, or paste the text.", call. = FALSE))
  pages <- vapply(pages, function(pg) .tidy_plan_text(strsplit(pg, "\n", fixed = TRUE)[[1]]), "")
  list(text = paste(pages[nzchar(pages)], collapse = "\n\n"), pages = length(pages))
}

# A .docx is a zip archive; the body is word/document.xml. Paragraphs become lines and each
# table row becomes one line with its cells joined by " | ", since protocol synopses are
# often two-column tables. Deleted text of tracked changes (w:delText) is left out.
.docx_plan_text <- function(path) {
  files <- tryCatch(utils::unzip(path, list = TRUE)$Name, error = function(e) character(0))
  if (!"word/document.xml" %in% files)
    stop("The file is not a Word .docx document. Save it as .docx or PDF, or paste the text.", call. = FALSE)
  dir <- tempfile("docx"); on.exit(unlink(dir, recursive = TRUE), add = TRUE)
  utils::unzip(path, files = "word/document.xml", exdir = dir)
  doc <- xml2::read_xml(file.path(dir, "word", "document.xml"))
  ns <- xml2::xml_ns(doc)
  para_text <- function(p) {
    bits <- xml2::xml_find_all(p, ".//w:t | .//w:tab | .//w:br | .//w:cr", ns)
    paste(ifelse(xml2::xml_name(bits) == "t", xml2::xml_text(bits), " "), collapse = "")
  }
  cell_text <- function(tc) paste(trimws(vapply(xml2::xml_find_all(tc, ".//w:p", ns), para_text, "")), collapse = " ")
  blocks <- xml2::xml_find_all(doc, "//w:body//w:p[not(ancestor::w:tbl)] | //w:body//w:tbl[not(ancestor::w:tbl)]", ns)
  lines <- vapply(blocks, function(b) {
    if (xml2::xml_name(b) == "tbl") {
      rows <- xml2::xml_find_all(b, "./w:tr", ns)
      paste(vapply(rows, function(r) {
        cells <- trimws(vapply(xml2::xml_find_all(r, "./w:tc", ns), cell_text, ""))
        paste(cells[nzchar(cells)], collapse = " | ")
      }, ""), collapse = "\n")
    } else para_text(b)
  }, "")
  list(text = .tidy_plan_text(unlist(strsplit(lines, "\n", fixed = TRUE))), pages = NA_integer_)
}

.plain_plan_text <- function(path) {
  raw <- readBin(path, "raw", file.info(path)$size)
  if (length(raw) >= 3 && all(raw[1:3] == as.raw(c(0xef, 0xbb, 0xbf)))) raw <- raw[-(1:3)]   # UTF-8 byte-order mark
  if (any(raw == as.raw(0))) stop("The file holds binary data, not text. Upload a PDF or Word (.docx) file, or paste the text.", call. = FALSE)
  txt <- rawToChar(raw)
  if (!validUTF8(txt)) txt <- iconv(txt, "windows-1252", "UTF-8", sub = " ")
  list(text = .tidy_plan_text(strsplit(gsub("\r\n?", "\n", txt), "\n", fixed = TRUE)[[1]]), pages = NA_integer_)
}

# `path`: where the file is stored; `name`: the name the user gave it (its extension decides
# the reader). Returns the text, the page count (PDF only), the word count and the type.
plan_text_from_file <- function(path, name = basename(path)) {
  ext <- tolower(paste0(".", tools::file_ext(name)))
  if (ext %in% c(".doc", ".rtf", ".odt", ".pages"))
    stop(sprintf("%s files cannot be read here. Save the document as PDF or Word (.docx) and upload it again, or paste the text.", toupper(sub(".", "", ext, fixed = TRUE))), call. = FALSE)
  if (!ext %in% PLAN_FILE_TYPES)
    stop(sprintf("Upload a %s file, or paste the text.", PLAN_FILE_WORDS), call. = FALSE)
  r <- switch(ext, ".pdf" = .pdf_plan_text(path), ".docx" = .docx_plan_text(path), .plain_plan_text(path))
  words <- plan_word_count(r$text)
  if (words < 20) stop(if (ext == ".pdf") "The PDF holds almost no text. A scanned PDF has no text layer: paste the text, or upload the Word version." else
                         "The file holds almost no text. Paste the synopsis instead.", call. = FALSE)
  list(text = r$text, pages = r$pages, words = words, type = sub(".", "", ext, fixed = TRUE), name = name)
}

plan_word_count <- function(x) if (is.null(x) || !nzchar(trimws(x))) 0L else length(strsplit(trimws(x), "\\s+")[[1]])

# Cost of reading a plan of `words` words: the profiler and the checker each read the whole text
# once. Fitted to the live readings of draft 3.4 on plans of 142 and 2,374 words (Haiku 5.5 with
# Sonnet 5.5, Opus 5.5 and Opus 5.6; 2026-12-22). Input: the instructions, about 5,500 and 8,300
# tokens, and 2.5 tokens a word for the profiler and 4 for the checker, which reads the profile too;
# most of it is written to the cache, at 1.25 times its price. Output: the profile grows with the
# plan and is taken to level off at 12,000 tokens; the checker writes about 900.
plan_read_cost <- function(words, agents = PRECEDENT$agents) {
  p <- PRICES[[agents$profiler$model]]; v <- PRICES[[agents$verifier$model]]
  written <- pmin(2050 + 2.4 * words, 12000)
  ((5500 + 2.5 * words) * 1.2 * p[1] + written * p[2] + (8300 + 4 * words) * 1.2 * v[1] + 900 * v[2]) / 1e6
}
