# Plan text from uploaded documents, and the outcome groups of the dossier (2026-12-20).

fixture <- function(f) testthat::test_path("fixtures", f)

test_that("a Word synopsis keeps its paragraphs, joins table cells and drops deleted text", {
  r <- plan_text_from_file(fixture("plan_synopsis.docx"))
  expect_equal(r$type, "docx")
  expect_match(r$text, "advanced non-small cell lung cancer.", fixed = TRUE)
  expect_false(grepl("mesothelioma", r$text))
  expect_match(r$text, "Line of therapy | After progression on immunotherapy", fixed = TRUE)
  expect_match(r$text, "Planned enrollment | 40 patients at 6 sites", fixed = TRUE)
  expect_true(quote_in_source("15% against 35%, one-sided alpha 0.05", r$text))
})

test_that("a PDF with a text layer is read page by page", {
  f <- tempfile(fileext = ".pdf")
  grDevices::pdf(f, width = 8, height = 6)
  plot.new(); text(0.5, 0.8, "A phase II trial of drug X in advanced non-small cell lung cancer after immunotherapy.")
  text(0.5, 0.6, "Primary endpoint objective response rate; planned enrollment 40 patients at 6 sites in two countries.")
  plot.new(); text(0.5, 0.5, "Exclusion: untreated brain metastases, autoimmune disease needing systemic treatment.")
  grDevices::dev.off()
  r <- plan_text_from_file(f, "synopsis.pdf")
  expect_equal(r$pages, 2)
  expect_match(r$text, "untreated brain metastases", fixed = TRUE)
  expect_gt(r$words, 30)
})

test_that("text files are read whatever their encoding, and other formats are refused with advice", {
  f <- tempfile(fileext = ".txt")
  writeBin(c(as.raw(c(0xef, 0xbb, 0xbf)), charToRaw(paste(rep("Phase II trial in gastric cancer \u2265 18 years.", 5), collapse = "\n"))), f)
  r <- plan_text_from_file(f, "plan.txt")
  expect_false(startsWith(r$text, "\ufeff"))
  expect_match(r$text, "\u2265 18 years", fixed = TRUE)
  g <- tempfile(fileext = ".md"); writeBin(iconv(paste(rep("Caf\u00e9 au lait spots excluded in this phase II plan.", 4), collapse = " "), "UTF-8", "latin1", toRaw = TRUE)[[1]], g)
  expect_match(plan_text_from_file(g, "plan.md")$text, "Caf\u00e9", fixed = TRUE)
  expect_error(plan_text_from_file(f, "plan.doc"), "PDF or Word")
  expect_error(plan_text_from_file(f, "plan.xlsx"), "Upload a PDF")
  h <- tempfile(fileext = ".txt"); writeLines("Too short.", h)
  expect_error(plan_text_from_file(h, "plan.txt"), "almost no text")
})

test_that("outcome groups separate stops after the window and open trials from completions", {
  t <- data.frame(nct = sprintf("NCT%08d", 1:7),
                  outcome = c("Completed", "Failed to recruit", "Stopped, not for recruitment", "Open at end of window", "Open at end of window",
                              "Open at end of window", "Stopped, no usable reason"),
                  status = c("COMPLETED", "TERMINATED", "TERMINATED", "TERMINATED", "ACTIVE_NOT_RECRUITING", "WITHDRAWN", "TERMINATED"),
                  category = c(NA, "recruitment", "safety", NA, NA, NA, "no_usable_reason"),
                  subreason = c(NA, "eligible_pool", NA, NA, NA, NA, NA),
                  stop_category = c(NA, "recruitment", "safety", "recruitment", NA, "business_strategic", "no_usable_reason"),
                  stop_subreason = c(NA, "eligible_pool", NA, "no_detail", NA, NA, NA),
                  why_stopped = c(NA, "Too few eligible", "Toxicity", "Slow accrual", NA, "Funding", NA),
                  weight = 1, stringsAsFactors = FALSE)
  g <- outcome_group_of(t)
  expect_equal(g$family, c("done", "fail", "other", "late", "open", "late", "missing"))
  expect_equal(reason_label(t, g), c("Not applicable", "Too few eligible patients", "Safety", "Recruitment: no detail given",
                                     "Not applicable", "Strategy or business", "No usable reason"))
  b <- outcome_breakdown(t[g$family != "missing", ])
  expect_equal(b$outcome, c("Failed to recruit: too few eligible patients", "Completed", "Stopped for safety",
                            "Stopped after the window, for recruitment", "Stopped after the window, for another reason", "Still open after the window"))
  expect_equal(sum(b$trials), 6)
  expect_equal(purpose_label(c("SUPPORTIVE_CARE", NA, "")), c("Supportive care", "not available", "not available"))
})
