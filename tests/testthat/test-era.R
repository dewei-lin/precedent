# Precedent era (R/era.R): the start-year range of the precedents, set by the user.

test_that("the era is capped at the last start year whose four-year window has closed", {
  expect_equal(latest_start_year("2026-12-18"), 2022L)
  expect_equal(unname(resolve_start_years(c(2008, NA), "2026-12-18")), c(2008L, 2022L))
  expect_equal(unname(resolve_start_years(c(2010, 2030), "2026-12-18")), c(2010L, 2022L))
  expect_equal(unname(resolve_start_years(2015, "2026-12-18")), c(2015L, 2022L))
  expect_null(resolve_start_years(NULL, "2026-12-18"))
  expect_equal(start_years_label(resolve_start_years(c(2008, NA), "2026-12-18")), "2008 to 2022")
  d <- as.Date(c("2007-12-31", "2008-01-01", "2022-12-31", "2023-01-01", NA))
  expect_equal(in_start_years(d, c(from = 2008L, to = 2022L)), c(FALSE, TRUE, TRUE, FALSE, FALSE))
  expect_equal(in_start_years(d, NULL), rep(TRUE, 5))
})

test_that("start-year counts separate scorable, failed, open and read trials, and the chart has a hover text per bar", {
  tr <- data.frame(nct = paste0("N", 1:6), start_date = as.Date(c("2007-03-01", "2009-05-01", "2009-07-01", "2010-01-01", "2024-02-01", "2024-06-01")),
                   at_risk = c(TRUE, TRUE, TRUE, TRUE, FALSE, FALSE), window_closed = c(TRUE, TRUE, TRUE, TRUE, FALSE, FALSE),
                   excluded_stale = FALSE, y = c(0, 1, NA, 0, NA, NA), stringsAsFactors = FALSE)
  cnt <- start_year_counts(tr, read_ncts = c("N2", "N4"))
  expect_equal(cnt$year, 2007:2024)
  r <- cnt[cnt$year %in% c(2007, 2009, 2010, 2024), ]
  expect_equal(r$scorable, c(1, 2, 1, 0)); expect_equal(r$failed, c(0, 1, 0, 0)); expect_equal(r$missing, c(0, 1, 0, 0))
  expect_equal(r$open, c(0, 0, 0, 2)); expect_equal(r$read, c(0, 1, 1, 0))
  svg <- as.character(era_chart_svg(cnt, c(from = 2008L, to = 2022L), 2022L))
  expect_match(svg, "2007: 1 trial with a closed window, outside the era")
  expect_match(svg, "2009: 2 trials with a closed window; 1 failed to recruit \\(100% of 1 with a known outcome\\); 1 for the matcher to read")
  expect_match(svg, "2024: 2 trials still inside the four-year window")
  expect_equal(lengths(regmatches(svg, gregexpr("<title>", svg))), nrow(cnt) + 2)   # one per bar, one per year with trials read
  expect_match(svg, "2009: 1 trial for the matcher to read")
})

test_that("the ranking's tag cache returns the same scores on a second call", {
  cand <- data.frame(nct = c("A", "B"), title = c("Drug X in previously treated EGFR-mutant non-small cell lung cancer", "Exercise for fatigue"),
                     official_title = NA_character_, conditions = c("Non-small Cell Lung Cancer", "Fatigue"),
                     purpose = c("TREATMENT", "SUPPORTIVE_CARE"), stringsAsFactors = FALSE)
  pt <- list(tumour = c("non", "small", "cell", "lung"), family = character(), line = "pretreated", bio = "egfr", nontreatment = FALSE)
  idf <- c(non = 1, small = 1, cell = 1, lung = 2)
  s1 <- key_attribute_scores(pt, cand, idf); s2 <- key_attribute_scores(pt, cand, idf)
  expect_identical(s1, s2)
  expect_gt(s1$tumour[1], s1$tumour[2])
})
