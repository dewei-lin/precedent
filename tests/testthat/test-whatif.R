# What went into a What-if contrast, and the advice that rests on it (advisor draft 3.4,
# R/whatif.R, R/display.R). The trials are invented, except those of the example dossier.
example_dossier <- function() readRDS(file.path(testthat::test_path(), "..", "..", "examples", "example_dossier.rds"))
trials <- function(n_sites, y = 0, cats = "", sponsor = "other") data.frame(
  nct = sprintf("NCT%08d", seq_along(n_sites)), y = y, weight = 1, n_sites = n_sites, elig_cats = cats, regions = "NA_", masked = FALSE, comparator = "none",
  subreason = ifelse(y > 0, "no_detail", NA_character_), sponsor_type = sponsor, outcome = ifelse(y > 0, "Failed to recruit", "Completed"), stringsAsFactors = FALSE)

test_that("a contrast on the number of sites names its cut-off and holds the trials on each side", {
  prec <- trials(c(1, 2, 9, 10, 29, 30, 179, NA), y = c(1, 1, 0, 0, 0, 0, 0, 0))
  at <- function(n) whatif_contrasts(prec, list(sites = n))
  expect_equal(vapply(c(1, 2, 9, 10, 29), function(n) at(n)$change, ""), paste0("More sites (", c(2, 10, 10, 30, 30), " or more)"))
  expect_null(at(30))   # no larger group to compare with
  k <- at(6)
  expect_equal(c(k$plan_has, k$planned_is, k$changed_is), c("6 sites", "with 2 to 9 sites", "with 10 or more sites"))
  expect_equal(c(k$planned_ncts, k$changed_ncts), c("NCT00000002;NCT00000003", "NCT00000004;NCT00000005;NCT00000006;NCT00000007"))
  expect_equal(c(k$planned_detail, k$changed_detail), c("2 to 9 sites, median 5.5", "10 to 179 sites, median 29.5"))
  expect_equal(k$neither_n, 2)   # one site, and no count on record
  expect_equal(at(1)$plan_has, "1 site")
})

test_that("a trial that changes side changes the contrast's key, and sponsors are counted on each side", {
  k <- function(p) whatif_contrasts(p, list(sites = 6)); n <- c("planned_n", "planned_S", "changed_n", "changed_S")
  a <- trials(c(3, 5, 12, 40), y = c(1, 0, 0, 0), sponsor = c("other", "nih_network", "industry", "industry")); b <- a; b$n_sites <- c(3, 12, 5, 40)
  expect_equal(k(a)[, n], k(b)[, n]); expect_false(identical(contrast_key(k(a)), contrast_key(k(b))))
  expect_identical(contrast_key(k(a)), contrast_key(k(a[4:1, ])))   # the order of the trials does not matter
  expect_equal(c(k(a)$planned_industry, k(a)$changed_industry), c(0, 2))
  expect_equal(sponsor_line(k(a)), "industry sponsor in 0 of 2 as planned, in 2 of 2 with the change.")
  a$sponsor_type <- NULL; expect_null(sponsor_line(k(a)))   # no sponsor on record: nothing is said
})

test_that("the passage behind a restriction is found by trial and category, in plain signs", {
  rd <- data.frame(nct = c("NCT1", "NCT1", "NCT2"), attr = c("elig", "ind", "elig"), stringsAsFactors = FALSE,
                   elig_quotes = c("organ_function\tCreatinine clearance \\>= 45 mL/min\ninfection\tKnown HIV", NA, NA))
  expect_equal(restriction_passages(rd, "organ_function", c("NCT1", "NCT2")), c(NCT1 = "Creatinine clearance >= 45 mL/min", NCT2 = NA))
  expect_equal(unname(restriction_passages(rd, "infection", "NCT1")), "Known HIV")
  expect_equal(unname(restriction_passages(rd, "age", "NCT2", list(NCT2 = "Sex: ALL; Ages: 18 Years to 75 Years; Phase 2"))), "Ages: 18 Years to 75 Years")
  expect_true(is.na(restriction_passages(rd[, c("nct", "attr")], "infection", "NCT1")))   # a dossier from before the passages were kept
})

test_that("the advisor reads the cut-off, the values and the passages, and the page lists every trial with its value", {
  prec <- trials(c(4, 6, 12, 40), y = c(0, 1, 0, 0), cats = c("organ_function", "organ_function;infection", "", ""))
  ctr <- whatif_contrasts(prec, list(sites = 6, elig_cats = "organ_function", elig_text = c(organ_function = "Excluded if creatinine clearance is below 60 mL/min")))
  ps <- list(C_organ_function = c(NCT00000001 = "Creatinine clearance >= 45 mL/min", NCT00000002 = NA))
  txt <- function(id) paste(contrast_text(ctr[ctr$id == id, ], list(passages = ps), prec), collapse = "\n")
  expect_match(txt("C_sites"), "The plan: 6 sites\n- As planned = trials with 2 to 9 sites: 2 close precedents, 4 to 6 sites, median 5; failure share 0.50")
  expect_match(txt("C_sites"), "Industry sponsor: 0 of the precedents as planned, 0 of those changed")
  expect_match(txt("C_organ_function"), "The plan: Excluded if creatinine clearance is below 60 mL/min\n", fixed = TRUE)
  expect_match(txt("C_organ_function"), "NCT00000001, Completed: \"Creatinine clearance >= 45 mL/min\"", fixed = TRUE)
  expect_false(grepl("NCT00000002", txt("C_organ_function")))   # no passage kept for this one
  d <- contrast_trials(ctr[ctr$id == "C_sites", ], prec)
  expect_equal(d$value, c("6 sites", "4 sites", "12 sites", "40 sites")); expect_equal(d$failed, c(TRUE, FALSE, FALSE, FALSE))   # failures first on each side
  expect_equal(contrast_trials(ctr[ctr$id == "C_organ_function", ], prec, ps$C_organ_function)$value,
               c("on record", "Creatinine clearance >= 45 mL/min", "none on record", "none on record"))
  html <- as.character(contrast_table(ctr, prec, ps))
  for (x in c("More sites (10 or more)", "Your plan: 6 sites", "50% (1 of 2 trials)", "trials with 2 to 9 sites", "trials with 10 or more sites", "Creatinine clearance &gt;= 45 mL/min",
              "Not adjusted for: industry sponsor in 0 of 2 as planned, in 0 of 2 with the change.", paste0(NCT_URL, "NCT00000003"))) expect_true(grepl(x, html, fixed = TRUE), info = x)
})

test_that("every number and passage in a suggestion needs a source the advisor was given", {
  prec <- trials(c(4, 6, 12, 40), y = c(0, 1, 0, 0), cats = c("organ_function", "organ_function", "", "")); src <- "Phase II trial, 43 patients in 24 months at 6 sites."
  ctr <- whatif_contrasts(prec, list(sites = 6, elig_cats = "organ_function", elig_text = c(organ_function = "Excluded if creatinine clearance is low"))); ctr$tier <- "indicative"   # four trials are too few; the tier is not what is tested
  ev <- list(texts = list(NCT00000001 = "Creatinine clearance \\>= 45 mL/min", NCT00000003 = "No limit."))
  flags <- function(...) {
    s <- list(field = "sites", change = "Plan for 10 or more sites instead of 6.", steps = list("Count eligible patients at every site before the protocol is final."), plan_quote = "",
              contrast_id = "C_sites", precedent_ncts = list(), precedent_quotes = list(), guidance_id = "G_accrual_sites", strength = "contrast_suggestive_only",
              rationale = "Precedents with 10 or more sites failed to recruit less often.", scientific_cost = "More sites cost more.")
    a <- list(...); s[names(a)] <- a
    check_advisor(list(summary = "", suggestions = list(s)), src, prec, ctr, c("sites", "organ_function"), ev)$suggestions$flags
  }
  expect_equal(flags(), "")
  late <- list("Open further sites if accrual is below 50% of the projected rate.")
  expect_equal(flags(steps = late), ""); expect_match(flags(steps = late, guidance_id = "none"), "number without a source: 50")
  expect_match(flags(change = "Plan for 13 sites instead of 6."), "number without a source: 13; the change does not name the cut-off")
  expect_match(flags(steps = list()), "no steps")
  expect_equal(flags(plan_quote = "43 patients in 24 months"), ""); expect_match(flags(plan_quote = "43 patients at 20 sites"), "plan quote not found")
  expect_match(flags(rationale = "Industry ran nearly all larger trials."), "count in words \\(nearly all larger trials\\)")
  expect_match(flags(rationale = "More sites will improve recruitment."), "effect wording")
  expect_equal(flags(rationale = "The stop reasons do not point to a specific cause."), "")   # a cause that is denied is no claim of an effect
  organ <- function(...) flags(field = "organ_function", contrast_id = "C_organ_function", guidance_id = "none", change = "Lower the creatinine clearance limit.",
                               steps = list("Write 45 mL/min into the protocol."), rationale = "Precedents with none on record failed to recruit less often.", ...)
  quote <- function(nct) list(list(nct = nct, quote = "Creatinine clearance >= 45 mL/min"))
  expect_equal(organ(precedent_quotes = quote("NCT00000001")), "")
  expect_equal(organ(precedent_quotes = quote("NCT00000001"), plan_quote = "Excluded if creatinine clearance is low"), "")   # the profile's words, as the contrast shows them
  expect_match(organ(), "number without a source: 45")
  expect_match(organ(precedent_quotes = quote("NCT00000003")), "passage not found in the record of NCT00000003; number without a source: 45")
})

test_that("the example's advice names the cut-off, has steps with sources and does not repeat its instructions", {
  ex <- example_dossier(); st <- refresh_dossier(ex$state); tb <- ex$adv$table; ok <- advisable_contrasts(dossier_contrasts(st))
  expect_equal(st$meta$prompts[["advisor"]], SKILLS[["precedent-advisor"]]$version)
  expect_true(all(ex$adv$check$suggestions$ok)); expect_equal(c(ex$adv$check$summary_flags, ex$adv$check$context_flags), c("", ""))
  expect_true(all(lengths(strsplit(tb$steps, "\n", fixed = TRUE)) %in% 2:4))
  expect_match(tb$change[tb$field == "sites"], "\\b10 or more sites\\b")
  again <- run_dossier_advisor(st, prev = ex$adv)   # the contrasts are unchanged: checked with the code of today, no call
  expect_equal(again$status, "kept"); expect_equal(again$check, ex$adv$check)
  ev <- advisor_evidence(st, ok); expect_setequal(names(ev$passages), ok$id)
  for (id in c("C_organ_function", "C_infection")) { p <- ev$passages[[id]]   # one passage for every trial on the planned side, each in that trial's record
    expect_setequal(names(p), strsplit(ok$planned_ncts[ok$id == id], ";")[[1]])
    expect_true(all(mapply(function(n, q) quote_in_source(q, plain_registry_text(st$texts[[n]])), names(p), p)), info = id) }
  html <- dossier_report_html(st, ex$adv)
  for (x in c("More sites (10 or more)", "Your plan: 6 sites", "12% (1 of 8 trials)", "trials with 2 to 9 sites", "2 to 8 sites, median 5.5", "What to do", "What it rests on (numbers from code)",
              "Industry sponsor in 1 of 8 as planned, in 9 of 11 with the change.", "passed: every number and passage has a source")) expect_true(grepl(x, html, fixed = TRUE), info = x)
  # the sample sentences in the instructions come from another kind of plan
  for (x in c("instead of 6", "60 mL/min", "creatinine", "HIV")) expect_false(grepl(x, ADVISOR_SYSTEM_V34, fixed = TRUE), info = x)
})

test_that("advice from before draft 3.4 still shows, without steps", {
  ex <- example_dossier(); st <- refresh_dossier(ex$state); ok <- advisable_contrasts(dossier_contrasts(st))
  old <- ex$adv$out; old$suggestions <- lapply(old$suggestions, function(s) { s$steps <- NULL; s$precedent_quotes <- NULL; s })
  a <- run_dossier_advisor(st, prev = list(out = old, key = contrast_key(ok)))
  html <- paste(vapply(suggestion_cards(a$table), as.character, ""), collapse = "")
  expect_false(grepl("What to do", html, fixed = TRUE)); expect_true(grepl("What it rests on", html, fixed = TRUE))
  expect_false(any(grepl("no steps", a$check$suggestions$flags)))
})
