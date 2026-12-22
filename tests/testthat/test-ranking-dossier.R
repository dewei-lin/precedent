# Key-attribute ranking (R/ranking.R) and the dossier's consult step (R/dossier.R).

test_that("tokens expand abbreviations, unify spelling and drop setting words", {
  t <- rank_tokens("Metastatic NSCLC; non-small-cell lung tumours after first-line therapy")
  expect_true(all(c("non", "small", "cell", "lung") %in% t))
  expect_false(any(c("metastatic", "first", "line", "therapy", "tumor", "tumors") %in% t))
  expect_equal(rank_tokens("leukaemia"), "leukemia")
})

test_that("ranking scores order a close candidate first", {
  cand <- data.frame(nct = c("A", "B", "C"),
    title = c("Drug X in previously treated metastatic non-small cell lung cancer",
              "Adjuvant drug Y after resection of non-small cell lung cancer",
              "Exercise for fatigue in lung cancer survivors"),
    official_title = NA_character_, conditions = c("Non-small Cell Lung Cancer", "Non-small Cell Lung Cancer", "Lung Cancer; Fatigue"),
    purpose = c("TREATMENT", "TREATMENT", "SUPPORTIVE_CARE"), stringsAsFactors = FALSE)
  prof <- list(indication = list(value = "Metastatic non-small-cell lung cancer"),
               line_of_therapy = list(value = "After progression on platinum-based chemotherapy"),
               biomarker = list(value = "unselected"), intervention = list(value = "ZX-101"), mesh_term = "Carcinoma, Non-Small-Cell Lung")
  pt <- rank_plan_terms(prof)
  expect_equal(pt$family, "advanced"); expect_equal(pt$line, "pretreated"); expect_false(pt$nontreatment)
  idf <- c(non = 2, small = 2, cell = 1, lung = 2, carcinoma = 1)
  S <- key_attribute_scores(pt, cand, idf)
  expect_equal(S$family, c(1, 0, 0))          # advanced vs curative-intent vs supportive care
  expect_equal(S$line[1], 1)
  sc <- key_attribute_rank_score(S)
  expect_equal(order(-sc)[1], 1L)
})

test_that("phase distance covers phase II levels and keeps the phase III values", {
  expect_equal(phase_dist("PHASE3", "PHASE2|PHASE3"), 0.5)
  expect_equal(phase_dist("PHASE2", "PHASE2"), 0)
  expect_equal(phase_dist("PHASE1|PHASE2", "PHASE2_PHASE3"), 1)
})

test_that("summarised reads keep the code-computed eligibility distance", {
  rd <- data.frame(nct = "A", read = 1:2, attr = c("elig", "elig"), level = NA_character_, quote = "", quote_ok = NA,
                   d = c(0.2, 0.4), stringsAsFactors = FALSE)
  s <- summarise_reads(rd)
  expect_equal(s$d, 0.3); expect_equal(s$n_valid, 2)
})

test_that("profile questions: unquoted, inferred, missing and flagged entries, one per field", {
  src <- "Phase II study in adults with metastatic melanoma. Sponsor: Acme Oncology."
  e <- function(v, q = character(), s = "stated", note = "") list(value = v, status = s, quotes = as.list(q), note = note)
  p <- list(indication = e("Metastatic melanoma", "adults with metastatic melanoma"),
            line_of_therapy = e("NOT_STATED", s = "not_stated"), biomarker = e("BRAF V600E", "BRAF V600E mutation"),
            sponsor_class = e("INDUSTRY", "Acme Oncology", "inferred", "Company name."), eligibility = list(items = list()))
  for (f in setdiff(ENTRY_FIELDS_V3, names(p))) p[[f]] <- e("NOT_STATED", s = "not_stated")
  vlog <- data.frame(field = "sponsor_class", problem = "unsupported", corrected_value = "INDUSTRY", accepted = FALSE,
                     explanation = "Judged from the name.", stringsAsFactors = FALSE)
  q <- compile_questions(p, src, vlog)
  expect_setequal(q$field, c("biomarker", "line_of_therapy", "sponsor_class"))
  expect_match(q$question[q$field == "sponsor_class"], "Inferred.*checker flagged")
})

test_that("consult questions stop at the cap for the whole dossier", {
  rd <- do.call(rbind, lapply(sprintf("NCT%08d", 1:5), function(n) data.frame(nct = n, read = 1, attr = c("ind", "line", "bio"),
    level = "same", reason = "r", quote = "q", quote_ok = TRUE, d = 0, categories = NA_character_, settled = "judgment_call",
    question = "Q?", error = NA_character_, stringsAsFactors = FALSE)))
  st <- list(readings = rd, labels = NULL, answered = character(0),
             result = list(trials = data.frame(nct = sprintf("NCT%08d", 1:5), weight = 5:1 / 10, included = TRUE,
                                               d_ind = 0, d_line = 0, d_bio = 0, stringsAsFactors = FALSE)))
  q <- dossier_questions(st, n_show = 5, cap = 4)
  expect_equal(nrow(q), 4); expect_equal(q$nct[1], "NCT00000001")
  st$answered <- q$id
  expect_null(dossier_questions(st, n_show = 5, cap = 4))
})

test_that("the evidence tier counts close precedents once each and leaves out stops without a reason", {
  t <- data.frame(nct = sprintf("NCT%08d", 1:6), weight = c(0.05, 0.04, 0.03, 0.02, 0.01, 0.01), included = c(TRUE, TRUE, TRUE, TRUE, TRUE, FALSE),
                  read_ind = TRUE, read_line = c(TRUE, TRUE, TRUE, FALSE, TRUE, TRUE), d_ind = c(0, 0.5, 0, 0, 1, 0), d_line = c(0, 0, 0.5, 0, 0, 0),
                  y = c(1, 0, NA, 0, 0, 0), outcome = c("Failed to recruit", "Completed", "Stopped, no usable reason", "Completed", "Completed", "Completed"),
                  sites = 5, stringsAsFactors = FALSE)
  t$close <- t$read_ind & t$read_line & t$d_ind <= 0.5 & t$d_line <= 0.5
  cl <- close_precedents(t)
  expect_equal(cl$nct, sprintf("NCT%08d", 1:2))          # 3 has no usable reason, 4 not read on line, 5 different, 6 excluded
  expect_equal(cl$weight, c(1, 1))
  r <- precedent_rate(cl$weight, cl$y)
  expect_equal(c(r$n, r$W, r$S), c(2, 2, 1))
  expect_equal(r$tier, "too_few")
})

test_that("a stop without a usable reason has a missing outcome and enters no rate", {
  tr <- data.frame(y_missing = c(FALSE, FALSE, TRUE, NA), y_recruit = c(1, 0, 0, 0))
  expect_equal(outcome_y(tr), c(1, 0, NA, 0))
  r <- precedent_rate(rep(1, 3), c(1, 0, NA))
  expect_equal(c(r$n, r$S), c(2, 1))
})

test_that("target view 3 states the purpose and the ranking uses it", {
  e <- function(v) list(value = v, status = "stated", quotes = list(), note = "")
  p <- list(purpose = e("diagnostic_or_imaging"), indication = e("Advanced renal cell carcinoma"),
            line_of_therapy = e("NOT_STATED"), biomarker = e("NOT_STATED"), intervention = e("18F-RGD-PET-CT scans"))
  expect_match(target_text_v3(p), "Trial purpose: diagnosis or imaging; tests no anticancer treatment", fixed = TRUE)
  expect_true(rank_plan_terms(p)$nontreatment)
  p$purpose <- e("treatment")
  expect_match(target_text_v3(p), "Trial purpose: tests an anticancer treatment", fixed = TRUE)
  expect_false(rank_plan_terms(p)$nontreatment)
  p$purpose <- e("NOT_STATED")   # earlier profiles: view 2 and word matching, which misses the scan
  expect_identical(target_text_v3(p), target_text_v2(p))
  expect_false(rank_plan_terms(p)$nontreatment)
  n <- profile_v33_normalize(list(entries = list(list(field = "purpose", value = "Diagnostic_or_imaging", status = "stated"))))
  expect_equal(n$purpose$value, "diagnostic_or_imaging")
  expect_equal(profile_v33_normalize(list(entries = list()))$purpose$value, "NOT_STATED")
})

test_that("advisor strength: a contrast whose interval includes no difference is suggestive only", {
  ct <- data.frame(id = c("C1", "C2"), field = "organ_function", tier = "indicative", diff = c(-0.10, -0.12),
                   diff_lo = c(-0.30, -0.25), diff_hi = c(0.08, -0.02), stringsAsFactors = FALSE)
  sug <- function(cid, str) list(field = "organ_function", change = "Relax the creatinine limit.", plan_quote = "",
    contrast_id = cid, precedent_ncts = list(), guidance_id = "none", rationale = "Precedents that allowed it recruited.",
    scientific_cost = "Kidney safety.", strength = str)
  out <- list(summary = "", suggestions = list(sug("C1", "supported_by_contrast"), sug("C1", "contrast_suggestive_only"),
                                               sug("C2", "supported_by_contrast"), sug("none", "contrast_suggestive_only")))
  chk <- check_advisor(out, "plan text", data.frame(nct = character()), ct, c("organ_function"))$suggestions
  expect_equal(chk$ok, c(FALSE, TRUE, TRUE, FALSE))
  expect_match(chk$flags[1], "interval includes no difference")
  expect_match(chk$flags[4], "strength needs a contrast")
  expect_true(all(c("contrast_suggestive_only", "supported_by_contrast") %in% ADVISOR_STRENGTHS_V31))
  expect_equal(render_advisor(list(suggestions = chk), NULL)$support[2], unname(STRENGTH_WORDS["contrast_suggestive_only"]))
})

test_that("code gates the advisor: a green contrast is needed, and an unchanged one makes no call", {
  ctr <- data.frame(id = paste0("C_", 1:5), field = c("organ_function", "infection", "washout", "sites", "masking"),
                    tier = c("indicative", "informative", "indicative", "too_few", "indicative"),
                    planned_rate = c(0.2, 0.1, 0, 0.3, 0.2), changed_rate = c(0, 0.2, 0, 0, 0.1),
                    planned_n = 10, planned_S = 2, changed_n = 9, changed_S = 0, stringsAsFactors = FALSE)
  expect_equal(contrast_signal(ctr), c("better", "worse", "same", "thin", "better"))
  expect_equal(advisable_contrasts(ctr, c("organ_function", "infection", "washout", "sites"))$id, "C_1")
  expect_null(advisable_contrasts(ctr[2:4, ]))
  expect_false("none" %in% advisor_schema("organ_function", "C_1", character(), contrast_required = TRUE)$properties$suggestions$items$properties$contrast_id$enum)
  expect_match(as.character(diff_pill(-0.2, "better")), "dpill-better.*20 points fewer failures")
  expect_match(as.character(diff_pill(0.13, "worse")), "dpill-worse.*13 points more failures")
  # the advisor itself is never reached in the two runs below
  orig <- claude_run; on.exit(assign("claude_run", orig, envir = globalenv()))
  assign("claude_run", function(...) stop("the advisor was called"), envir = globalenv())
  st <- refresh_dossier(readRDS(file.path(testthat::test_path(), "..", "..", "examples", "example_dossier.rds"))$state)
  ok <- advisable_contrasts(dossier_contrasts(st))
  expect_true(NROW(ok) >= 1)
  prev <- list(out = mock_advisor(ok$field, ok, character()), key = contrast_key(ok))
  a <- run_dossier_advisor(st, prev = prev)
  expect_equal(a$status, "kept")
  expect_identical(a$out, prev$out)
  st0 <- st; st0$profile$eligibility$items <- list(); st0$plan$sites <- NA; st0$plan$regions <- character()
  b <- run_dossier_advisor(st0, prev = prev)
  expect_equal(b$status, "not_called")
  expect_null(b$out)
  # the memory lists earlier runs and the user's changes
  st$advisor_log <- NULL; st$overrides$log <- NULL; st$consult_log <- NULL
  expect_match(advisor_memory_text(st), "No earlier run in this session.*No change by the user")
  st <- log_advisor_run(st, a, "asked by the user")
  st$overrides$log <- data.frame(time = "t", nct = "NCT00000001", type = "level", attr = "ind", level = "different",
                                 reason = "other tumour", stringsAsFactors = FALSE)
  m <- advisor_memory_text(st)
  expect_match(m, "Run 1, asked by the user; not called: the contrasts it reads were unchanged")
  expect_match(m, "NCT00000001: tumour and setting set to different \\(reason: other tumour\\)")
})

test_that("looking back from an earlier date shrinks the at-risk set and recomputes the outcome", {
  tr <- data.frame(nct = c("A", "B", "C"), start_date = as.Date(c("2005-01-01", "2010-01-01", "2015-01-01")),
                   status = c("TERMINATED", "COMPLETED", "COMPLETED"), cd_date = as.Date(c("2006-01-01", "2012-01-01", "2017-01-01")),
                   pcd_date = as.Date(NA), last_update_date = as.Date(c("2006-02-01", "2012-02-01", "2017-02-01")),
                   category = c("recruitment", NA, NA), stringsAsFactors = FALSE)
  reg <- list(trials = tr, as_of = as.Date("2026-12-18"))
  now <- registry_as_of(reg, reg$as_of); back <- registry_as_of(reg, as.Date("2012-06-01"))
  expect_equal(sum(now$trials$at_risk), 3)
  expect_equal(back$trials$nct[back$trials$at_risk], "A")
  expect_equal(back$trials$y[1], 1)
  expect_equal(back$as_of, as.Date("2012-06-01"))
})

test_that("advisor count words: plan numbers and compound terms pass, computed counts are flagged", {
  src <- .numbers("Exclusions: another cancer within 5 years; anticancer therapy within 4 weeks; grade 2 neuropathy.")   # 2 appears in the plan
  expect_length(.count_words("Shorten the five-year exclusion and the four-week washout; drug half-life; triple-negative; double-blind.", src), 0)
  expect_setequal(.count_words("Two precedents with the restriction stopped; half of them for accrual.", src), c("two", "half"))
})

test_that("a purpose whose note names another non-treatment purpose is put to the user", {
  e <- function(v, note = "") list(value = v, status = "stated", quotes = list("x"), note = note)
  base <- list(indication = e("Lung cancer"), line_of_therapy = e("Untreated"), biomarker = e("unselected"), eligibility = list(items = list()))
  for (f in setdiff(ENTRY_FIELDS_V3, names(base))) base[[f]] <- list(value = "NOT_STATED", status = "not_stated", quotes = list(), note = "")
  ask <- function(v, note) { p <- base; p$purpose <- e(v, note); q <- compile_questions(p, "x"); q$question[q$field == "purpose"] }
  expect_match(ask("treatment", "Lisinopril given to relieve dyspnoea, so the purpose is supportive_care rather than treatment."), "supportive care")
  expect_match(ask("other", "Imaging study, classed as other with a diagnostic/imaging focus."), "diagnostic or imaging")
  expect_length(ask("diagnostic_or_imaging", "Tests a PET tracer; no anticancer treatment is tested."), 0)
  expect_length(ask("treatment", "Tests afatinib with paclitaxel as neoadjuvant treatment."), 0)
})

test_that("an unmapped category value becomes not stated and is put to the user; odd field labels do not fail", {
  e <- function(v) list(value = v, status = "stated", quotes = list("open-label"), note = "")
  p <- list(masking = e("Open label (no masking)"), comparator = e("none"), indication = e("Lung cancer"),
            line_of_therapy = e("Untreated"), biomarker = e("unselected"), eligibility = list(items = list()))
  p <- unmap_enums(p)
  expect_equal(p$masking$value, "NOT_STATED"); expect_equal(p$comparator$value, "none")
  q <- compile_questions(p, "open-label")
  expect_match(q$question[q$field == "masking"], "not one of the categories")
  expect_equal(field_label(c("mesh_term", "sites", "unknown_field")), c("Condition term (MeSH)", "Number of sites", "unknown field"))
})

test_that("biomarker tags keep polarity and MET needs a qualifier", {
  expect_setequal(.marker_tags("No known EGFR or ALK alteration"), c("neg_egfr", "neg_alk"))
  expect_equal(.marker_tags("EGFR exon 19 deletion"), "egfr")
  expect_equal(.marker_tags("KRAS wild-type"), "neg_ras")
  expect_equal(.marker_tags("Microsatellite stable"), "neg_msi")
  expect_equal(.marker_tags("MSI-high or dMMR"), "msi")
  expect_length(.marker_tags("patients who met the criteria"), 0)
  expect_equal(.marker_tags("MET exon 14 skipping"), "met")
})

test_that("the example dossier holds what its plan says: nothing typed in, every passage found, 6 sites", {
  ex <- readRDS(file.path(testthat::test_path(), "..", "..", "examples", "example_dossier.rds")); st <- ex$state; p <- st$profile
  expect_identical(names(p)[vapply(p, function(e) is.list(e) && identical(e$status, "user"), TRUE)], character())
  expect_true(all(vapply(p$eligibility$items, function(i) length(unlist(i$quotes)) > 0, TRUE)))
  expect_true(all(profile_v3_quotes(p, st$synopsis)$ok))
  expect_true(all(ENTRY_FIELDS_V33 %in% names(p)))   # saved with every field the profile page shows
  expect_equal(c(as.numeric(p$sites$value), st$plan$sites), c(6, 6))
  expect_false(any(grepl("site count", unlist(ex$adv$out$questions_for_team))))
})

test_that("the What-if page shows no codes: guidance items and restrictions are named in words", {
  expect_equal(advisor_words("Trials failed less often. G_organ recommends liberal criteria (G_prior_malignancy too)."),
               "Trials failed less often. The cited guidance recommends liberal criteria (the cited guidance too).")
  expect_equal(advisor_words("G_infection applies."), "The cited guidance applies."); expect_equal(advisor_words("EGFR and G12C stay."), "EGFR and G12C stay.")
  expect_equal(field_words(c("cns_metastases", "organ_function", "sites")), c("brain metastases", "organ function", "sites"))
  ex <- readRDS(file.path(testthat::test_path(), "..", "..", "examples", "example_dossier.rds")); st <- refresh_dossier(ex$state)
  expect_true("Relax or drop the brain metastases restriction" %in% dossier_contrasts(st)$change)
  expect_false(grepl("\\b[GC]_[a-z]|cns_|cns metastases", dossier_report_html(st, ex$adv)))
})

test_that("every category code has words, and the user never reads a code", {
  for (f in names(ENUM_V33)) expect_true(all(ENUM_V33[[f]] %in% names(VALUE_LABELS[[f]])))
  expect_equal(unname(VALUE_LABELS$sponsor_class[SPONSOR_TYPE_CODES]), unname(SPONSOR_TYPE_LABELS))   # the profile and the dossier table use the same words
  expect_equal(c(value_label("masking", "NONE"), value_label("comparator", "none"), value_label("phase", "PHASE2"), value_label("sites", "12")),
               c("None (open label)", "None (no control arm)", "Phase II", "12"))
  expect_equal(plain_codes("A university, so OTHER.", "sponsor_class"), "A university, so academic or non-profit.")
  expect_equal(plain_codes("other_specific repeats line_of_therapy; NOT_STATED", "eligibility"), "other restrictions repeats line of therapy; not stated")
})

test_that("the sponsor's group: a cooperative group is found by name, and a group the user chose stands", {
  p <- function(name, cls, status = "inferred") list(sponsor_name = list(value = name), sponsor_class = list(value = cls, status = status, note = "Judged from the name."))
  g <- function(...) group_sponsor(p(...))$sponsor_class
  expect_equal(g("Yale University", "OTHER"), p("Yale University", "OTHER")$sponsor_class)
  expect_equal(g("SWOG Cancer Research Network", "OTHER")$value, "NIH_NETWORK"); expect_match(g("SWOG Cancer Research Network", "OTHER")$note, "cooperative group")
  expect_equal(g("Acme Oncology", "INDUSTRY")$value, "INDUSTRY"); expect_equal(g("NOT_STATED", "NOT_STATED")$value, "NOT_STATED")
  expect_equal(g("SWOG Cancer Research Network", "OTHER", "user")$value, "OTHER")
  ref <- data.frame(sponsor = "SWOG Cancer Research Network", sponsor_class = "NETWORK")
  expect_equal(plan_sponsor_type(p("SWOG Cancer Research Network", "OTHER"), ref), "nih_network")
  expect_equal(plan_sponsor_type(p("SWOG Cancer Research Network", "OTHER", "user"), ref, "SWOG Cancer Research Network"), "other")
  expect_equal(plan_sponsor_type(p("Yale University", "NIH_NETWORK", "user"), ref), "nih_network")
  expect_true(is.na(plan_sponsor_type(p("Yale University", "NOT_STATED", "user"), ref)))
  expect_true(is.na(plan_sponsor_type(p("Acme Oncology", "NOT_STATED", "not_stated"), ref)))   # a name alone does not make a sponsor academic
})

test_that("the user is asked about one site in a multicenter trial, and not about a flag that changes nothing", {
  e <- function(v, s = "stated") list(value = v, status = s, quotes = list(), note = "")
  p <- list(sites = e("1"), mesh_term = "Osteosarcoma", sponsor_name = e("SWOG"), sponsor_class = e("NIH_NETWORK"), eligibility = list(items = list()))
  for (f in setdiff(ENTRY_FIELDS_V33, names(p))) p[[f]] <- e(if (f %in% KEY_FIELDS_V3) "x" else "NOT_STATED", if (f %in% KEY_FIELDS_V3) "stated" else "not_stated")
  flag <- function(field, problem, value) data.frame(field = field, problem = problem, corrected_value = value, accepted = FALSE, explanation = "Why.", stringsAsFactors = FALSE)
  v <- rbind(flag("primary_endpoint", "omission", "NOT_STATED"), flag("mesh_term", "wrong_value", " osteosarcoma"), flag("sponsor_class", "wrong_category", "OTHER"),
             flag("line_of_therapy", "wrong_value", "After one line"), flag("indication", "unsupported", "x"))
  src <- "A multicenter, open-label trial.\nNumber of sites: 1\nStart: 2027-02"
  q <- compile_questions(p, src, v)
  expect_setequal(q$field, c("sites", "line_of_therapy", "indication"))
  expect_match(q$question[q$field == "sites"], "multicenter, but this entry is 1 site. A registry record may list only its first site")
  p$sites <- e("12"); expect_false("sites" %in% compile_questions(p, src, v)$field)
  p$sites <- e("1"); expect_false("sites" %in% compile_questions(p, "A trial at one centre.", v)$field)
  expect_false(grepl("registry record", compile_questions(p, "A multi-centre trial.")$question))   # a typed plan has no record
})

test_that("a registered trial's text states its primary outcome, cohorts and planned enrollment, never the actual one", {
  rec <- function(type) list(protocolSection = list(identificationModule = list(briefTitle = "T"), conditionsModule = list(conditions = list("Osteosarcoma")),
    designModule = list(phases = list("PHASE2"), enrollmentInfo = list(count = 25, type = type)),
    descriptionModule = list(briefSummary = "Short summary.", detailedDescription = "Short summary.\n\nCohort A: prior TKI."),
    outcomesModule = list(primaryOutcomes = list(list(measure = "PFS", timeFrame = "18 months", description = "RECIST 1.1"), list(measure = "ORR"))),
    sponsorCollaboratorsModule = list(leadSponsor = list(name = "Yale University")), statusModule = list(startDateStruct = list(date = "2027-02")),
    contactsLocationsModule = list(locations = list(list(facility = "Yale", country = "United States")))))
  t <- nct_record_text(rec("ESTIMATED"), "NCT1"); l <- strsplit(t$text, "\n")[[1]]
  expect_true(all(c("Detailed description: Cohort A: prior TKI.", "Primary outcomes:", "- PFS [time frame: 18 months]: RECIST 1.1", "- ORR", "Planned enrollment: 25", "Number of sites: 1", "Start: 2027-02") %in% l))
  expect_equal(t$start, as.Date("2027-02-01"))
  expect_false(grepl("enrollment", nct_record_text(rec("ACTUAL"), "NCT1")$text))
  expect_false(grepl("Detailed|Primary outcomes|enrollment", nct_record_text(rec("ESTIMATED"), "NCT1", full = FALSE)$text))
})

test_that("a plan that states no country has no region, so it is not compared as if it ran in other regions", {
  plan <- function(v) to_regions(setdiff(unlist(list(v)), "NOT_STATED"))
  expect_length(plan("NOT_STATED"), 0); expect_true(is.na(geo_dist(list("NA_"), plan("NOT_STATED"))))
  expect_equal(plan("United States"), "NA_")
})
