# The skill files in skills/ must carry the instructions and schemas the app sends
# (R/skills.R names them). After an edit to an agent's instructions, run
# Rscript scripts/export_skills.R.
skills_dir <- file.path(testthat::test_path(), "..", "..", "skills")
read_text <- function(...) paste(readLines(file.path(...), encoding = "UTF-8", warn = FALSE), collapse = "\n")

test_that("every skill file carries its agent's instructions verbatim", {
  skip_if_not(dir.exists(skills_dir), "skills/ not exported")
  for (n in names(SKILLS)) {
    md <- read_text(skills_dir, n, "SKILL.md")
    expect_true(grepl(paste0("````text\n", SKILLS[[n]]$system(), "\n````"), md, fixed = TRUE),
                info = paste(n, "instructions differ from the code: run scripts/export_skills.R"))
    expect_true(grepl(paste0("\nname: ", n, "\n"), md, fixed = TRUE), info = n)
    expect_true(grepl(sprintf("version: \"%s\"", SKILLS[[n]]$version), md, fixed = TRUE), info = n)
  }
})

test_that("every fixed schema file matches the schema the agent sends", {
  skip_if_not(dir.exists(skills_dir), "skills/ not exported")
  for (n in names(SKILLS)) {
    f <- file.path(skills_dir, n, "schema.json")
    expect_true(file.exists(f), info = n)
    if (is.null(SKILLS[[n]]$schema)) next   # the advisor's schema is built per dossier
    expect_identical(jsonlite::fromJSON(f, simplifyVector = FALSE),
                     jsonlite::fromJSON(skill_schema_json(SKILLS[[n]]$schema()), simplifyVector = FALSE),
                     info = paste(n, "schema differs from the code: run scripts/export_skills.R"))
  }
})

test_that("the skills are the drafts the app sends, and the earlier drafts stay for their runs", {
  for (k in c("profiler", "verifier", "matcher", "adjudicator")) {
    sk <- SKILLS[[paste0("precedent-", k)]]
    expect_identical(sk$version, DRAFTS[[k]]$version); expect_identical(sk$system(), DRAFTS[[k]]$system)
    expect_false(DRAFTS[[k]]$agent == DRAFTS_2026_12_20[[k]]$agent)
    expect_false(identical(DRAFTS[[k]]$system, DRAFTS_2026_12_20[[k]]$system))
  }
  # The checker judges by the profiler's own instructions, and both share the category text with the matcher.
  expect_true(grepl(DRAFTS$profiler$system, DRAFTS$verifier$system, fixed = TRUE))
  shared <- ELIG_CATEGORY_LINES_V42[!grepl("^  - age:", ELIG_CATEGORY_LINES_V42)]
  for (k in c("profiler", "verifier", "matcher")) for (l in shared) expect_true(grepl(l, DRAFTS[[k]]$system, fixed = TRUE), info = paste(k, substr(l, 1, 30)))
})

test_that("the words the profiler is told to use are the words the ranking reads", {
  tags <- function(ind, line) rank_plan_terms(list(indication = list(value = ind), line_of_therapy = list(value = line), mesh_term = ""))
  words <- c("untreated", "first line", "second line", "third line or later", "maintenance", "relapsed or refractory", "previously treated")
  for (w in words) {
    expect_true(grepl(w, DRAFTS$profiler$system, fixed = TRUE), info = w)
    expect_true(length(tags("osteosarcoma", w)$line) > 0, info = w)
  }
  expect_identical(tags("unresectable metastatic or locally advanced osteosarcoma", "Previously treated")$family, "advanced")
  expect_true("curative" %in% tags("osteosarcoma not amenable to resection", "")$family)   # why the prompt asks for the one word
})

test_that("a checker flag with nothing to remove raises no question", {
  p <- list(comparator = list(value = "active"), eligibility = list(items = list()))
  expect_true(flag_changes_nothing(p, "eligibility", "unsupported", "Remove: none"))
  expect_false(flag_changes_nothing(p, "eligibility", "unsupported", "Remove: age of at least 18 years"))
  expect_false(flag_changes_nothing(p, "comparator", "wrong_value", "none"))   # a single arm, not "nothing"
})

test_that("the agents that check other agents carry the notes on common mistakes", {
  v <- DRAFTS$verifier$system; a <- DRAFTS$adjudicator$system; j <- JUDGE_SYSTEM_V42
  at <- function(x, big) as.integer(regexpr(x, big, fixed = TRUE))
  expect_true(at(notes_prompt(CHECKER_NOTES), v) > 0 && at(notes_prompt(CHECKER_NOTES), v) < at(DRAFTS$profiler$system, v))
  expect_identical(a, paste0(LABELLER_SYSTEM_V24, "\n\n", notes_prompt(ADJUDICATOR_NOTES)))
  expect_true(at(notes_prompt(JUDGE_NOTES), j) > 0 && at(notes_prompt(JUDGE_NOTES), j) < at(DRAFTS$matcher$system, j))
  for (x in list(CHECKER_NOTES, ADJUDICATOR_NOTES, JUDGE_NOTES)) {   # every note says where it was seen, or that it is expected
    r <- do.call(rbind, lapply(x, `[[`, "rows")); expect_true(all(nzchar(r$note) & nzchar(r$seen)))
  }
  # The checker's notes name entries of the profile, and the second reader's cite rules that exist.
  about <- unlist(strsplit(CHECKER_NOTES[[1]]$rows$about, " and ", fixed = TRUE)); expect_identical(setdiff(about, PROFILE_VIEW_FIELDS_V33), character(0))
  cited <- unique(unlist(regmatches(notes_prompt(ADJUDICATOR_NOTES), gregexpr("(?<=rule )[0-9]+", notes_prompt(ADJUDICATOR_NOTES), perl = TRUE))))
  for (k in cited) expect_true(grepl(paste0("\n", k, ". "), LABELLER_SYSTEM_V24, fixed = TRUE), info = paste("rule", k))
})

test_that("the checker explains before it names the problem, and a flag it withdraws raises no question", {
  it <- names(verifier_schema_v34()$properties$flags$items$properties)
  expect_true(match("explanation", it) < match("problem", it))
  flag <- function(problem) list(field = "comparator", explanation = "Two active control arms; the entry stays.", problem = problem,
                                 corrected_value = "placebo", eligibility_category = "not_applicable", quotes = list())
  expect_length(standing_flags(list(flag("none"), flag("wrong_value"))), 1); expect_length(standing_flags(NULL), 0)
  orig <- claude_run; on.exit(assign("claude_run", orig, envir = globalenv()))
  asked <- function(problem) {
    assign("claude_run", function(agent, items, progress = NULL) lapply(items, function(i)
      list(ok = TRUE, parsed = if (grepl("^verifier", agent)) list(flags = list(flag(problem))) else i$mock())), envir = globalenv())
    "comparator" %in% profile_plan("Phase II, open-label, single-arm study of ZX-101 in adults with metastatic lung cancer.")$questions$field
  }
  expect_true(asked("wrong_value")); expect_false(asked("none"))
})

test_that("the second reader gets its own instructions, and the earlier runs the labeller's", {
  orig <- claude_run; on.exit(assign("claude_run", orig, envir = globalenv()))
  seen <- list()
  assign("claude_run", function(agent, items, progress = NULL) {
    seen[[agent]] <<- items[[1]]$body; lapply(items, function(i) list(ok = TRUE, parsed = i$mock(), cached = FALSE)) }, envir = globalenv())
  why <- "No accrual in initial period, PI decided to close study."
  run_label_workflow("NCT00000001", why); run_label_workflow("NCT00000001", why, adj_draft = DRAFTS_2026_12_20$adjudicator)
  expect_setequal(names(seen), c("labeller_v2", "adjudicator_v25", "labeller_v2_adjudicator"))
  expect_identical(seen$adjudicator_v25$system[[1]]$text, ADJUDICATOR_SYSTEM_V25)
  expect_identical(seen$labeller_v2_adjudicator$system[[1]]$text, LABELLER_SYSTEM_V24)
  expect_identical(seen$labeller_v2$system[[1]]$text, LABELLER_SYSTEM_V24)
})
