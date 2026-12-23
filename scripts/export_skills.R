# Writes each agent of the Precedent workflow as an Agent Skill in skills/<name>/:
#   SKILL.md          what the agent does, its input and output, the checks code runs on
#                     its answer, and its instructions verbatim
#   schema.json       the structured-output schema sent with every request
#   example-input.md  the user message of one request, built from the example plan (for the sponsor picker,
#                     from a real sponsor's name, looked up on ClinicalTrials.gov)
# Every piece is taken from the request the app builds (R/skills.R names the sources), so
# the files match the code; tests/testthat/test-skills.R fails when they drift. No model
# is called: the advisor's request is captured before it would be sent.
# Usage (from the project folder): Rscript scripts/export_skills.R
source("scripts/load.R")
if (identical(Sys.getenv("PRECEDENT_CHEAP"), "1")) stop("unset PRECEDENT_CHEAP: the skills record the app's default models")
out <- "skills"
ag <- PRECEDENT$agents; tested_ag <- PRECEDENT$tested_agents   # the app's default models, and those the instructions were tested with

# ---- example requests ----------------------------------------------------------------
ex <- readRDS(file.path("examples", "example_dossier.rds")); st <- ex$state; syn <- st$synopsis
prof <- st$profile; stopifnot(all(profile_v3_quotes(prof, syn)$ok))
nct1 <- names(st$texts)[1]
why_l <- "Slow accrual; enrollment was closed after 14 of 28 planned participants."
why_a <- "Another trial in the department directly competes for the the same patient population"   # stated by NCT02225496
stopifnot(grepl("(^|;)13($|;)", rule_flags(why_a)))   # the wording check flags it (rule 13, competition), so the second reader sees it
sponsor_q <- "Sanofi"   # the example plan's sponsor is fictional and has no trial in the registry

capture_body <- function(fun) {   # runs `fun` with claude_run replaced, and returns the first request it would send
  orig <- claude_run; on.exit(assign("claude_run", orig, envir = globalenv()))
  got <- NULL
  assign("claude_run", function(agent, items, progress = NULL) {
    if (is.null(got)) got <<- items[[1]]$body
    lapply(items, function(it) list(ok = TRUE, parsed = it$mock(), cached = FALSE, mock = TRUE))
  }, envir = globalenv())
  fun(); got
}

bodies <- list(
  `precedent-profiler` = profiler_body_v33(syn, ag$profiler$model, ag$profiler$effort, DRAFTS$profiler$system),
  `precedent-verifier` = DRAFTS$verifier$body(prof, syn, ag$verifier$model, ag$verifier$effort, DRAFTS$verifier$system),
  `precedent-matcher` = matcher_body_v4(target_text_v3(prof), nct1, st$texts[[nct1]], ag$matcher$model, ag$matcher$effort, DRAFTS$matcher$system),
  `precedent-stop-labeller` = labeller_items_v2(why_l, ag$labeller$model, ag$labeller$effort)[[1]]$body,
  `precedent-adjudicator` = labeller_items_v2(why_a, ag$adjudicator$model, ag$adjudicator$effort, DRAFTS$adjudicator$system,
                                              notes = rule_note(rule_flags(why_a)))[[1]]$body,
  `precedent-advisor` = capture_body(function() run_dossier_advisor(st)),
  `precedent-sponsor-picker` = sponsor_picker_body(sponsor_q, sponsor_shortlist(sponsor_q, search_sponsor_names(sponsor_q)), ag$sponsor$model, ag$sponsor$effort))
for (n in names(SKILLS)) stopifnot(identical(bodies[[n]]$system[[1]]$text, SKILLS[[n]]$system()))

# ---- what each skill says about itself ------------------------------------------------
# `tested`: what the draft in use was run on, when that differs from "tested with the tested model
# of its step"; `earlier`: the draft that was; `changes`: what the draft in use changed; `notes`: the
# common mistakes in its instructions, printed with where each was seen; `evidence`: what the counts refer to.
TEXT <- list(
`precedent-profiler` = list(
  title = "Precedent profiler",
  description = paste("Reads the synopsis or protocol excerpt of a planned phase II cancer trial and returns a structured profile",
    "with the quoted passage behind every entry: trial purpose, tumour and setting, line of therapy, biomarker selection,",
    "eligibility restrictions by category, design and planning entries, and a MeSH condition term. Use as the first step",
    "of the Precedent workflow, or whenever a free-text oncology trial plan has to be turned into fields that can be",
    "compared with registry records."),
  role = paste("The profiler is the first agent of the Precedent workflow. It turns the planner's text into a profile in",
    "which each entry carries a value, a status (stated, inferred or not stated), the passages it rests on and a note.",
    "The matcher compares the profile with registered trials, and the advisor reads it. The profiler computes nothing:",
    "code checks its quotes and asks the planner about every entry the profiler could not settle."),
  input = paste("One user message: `Planned trial:` followed by the synopsis or protocol excerpt. A plan loaded from a",
    "registry record arrives in the same form, built from the record without its status, completion dates, results or",
    "stop reason; its enrollment is included only while the record gives it as an estimate."),
  output = paste("A JSON object that follows `schema.json`: one entry per field with its value, status, quotes and note,",
    "and the eligibility items, each with a category and its quotes. Category fields take one of the listed codes."),
  checks = c(
    "Every quote is looked up in the plan text (`quote_in_source`, R/agents.R); the app marks each quote found or not found.",
    "Category values are mapped to the fixed codes (`profile_v33_normalize`, R/agents_onc_v4.R). A value that maps to no code becomes NOT_STATED and is put to the planner (`unmap_enums`, R/dossier.R).",
    "Entries that are inferred, unquoted or flagged by the verifier, and a purpose that the profiler's own note contradicts, become questions the planner confirms before the dossier is built (`compile_questions`, R/dossier.R)."),
  earlier = "3.3",
  tested = paste("Draft 3.3 was run on eight development trials with Claude Haiku 5.5, effort low. Draft 3.4 has been tried on",
    "two plans only: NCT08000330, with Claude Haiku 5.5 and Claude Opus 5.6, and the fictional example plan, with Claude Opus 5.5."),
  changes = c(
    "An exclusion of resectable disease sets the tumour entry (\"unresectable\"), and a rule on earlier treatment sets the line of therapy even when the plan writes it as an exclusion. Draft 3.3 listed such exclusions under eligibility, which the matcher does not read.",
    "The line of therapy starts with a standard position word, such as \"previously treated\", so that the ranking code can read it.",
    "The tumour entry leaves out what nearly every trial shares: histological confirmation, adults, both sexes, a minimum age of 18.",
    "The profiler checks its list of restrictions before returning it and removes items that do not count, such as a QT limit. An optional biopsy and a rule on biopsy timing no longer count as a required procedure.")),
`precedent-verifier` = list(
  title = "Precedent verifier",
  description = paste("Checks a trial profile written by the Precedent profiler against the trial text it came from and",
    "reports omissions, unsupported entries, entries in the wrong field, wrong values and wrong eligibility categories,",
    "each with quotes from the text. Use after the profiler and before the profile is shown to the planner."),
  role = paste("The verifier is a second reader of the profile. Its system prompt ends with the profiler's own",
    "instructions, so the verifier judges the profile by the same definitions. The verifier changes nothing itself;",
    "code applies what can be checked and puts the rest to the planner."),
  input = paste("Two blocks in one user message: `Trial record:` followed by the plan text, and `Profile to check:`",
    "followed by the profile written out field by field."),
  output = paste("A list of flags that follows `schema.json`: the field, the kind of problem, an explanation, a corrected",
    "value, an eligibility category where one applies, and quotes from the plan."),
  checks = c(
    "An eligibility restriction the profile missed is added when every quote of the flag is found in the plan (`apply_verifier_fixes_v3`, R/agents_onc.R).",
    "The other flags become questions for the planner, shown with the verifier's explanation and corrected value (`compile_questions`, R/dossier.R). A flag that leaves the entry as it is raises no question (`flag_changes_nothing`), and a flag that the verifier withdrew with the kind `none` is dropped (`standing_flags`, R/agents_onc_v4.R)."),
  earlier = "3.3", notes = CHECKER_NOTES,
  evidence = paste("Counts out of 90 are profiles of phase III trials in any disease, written by draft 2 with the verifier's additions and",
    "judged by Claude Opus 5.5. The 56 flags on right entries are those of the same test that asked to change an entry (78 in all)."),
  tested = paste("Draft 3.3 was run on eight development trials with Claude Sonnet 5.5, effort medium. Draft 3.4 has been tried on",
    "four plans only: with Claude Sonnet 5.5 and Claude Opus 5.6 on NCT08000330, NCT02034110 and a fictional plan whose profile",
    "carried 12 planted mistakes (all 12 were found, with and without the notes on common mistakes), and with Claude Opus 5.5 on",
    "the example plan."),
  changes = c(
    "The verifier carries notes on common mistakes: where profiles have gone wrong or are likely to, and where its own flags did.",
    "The verifier explains before it names the kind of problem, and can withdraw a flag with the kind `none`. Told only to leave out flags that change nothing, Claude Sonnet 5.5 still wrote them.",
    "The verifier reports a missing restriction when the profile has none in its category or when the restriction is likely to exclude many patients. In an earlier test on 60 profiles the added restrictions made 49 lists right, against 38 before, but without a limit Claude Opus 5.6 added 22 to one plan, most of them rare conditions.",
    "The verifier flags a listed restriction that the instructions rule out, such as a minimum age of 18, and an exclusion of resectable disease or a rule on earlier treatment filed under eligibility.",
    "The profiler's instructions at the end are those of draft 3.4.")),
`precedent-matcher` = list(
  title = "Precedent matcher",
  description = paste("Compares a planned phase II cancer trial with one registered trial and rates three attributes as same,",
    "adjacent, different or not reported (tumour and setting, line of therapy, biomarker selection), each with a reason",
    "and a quote from the registered record, and lists the registered trial's eligibility restriction categories. Use to",
    "judge how close a precedent is to a plan in the Precedent workflow."),
  role = paste("The matcher reads the candidate precedents that code has ranked, one candidate per request. Code turns its",
    "levels into distances, similarity weights and the evidence tier; the matcher never sees outcomes, rates or weights.",
    "When a rating rests on a judgment call, the matcher says so and writes the question it would put to the planner."),
  input = paste("Three blocks: the plan as a target view (the profile in fixed wording, the trial purpose first;",
    "`target_text_v3`, R/agents_onc_v4.R); `Candidate record NCT...:` followed by the registered record without its",
    "status, dates, results or stop reason; and the line `Rate ind, line and bio, then list the candidate's eligibility",
    "restriction categories.`"),
  output = paste("For each of ind, line and bio: a reason, a level, a quote, whether the rating is settled or a judgment",
    "call, and a question for the planner; then the eligibility categories, each with a quote (`schema.json`)."),
  checks = c(
    "Quotes are looked up in the candidate record, and an eligibility category counts only when its quote is found (`run_matcher_v4`, R/agents_onc_v4.R).",
    "Levels map to distances: same 0, adjacent 0.5, different 1 (`LEVELS`, R/config.R). Code computes the eligibility distance from the two category sets and adds an age restriction from the registry's age fields.",
    "A judgment call on a precedent shown in the dossier becomes a question for the planner, with at most eight questions per dossier (`consult_cap`, R/config.R)."),
  earlier = "4.1",
  tested = paste("Draft 4.1 was audited by a judge model on development pairs, with Claude Opus 5.5, effort medium. Draft 4.2 has",
    "been tried on two plans only, with Claude Opus 5.5: on five registered trials against NCT08000330 and on 20 against the example plan."),
  changes = c(
    "Patients free of disease at entry after earlier systemic treatment, such as those in a second or later complete remission or with a completely resected relapse, count as after treatment without progression. A trial of such patients is different on line from a trial of active disease. Draft 4.1 rated two such trials differently.",
    "When the plan has cohorts, its cohort nearest to the candidate decides, and an open fact about another cohort raises no question. Five of the seven questions in the first dossier on a plan with two cohorts asked for the same such fact.",
    "Metastases in one organ against metastases at any site are a subgroup, rated adjacent.")),
`precedent-stop-labeller` = list(
  title = "Precedent stop labeller",
  description = paste("Reads the stated reason why a clinical trial stopped early and lists every reason the text gives",
    "(recruitment, safety, efficacy or futility, business or strategic, other), each with a quote, with the recruitment",
    "sub-reason or the detail of another reason. Use to label registry stop reasons for recruitment-failure outcomes in",
    "the Precedent workflow. The adjudicator, a second reader with its own skill, settles the doubtful ones."),
  role = paste("The labeller reads each stop reason once. The keyword rule in code acts as a second coder, and a wording",
    "check flags the reasons that touch the rules coders most often misread. Wherever the labeller and the keyword rule",
    "disagree, a quote is not found, or the wording check flags the text, the adjudicator (`precedent-adjudicator`) reads",
    "the reason too, and the adjudicator's label stands."),
  input = "One user message: `Stated reason for stopping:` followed by the registry text.",
  output = paste("The reasons stated, each with a category and a quote; the recruitment sub-reason (too few eligible",
    "patients, competing trials or treatments, site or operational problems, no detail); and, for a stop labelled",
    "other, its detail (`schema.json`)."),
  checks = c(
    "Code takes the primary category: recruitment when any listed reason is recruitment, otherwise the reason quoted earliest in the text (`label_primary_v2`, R/agents.R).",
    "Quotes are looked up in the stated reason; a quote that is not found sends the text to the adjudicator.",
    "The keyword rule (`kw_label`, R/labels.R) and the wording check (`rule_flags`, R/agents.R) decide which texts the adjudicator reads (`run_label_workflow`, R/agents.R).",
    "A stop with no usable reason gets no outcome: the trial counts as missing, not as a success."),
  tested = paste("The instructions were tested with Claude Sonnet 5.5, effort low, on 200 development texts. On the 100 texts held out,",
    "Claude Opus 5.5 did about as well under the earlier draft 2.2 (agreement with the reference 0.95, against 0.94 for Claude Sonnet 5.5).")),
`precedent-adjudicator` = list(
  title = "Precedent adjudicator",
  description = paste("Second reader of the stated reason why a clinical trial stopped early. Reads the reasons that a first reader",
    "and a keyword rule could not settle, by the labeller's rules and with notes on the texts that readers got wrong, and lists",
    "every reason the text gives with a category and a quote. Use after the Precedent stop labeller, on doubtful stop reasons only."),
  role = paste("The adjudicator works by the labeller's rules, followed by notes on common mistakes. Code sends it a stop reason",
    "when the labeller and the keyword rule disagree, when a quote is not found, or when the wording check flags the text. The",
    "adjudicator sees neither answer, and its label stands."),
  input = paste("One user message: `Stated reason for stopping:` followed by the registry text and, when the wording check",
    "flagged it, a note that names the rules the words may touch."),
  output = paste("As for the labeller: the reasons stated, each with a category and a quote; the recruitment sub-reason; and, for a",
    "stop labelled other, its detail (`schema.json`)."),
  checks = c(
    "Code takes the primary category as it does for the labeller (`label_primary_v2`, R/agents.R).",
    "Quotes are looked up in the stated reason. When the call fails, the labeller's reading stays and the label is marked unresolved.",
    "When the adjudicator overruled the labeller on a flagged text and the trial is among the precedents shown, the label is put to the planner."),
  earlier = "2.4", notes = ADJUDICATOR_NOTES,
  evidence = paste("The misreadings come from 200 development texts. Both models means Claude Opus 5.5 and Claude Sonnet 5.5 under draft 2.2,",
    "before the rules for these texts were written."),
  tested = paste("Draft 2.4 was the labeller's text without the notes. Draft 2.5 has been tried on eight stop reasons only, with Claude",
    "Opus 5.5, effort medium: all eight were read as in the reference, against seven without the notes."),
  changes = c(
    "The adjudicator has its own instructions: the labeller's draft 2.4 followed by notes on common mistakes. Two of 200 development texts were still misread by the labeller under draft 2.4, and the wording check flags neither.",
    "A cause that the text only rules out, as in \"not due to safety concerns\", is not a reason. The rules did not say so.",
    "The note from the wording check names rules that the words may touch, and the adjudicator sets aside a rule that does not fit.")),
`precedent-advisor` = list(
  title = "Precedent advisor",
  description = paste("Reads a finished Precedent dossier (the plan profile, the evidence summary computed by code, the",
    "closest precedents with their outcomes and stop reasons, the contrasts between precedents that favour a change with",
    "what went into each, published guidance, and a memory of the session) and turns each contrast into a change the team",
    "can carry out: the change in the terms of the contrast, two to four steps, the reason, the cost to weigh and the",
    "source of every value; then context notes and questions. Use at the end of the Precedent workflow, only when code",
    "passes at least one contrast. The advisor computes no number."),
  role = paste("The advisor is the last agent. Code has already computed every rate, interval and contrast, and passes",
    "on only the contrasts in which both sides are at least indicative and the precedents that made the change failed",
    "to recruit less often; with none, code makes no call (`run_dossier_advisor`, R/dossier.R). A contrast arrives with",
    "what went into it: what the plan has, the restriction or cut-off that splits the precedents, the values and the",
    "failures on each side, how many precedents are on neither side or have an industry sponsor, and the passage behind",
    "each restriction. The advisor turns the contrast into a change to a feature the planner can modify (eligibility",
    "restrictions, sites, countries and similar), in the terms the calculation used, and adds steps, the reason and the",
    "cost. It sets no target of its own, such as an exact number of sites, because the contrast supports the cut-off and",
    "nothing finer. A limit or a threshold did not enter the calculation, so the advisor says which trial's record or",
    "guidance it comes from. Its memory of the session lists its earlier runs and the user's changes to the dossier."),
  input = paste("Three blocks: `1. PLAN PROFILE`; the dossier in six numbered parts (fields and whether each is",
    "modifiable, the evidence summary, the precedents closest first, the contrasts that favour a change with what went",
    "into each, the guidance, the session memory); and the line `Write your suggestions, context notes and questions.`"),
  output = paste("A summary that says which change to look at first. Suggestions, each with a field, the change, the steps,",
    "the reason, the scientific cost, a strength (supported by contrast, or contrast suggestive only) and what it relies",
    "on: the contrast, the guidance, passages copied from precedents' records and the precedents whose stop reasons it",
    "uses. Then context notes on fixed parts of the plan and questions for the team. The field, contrast and guidance",
    "codes are listed per dossier, so `schema.json` holds the schema of the example dossier."),
  checks = c(
    "Before the call, code keeps only the contrasts that are at least indicative on both sides and favour the change (`advisable_contrasts`, R/whatif.R), makes no call when none is left, and keeps the earlier advice without a call when they are unchanged since the last run.",
    "A field must be modifiable and part of the plan; a contrast, guidance item or precedent must exist in the dossier and concern the field (`check_advisor`, R/whatif.R). The app shows no suggestion whose contrast does not favour the change.",
    "The strength must fit the evidence. A contrast too thin to support the suggestion, one whose interval includes no difference, one that favours the plan as written, or one that points away from the change is flagged, and each strength needs its evidence: a contrast, named precedents or a guidance item.",
    "Every number in a suggestion is looked up in the plan text, the contrast and the guidance it cites, and the passages it copied; each copied passage is looked up in that trial's record. What is not found is flagged.",
    "A suggestion without steps, one on the number of sites that does not name the cut-off, a number of trials in digits or in words, wording that claims an effect, and a plan quote not found in the plan are flagged. The flags are shown with the suggestion.",
    "Code prints what the suggestion rests on beside its text: what the plan has, the trials and failures on each side, the interval, and how many trials on each side have an industry sponsor (`suggestion_cards`, R/display.R)."),
  earlier = "3.3",
  tested = paste("Earlier drafts, the last of them 3.3, were tried with Claude Sonnet 5.5, effort medium, in five calls. Draft 3.4 has been tried on the",
    "example dossier only: once with Claude Haiku 5.5 and three times with Claude Opus 5.5, effort medium, while the text was being edited. The",
    "last run used the text below, and the example dossier shows its advice."),
  changes = c(
    "A suggestion can be acted on: it has two to four steps, each with what is done and when. Draft 3.3 stopped at \"consider adding sites beyond the planned 6\".",
    "The advice rests on what the calculation used. The input shows what went into each contrast, and the change names its cut-off or category. The advisor sets no target of its own.",
    "A number may come from the contrast, the cited guidance or a passage copied from a precedent's record. Draft 3.3 could copy numbers from the plan only, so it could name no threshold.",
    "The reason says so when industry sponsors are far more common on one side of a contrast, and when a precedent that completed has the plan's own limit.",
    "Guidance on following accrual was added, for the number of sites and the countries. The entries on eligibility now carry the thresholds of their sources.")),
`precedent-sponsor-picker` = list(
  title = "Precedent sponsor picker",
  description = paste("Matches the sponsor named in a clinical trial plan to lead-sponsor names in a trial registry, given a",
    "numbered shortlist, and keeps the same organisation apart from connected ones such as a parent company. Use to link",
    "a plan's sponsor to its registry track record in the Precedent workflow."),
  role = paste("Code searches ClinicalTrials.gov for the lead sponsors that share a word with the stated name",
    "(`search_sponsor_names`, R/search.R) and shortlists those that look most alike (`sponsor_shortlist`, R/sponsor.R).",
    "The picker says which names denote the same organisation and which a connected one. When the stated name is an",
    "abbreviation that matches no listed name, the picker gives the expanded name, and code searches and asks once more.",
    "Code then counts the sponsor's earlier trials and failures (`sponsor_record`, R/sponsor.R)."),
  input = paste("`Sponsor as written in the plan:` followed by the name, then `Registry names:` and a numbered list with",
    "each name's registry class and its number of phase II cancer trials, or a line saying that no registry name shares a",
    "word with the stated one."),
  example = "for a real sponsor, because the sponsor of the example plan is fictional",
  source_note = sprintf("Built by scripts/export_skills.R. The names and counts come from a search of ClinicalTrials.gov on %s.", format(Sys.Date(), "%d %B %Y")),
  output = "The numbers of the matching names and of the related names, an expanded name or an empty string, and a one-sentence reason (`schema.json`).",
  checks = "Numbers outside the list are dropped (`pick_sponsor`, R/sponsor.R).",
  tested = "The instructions were tried with Claude Haiku 5.5, effort low, in ten calls, and with Claude Opus 5.5 on the example plan only.")
)
stopifnot(setequal(names(TEXT), names(SKILLS)))

# ---- writers ---------------------------------------------------------------------------
fence <- function(x) c("````text", x, "````")
user_blocks <- function(b) vapply(b$messages[[1]]$content, function(k) k$text, "")

skill_md <- function(n) {
  s <- SKILLS[[n]]; t <- TEXT[[n]]; b <- bodies[[n]]
  a <- tested_ag[[s$agent]]; words <- function(m, e) sprintf("%s, effort %s", m, e)
  c("---", paste0("name: ", n), sprintf("description: \"%s\"", gsub("\"", "\\\"", t$description, fixed = TRUE)), "metadata:",
    sprintf("  version: \"%s\"", s$version),
    sprintf("  app-default: \"%s\"", words(b$model, b$output_config$effort)),
    sprintf("  tested-with: \"%s%s\"", words(a$model, a$effort), if (is.null(t$earlier)) "" else sprintf(" (draft %s)", t$earlier)),
    sprintf("  max-tokens: \"%d\"", b$max_tokens), sprintf("  source: \"%s\"", s$source),
    "  generated-by: \"scripts/export_skills.R\"", "---", "",
    sprintf("# %s (draft %s)", t$title, s$version), "", t$role, "",
    "## How to call it", "",
    paste("Send the instructions below as the system prompt and the input as the user message, with structured output",
          sprintf("on: `output_config: {format: {type: \"json_schema\", schema: <schema.json>}, effort: \"%s\"}` and `max_tokens: %d`.",
                  b$output_config$effort, b$max_tokens),
          sprintf("The app builds the request in `claude_body()` (R/claude.R) and sends it to %s unless the user chooses another model.", model_name(b$model)),
          t$tested %||% sprintf("The instructions were tested with %s.", words(model_name(a$model), a$effort)),
          "Inside an agent, the file can be loaded as a skill instead: the agent then follows the instructions and returns the JSON object the schema describes."),
    "", "## Input", "", t$input, "", sprintf("`example-input.md` shows a request %s.", t$example %||% "built from the example plan"), "",
    "## Output", "", t$output, "",
    "## Checks code runs on the answer", "", paste("-", t$checks), "",
    if (!is.null(t$changes)) c(sprintf("## What draft %s changed", s$version), "", paste("-", t$changes), ""),
    if (!is.null(t$notes)) c("## Evidence for the notes on common mistakes", "",
      paste("The notes stand in the instructions below under \"Common mistakes\" and are kept in `R/agents_notes.R`, one row each. \"Expected\"",
            "marks a mistake that has not been seen in this project.", t$evidence), "", notes_table(t$notes), ""),
    "## Instructions", "", "The system prompt, verbatim:", "", fence(b$system[[1]]$text), "")
}

example_md <- function(n) {
  b <- bodies[[n]]; ub <- user_blocks(b)
  one <- function(title, ub) c(paste0("## ", title), "", unlist(lapply(seq_along(ub), function(i)
    c(sprintf("Block %d of the user message:", i), "", fence(ub[i]), ""))))
  c(sprintf("# Example request: %s", TEXT[[n]]$title), "",
    TEXT[[n]]$source_note %||% paste("Built by scripts/export_skills.R from the example plan (examples/example_synopsis_onc.txt) and the example",
          "dossier (examples/example_dossier.rds). The plan and its sponsor are fictional; candidate records and stop",
          "reasons come from ClinicalTrials.gov."), "",
    one(if (n == "precedent-adjudicator") "Request on a reason the wording check flagged" else "Request", ub))
}

dir.create(out, showWarnings = FALSE)
for (n in names(SKILLS)) {
  d <- file.path(out, n); dir.create(d, showWarnings = FALSE)
  writeLines(enc2utf8(skill_md(n)), file.path(d, "SKILL.md"), useBytes = TRUE)
  sch <- bodies[[n]]$output_config$format$schema
  if (!is.null(SKILLS[[n]]$schema)) stopifnot(identical(skill_schema_json(sch), skill_schema_json(SKILLS[[n]]$schema())))
  writeLines(skill_schema_json(sch), file.path(d, "schema.json"), useBytes = TRUE)
  writeLines(enc2utf8(example_md(n)), file.path(d, "example-input.md"), useBytes = TRUE)
}

ver <- vapply(SKILLS, function(s) s$version, "")
readme <- c("# Precedent agent skills", "",
  paste("The instructions of the seven agents in the Precedent workflow, one folder each, in the Agent Skills layout:",
        "`SKILL.md` (what the agent does, its input and output, the checks code runs on its answer, and its instructions",
        "verbatim), `schema.json` (the structured-output schema) and `example-input.md` (a request built from the example plan)."), "",
  "| Order | Skill | Draft | Reads | Returns |", "|---|---|---|---|---|",
  sprintf("| 1 | `precedent-profiler` | %s | The plan text | A profile with a quote behind every entry |", ver[["precedent-profiler"]]),
  sprintf("| 2 | `precedent-verifier` | %s | The plan text and the profile | Flags on the profile |", ver[["precedent-verifier"]]),
  sprintf("| 3 | `precedent-sponsor-picker` | %s | The plan's sponsor and registry names | The matching and related names |", ver[["precedent-sponsor-picker"]]),
  sprintf("| 4 | `precedent-matcher` | %s | The plan and one registered trial | Levels for tumour, line and biomarker; eligibility categories |", ver[["precedent-matcher"]]),
  sprintf("| 5 | `precedent-stop-labeller` | %s | A registered trial's stated reason for stopping | The reasons stated, with quotes |", ver[["precedent-stop-labeller"]]),
  sprintf("| 6 | `precedent-adjudicator` | %s | A stop reason that the labeller and code could not settle | The reasons stated, with quotes |", ver[["precedent-adjudicator"]]),
  sprintf("| 7 | `precedent-advisor` | %s | The finished dossier | Changes to the plan with steps, their evidence and strength |", ver[["precedent-advisor"]]), "",
  paste("The agents only read. Code ranks the candidates, turns the levels into weights, computes every rate, interval",
        "and contrast, and checks each answer: quotes are looked up in the text they cite, and the advisor's suggestions",
        "are checked against the dossier. Each `SKILL.md` names the R functions that do so, and says what the current",
        "draft changed and what it was tried on."), "",
  paste(sprintf("The app runs every agent on %s.", model_name(ag$matcher$model)), "The instructions of the matcher and the adjudicator were tested on that model;",
        "the other five were tested on Claude Haiku 5.5 or Claude Sonnet 5.5, which cost less. The header of each `SKILL.md` names both."), "",
  paste("The verifier and the adjudicator check other agents' work. Their instructions carry notes on common mistakes, kept in",
        "`R/agents_notes.R` with where each was seen; the judge of the matcher, which runs in tests only, has its own notes there.",
        "To add a mistake, add a row to that file and export again."), "",
  paste("The files are generated from the code by `Rscript scripts/export_skills.R`; edit the instructions in R/ and",
        "export again. `tests/testthat/test-skills.R` fails when a file no longer matches the instructions or schema",
        "the app sends."), "")
writeLines(readme, file.path(out, "README.md"), useBytes = TRUE)
cat("Wrote", length(SKILLS), "skills to", out, "\n")
print(data.frame(skill = names(SKILLS), model = vapply(bodies, function(b) b$model, ""),
                 instructions_chars = vapply(bodies, function(b) nchar(b$system[[1]]$text), 0),
                 example_chars = vapply(bodies, function(b) sum(nchar(user_blocks(b))), 0)), row.names = FALSE)
cat("Adjudicator example reason:", why_a, "\n")
