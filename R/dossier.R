# The precedent dossier for a planned phase II cancer trial (2026-12-19).
#   plan text -> profiler and verifier -> questions for the user -> trials of the condition group from
#   ClinicalTrials.gov (R/search.R) -> candidates (key-attribute ranking, R/ranking.R) -> matcher on target view 3 (drafts in use: DRAFTS, R/agents_onc_v4.R)
#   -> stop labels (labeller 2.4 workflow) -> dossier with the evidence tier, the pooled forecast in the background
#   -> questions for the user -> advisor draft 3.4 (what-if).
# Models read and explain; code computes every number and checks every quote.
# Consult rule (user, 2026-12-19): when a profile entry, a match or a stop label is not
# settled with confidence, the user is asked, and every answer is logged.


FIELD_LABELS_V3 <- c(purpose = "Trial purpose", mesh_term = "Condition term (MeSH)", indication = "Tumour and setting", line_of_therapy = "Line of therapy",
  biomarker = "Biomarker selection", eligibility = "Eligibility restrictions", intervention = "Intervention",
  phase = "Phase", comparator = "Comparator", masking = "Masking", primary_endpoint = "Primary endpoint",
  statistical_assumptions = "Statistical assumptions", enrollment = "Planned enrollment",
  accrual_months = "Accrual period (months)", sites = "Number of sites", countries = "Countries",
  sponsor_name = "Sponsor", sponsor_class = "Sponsor class", planned_start = "Planned start (YYYY-MM)",
  profile = "Whole profile")
KEY_FIELDS_V3 <- c("indication", "line_of_therapy", "biomarker")
field_label <- function(f) { x <- unname(FIELD_LABELS_V3[f]); ifelse(is.na(x), gsub("_", " ", f), x) }
ELIG_LABELS <- setNames(MODIFIABILITY$label[match(ELIG_CATEGORIES_V3, MODIFIABILITY$field)], ELIG_CATEGORIES_V3)

# Words for the category codes. The codes go to the agents and to the comparison with the registry;
# the pages and the report show the words. The profiler gives a sponsor INDUSTRY or OTHER, as the
# registry does; NIH_NETWORK is set by code (group_sponsor) or by the user.
VALUE_LABELS <- list(
  purpose = c(treatment = "Treatment", supportive_care = "Supportive care", prevention = "Prevention", screening = "Screening",
              diagnostic_or_imaging = "Diagnostic or imaging", other = "Something else, such as care delivery"),
  phase = c(PHASE2 = "Phase II", PHASE1_PHASE2 = "Phase I/II", PHASE2_PHASE3 = "Phase II/III"),
  comparator = c(none = "None (no control arm)", active = "Another treatment or standard of care", placebo = "Placebo", sham = "Sham procedure",
                 no_intervention = "No treatment", other = "Something else, such as another dose or schedule"),
  masking = c(NONE = "None (open label)", SINGLE = "Single blind", DOUBLE = "Double blind", TRIPLE = "Triple blind", QUADRUPLE = "Quadruple blind"),
  sponsor_class = c(INDUSTRY = "Industry", NIH_NETWORK = "NIH or cooperative group", OTHER = "Academic or non-profit"))
value_label <- function(f, v) { w <- VALUE_LABELS[[f]]; v <- .s(v); if (v %in% names(w)) w[[v]] else v }
value_choices <- function(f) c(setNames(names(VALUE_LABELS[[f]]), VALUE_LABELS[[f]]), "Not stated" = "NOT_STATED")
# The agents write codes in their notes ("A university, so OTHER"); the user reads the words. Used on
# text an agent wrote, never on a passage quoted from the plan.
.mid <- function(x) ifelse(grepl("^[A-Z][A-Z]", x), x, paste0(tolower(substr(x, 1, 1)), substring(x, 2)))
plain_codes <- function(text, f = "") {
  w <- VALUE_LABELS[[f]]; w <- w[names(w) == toupper(names(w))]
  l <- c(w, NOT_STATED = "not stated", FIELD_LABELS_V3[grepl("_", names(FIELD_LABELS_V3))], ELIG_LABELS[grepl("_", names(ELIG_LABELS))])
  for (k in names(l)) text <- gsub(paste0("\\b", k, "\\b"), .mid(l[[k]]), text, perl = TRUE)
  text
}

# ---- 1. profile and its questions ---------------------------------------------------
# `agents`: the model and effort of every step (R/models.R); Opus 5.5 throughout unless the user chose others.
# `drafts`: the instructions of the profiler and the checker (R/agents_onc_v4.R). Flags the checker withdrew are dropped.
profile_plan <- function(synopsis, agents = PRECEDENT$agents, drafts = DRAFTS) {
  p <- agents$profiler; v <- agents$verifier; dp <- drafts$profiler; dv <- drafts$verifier
  r <- claude_run(dp$agent, list(list(body = profiler_body_v33(synopsis, p$model, p$effort, dp$system), read = 1L,
                                      mock = function() mock_profile_v3(synopsis))))[[1]]
  if (!isTRUE(r$ok)) stop("Profiler failed: ", r$error %||% "unknown error")
  prof <- profile_v33_normalize(r$parsed)
  vr <- claude_run(dv$agent, list(list(body = dv$body(prof, synopsis, v$model, v$effort, dv$system), read = 1L,
                                       mock = function() mock_verifier_v3(prof, synopsis))))[[1]]
  fx <- if (isTRUE(vr$ok)) apply_verifier_fixes_v3(prof, standing_flags(vr$parsed$flags), synopsis) else list(profile = prof, log = NULL)
  fx$profile <- group_sponsor(unmap_enums(fx$profile))
  list(profile = fx$profile, source = synopsis, agents = agents[c("profiler", "verifier")], verifier_log = fx$log, verifier_ok = isTRUE(vr$ok),
       questions = compile_questions(fx$profile, synopsis, fx$log, isTRUE(vr$ok)))
}

PURPOSE_NOTE_RX <- c(supportive_care = "supportive[ _]care", prevention = "\\bprevention\\b", screening = "\\bscreening\\b",
                     diagnostic_or_imaging = "diagnostic[ _/]?(or[ _])?imaging")

# A category entry the normaliser could not map (masking "Open label (no masking)") would show
# as the first choice of its list and be stored as a user edit. It is set to NOT_STATED, its
# text kept in the note, and put to the user.
unmap_enums <- function(p, enums = ENUM_V33) {
  for (f in intersect(names(enums), names(p))) {
    v <- .s(p[[f]]$value, "NOT_STATED")
    if (!v %in% c(enums[[f]], "NOT_STATED")) {
      p[[f]]$unmapped <- v; p[[f]]$value <- "NOT_STATED"
      p[[f]]$note <- trimws(paste(.s(p[[f]]$note), sprintf("Value given: \u201c%s\u201d, not one of the categories.", v)))
    }
  }
  p
}

# The sponsor's group as code compares it (sponsor_type, R/registry.R). The profiler knows INDUSTRY and
# OTHER only, so a cooperative group or the NIH, found by its name, is set here: the user sees and can
# change the group that enters the comparison.
group_sponsor <- function(p) {
  nm <- .s(p$sponsor_name$value, "NOT_STATED"); v <- .s(p$sponsor_class$value)
  if (nm %in% c("NOT_STATED", "") || v == "NIH_NETWORK" || identical(p$sponsor_class$status, "user")) return(p)
  if (identical(sponsor_type(v, nm), "nih_network")) {
    p$sponsor_class$value <- "NIH_NETWORK"
    if (!identical(p$sponsor_class$status, "stated")) p$sponsor_class$status <- "inferred"
    p$sponsor_class$note <- "Recognised by its name as a cooperative group or part of the NIH."
  }
  p
}

# A checker flag that suggests the entry as it already stands leaves the user nothing to decide
# ("Nothing to correct. Its suggestion: NOT_STATED"). "unsupported" is about the passage quoted, so it
# is kept, unless the entry is empty.
# Draft 3.4 writes "Remove: " and the criterion for a listed restriction that does not count; with
# nothing to remove, Sonnet 5.5 once wrote "Remove: none".
flag_changes_nothing <- function(p, field, problem, suggestion) {
  if (field == "eligibility" && grepl("^\\s*(remove:\\s*)?(none|nothing)\\W*$", .s(suggestion), ignore.case = TRUE)) return(TRUE)
  e <- p[[field]]; v <- if (is.list(e)) .s(e$value) else .s(e)
  if (field == "sponsor_class") suggestion <- .s(group_sponsor(list(sponsor_name = p$sponsor_name, sponsor_class = list(value = suggestion)))$sponsor_class$value)
  same <- nzchar(v) && tolower(norm_ws(v)) == tolower(norm_ws(.s(suggestion)))
  same && (problem != "unsupported" || v == "NOT_STATED")
}
MULTICENTER_RX <- "multi[- ]?(cent(er|re)|site|institution)"

# One question per field: a quote code could not find, an inferred value, a missing
# patient-pool entry, one site for a trial its text calls multicenter, or a checker flag
# that was not applied automatically.
compile_questions <- function(p, source, vlog = NULL, verifier_ok = TRUE) {
  q <- list()
  add <- function(field, text) q[[length(q) + 1]] <<- data.frame(field = field, text = text, stringsAsFactors = FALSE)
  qt <- profile_v3_quotes(p, source)
  for (i in which(!qt$ok)) add(qt$field[i], sprintf("The passage quoted was not found in your text: \u201c%s\u201d.", qt$quote[i]))
  for (f in ENTRY_FIELDS_V33) if (identical(p[[f]]$status, "inferred"))
    add(f, sprintf("Inferred, not stated: %s", if (nzchar(.s(p[[f]]$note))) plain_codes(.s(p[[f]]$note), f) else "no reason given."))
  # A purpose whose note names a non-treatment purpose other than the value is put to the
  # user: in the draft 3.3 check Haiku wrote "treatment" with a note saying supportive care,
  # and "other" with a note saying diagnostic or imaging. Notes on non-treatment trials often
  # say "no anticancer treatment", so treatment itself is not looked for.
  pu <- .s(p$purpose$value, "NOT_STATED"); pn <- tolower(.s(p$purpose$note))
  named <- names(PURPOSE_NOTE_RX)[vapply(PURPOSE_NOTE_RX, function(r) grepl(r, pn, perl = TRUE), TRUE)]
  named <- setdiff(named, pu)
  if (pu %in% PURPOSE_V33 && length(named))
    add("purpose", sprintf("The entry says %s, but the profiler's note names %s. Which is the trial's purpose?", gsub("_", " ", pu), paste(gsub("_", " ", named), collapse = " or ")))
  for (f in names(ENUM_V33)) if (!is.null(p[[f]]$unmapped))
    add(f, sprintf("The profiler wrote \u201c%s\u201d, which is not one of the categories. Choose one.", p[[f]]$unmapped))
  for (f in KEY_FIELDS_V3) if (identical(.s(p[[f]]$value), "NOT_STATED"))
    add(f, "Your text does not state this entry. Enter it, or confirm that the plan sets no requirement.")
  # Of 61 phase II cancer trials not yet recruiting whose text says multicenter, 25 listed one site (registry, 2026-12-22).
  if (.num_or_na(.s(p$sites$value)) %in% 1 && grepl(MULTICENTER_RX, tolower(source), perl = TRUE))
    add("sites", paste0("Your text calls the trial multicenter, but this entry is 1 site.",
                        if (grepl("(^|\n)Number of sites: 1(\n|$)", source)) " A registry record may list only its first site so far." else "",
                        " Enter the planned number, or clear the box if it is not decided."))
  if (!is.null(vlog)) for (i in which(!vlog$accepted)) {
    f <- vlog$field[i]
    if (flag_changes_nothing(p, f, vlog$problem[i], vlog$corrected_value[i])) next
    add(f, sprintf("The checker flagged %s: %s%s", gsub("_", " ", vlog$problem[i]), plain_codes(vlog$explanation[i], f),
                   if (nzchar(vlog$corrected_value[i])) sprintf(" Its suggestion: \u201c%s\u201d.", plain_codes(vlog$corrected_value[i], f)) else ""))
  }
  if (!verifier_ok) add("profile", "The checker could not read the profile; check every entry against your text.")
  if (!length(q)) return(data.frame(id = character(), field = character(), question = character(), stringsAsFactors = FALSE))
  q <- do.call(rbind, q)
  out <- do.call(rbind, lapply(split(q, factor(q$field, unique(q$field))), function(g)
    data.frame(field = g$field[1], question = paste(unique(g$text), collapse = " "), stringsAsFactors = FALSE)))
  out$id <- paste0("p_", out$field)
  rownames(out) <- NULL
  out[, c("id", "field", "question")]
}

# ---- plan from a registered trial (NCT input) ------------------------------------------
# The record as the matcher reads candidates, without status, results or stop reason, plus what a
# plan states: detailed description, primary outcomes, sponsor, countries, number of sites and start
# month. Enrollment is taken only while the registry marks it ESTIMATED, which is the planned number:
# a finished trial reports its actual enrollment, which reflects the outcome. It enters no weight.
# Sites are the record's current list. `full = FALSE` leaves out the detailed description, primary
# outcomes and enrollment: the text of the ground-truth runs of 2026-12-20, whose readings are cached.
NCT_PLAN_FIELDS <- c("LeadSponsorName", "LocationCountry", "LocationFacility", "StartDate", "DetailedDescription",
                     "PrimaryOutcomeMeasure", "PrimaryOutcomeDescription", "PrimaryOutcomeTimeFrame", "EnrollmentCount", "EnrollmentType")
nct_plan_text <- function(nct, full = TRUE) {
  s <- ctgov_fetch_ids(nct, c(CTGOV_TEXT_FIELDS, NCT_PLAN_FIELDS))
  if (!length(s)) stop("ClinicalTrials.gov returned no record for ", nct, ".")
  nct_record_text(s[[1]], nct, full)
}
nct_record_text <- function(s, nct, full = TRUE) {
  ps <- s$protocolSection
  loc <- ps$contactsLocationsModule$locations %||% list()
  ctry <- unique(.pluck_chr(loc, "country")); fac <- unique(.pluck_chr(loc, "facility"))
  sponsor <- .s(ps$sponsorCollaboratorsModule$leadSponsor$name, ""); start <- .s(ps$statusModule$startDateStruct$date, "")
  dd <- if (full) .s(ps$descriptionModule$detailedDescription) else ""; bs <- .s(ps$descriptionModule$briefSummary)
  if (nzchar(bs) && startsWith(dd, bs)) dd <- trimws(substring(dd, nchar(bs) + 1))   # some records repeat the summary there
  po <- if (full) vapply(ps$outcomesModule$primaryOutcomes %||% list(), function(o) paste0("- ", norm_ws(.s(o$measure)),
    if (nzchar(.s(o$timeFrame))) paste0(" [time frame: ", norm_ws(.s(o$timeFrame)), "]"), if (nzchar(.s(o$description))) paste0(": ", norm_ws(.s(o$description)))), "")
  en <- ps$designModule$enrollmentInfo
  extra <- c(if (nzchar(dd)) paste0("Detailed description: ", dd),
             if (length(po)) paste(c("Primary outcomes:", po), collapse = "\n"),
             if (nzchar(sponsor)) paste0("Sponsor: ", sponsor),
             if (length(ctry)) paste0("Countries: ", paste(ctry, collapse = "; ")),
             if (length(fac)) paste0("Number of sites: ", length(fac)),
             if (full && identical(.s(en$type), "ESTIMATED") && nzchar(.s(en$count))) paste0("Planned enrollment: ", .s(en$count)),
             if (nzchar(start)) paste0("Start: ", start))
  list(nct = nct, text = paste(c(format_trial_text(s), extra), collapse = "\n"),
       start = suppressWarnings(as.Date(if (nchar(start) == 7) paste0(start, "-01") else start)))
}

# The registry as it could be read at an earlier date, as in the evaluation: the at-risk
# set and the outcomes are derived again at that date. Records keep their current fields.
registry_as_of <- function(reg, as_of) {
  reg$as_of <- as.Date(as_of)
  reg$trials <- derive_outcomes(reg$trials, reg$as_of)
  reg$trials$y <- outcome_y(reg$trials)
  reg
}

# ---- 2. the dossier ------------------------------------------------------------------
# `reg`: the trials of the condition group (search_group, R/search.R).
# `n_reads`: matcher reads per candidate; a second read finds disagreements to ask about.
# `exclude`: NCT numbers never offered as candidates (the registered trial a plan came from).
# `start_years`: the precedent era, c(from, to) in calendar years (R/era.R); NA `to` is the latest
# start year whose window has closed, and NULL keeps every year.
run_dossier <- function(reg, profile, group_id, synopsis = "", n_candidates = 20, n_reads = 1,
                        sponsor_pick = NULL, progress = function(...) NULL, exclude = character(0),
                        start_years = c(PRECEDENT$start_year_from, NA), agents = PRECEDENT$agents, drafts = DRAFTS) {
  t0 <- Sys.time()
  start_years <- resolve_start_years(start_years, reg$as_of)
  as_of0 <- reg$as_of   # a look-back date (registry_as_of) must survive the label refresh below
  progress("Matching the sponsor to the registry", 0.02, "")
  sp <- agents$sponsor
  if (is.null(sponsor_pick)) sponsor_pick <- pick_sponsor(.val(profile, "sponsor_name"), reg, sp$model, sp$effort)
  if (!is.null(reg$sponsors)) reg <- with_sponsors(reg, c(sponsor_pick$matches, .val(profile, "sponsor_name")))
  progress("Ranking the condition group", 0.05, "")
  plan <- plan_from_profile(profile, reg, group_id, sponsor_pick$matches)
  plan$sponsor_pick <- sponsor_pick[c("name", "matches", "related", "reason")]
  # A plan copied from a registered trial must not find itself: NCT numbers named in the plan are left out.
  self <- unique(c(exclude, regmatches(synopsis, gregexpr("NCT[0-9]{8}", synopsis))[[1]]))
  rc <- retrieve_candidates(reg, plan, n_candidates, profile, exclude = self, start_years = start_years)
  if (!nrow(rc$cand)) stop(sprintf("No trial of this condition group that started %s has a closed four-year window and a known outcome.",
                                   if (is.null(start_years)) "in any year" else paste("from", start_years_label(start_years))))

  progress("Fetching the candidate records", 0.08, sprintf("%d records", nrow(rc$cand)))
  rc <- complete_candidates(rc, plan, reg)
  texts <- fetch_candidate_texts(rc$cand$nct, keep = is.null(reg$sponsors))

  m <- agents$matcher
  target_text <- target_text_v3(profile)
  tcats <- profile_elig_categories(profile)
  ci <- match(names(texts), rc$cand$nct)
  cand_age <- setNames(age_restricted(rc$cand$min_age[ci], rc$cand$max_age[ci]), names(texts))
  chunks <- split(names(texts), ceiling(seq_along(texts) / PRECEDENT$max_parallel))
  readings <- NULL
  for (k in seq_along(chunks)) {
    progress("Matcher reading candidates", 0.12 + 0.7 * (k - 1) / length(chunks),
             sprintf("%d of %d candidates", length(unlist(chunks[seq_len(k - 1)])), length(texts)))
    r <- run_matcher_v4(target_text, tcats, texts[chunks[[k]]], cand_age, reads = seq_len(n_reads),
                        model = m$model, effort = m$effort, agent = drafts$matcher$agent, system = drafts$matcher$system)
    attr(r, "parsed") <- NULL
    readings <- rbind(readings, r)
  }

  progress("Labeller reading stop reasons", 0.85, "")
  stopped <- rc$cand[rc$cand$stopped_in_window & rc$cand$label_source %in% "keyword rule", ]
  labels <- NULL
  if (nrow(stopped)) {
    l <- agents$labeller; a <- agents$adjudicator
    labels <- run_label_workflow(stopped$nct, stopped$why_stopped, l$model, l$effort, a$model, a$effort, adj_draft = drafts$adjudicator)
    ok <- !is.na(labels$category)
    if (any(ok)) reg <- refresh_labels(reg, data.frame(nct = labels$nct[ok], why_hash = labels$why_hash[ok],
      category = labels$category[ok], subreason = labels$subreason[ok], quote = labels$quote[ok],
      quote_ok = labels$quotes_ok[ok], model = labels$model[ok],
      prompt_version = ifelse(labels$source[ok] == "adjudicator", paste0("adjudicator_v", drafts$adjudicator$version), "labeller_v2.4"),
      labelled_at = format(Sys.time(), "%Y-%m-%d %H:%M:%S"), stringsAsFactors = FALSE))
    # refresh_labels re-derives outcomes at the registry date; restore a look-back date
    if (!identical(reg$as_of, as_of0)) reg <- registry_as_of(reg, as_of0)
  }

  progress("Pooling", 0.95, "")
  base <- base_rates(reg, group_id, start_years)
  cand <- rc$cand   # with the labels and outcomes after the labeller
  lab <- c("category", "subreason", "label_source", "stop_date", "stopped_in_window", "y_recruit", "y_missing", "y")
  cand[lab] <- reg$trials[match(cand$nct, reg$trials$nct), lab]
  state <- list(
    meta = list(product = "Precedent", version = PRECEDENT$version, scope = "phase II oncology dossier",
                agents = agents, prompts = c(vapply(drafts[c("profiler", "verifier", "matcher")], `[[`, "", "version"), target_view = "3", labeller = "2.4",
                                             adjudicator = drafts$adjudicator$version, advisor = SKILLS[["precedent-advisor"]]$version),
                llm_mode = PRECEDENT$llm_mode, as_of = as.character(reg$as_of), registry_timestamp = reg$meta[["data_timestamp"]],
                created = format(Sys.time(), "%Y-%m-%d %H:%M:%S"), n_reads = n_reads, n_candidates = n_candidates,
                start_years = start_years, search = reg$search,
                ranking = rc$method, rank_weights = as.list(RANK_WEIGHTS), theta = as.list(THETA),
                dropped_attributes = PRECEDENT$drop_attrs, window_years = PRECEDENT$window_years,
                interval = PRECEDENT$interval, tier_level = PRECEDENT$tier_level, tier_widths = as.list(PRECEDENT$tier_widths)),
    synopsis = synopsis, profile = profile, plan = plan, counts = rc$counts, base = base,
    cand = cand, code_D = rc$D, rank_scores = rc$rank_scores, readings = readings, texts = texts, labels = labels,
    group_trials = group_ncts(reg, group_id),   # the trials searched that day, for a later check of the ranking
    overrides = list(excluded = character(0), levels = NULL, log = NULL), answered = character(0), consult_log = NULL,
    seconds = NA_real_)
  state <- refresh_dossier(state)
  state$seconds <- as.numeric(difftime(Sys.time(), t0, units = "secs"))
  progress("Done", 1, "")
  state
}

# Level in words; two reads that differ give a range.
level_word <- function(d) ifelse(is.na(d), "not read", ifelse(d == 0, "same", ifelse(d == 0.5, "adjacent",
  ifelse(d == 1, "different", ifelse(d < 0.5, "same or adjacent", "adjacent or different")))))

# Eligibility categories per candidate: those found in at least half of the valid reads.
.cand_elig_cats <- function(readings, ncts) vapply(ncts, function(n) {
  r <- readings[readings$nct == n & readings$attr == "elig" & !is.na(readings$categories), ]
  if (!nrow(r)) return(NA_character_)
  cs <- strsplit(r$categories, ";", fixed = TRUE); tab <- table(unlist(cs))
  paste(sort(names(tab)[tab >= nrow(r) / 2]), collapse = ";")
}, "")

# Recomputes the pooling, the dossier columns, the evidence and the open questions.
refresh_dossier <- function(state) {
  # Outcomes follow the current stop dating, also in a dossier saved under an older rule.
  state$cand <- stop_outcomes(state$cand)
  state$cand$y <- outcome_y(state$cand)
  state$result <- compute_pool(state)
  t <- state$result$trials
  t$elig_cats <- .cand_elig_cats(state$readings, t$nct)
  rd <- state$readings[state$readings$attr %in% c("ind", "line", "bio"), ]
  for (a in c("ind", "line", "bio")) {
    jc <- tapply(rd$settled[rd$attr == a] %in% "judgment_call", rd$nct[rd$attr == a], any)
    t[[paste0("jc_", a)]] <- unname(jc[t$nct]) %in% TRUE
  }
  if (!is.null(state$rank_scores)) {
    k <- match(t$nct, state$rank_scores$nct)
    t$rank_score <- round(key_attribute_rank_score(state$rank_scores[k, names(RANK_WEIGHTS)]), 2)
  }
  if (!is.null(state$labels)) {
    k <- match(t$nct, state$labels$nct)
    t$label_rule_flags <- state$labels$rule_flags[k]
  }
  ov <- state$overrides$levels
  t$user_rated <- if (is.null(ov)) "" else vapply(t$nct, function(n) paste(ov$attr[ov$nct == n], collapse = ","), "")
  # Attributes with no valid read count as 0.5 in the weights; the dossier says "not read".
  sr <- summarise_reads(state$readings)
  for (a in LLM_ATTRS) {
    nv <- sr$n_valid[sr$attr == a][match(t$nct, sr$nct[sr$attr == a])]
    t[[paste0("read_", a)]] <- (!is.na(nv) & nv > 0) | grepl(a, t$user_rated, fixed = TRUE)
  }
  state$failed_calls <- length(unique(paste(state$readings$nct, state$readings$read)[!is.na(state$readings$error)]))
  # Evidence tier (user decision 2026-12-19): close precedents counted once each, not the
  # pooling weights, which design differences shrink to a median of 0.045 even for close
  # trials. Close: tumour and setting, and line, rated same or adjacent (median of valid
  # reads, or the user's level). Stops with no usable reason are left out, as the outcome
  # is missing.
  t$close <- t$read_ind & t$read_line & t$d_ind <= 0.5 & t$d_line <= 0.5
  state$result$trials <- t
  cl <- close_precedents(t)
  fam <- outcome_group_of(cl)$family
  state$evidence <- list(overall = precedent_rate(cl$weight, cl$y), breakdown = if (nrow(cl)) outcome_breakdown(cl) else NULL,
                         n_read = sum(t$included), n_close = nrow(cl), n_failed = sum(cl$y >= 1),
                         n_stopped = sum(!is.na(cl$category)), n_completed = sum(cl$status %in% "COMPLETED"),
                         n_other_stop = sum(fam == "other"), n_late = sum(fam == "late"), n_open = sum(fam == "open"),
                         n_no_reason = sum(t$included & t$close & t$outcome %in% "Stopped, no usable reason"))
  state$questions <- dossier_questions(state)
  state
}

# ---- 3. questions after matching and labelling --------------------------------------
LABEL_ANSWERS <- c(
  "recruitment|eligible_pool" = "Recruitment: too few eligible patients",
  "recruitment|competition" = "Recruitment: competing trials or treatments",
  "recruitment|site_operational" = "Recruitment: site or operational problems",
  "recruitment|no_detail" = "Recruitment: no detail given",
  "safety|not_applicable" = "Safety",
  "efficacy_futility|not_applicable" = "Efficacy or futility",
  "business_strategic|not_applicable" = "Strategy or business",
  "other|operational" = "Other: supply, staff, logistics, regulatory or protocol",
  "other|retention" = "Other: participants withdrew after enrolling",
  "other|earlier_phase" = "Other: an earlier phase did not progress",
  "other|unclear" = "Other: points to a reason without stating it",
  "no_usable_reason|not_applicable" = "No usable reason")

# Match questions: a judgment call by the matcher, or reads that disagree. Label
# questions: the adjudicator overruled the labeller on a text the rule check flagged,
# the workflow could not settle the label, or the label is other/unclear. Only for the
# precedents shown first, most similar first, at most `cap` in all.
dossier_questions <- function(state, n_show = PRECEDENT$dossier_show, cap = PRECEDENT$consult_cap) {
  t <- state$result$trials
  inc <- t[t$included, ]; inc <- inc[order(-inc$weight), ]
  shown <- head(inc$nct, n_show); w <- setNames(inc$weight, inc$nct)
  out <- list()
  rd <- state$readings[state$readings$attr %in% c("ind", "line", "bio") & state$readings$nct %in% shown, ]
  for (g in split(rd, list(rd$nct, rd$attr), drop = TRUE)) {
    lv <- unique(g$level[!is.na(g$level) & g$level != "not_reported"])
    jc <- g$settled %in% "judgment_call"
    if (!any(jc) && length(lv) <= 1) next
    qs <- g$question[jc & nzchar(g$question)]
    text <- if (length(qs)) qs[1] else sprintf("The reads disagree (%s). Which level fits your plan?", paste(lv, collapse = " against "))
    d <- t[[paste0("d_", g$attr[1])]][t$nct == g$nct[1]]
    out[[length(out) + 1]] <- data.frame(id = paste0("m_", g$nct[1], "_", g$attr[1]), stage = "match", nct = g$nct[1],
      attr = g$attr[1], weight = w[[g$nct[1]]], current = level_word(d), question = text,
      context = paste(unique(g$reason[nzchar(g$reason)]), collapse = " | "), stringsAsFactors = FALSE)
  }
  lab <- state$labels
  if (!is.null(lab) && nrow(lab)) {
    lab <- lab[lab$nct %in% shown, ]
    flip <- nzchar(lab$rule_flags %||% "") & !is.na(lab$adj_category) & !is.na(lab$lab_category %||% NA) &
            lab$adj_category != (lab$lab_category %||% lab$adj_category)
    doubt <- lab$source %in% "unresolved" | flip | (lab$category %in% "other" & lab$subreason %in% "unclear")
    for (i in which(doubt)) {
      n <- lab$nct[i]; tt <- t[t$nct == n, ]
      why <- if (lab$source[i] %in% "unresolved") "The labelling workflow could not settle the reason."
             else if (flip[i]) sprintf("The labeller read %s and the adjudicator %s.", gsub("_", " ", lab$lab_category[i]), gsub("_", " ", lab$adj_category[i]))
             else "The stated reason points to a cause without naming it."
      out[[length(out) + 1]] <- data.frame(id = paste0("l_", n), stage = "label", nct = n, attr = "label",
        weight = w[[n]], current = paste(tt$category, tt$subreason %||% "", sep = "|"),
        question = paste(why, "Which reason fits the stated text?"),
        context = .s(tt$why_stopped), stringsAsFactors = FALSE)
    }
  }
  if (!length(out)) return(NULL)
  q <- do.call(rbind, out)
  q <- q[!q$id %in% state$answered, ]
  if (!nrow(q)) return(NULL)
  q <- q[order(-q$weight), ]
  rownames(q) <- NULL
  left <- cap - length(state$answered)   # the cap holds for the whole dossier, not for each round
  if (left <= 0) return(NULL)
  head(q, left)
}

# `answer`: a level (same, adjacent, different) for a match question, a LABEL_ANSWERS
# key for a label question, or "keep" to confirm the current reading. Logged in the
# state and in cache/consult_log.csv, so answers that recur can become rules.
answer_question <- function(state, qrow, answer, note = "") {
  before <- qrow$current
  if (!identical(answer, "keep")) {
    if (qrow$stage == "match") {
      state <- apply_override(state, qrow$nct, "level", qrow$attr, answer, reason = paste("User answer:", note))
    } else {
      p <- strsplit(answer, "|", fixed = TRUE)[[1]]
      i <- match(qrow$nct, state$cand$nct); c <- state$cand
      c$category[i] <- p[1]; c$subreason[i] <- p[2]; c$label_source[i] <- "user"
      c$y_recruit[i] <- as.numeric(c$stopped_in_window[i] & p[1] == "recruitment")
      c$y_missing[i] <- c$stopped_in_window[i] & p[1] == "no_usable_reason"
      c$y[i] <- if (c$y_missing[i] %in% TRUE) NA_real_ else c$y_recruit[i]
      state$cand <- c
    }
  }
  row <- data.frame(time = format(Sys.time(), "%Y-%m-%d %H:%M:%S"), stage = qrow$stage, nct = qrow$nct, attr = qrow$attr,
                    question = qrow$question, before = before, answer = answer, note = note, stringsAsFactors = FALSE)
  state$consult_log <- rbind(state$consult_log, row)
  real <- PRECEDENT$llm_mode == "live" && !identical(Sys.getenv("PRECEDENT_CHEAP"), "1") && !isTRUE(state$meta$example) &&
    !identical(Sys.getenv("PRECEDENT_TEST"), "1")   # scripts/app_test.R --live gives scripted answers
  f <- file.path(PRECEDENT$cache_dir, if (real) "consult_log.csv" else "consult_log_test.csv")
  dir.create(dirname(f), showWarnings = FALSE, recursive = TRUE)
  utils::write.table(row, f, sep = ",", row.names = FALSE, col.names = !file.exists(f), append = file.exists(f))
  state$answered <- c(state$answered, qrow$id)
  refresh_dossier(state)
}

# Exclusions and level overrides from the dossier screen, logged as in the forecast draft.
dossier_override <- function(state, ...) refresh_dossier(apply_override(state, ...))

# Close precedents with a known outcome, each with weight 1: the unit of the evidence
# tier and of the what-if contrasts.
close_precedents <- function(t) {
  cl <- t[t$included & t$close %in% TRUE & !(t$outcome %in% "Stopped, no usable reason"), ]
  if (is.null(cl$n_sites)) cl$n_sites <- cl$sites
  cl$weight <- rep(1, nrow(cl))
  cl
}

# ---- 4. advisor --------------------------------------------------------------------
# The advisor lists every included precedent, most similar first; contrasts use the
# close precedents only.
advisor_precedents <- function(state) {
  t <- state$result$trials
  t <- t[t$included, ]
  if (is.null(t$n_sites)) t$n_sites <- t$sites
  t
}

# The plan's restrictions in the words of the profile, by category.
profile_elig_text <- function(p) {
  it <- p$eligibility$items %||% list()
  vapply(split(vapply(it, function(i) .s(i$criterion), ""), vapply(it, function(i) .s(i$category), "")), paste, "", collapse = "; ")
}
dossier_target <- function(state) list(elig_cats = profile_elig_categories(state$profile), elig_text = profile_elig_text(state$profile),
  masked = state$plan$masked, comparator = state$plan$comparator, sites = state$plan$sites, regions = state$plan$regions)

dossier_contrasts <- function(state) whatif_contrasts(close_precedents(state$result$trials), dossier_target(state))

# What the advisor reads beside the counts: for a restriction, the passage each precedent on the
# planned side has on record, closest first. `texts` are the records, where code looks up what
# the advisor quotes.
contrast_passages <- function(state, r) {
  if (!r$field %in% profile_elig_categories(state$profile)) return(NULL)
  t <- state$result$trials; n <- strsplit(r$planned_ncts, ";", fixed = TRUE)[[1]]
  restriction_passages(state$readings, r$field, n[order(-t$weight[match(n, t$nct)])], state$texts)
}
advisor_evidence <- function(state, ctr) {
  if (is.null(ctr)) return(NULL)
  list(passages = setNames(lapply(seq_len(nrow(ctr)), function(i) contrast_passages(state, ctr[i, ])), ctr$id), texts = state$texts)
}

# Code decides whether the advisor is called (user decision 2026-12-20). It is called only when
# a contrast is at least indicative on both sides and favours a change to a changeable field, and
# it reads only those contrasts. When none qualifies no call is made; when the qualifying contrasts
# are those of the previous run (`prev`), the earlier advice stands, rechecked against the current
# dossier, and no call is made. `status`: called, kept or not_called.
run_dossier_advisor <- function(state, prev = NULL, agents = PRECEDENT$agents) {
  prec <- advisor_precedents(state); target <- dossier_target(state)
  ctr <- dossier_contrasts(state)
  plan_fields <- c(setdiff(PROFILE_FIELDS_V3, "eligibility"), target$elig_cats)
  ok <- advisable_contrasts(ctr, intersect(modifiable_fields(), plan_fields))
  res <- list(contrasts = ctr, advisable = ok, key = contrast_key(ok), cost = 0)
  if (is.null(ok)) return(c(res, list(status = "not_called", out = NULL, check = NULL, table = NULL)))
  ev <- advisor_evidence(state, ok)
  if (!is.null(prev$out) && identical(prev$key, res$key)) {
    chk <- check_advisor(prev$out, state$synopsis, prec, ok, plan_fields, ev)
    return(c(res, list(status = "kept", out = prev$out, check = chk, table = render_advisor(chk, ok))))
  }
  inp <- advisor_input(profile_text_v3(state$profile), plan_fields, prec, ok, state$evidence$overall,
                       state$evidence$breakdown %||% data.frame(outcome = "No close precedents", share = NA, trials = 0),
                       memory = advisor_memory_text(state), guidance_fields = ok$field, evidence = ev)
  a <- agents$advisor
  out <- run_advisor(inp, plan_fields, ok, model = a$model, effort = a$effort)
  chk <- check_advisor(out, state$synopsis, prec, ok, plan_fields, ev)
  c(res, list(status = "called", out = out, check = chk, table = render_advisor(chk, ok)))
}

# Rough live cost of a run, for the estimate shown before it starts.
dossier_cost_estimate <- function(n_cand, n_reads, stop_share = 0.15, agents = PRECEDENT$agents) {
  cc <- function(s) call_cost(s, agents)
  n_cand * n_reads * cc("matcher") + n_cand * stop_share * (cc("labeller") + 0.5 * cc("adjudicator"))
}

# Everything needed to rebuild the numbers without calling a model.
export_dossier <- function(state) {
  x <- state; x$texts <- NULL; x$cand <- NULL
  jsonlite::toJSON(x, auto_unbox = TRUE, null = "null", na = "null", digits = NA, pretty = TRUE,
                   dataframe = "rows", Date = "ISO8601")
}
