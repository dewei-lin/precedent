# What-if support for the advisor. Code decides which fields can change,
# computes how much evidence the precedents carry and the contrasts between
# precedents that share a feature of the plan and those that differ, assembles
# everything the advisor reads, and checks what the advisor writes.

# ---- published guidance the advisor may cite ----------------------------------
# Each text paraphrases a source that was opened and checked on 2026-12-19:
# the FDA guidance list of the Oncology Center of Excellence (titles, status,
# dates), the full text of the FDA brain metastases guidance, and the abstracts
# of Kim et al. (2017, 2021). Where only the title of a guidance was checked,
# the text says no more than the title.
GUIDANCE <- data.frame(
  id = c("G_brain_mets", "G_organ", "G_infection", "G_prior_malignancy", "G_min_age",
         "G_performance_status", "G_washout", "G_available_therapy"),
  fields = c("cns_metastases", "organ_function", "infection", "prior_or_concurrent_disease", "age",
             "performance_status", "washout", "line_of_therapy"),
  source = c("FDA, Cancer Clinical Trial Eligibility Criteria: Brain Metastases, final guidance, July 2020; Kim et al. 2017, J Clin Oncol, doi 10.1200/JCO.2017.73.7916",
             "FDA, Cancer Clinical Trial Eligibility Criteria: Patients with Organ Dysfunction or Prior or Concurrent Malignancies, final guidance, July 2020; FDA, Laboratory Values, final guidance, July 2026; Kim et al. 2017",
             "FDA, Cancer Clinical Trial Eligibility Criteria: Patients with HIV, Hepatitis B Virus, or Hepatitis C Virus Infections, final guidance, July 2020; Kim et al. 2017",
             "FDA, Patients with Organ Dysfunction or Prior or Concurrent Malignancies, final guidance, July 2020; Kim et al. 2017",
             "FDA, Minimum Age Considerations for Inclusion of Pediatric Patients, final guidance, July 2020; Kim et al. 2017",
             "FDA, Cancer Clinical Trial Eligibility Criteria: Performance Status, final guidance, July 2026; Kim et al. 2021, Clin Cancer Res, doi 10.1158/1078-0432.CCR-20-3852",
             "FDA, Cancer Clinical Trial Eligibility Criteria: Washout Periods and Concomitant Medications, final guidance, July 2026; Kim et al. 2021",
             "FDA, Cancer Clinical Trial Eligibility Criteria: Available Therapy in Non-Curative Settings, final guidance, July 2022"),
  text = c("Patients with treated or stable brain metastases should be included unless there is a strong rationale to exclude them, and inclusion should not depend on whether the drug is predicted to cross the blood-brain barrier. Patients with active brain metastases can be enrolled in a separate subgroup. Any rationale for exclusion should be described in the protocol.",
           "Kim et al. (2017) recommend liberal creatinine clearance criteria unless the drug is cleared by the kidney. FDA has issued guidance on organ dysfunction and on laboratory values as eligibility criteria.",
           "Kim et al. (2017) recommend including people with HIV who are healthy and at low risk of AIDS-related outcomes. FDA has issued guidance on HIV, hepatitis B and hepatitis C as eligibility criteria.",
           "Kim et al. (2017) recommend including patients with prior or concurrent cancers when the risk that the other cancer interferes with safety or efficacy endpoints is very low.",
           "Kim et al. (2017) recommend pediatric cohorts in early dose-finding trials when the rationale is strong and inclusion of patients aged 12 and over in later-phase trials of cancers that occur in both adults and children. The recommendation concerns minimum ages, not upper age limits.",
           "Kim et al. (2021) recommend modernizing performance status criteria so that trial populations are more inclusive. FDA has issued final guidance on performance status as an eligibility criterion.",
           "Kim et al. (2021) recommend modernizing washout periods and criteria on concomitant medications. FDA has issued final guidance on washout periods and concomitant medications.",
           "FDA has issued final guidance on eligibility criteria about available therapy in non-curative settings, which concerns requirements that patients first receive the available therapy."),
  stringsAsFactors = FALSE)

# ---- how much evidence the precedents carry ---------------------------------
# The interval of the precedents alone (Jeffreys prior), not of the shrunk
# forecast: the shrunk interval borrows the prior strength m and stays narrow
# however few precedents there are.
evidence_tier <- function(width, cut = PRECEDENT$tier_widths) {
  ifelse(is.na(width), "too_few", ifelse(width > cut[["too_few"]], "too_few",
         ifelse(width > cut[["informative"]], "indicative", "informative")))
}

precedent_rate <- function(w, y, level = PRECEDENT$tier_level) {
  keep <- !is.na(y) & !is.na(w) & w > 0
  w <- w[keep]; y <- y[keep]
  W <- sum(w); S <- sum(w * y)
  a <- S + 0.5; b <- W - S + 0.5; t <- (1 - level) / 2
  lo <- stats::qbeta(t, a, b); hi <- stats::qbeta(1 - t, a, b)
  list(W = W, S = S, n = length(w), rate = if (W > 0) S / W else NA_real_, lo = lo, hi = hi,
       width = hi - lo, tier = evidence_tier(hi - lo), a = a, b = b)
}

# How the precedents ended. The stop categories follow Bowling et al. (2026); recruitment
# failures are split by sub-reason.
# Outcome groups of the dossier (2026-12-20), in reading order. A trial is placed by how it
# ended relative to the four-year window that defines the outcome: a recruitment stop inside
# the window is a failure (y = 1); a stop after the window has y = 0 whatever its reason and
# is shown apart, so its reason is not hidden; a trial still open when its window closed has y = 0.
OUTCOME_LABELS <- c(
  "fail|eligible_pool" = "Failed to recruit: too few eligible patients",
  "fail|competition" = "Failed to recruit: competing trials or treatments",
  "fail|site_operational" = "Failed to recruit: site or operational problems",
  "fail|no_detail" = "Failed to recruit: no detail given",
  "done|" = "Completed",
  "other|efficacy_futility" = "Stopped for efficacy or futility",
  "other|safety" = "Stopped for safety",
  "other|business_strategic" = "Stopped for strategy or business",
  "other|other" = "Stopped for an operational or other reason",
  "late|recruitment" = "Stopped after the window, for recruitment",
  "late|other" = "Stopped after the window, for another reason",
  "late|none" = "Stopped after the window, no usable reason",
  "open|" = "Still open after the window",
  "missing|" = "Stopped, no usable reason (left out of the rate)")

# Group key and label of each trial; `prec` needs outcome, status, category and subreason and,
# from 2026-12-20, stop_category (dossiers built earlier fall back to category).
outcome_group_of <- function(prec) {
  n <- nrow(prec)
  stop_cat <- prec$stop_category %||% prec$category %||% rep(NA_character_, n)
  stopped <- prec$status %in% c("TERMINATED", "WITHDRAWN")
  fam <- ifelse(prec$outcome %in% "Stopped, no usable reason", "missing",
         ifelse(prec$outcome %in% "Failed to recruit", "fail",
         ifelse(prec$outcome %in% "Stopped, not for recruitment", "other",
         ifelse(prec$status %in% "COMPLETED", "done",
         ifelse(stopped, "late", "open")))))
  sub <- ifelse(is.na(prec$subreason) | !prec$subreason %in% names(SUBREASONS), "no_detail", prec$subreason)
  oth <- ifelse(prec$category %in% c("efficacy_futility", "safety", "business_strategic"), prec$category, "other")
  late <- ifelse(stop_cat %in% "recruitment", "recruitment", ifelse(is.na(stop_cat) | stop_cat %in% "no_usable_reason", "none", "other"))
  key <- paste0(fam, "|", ifelse(fam == "fail", sub, ifelse(fam == "other", oth, ifelse(fam == "late", late, ""))))
  data.frame(family = fam, key = key, label = unname(OUTCOME_LABELS[key]), stringsAsFactors = FALSE)
}

# How the close precedents ended, each counted once (the dossier passes weight 1 each). One row
# per outcome group that occurs, in the order of OUTCOME_LABELS; `ncts` lists the trials.
outcome_breakdown <- function(prec) {
  g <- outcome_group_of(prec)
  keys <- names(OUTCOME_LABELS)[names(OUTCOME_LABELS) %in% g$key]
  W <- sum(prec$weight)
  do.call(rbind, lapply(keys, function(k) { i <- g$key == k
    data.frame(outcome = OUTCOME_LABELS[[k]], family = g$family[i][1], weighted = sum(prec$weight[i]),
               share = sum(prec$weight[i]) / W, trials = sum(i), ncts = paste(prec$nct[i], collapse = ";"),
               stringsAsFactors = FALSE) }))
}

# ---- contrasts ------------------------------------------------------------------
# For each modifiable feature of the plan, the precedents that share it (as
# planned) against those that differ in the direction of the change. Each side uses
# the weights passed in; the dossier passes the close precedents with weight 1 each
# (user decision 2026-12-19, as for the evidence tier). The difference interval uses a normal
# approximation to the two beta distributions; it describes the precedents and
# is an association, not the effect of a change.
site_band <- function(n) cut(n, c(-Inf, 1, 9, 29, Inf), labels = FALSE)

whatif_contrasts <- function(prec, target, level = PRECEDENT$tier_level) {
  out <- list()
  cats <- strsplit(ifelse(is.na(prec$elig_cats), "", prec$elig_cats), ";", fixed = TRUE)
  add <- function(id, field, change, as_planned, changed) {
    as_planned[is.na(as_planned)] <- FALSE; changed[is.na(changed)] <- FALSE
    if (!any(as_planned) || !any(changed)) return(invisible(NULL))   # nothing to contrast
    A <- precedent_rate(prec$weight[as_planned], prec$y[as_planned], level)
    B <- precedent_rate(prec$weight[changed], prec$y[changed], level)
    va <- A$a * A$b / ((A$a + A$b)^2 * (A$a + A$b + 1)); vb <- B$a * B$b / ((B$a + B$b)^2 * (B$a + B$b + 1))
    z <- stats::qnorm(1 - (1 - level) / 2)
    d <- (B$a / (B$a + B$b)) - (A$a / (A$a + A$b))
    fail_sub <- function(idx) { s <- prec$subreason[idx & prec$y > 0]; if (!length(s)) "none" else
      paste(names(table(s)), table(s), sep = " ", collapse = ", ") }
    tiers <- c(A$tier, B$tier)
    out[[length(out) + 1]] <<- data.frame(
      id = id, field = field, change = change,
      planned_n = A$n, planned_W = A$W, planned_S = A$S, planned_rate = A$rate, planned_lo = A$lo, planned_hi = A$hi,
      changed_n = B$n, changed_W = B$W, changed_S = B$S, changed_rate = B$rate, changed_lo = B$lo, changed_hi = B$hi,
      diff = d, diff_lo = max(-1, d - z * sqrt(va + vb)), diff_hi = min(1, d + z * sqrt(va + vb)),
      diff_obs = B$rate - A$rate,   # observed shares; `diff` is the difference of the Jeffreys means
      tier = if ("too_few" %in% tiers) "too_few" else if ("indicative" %in% tiers) "indicative" else "informative",
      planned_failure_reasons = fail_sub(as_planned), changed_failure_reasons = fail_sub(changed),
      stringsAsFactors = FALSE)
  }
  for (c in unique(target$elig_cats %||% character()))
    add(paste0("C_", c), c, paste0("Relax or drop the ", field_words(c), " restriction"),
        vapply(cats, function(x) c %in% x, TRUE), vapply(cats, function(x) !c %in% x, TRUE))
  if (isTRUE(target$masked))
    add("C_masking", "masking", "Open-label design", prec$masked %in% TRUE, prec$masked %in% FALSE)
  if (isTRUE(target$comparator %in% c("placebo", "active", "sham")))
    add("C_comparator", "comparator", "Single-arm design",
        prec$comparator %in% c("placebo", "active", "sham"), prec$comparator %in% "none")
  if (!is.na(target$sites %||% NA) && site_band(target$sites) < 4)
    add("C_sites", "sites", "More sites", site_band(prec$n_sites) == site_band(target$sites),
        site_band(prec$n_sites) > site_band(target$sites))
  regs <- target$regions %||% character()
  if (length(regs) == 1) {
    pr <- strsplit(ifelse(is.na(prec$regions), "", prec$regions), "|", fixed = TRUE)
    add("C_regions", "countries", "Recruit in more than one region",
        vapply(pr, function(x) identical(sort(unique(x)), regs), TRUE),
        vapply(pr, function(x) regs %in% x && length(unique(x)) > 1, TRUE))
  }
  if (!length(out)) return(NULL)
  out <- do.call(rbind, out)
  out$signal <- contrast_signal(out)
  out
}

# How a contrast reads (user decision 2026-12-20). "thin" when either side is too few to show a
# rate; otherwise "better" when the precedents that made the change failed to recruit less often
# than those that kept the feature as planned, "worse" when more often, "same" when equally often.
# The direction uses the observed shares: with no failure on either side the Jeffreys means still
# differ by sample size alone. Only "better" contrasts on changeable fields reach the advisor, and
# with none the advisor is not called.
contrast_signal <- function(ctr) {
  d <- ctr$changed_rate - ctr$planned_rate
  ifelse(ctr$tier == "too_few", "thin", ifelse(is.na(d) | abs(d) < 1e-9, "same", ifelse(d < 0, "better", "worse")))
}
advisable_contrasts <- function(ctr, fields = modifiable_fields()) {
  if (is.null(ctr)) return(NULL)
  k <- ctr[contrast_signal(ctr) == "better" & ctr$field %in% fields, , drop = FALSE]
  if (nrow(k)) k else NULL
}
# The numbers the advisor reads from the contrasts it is given: when they are unchanged, its
# earlier advice stands and no call is made.
contrast_key <- function(k) if (is.null(k)) "" else
  paste(k$id, k$planned_n, k$planned_S, k$changed_n, k$changed_S, sep = ":", collapse = ";")

# ---- the advisor's memory of the session -------------------------------------------------
# One row per advisor run (called, kept or not called), kept in the dossier state so the report
# and the JSON carry it; with the override log and the answers it is the memory the advisor reads.
advisor_log_row <- function(a, trigger) {
  sug <- a$check$suggestions
  data.frame(time = format(Sys.time(), "%Y-%m-%d %H:%M:%S"), trigger = trigger, status = a$status,
             contrasts = if (is.null(a$advisable)) "none" else paste(a$advisable$id, collapse = ", "),
             suggestions = if (is.null(sug)) "none" else paste0(sug$field, ": ", sug$change, collapse = " | "),
             cost = a$cost %||% 0, stringsAsFactors = FALSE)
}
log_advisor_run <- function(state, a, trigger) {
  state$advisor_log <- rbind(state$advisor_log, advisor_log_row(a, trigger))
  state
}
ADVISOR_STATUS_WORDS <- c(called = "called", kept = "not called: the contrasts it reads were unchanged, so its advice stood",
                          not_called = "not called: no contrast was at least indicative and in favour of a change")
advisor_memory_text <- function(state) {
  lg <- state$advisor_log
  runs <- if (is.null(lg) || !nrow(lg)) "No earlier run in this session." else
    paste0("- Run ", seq_len(nrow(lg)), ", ", lg$trigger, "; ", ADVISOR_STATUS_WORDS[lg$status],
           "; contrasts listed: ", lg$contrasts, "; suggested: ", lg$suggestions, collapse = "\n")
  ov <- state$overrides$log
  ch <- if (is.null(ov) || !nrow(ov)) character() else
    paste0("- ", ov$nct, ": ", ifelse(ov$type == "level", paste0(ifelse(ov$attr %in% names(ATTR_WORDS_LOG), ATTR_WORDS_LOG[ov$attr], ov$attr), " set to ", ov$level),
                                      ifelse(ov$type == "exclude", "excluded", "included again")),
           ifelse(is.na(ov$reason) | !nzchar(ov$reason), "", paste0(" (reason: ", ov$reason, ")")))
  cl <- state$consult_log
  ch <- c(ch, if (!is.null(cl) && nrow(cl)) paste0("- ", ifelse(is.na(cl$nct) | !nzchar(cl$nct), "plan", cl$nct), ": asked \"",
                                                   cl$question, "\"; answered ", cl$answer))
  paste(c("Earlier runs, oldest first:", runs, "Changes by the user, oldest first:",
          if (length(ch)) ch else "No change by the user."), collapse = "\n")
}
ATTR_WORDS_LOG <- c(ind = "tumour and setting", line = "line of therapy", bio = "biomarker selection", elig = "eligibility restrictions")

# ---- what the advisor reads -------------------------------------------------------
.f2 <- function(x) ifelse(is.na(x), "NA", formatC(x, format = "f", digits = 2))
.lvl <- function(d) ifelse(is.na(d), "not read", c("same", "adjacent", "different")[match(d, c(0, 0.5, 1))])

advisor_input <- function(profile_text, plan_fields, prec, contrasts, overall, breakdown, n_show = 20, memory = NULL,
                          guidance_fields = plan_fields) {
  if (is.null(prec$sponsor_type)) prec$sponsor_type <- sponsor_type(prec$sponsor_class, prec$sponsor %||% NA_character_)
  for (k in c("collab_industry", "enrolled")) if (is.null(prec[[k]])) prec[[k]] <- NA
  mod <- MODIFIABILITY[MODIFIABILITY$field %in% plan_fields, ]
  fields <- paste0(mod$field, " | ", mod$class, " | ", mod$note, collapse = "\n")
  ev <- c(sprintf("Precedents read: %d; close precedents with a known outcome (tumour and setting, and line, rated same or adjacent), each counted once: %d.", nrow(prec), overall$n),
          sprintf("Share of the close precedents that failed to recruit: %s (%.0f%% interval %s to %s); evidence tier: %s.",
                  .f2(overall$rate), 100 * PRECEDENT$tier_level, .f2(overall$lo), .f2(overall$hi), overall$tier),
          "How the close precedents ended (share; number of trials):",
          paste0("- ", breakdown$outcome, ": ", .f2(breakdown$share), "; ", breakdown$trials, collapse = "\n"))
  p <- prec[order(-prec$weight), ][seq_len(min(n_show, nrow(prec))), ]
  rows <- vapply(seq_len(nrow(p)), function(i) with(p[i, ], paste0(
    i, ". ", nct, " | weight ", .f2(weight), " | tumour ", .lvl(d_ind), ", line ", .lvl(d_line), ", biomarker ", .lvl(d_bio),
    " | eligibility categories: ", ifelse(is.na(elig_cats) | !nzchar(elig_cats), "none listed", elig_cats),
    " | comparator ", ifelse(is.na(comparator), "NA", comparator), ", ", ifelse(masked %in% TRUE, "masked", ifelse(masked %in% FALSE, "open label", "masking NA")),
    " | sites ", ifelse(is.na(n_sites), "NA", n_sites), " | regions ", ifelse(is.na(regions), "NA", regions),
    " | sponsor ", ifelse(is.na(sponsor_type), "NA", SPONSOR_TYPE_LABELS[sponsor_type]),
    ifelse(collab_industry %in% TRUE, " with an industry collaborator", ""), " | started ", start,
    ifelse(is.na(enrolled), "", paste0(" | enrolled ", enrolled)),
    " | outcome: ", outcome, ifelse((y > 0) %in% TRUE | subreason %in% names(OTHER_DETAILS), paste0(" (", subreason, ")"), ""),
    ifelse(is.na(why_stopped) | !nzchar(why_stopped), "", paste0(" | stated reason: \"", why_stopped, "\"")))), "")
  ctr <- if (is.null(contrasts)) "None: no modifiable feature of the plan could be contrasted." else
    vapply(seq_len(nrow(contrasts)), function(i) with(contrasts[i, ], sprintf(
      "%s | field %s | change: %s | as planned: %d close precedents, failure share %s (%s to %s) | changed: %d close precedents, failure share %s (%s to %s) | difference, changed minus as planned: %s (%s to %s) | tier %s | failure reasons as planned: %s; changed: %s",
      id, field, change, planned_n, .f2(planned_rate), .f2(planned_lo), .f2(planned_hi),
      changed_n, .f2(changed_rate), .f2(changed_lo), .f2(changed_hi),
      .f2(diff), .f2(diff_lo), .f2(diff_hi), tier, planned_failure_reasons, changed_failure_reasons)), "")
  g <- GUIDANCE[GUIDANCE$fields %in% guidance_fields, ]
  gd <- if (nrow(g)) paste0(g$id, " | applies to ", g$fields, " | ", g$text, " | Source: ", g$source, collapse = "\n") else "None applies."
  list(
    plan = paste0("1. PLAN PROFILE\n", profile_text),
    dossier = paste(c("2. FIELDS (code)", "field | class | note", fields, "",
                      "3. EVIDENCE SUMMARY (code)", ev, "",
                      "4. PRECEDENTS, closest first", rows, "",
                      "5. CONTRASTS (code)", ctr, "",
                      "6. GUIDANCE", gd,
                      if (!is.null(memory)) c("", "7. SESSION MEMORY (code)", memory)), collapse = "\n"))
}

# ---- running and checking the advisor -------------------------------------------
run_advisor <- function(inp, plan_fields, contrasts, model = PRECEDENT$agents$advisor$model,
                        effort = PRECEDENT$agents$advisor$effort, agent = "advisor") {
  # draft 3.3: a suggestion may concern only the field of a contrast it is given
  fields <- intersect(intersect(modifiable_fields(), plan_fields), contrasts$field)
  cids <- if (is.null(contrasts)) character() else contrasts$id
  gids <- GUIDANCE$id[GUIDANCE$fields %in% fields]
  body <- claude_body(ADVISOR_SYSTEM_V33, list(list(text = inp$plan, cache = TRUE), list(text = inp$dossier),   # draft 3.3
                                           list(text = "Write your suggestions, context notes and questions.")),
                      advisor_schema(if (length(fields)) fields else "none", cids, gids, strengths = ADVISOR_STRENGTHS_V33,
                                     contrast_required = length(cids) > 0), output_limit(6000, model), model, effort)
  res <- claude_run(agent, list(list(body = body, read = 1L,
                                     mock = function() mock_advisor(fields, contrasts, gids))))[[1]]
  if (!isTRUE(res$ok)) stop("Advisor failed: ", res$error %||% "unknown error")
  res$parsed
}

# Numbers the advisor writes must come from the plan's own text; computed
# numbers come only from code. Wording that claims an effect is flagged.
.numbers <- function(x) {
  x <- gsub("NCT[0-9]{8}", " ", x %||% "")
  m <- regmatches(x, gregexpr("[0-9]+(\\.[0-9]+)?", x))[[1]]
  unique(m)
}
.CAUSAL <- paste0("\\b(will|would|should) (improve|increase|reduce|decrease|boost|speed|accelerate|lower|raise|prevent|ensure)",
                  "|\\b(causes?|caused)\\b|\\bleads? to\\b|\\bresults? in\\b|\\bensures?\\b|\\bguarantees?\\b")

.NUMWORDS <- "\\b(two|three|four|five|six|seven|eight|nine|ten|eleven|twelve|half|twice|double|triple|majority)\\b"
.NUMWORD_VALUES <- c(two = "2", three = "3", four = "4", five = "5", six = "6", seven = "7", eight = "8", nine = "9",
                     ten = "10", eleven = "11", twelve = "12")
.NOT_COUNTS <- "\\b(double|triple|quadruple)[- ](blind(ed)?|negative|positive|masked|hit)\\b|\\bhalf[- ]li(fe|ves)\\b"
# Count words that need checking. A number word passes only as a duration or dose taken from
# the plan ("five-year exclusion" when the plan says 5 years): a bare "two precedents" is a
# computed count even though the digit 2 appears in nearly every plan. Ratio words always
# need checking.
.count_words <- function(x, src_nums) {
  x <- gsub(.NOT_COUNTS, " ", x, ignore.case = TRUE, perl = TRUE)
  for (w in names(.NUMWORD_VALUES)[.NUMWORD_VALUES %in% src_nums])
    x <- gsub(paste0("\\b", w, "[- ](years?|weeks?|months?|days?|hours?|cycles?|lines?|regimens?|doses?)\\b"), " ", x,
              ignore.case = TRUE, perl = TRUE)
  unique(tolower(regmatches(x, gregexpr(.NUMWORDS, x, ignore.case = TRUE, perl = TRUE))[[1]]))
}

check_advisor <- function(out, source, prec, contrasts, plan_fields) {
  sug <- out$suggestions %||% list()
  src_nums <- .numbers(source)
  free <- function(s) paste(s$change, s$rationale, s$scientific_cost)
  rows <- lapply(seq_along(sug), function(k) {
    s <- sug[[k]]; flags <- character()
    f <- .s(s$field)
    if (!f %in% modifiable_fields()) flags <- c(flags, "field not modifiable")
    if (!f %in% plan_fields) flags <- c(flags, "field not in the plan")
    cid <- .s(s$contrast_id, "none")
    if (cid != "none") {
      if (is.null(contrasts) || !cid %in% contrasts$id) flags <- c(flags, "unknown contrast")
      else {
        ct <- contrasts[contrasts$id == cid, ]
        if (ct$field != f) flags <- c(flags, "contrast concerns another field")
        on_ct <- .s(s$strength) %in% c("supported_by_contrast", "contrast_suggestive_only")
        if (on_ct && ct$tier == "too_few") flags <- c(flags, "contrast too thin to support the suggestion")
        if (identical(.s(s$strength), "supported_by_contrast") && isTRUE(ct$diff_lo <= 0 && ct$diff_hi >= 0))
          flags <- c(flags, "contrast interval includes no difference")
        if (identical(.s(s$strength), "supported_by_contrast") && isTRUE(ct$diff_lo > 0))
          flags <- c(flags, "contrast favours the plan as written")
        if (identical(.s(s$strength), "contrast_suggestive_only") && isTRUE(ct$diff >= 0))
          flags <- c(flags, "contrast does not point toward the change")
      }
    }
    gid <- .s(s$guidance_id, "none")
    if (gid != "none" && !gid %in% GUIDANCE$id[GUIDANCE$fields == f]) flags <- c(flags, "guidance does not apply to the field")
    ncts <- unlist(s$precedent_ncts)
    if (length(setdiff(ncts, prec$nct))) flags <- c(flags, paste("precedent not in the dossier:", paste(setdiff(ncts, prec$nct), collapse = ", ")))
    str <- .s(s$strength)
    if (str %in% c("supported_by_contrast", "contrast_suggestive_only") && cid == "none") flags <- c(flags, "strength needs a contrast")
    if (str == "supported_by_stop_reasons" && !length(ncts)) flags <- c(flags, "strength needs named precedents")
    if (str == "supported_by_guidance_only" && gid == "none") flags <- c(flags, "strength needs a guidance id")
    q <- .s(s$plan_quote)
    if (nzchar(q) && !quote_in_source(q, source)) flags <- c(flags, "plan quote not found")
    bad_n <- setdiff(.numbers(free(s)), src_nums)
    if (length(bad_n)) flags <- c(flags, paste("number not in the plan:", paste(bad_n, collapse = ", ")))
    if (grepl(.CAUSAL, free(s), ignore.case = TRUE, perl = TRUE)) flags <- c(flags, "effect wording")
    cw <- .count_words(free(s), src_nums)
    if (length(cw)) flags <- c(flags, paste0("count in words (", paste(cw, collapse = ", "), "); check it against the dossier"))
    data.frame(k = k, field = f, change = .s(s$change), contrast_id = cid, guidance_id = gid,
               precedents = paste(ncts, collapse = ", "), strength = str, rationale = .s(s$rationale),
               scientific_cost = .s(s$scientific_cost), ok = !length(flags),
               flags = paste(flags, collapse = "; "), stringsAsFactors = FALSE)
  })
  sm <- .s(out$summary)
  summary_flags <- c(if (length(setdiff(.numbers(sm), src_nums))) "number in summary not in the plan",
                     if (grepl(.CAUSAL, sm, ignore.case = TRUE, perl = TRUE)) "effect wording in summary")
  cn <- vapply(out$context_notes %||% list(), function(z) .s(z$field), "")
  bad_cn <- setdiff(cn, fixed_fields())
  list(suggestions = if (length(rows)) do.call(rbind, rows) else NULL,
       summary_flags = paste(summary_flags, collapse = "; "),
       context_flags = if (length(bad_cn)) paste("context note on a changeable field:", paste(bad_cn, collapse = ", ")) else "")
}

# Report table: the advisor's text next to the numbers code computed.
STRENGTH_WORDS <- c(supported_by_contrast = "Precedent contrast: the whole interval favours the change",
                    supported_by_stop_reasons = "Stop reasons of named precedents", supported_by_guidance_only = "Guidance",
                    contrast_suggestive_only = "Suggestive: the contrast favours the change, but its interval includes no difference")
# Words for the reader. A field code is written out; where the advisor names a guidance item by its code
# ("G_organ recommends ..."), the reader sees "the cited guidance": the item's source stands beside it.
field_words <- function(x) gsub("_", " ", sub("^cns_", "brain_", x), fixed = TRUE)
advisor_words <- function(x) {
  x <- gsub("(^|[.!?:] +)(\\(?)G_[a-z_]+", "\\1\\2The cited guidance", x, perl = TRUE)
  gsub("\\bG_[a-z_]+", "the cited guidance", x, perl = TRUE)
}
render_advisor <- function(chk, contrasts) {
  s <- chk$suggestions
  if (is.null(s)) return(NULL)
  ev <- vapply(s$contrast_id, function(cid) {
    if (cid == "none" || is.null(contrasts) || !cid %in% contrasts$id) return("no contrast")
    ct <- contrasts[contrasts$id == cid, ]
    sprintf("as planned %s [%s, %s] (%d trials) against changed %s [%s, %s] (%d trials); tier %s",
            fmt_pct(ct$planned_rate, 0), fmt_pct(ct$planned_lo, 0), fmt_pct(ct$planned_hi, 0), ct$planned_n,
            fmt_pct(ct$changed_rate, 0), fmt_pct(ct$changed_lo, 0), fmt_pct(ct$changed_hi, 0), ct$changed_n, ct$tier)
  }, "")
  src <- vapply(s$guidance_id, function(g) if (g %in% GUIDANCE$id) GUIDANCE$source[GUIDANCE$id == g] else "", "")
  sup <- unname(STRENGTH_WORDS[s$strength]); sup[is.na(sup)] <- s$strength[is.na(sup)]
  ct <- if (is.null(contrasts)) NULL else contrasts[match(s$contrast_id, contrasts$id), ]
  num <- function(k) if (is.null(ct) || is.null(ct[[k]])) rep(NA_real_, nrow(s)) else ct[[k]]
  data.frame(field = s$field, change = advisor_words(s$change), support = sup, precedent_evidence = ev, precedents = s$precedents,
             guidance = src, rationale = advisor_words(s$rationale), cost = advisor_words(s$scientific_cost), checks = ifelse(s$ok, "passed", s$flags),
             contrast_id = s$contrast_id, planned_rate = num("planned_rate"), planned_n = num("planned_n"),
             changed_rate = num("changed_rate"), changed_n = num("changed_n"), diff_obs = num("diff_obs"),
             diff_lo = num("diff_lo"), diff_hi = num("diff_hi"),
             signal = if (is.null(ct)) NA_character_ else contrast_signal(ct), stringsAsFactors = FALSE)
}

# Deterministic stand-in for the advisor, for tests without API calls.
mock_advisor <- function(fields, contrasts, gids) {
  sug <- list()
  if (!is.null(contrasts)) for (i in seq_len(nrow(contrasts))) {
    ct <- contrasts[i, ]; if (!ct$field %in% fields) next
    g <- GUIDANCE$id[GUIDANCE$fields == ct$field & GUIDANCE$id %in% gids]
    sug[[length(sug) + 1]] <- list(field = ct$field, change = ct$change, plan_quote = "", contrast_id = ct$id,
      precedent_ncts = list(), guidance_id = if (length(g)) g[1] else "none",
      rationale = "Mock rationale.", scientific_cost = "Mock cost.",
      strength = if (isTRUE(ct$diff_hi < 0)) "supported_by_contrast" else "contrast_suggestive_only")
    if (length(sug) == 2) break
  }
  list(summary = "Mock summary.", suggestions = sug,
       context_notes = list(list(field = "sponsor_class", note = "Mock note.")), questions_for_team = list("Mock question?"))
}
