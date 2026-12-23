# What-if support for the advisor. Code decides which fields can change,
# computes how much evidence the precedents carry and the contrasts between
# precedents that share a feature of the plan and those that differ, assembles
# everything the advisor reads, and checks what the advisor writes.

# ---- published guidance the advisor may cite ----------------------------------
# Each text paraphrases a source that was opened and checked. 2026-12-19: the FDA guidance
# list of the Oncology Center of Excellence (titles, status, dates) and the abstracts of
# Kim et al. (2017, 2021). 2026-12-22, for the values a team can write into a protocol: the
# full texts of the FDA guidances on brain metastases, organ dysfunction and earlier cancers,
# HIV and hepatitis, laboratory values, washout and performance status; the abstracts of
# Lichtman et al. (2017) and Massett et al. (2016); the full text of the NCI accrual
# guidelines. Of the guidances on minimum age and on available therapy only the titles were
# checked, and their texts say no more than the title and Kim et al. (2017). Numbers are
# written as digits: the advisor may copy them, and code checks what it writes against the text.
GUIDANCE <- data.frame(
  id = c("G_brain_mets", "G_organ", "G_infection", "G_prior_malignancy", "G_min_age",
         "G_performance_status", "G_washout", "G_available_therapy", "G_accrual_sites", "G_accrual_regions"),
  fields = c("cns_metastases", "organ_function", "infection", "prior_or_concurrent_disease", "age",
             "performance_status", "washout", "line_of_therapy", "sites", "countries"),
  source = c("FDA, Cancer Clinical Trial Eligibility Criteria: Brain Metastases, final guidance, July 2020; Kim et al. 2017, J Clin Oncol, doi 10.1200/JCO.2017.73.7916",
             "FDA, Cancer Clinical Trial Eligibility Criteria: Patients with Organ Dysfunction or Prior or Concurrent Malignancies, final guidance, July 2020; FDA, Laboratory Values, final guidance, July 2026; Lichtman et al. 2017, J Clin Oncol, doi 10.1200/JCO.2017.74.4102",
             "FDA, Cancer Clinical Trial Eligibility Criteria: Patients with HIV, Hepatitis B Virus, or Hepatitis C Virus Infections, final guidance, July 2020; Kim et al. 2017, J Clin Oncol, doi 10.1200/JCO.2017.73.7916",
             "FDA, Cancer Clinical Trial Eligibility Criteria: Patients with Organ Dysfunction or Prior or Concurrent Malignancies, final guidance, July 2020; Kim et al. 2017, J Clin Oncol, doi 10.1200/JCO.2017.73.7916",
             "FDA, Cancer Clinical Trial Eligibility Criteria: Minimum Age Considerations for Inclusion of Pediatric Patients, final guidance, July 2020; Kim et al. 2017, J Clin Oncol, doi 10.1200/JCO.2017.73.7916",
             "FDA, Cancer Clinical Trial Eligibility Criteria: Performance Status, final guidance, July 2026; Kim et al. 2021, Clin Cancer Res, doi 10.1158/1078-0432.CCR-20-3852",
             "FDA, Cancer Clinical Trial Eligibility Criteria: Washout Periods and Concomitant Medications, final guidance, July 2026; Kim et al. 2021, Clin Cancer Res, doi 10.1158/1078-0432.CCR-20-3852",
             "FDA, Cancer Clinical Trial Eligibility Criteria: Available Therapy in Non-Curative Settings, final guidance, July 2022",
             rep("NCI Cancer Therapy Evaluation Program, Early Phase Trial Slow Accrual Guidelines, revised March 2015; Massett et al. 2016, Clin Cancer Res, doi 10.1158/1078-0432.CCR-16-0338", 2)),
  text = c("Patients with treated or stable brain metastases should be included unless there is a strong rationale to exclude them, and inclusion should not depend on whether the drug is predicted to cross the blood-brain barrier. Patients should be neurologically stable before entry; one way is to limit enrollment to patients on a stable or decreasing corticosteroid dose. Patients with active brain metastases should not be excluded automatically and can be enrolled in a separate subgroup. Any rationale for exclusion should be described in the protocol.",
           "Lichtman et al. (2017) recommend including patients with a creatinine clearance above 30 mL/min when kidney toxicity and kidney clearance are not of direct concern for the treatment. FDA (2020) recommends a criterion based on an estimated or measured glomerular filtration rate rather than serum creatinine, and including patients with reduced kidney function when the data indicate no unreasonable risk; while the main routes of elimination in humans are not well understood, it is reasonable to enroll only patients with relatively preserved kidney and liver function. FDA (2026) recommends laboratory limits only as restrictive as the clinical risk requires, and not carrying them over automatically from earlier trials.",
           "FDA (2020): patients with HIV should generally be eligible with a CD4 count of 350 cells/uL or more and no AIDS-defining opportunistic infection in the past 12 months. In advanced cancer without curative intent they should be on established antiretroviral therapy for at least 4 weeks, with a viral load below 400 copies/mL before enrollment. Specific antiretroviral drugs can be excluded because of drug interactions or overlapping toxicity. Patients with active chronic hepatitis B should be on suppressive antiviral therapy before cancer treatment starts; in incurable cancers, patients with untreated but stable hepatitis C may be enrolled when they are not at risk of hepatic decompensation. A strong rationale for exclusion should be given in the protocol.",
           "FDA (2020): patients whose earlier or concurrent cancer does not have the potential to interfere with the assessment of safety or efficacy should generally be eligible, and a history of such cancers should not exclude patients from preliminary activity-estimating or proof-of-concept studies.",
           "Kim et al. (2017) recommend pediatric cohorts in early dose-finding trials when the rationale is strong and inclusion of patients aged 12 and over in later-phase trials of cancers that occur in both adults and children. The recommendation concerns minimum ages, not upper age limits.",
           "FDA (2026): patients with an ECOG performance status of 2 (Karnofsky 60 to 70) should be included unless established safety considerations justify excluding them, and the reason for an exclusion should be stated in the protocol. Where there are concerns, a small pre-specified cohort with status 2, exempt from the primary analysis, is an alternative.",
           "FDA (2026): recovery shown by clinical and laboratory parameters, such as a stated test back within normal limits or at an acceptable baseline, should be used in place of a fixed washout period. A fixed period needs a justification in the protocol that considers the pharmacology of the earlier therapy; it may be appropriate when the earlier therapy can have delayed antitumor effects.",
           "FDA has issued final guidance on eligibility criteria about available therapy in non-curative settings, which concerns requirements that patients first receive the available therapy.",
           rep("The National Cancer Institute monitors accrual of the early phase trials it supports from the end of the second quarter, and asks for a corrective action plan when a trial accrues less than 50% of its projected rate. Massett et al. (2016) analyzed such plans: adding institutions was the action proposed most often for phase II trials, and the authors suggest that earlier accrual planning may be more beneficial than later correction.", 2)),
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
# Each contrast says what went into it (user decision 2026-12-22): what the plan has, what
# counts as planned and as changed with the cut-off of a number (`planned_is` and `changed_is`
# read after the word "trials"), the trials on each side, and
# the close precedents on neither. A restriction is compared as listed against not listed on
# the record, never one limit against another.
RESTRICTION_KIND <- c(cns_metastases = "brain or leptomeningeal metastases", organ_function = "kidney, liver, heart or marrow function",
  infection = "HIV, hepatitis or active infection", prior_or_concurrent_disease = "earlier or concurrent disease", age = "age, beyond adults only",
  performance_status = "performance status", washout = "time since earlier treatment, or other medication",
  tissue_or_procedure = "biopsies or procedures", line_of_therapy = "earlier treatment", other_specific = "another ground")
SITE_CUTS <- c(2, 10, 30)   # the smallest number of sites in each group above the first
SITE_BANDS <- c("1 site", "2 to 9 sites", "10 to 29 sites", "30 or more sites")
site_band <- function(n) cut(n, c(-Inf, SITE_CUTS - 1, Inf), labels = FALSE)
.num1 <- function(x, digits = 1) format(round(x, digits), trim = TRUE)
.count_range <- function(n, unit) {
  n <- n[!is.na(n)]
  if (!length(n)) "" else if (min(n) == max(n)) paste("all", n[1], unit) else sprintf("%s to %s %s, median %s", min(n), max(n), unit, .num1(stats::median(n)))
}

whatif_contrasts <- function(prec, target, level = PRECEDENT$tier_level) {
  out <- list()
  cats <- strsplit(ifelse(is.na(prec$elig_cats), "", prec$elig_cats), ";", fixed = TRUE)
  known <- !is.na(prec$y) & !is.na(prec$weight) & prec$weight > 0   # the rows precedent_rate() counts
  spon <- prec$sponsor_type %||% if (!is.null(prec$sponsor_class)) sponsor_type(prec$sponsor_class, prec$sponsor %||% NA_character_)
  industry <- function(i) if (is.null(spon)) NA_integer_ else sum(spon[i & known] %in% "industry")   # shown beside a contrast, which does not adjust for it
  add <- function(id, field, change, as_planned, changed, plan_has, planned_is, changed_is, neither_is = "", detail = function(i) "") {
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
      plan_has = plan_has, planned_is = planned_is, changed_is = changed_is,
      planned_detail = detail(as_planned & known), changed_detail = detail(changed & known),
      planned_ncts = paste(prec$nct[as_planned & known], collapse = ";"), changed_ncts = paste(prec$nct[changed & known], collapse = ";"),
      neither_n = sum(known & !as_planned & !changed), neither_is = neither_is,
      planned_industry = industry(as_planned), changed_industry = industry(changed),
      stringsAsFactors = FALSE)
  }
  for (c in unique(target$elig_cats %||% character()))
    add(paste0("C_", c), c, paste0("Relax or drop the ", field_words(c), " restriction"),
        vapply(cats, function(x) c %in% x, TRUE), vapply(cats, function(x) !c %in% x, TRUE),
        plan_has = if (c %in% names(target$elig_text)) target$elig_text[[c]] else "",
        planned_is = paste("with a restriction on", if (c %in% names(RESTRICTION_KIND)) RESTRICTION_KIND[[c]] else field_words(c), "on record"), changed_is = "with none of this kind on record")
  if (isTRUE(target$masked))
    add("C_masking", "masking", "Open-label design", prec$masked %in% TRUE, prec$masked %in% FALSE,
        plan_has = "masked", planned_is = "that were masked", changed_is = "that were open label", neither_is = "masking not on record")
  if (isTRUE(target$comparator %in% c("placebo", "active", "sham")))
    add("C_comparator", "comparator", "Single-arm design",
        prec$comparator %in% c("placebo", "active", "sham"), prec$comparator %in% "none",
        plan_has = paste(target$comparator, "control"), planned_is = "with a placebo, active or sham control", changed_is = "with no control arm",
        neither_is = "another kind of control, or none stated")
  if (!is.na(target$sites %||% NA) && site_band(target$sites) < 4) {
    b <- site_band(target$sites); s <- site_band(prec$n_sites); more <- paste(SITE_CUTS[b], "or more")
    add("C_sites", "sites", sprintf("More sites (%s)", more), s == b, s > b,
        plan_has = sprintf("%s site%s", .num1(target$sites), if (target$sites == 1) "" else "s"), planned_is = paste("with", SITE_BANDS[b]), changed_is = paste("with", more, "sites"),
        neither_is = "fewer sites, or no count on record", detail = function(i) .count_range(prec$n_sites[i], "sites"))
  }
  regs <- target$regions %||% character()
  if (length(regs) == 1) {
    pr <- strsplit(ifelse(is.na(prec$regions), "", prec$regions), "|", fixed = TRUE)
    home <- REGION_NAMES[[regs]]
    others <- function(i) { x <- sort(table(unlist(lapply(pr[i], setdiff, regs))), decreasing = TRUE)
      if (!length(x)) "" else paste0("also in ", paste0(REGION_NAMES[names(x)], " (", x, ")", collapse = ", ")) }
    add("C_regions", "countries", "Recruit in more than one region",
        vapply(pr, function(x) identical(sort(unique(x)), regs), TRUE),
        vapply(pr, function(x) regs %in% x && length(unique(x)) > 1, TRUE),
        plan_has = home, planned_is = paste("in", home, "only"), changed_is = paste("in", home, "and at least one other region"),
        neither_is = paste("no site in", home), detail = others)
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
# What the advisor reads from the contrasts it is given: the trials on each side and their
# failures. When they are unchanged, its earlier advice stands and no call is made.
contrast_key <- function(k) if (is.null(k)) "" else {
  side <- function(x) vapply(strsplit(as.character(x %||% rep("", nrow(k))), ";", fixed = TRUE), function(n) paste(sort(n), collapse = ","), "")
  paste(k$id, k$planned_n, k$planned_S, k$changed_n, k$changed_S, side(k$planned_ncts), side(k$changed_ncts), sep = ":", collapse = ";")
}

# ---- what went into a contrast (user decisions 2026-12-22) -------------------------------
# The advice rests on what the calculation used, so the page and the advisor both see it: for
# every trial, the value that put it on its side. For a number, a region or a design feature
# that is the registry field; for a restriction it is the passage behind it, which the matcher
# quoted when it recorded the restriction (`elig_quotes` of the readings) and code found in the
# record. An age limit comes from the registry's age fields. Nothing here is computed anew.
plain_registry_text <- function(x) gsub("\\\\(?=[[:punct:]])", "", x, perl = TRUE)   # the registry escapes signs, as in "\>="

# Named by trial; NA where the readings carry no passage, as in a dossier built earlier.
restriction_passages <- function(readings, field, ncts, texts = NULL) {
  one <- function(n) {
    if (field == "age") {
      x <- texts[[n]] %||% ""; a <- regmatches(x, regexpr("Ages: [^;\n]*", x))
      return(if (length(a)) a else NA_character_)
    }
    x <- readings$elig_quotes[readings$nct == n & readings$attr == "elig"]
    x <- as.character(unlist(strsplit(as.character(x[!is.na(x)]), "\n", fixed = TRUE)))   # empty when none was kept
    hit <- x[startsWith(x, paste0(field, "\t"))]
    if (length(hit)) norm_ws(plain_registry_text(substring(hit[1], nchar(field) + 2))) else NA_character_
  }
  vapply(ncts, one, "")
}

# The trials of one contrast with what each has: planned side first, failures first on each side.
contrast_trials <- function(r, prec, passages = NULL) {
  ncts <- function(x) strsplit(.s(x), ";", fixed = TRUE)[[1]]
  a <- ncts(r$planned_ncts); b <- ncts(r$changed_ncts)
  if (!length(c(a, b))) return(NULL)
  d <- data.frame(side = rep(c("planned", "changed"), c(length(a), length(b))), nct = c(a, b), stringsAsFactors = FALSE)
  p <- prec[match(d$nct, prec$nct), ]
  d$value <- switch(r$field,
    sites = paste(p$n_sites, ifelse(p$n_sites %in% 1, "site", "sites")),
    countries = vapply(strsplit(p$regions, "|", fixed = TRUE), region_label, ""),
    masking = ifelse(p$masked, "masked", "open label"),
    comparator = ifelse(p$comparator == "none", "no control arm", paste(p$comparator, "control")),
    { w <- unname(passages[d$nct]) %||% rep(NA_character_, nrow(d)); ifelse(d$side == "changed", "none on record", ifelse(is.na(w), "on record", w)) })
  d$outcome <- p$outcome; d$failed <- p$y %in% 1
  d <- d[order(d$side != "planned", !d$failed, if (r$field == "sites") p$n_sites else seq_len(nrow(d))), ]
  rownames(d) <- NULL
  d
}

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

# One contrast with what went into it, as the advisor reads it.
contrast_text <- function(r, evidence = NULL, prec = NULL) {
  w <- function(k) { x <- r[[k]]; if (is.null(x) || is.na(x)) "" else x }
  side <- function(what, is, n, rate, lo, hi, detail, why) sprintf("- %s%s: %d close precedents%s; failure share %s (%s to %s); failure reasons: %s", what,
    if (nzchar(is)) paste0(" = trials ", is) else "", n, if (nzchar(detail)) paste0(", ", detail) else "", .f2(rate), .f2(lo), .f2(hi), why)
  ps <- evidence$passages[[r$id]]; ps <- ps[!is.na(ps)]
  ended <- function(n) { o <- prec$outcome[match(n, prec$nct)]; ifelse(is.na(o), "outcome not listed", o) }
  c(sprintf("%s | field %s | change: %s", r$id, r$field, r$change),
    if (nzchar(w("plan_has"))) paste("- The plan:", w("plan_has")),
    side("As planned", w("planned_is"), r$planned_n, r$planned_rate, r$planned_lo, r$planned_hi, w("planned_detail"), r$planned_failure_reasons),
    side("Changed", w("changed_is"), r$changed_n, r$changed_rate, r$changed_lo, r$changed_hi, w("changed_detail"), r$changed_failure_reasons),
    if (isTRUE(r$neither_n > 0)) sprintf("- On neither side: %d (%s)", as.integer(r$neither_n), w("neither_is")),
    if (isTRUE(r$planned_industry >= 0)) sprintf("- Industry sponsor: %d of the precedents as planned, %d of those changed; the calculation does not adjust for it", r$planned_industry, r$changed_industry),
    if (r$field == "sites") "- Site numbers are those on the record today: a trial that stopped early may list fewer than it planned",
    sprintf("- Difference, changed minus as planned: %s (%s to %s); tier %s", .f2(r$diff), .f2(r$diff_lo), .f2(r$diff_hi), r$tier),
    if (length(ps)) c("- What the precedents on the planned side have on record, closest first (passages you may quote):",
      sprintf("  - %s, %s: \"%s\"", names(ps), ended(names(ps)), ps)), "")
}

# `evidence`: from advisor_evidence() (R/dossier.R), the passages behind each restriction by contrast.
advisor_input <- function(profile_text, plan_fields, prec, contrasts, overall, breakdown, n_show = 20, memory = NULL,
                          guidance_fields = plan_fields, evidence = NULL) {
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
    unlist(lapply(seq_len(nrow(contrasts)), function(i) contrast_text(contrasts[i, ], evidence, prec)))
  g <- GUIDANCE[GUIDANCE$fields %in% guidance_fields, ]
  gd <- if (nrow(g)) paste0(g$id, " | applies to ", g$fields, " | ", g$text, " | Source: ", g$source, collapse = "\n") else "None applies."
  list(
    plan = paste0("1. PLAN PROFILE\n", profile_text),
    dossier = paste(c("2. FIELDS (code)", "field | class | note", fields, "",
                      "3. EVIDENCE SUMMARY (code)", ev, "",
                      "4. PRECEDENTS, closest first", rows, "",
                      "5. CONTRASTS (code), with what went into each", ctr,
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
  body <- claude_body(ADVISOR_SYSTEM_V34, list(list(text = inp$plan, cache = TRUE), list(text = inp$dossier),   # draft 3.4
                                           list(text = "Write your suggestions, context notes and questions.")),
                      advisor_schema(if (length(fields)) fields else "none", cids, gids, strengths = ADVISOR_STRENGTHS_V33,
                                     contrast_required = length(cids) > 0, steps = TRUE), output_limit(6000, model), model, effort)
  res <- claude_run(agent, list(list(body = body, read = 1L,
                                     mock = function() mock_advisor(fields, contrasts, gids))))[[1]]
  if (!isTRUE(res$ok)) stop("Advisor failed: ", res$error %||% "unknown error")
  res$parsed
}

# Every number the advisor writes needs a source it was given: the plan's own text, the contrast
# it cites (the cut-off and the values on each side), the guidance entry it cites, or a passage
# it quotes from a precedent's record and that code finds there. Shares, intervals and numbers
# of trials come only from code, beside the text. Wording that claims an effect is flagged.
.numbers <- function(x) {
  x <- gsub("NCT[0-9]{8}", " ", x %||% "")
  m <- regmatches(x, gregexpr("[0-9]+(\\.[0-9]+)?", x))[[1]]
  unique(m)
}
# Names with a digit (CD4, PD-1, ZX-101) are not numbers, and 0.30 is 0.3.
.unsourced <- function(x, sources) {
  x <- .numbers(gsub("\\b[A-Z][A-Za-z]*-?[0-9]+[A-Za-z]*\\b", " ", x, perl = TRUE))
  x[!as.numeric(x) %in% as.numeric(.numbers(paste(sources, collapse = " ")))]
}
.CAUSAL <- paste0("\\b(will|would|should) (improve|increase|reduce|decrease|boost|speed|accelerate|lower|raise|prevent|ensure)",
                  "|(?<!\\bno |\\bany |specific |single |all-)\\b(causes?|caused)\\b|\\bleads? to\\b|\\bresults? in\\b|\\bensures?\\b|\\bguarantees?\\b")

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

.TRIAL_COUNT <- paste0("\\b([0-9]+|", paste(names(.NUMWORD_VALUES), collapse = "|"), "|most|mostly|nearly all|almost all|half) (of (the |these |those )?)?([a-z-]+ ){0,2}(precedents|trials)\\b")

check_advisor <- function(out, source, prec, contrasts, plan_fields, evidence = NULL) {
  sug <- out$suggestions %||% list()
  steps_of <- function(s) trimws(as.character(unlist(s$steps)))
  free <- function(s) paste(c(s$change, steps_of(s), s$rationale, s$scientific_cost), collapse = " ")
  used <- source   # what the summary may take a number from: the sources of every suggestion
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
    ct <- if (is.null(contrasts) || !cid %in% contrasts$id) NULL else contrasts[contrasts$id == cid, ]
    q <- .s(s$plan_quote)   # from the plan's text, or the words of the confirmed profile that the contrast shows
    if (nzchar(q) && !quote_in_source(q, paste(c(source, ct$plan_has), collapse = "\n"))) flags <- c(flags, "plan quote not found")
    qs <- Filter(function(z) nzchar(.s(z$quote)), s$precedent_quotes %||% list())
    q_nct <- vapply(qs, function(z) .s(z$nct), ""); q_txt <- vapply(qs, function(z) .s(z$quote), "")
    q_ok <- vapply(seq_along(qs), function(i) q_nct[i] %in% names(evidence$texts) && quote_in_source(q_txt[i], plain_registry_text(evidence$texts[[q_nct[i]]])), NA)
    if (any(!q_ok)) flags <- c(flags, paste("passage not found in the record of", paste(unique(q_nct[!q_ok]), collapse = ", ")))
    from <- c(source, ct$change, ct$plan_has, ct$planned_is, ct$changed_is, if (f == "sites") c(ct$planned_detail, ct$changed_detail),
              GUIDANCE$text[GUIDANCE$id == gid], q_txt[q_ok])
    used <- c(used, from)
    bad_n <- .unsourced(free(s), from)
    if (length(bad_n)) flags <- c(flags, paste("number without a source:", paste(bad_n, collapse = ", ")))
    if (!is.null(s$steps)) {   # from draft 3.4
      if (!length(steps_of(s))) flags <- c(flags, "no steps")
      if (f == "sites" && !any(.numbers(.s(ct$changed_is)) %in% .numbers(.s(s$change)))) flags <- c(flags, "the change does not name the cut-off")
    }
    if (grepl(.CAUSAL, free(s), ignore.case = TRUE, perl = TRUE)) flags <- c(flags, "effect wording")
    tc <- regmatches(free(s), gregexpr(.TRIAL_COUNT, free(s), ignore.case = TRUE, perl = TRUE))[[1]]
    cw <- .count_words(gsub(.TRIAL_COUNT, " ", free(s), ignore.case = TRUE, perl = TRUE), .numbers(paste(from, collapse = " ")))
    if (length(c(tc, cw))) flags <- c(flags, paste0("count in words (", paste(unique(tolower(c(tc, cw))), collapse = ", "), "); check it against the dossier"))
    data.frame(k = k, field = f, change = .s(s$change), contrast_id = cid, guidance_id = gid,
               steps = paste(steps_of(s), collapse = "\n"), quotes = paste(sprintf("%s: %s", q_nct[q_ok], q_txt[q_ok]), collapse = "\n"),
               precedents = paste(ncts, collapse = ", "), strength = str, rationale = .s(s$rationale),
               scientific_cost = .s(s$scientific_cost), ok = !length(flags),
               flags = paste(flags, collapse = "; "), stringsAsFactors = FALSE)
  })
  sm <- .s(out$summary)
  summary_flags <- c(if (length(.unsourced(sm, used))) "number in summary without a source",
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
  txt <- function(k) if (is.null(ct) || is.null(ct[[k]])) rep("", nrow(s)) else ifelse(is.na(ct[[k]]), "", ct[[k]])
  own <- function(k) if (is.null(s[[k]])) rep("", nrow(s)) else s[[k]]   # advice from before draft 3.4 has no steps
  data.frame(field = s$field, change = advisor_words(s$change), steps = advisor_words(own("steps")), quotes = own("quotes"),
             plan_has = txt("plan_has"), planned_is = txt("planned_is"), changed_is = txt("changed_is"), planned_detail = txt("planned_detail"),
             changed_detail = txt("changed_detail"), planned_S = num("planned_S"), changed_S = num("changed_S"),
             planned_industry = num("planned_industry"), changed_industry = num("changed_industry"),
             support = sup, precedent_evidence = ev, precedents = s$precedents,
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
      precedent_ncts = list(), guidance_id = if (length(g)) g[1] else "none", precedent_quotes = list(),
      steps = list("Mock step before the protocol is final.", "Mock step before sites open."),
      rationale = "Mock rationale.", scientific_cost = "Mock cost.",
      strength = if (isTRUE(ct$diff_hi < 0)) "supported_by_contrast" else "contrast_suggestive_only")
    if (length(sug) == 2) break
  }
  list(summary = "Mock summary.", suggestions = sug,
       context_notes = list(list(field = "sponsor_class", note = "Mock note.")), questions_for_team = list("Mock question?"))
}
