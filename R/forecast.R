# The forecast pipeline: confirmed profile -> retrieval -> matcher reads ->
# stop labels -> pooling -> report. Every number comes from code.

ATTR_FROM_FIELD <- c(indication = "ind", line_of_therapy = "line", biomarker = "bio", eligibility = "elig")

.num_or_na <- function(x) { v <- suppressWarnings(as.numeric(gsub("[^0-9.]", "", x %||% ""))); if (length(v) && !is.na(v)) v else NA_real_ }
.val <- function(profile, f) { v <- profile[[f]]$value %||% NA_character_; if (identical(v, "NOT_STATED") || !nzchar(v)) NA_character_ else v }

# The plan's sponsor group (sponsor_type, R/registry.R). A group the user chose stands; otherwise the
# record of the matched registry sponsor, then the profile's class with the name rule. A name alone
# does not make a sponsor academic: with no class stated, the group is unknown unless the name rule finds one.
plan_sponsor_type <- function(profile, ref, sponsor_names = NULL) {
  cls <- .val(profile, "sponsor_class")
  if (identical(profile$sponsor_class$status, "user")) return(names(SPONSOR_TYPE_CODES)[match(cls, SPONSOR_TYPE_CODES)])
  if (length(sponsor_names)) { k <- match(sponsor_names[1], ref$sponsor); return(sponsor_type(ref$sponsor_class[k], ref$sponsor[k])) }
  g <- sponsor_type(cls, .val(profile, "sponsor_name"))
  if (is.na(cls) && identical(g, "other")) NA_character_ else g
}

# Structured plan from the confirmed profile; code compares these fields.
# `sponsor_names`: registry names of the plan's sponsor from the sponsor picker (R/sponsor.R);
# without them the sponsor is matched by exact normalised name.
plan_from_profile <- function(profile, reg, group_id, sponsor_names = NULL) {
  as_of <- reg$as_of
  start <- parse_ym(.val(profile, "planned_start"))
  if (is.na(start)) start <- as_of
  phase <- .val(profile, "phase")
  sponsor <- .val(profile, "sponsor_name")
  masking <- .val(profile, "masking")
  group_all <- reg$trials[reg$trials$nct %in% group_ncts(reg, group_id), ]
  area_tab <- if (is.null(group_all$area)) character(0) else names(sort(table(group_all$area), decreasing = TRUE))   # a registry held in full only
  ref <- sponsor_ref(reg)
  list(
    group_id = group_id,
    group_term = reg$mesh$term[match(group_id, reg$mesh$mesh_id)],
    area = if (length(area_tab)) area_tab[1] else "Neoplasms",
    comparator = .val(profile, "comparator"),
    masked = if (is.na(masking)) NA else masking != "NONE",
    phase = if (is.na(phase)) NA else gsub("_", "|", phase),
    enrollment = .num_or_na(.val(profile, "enrollment")),
    sites = .num_or_na(.val(profile, "sites")),
    regions = to_regions(setdiff(unlist(profile$countries$values), "NOT_STATED")),   # none stated: missing, not the region "Other"
    sponsor_class = .val(profile, "sponsor_class"),
    sponsor_name = sponsor,
    sponsor_registry_names = sponsor_names,
    sponsor_type = plan_sponsor_type(profile, ref, sponsor_names),
    sponsor_prior_n = if (length(sponsor_names)) sponsor_record(sponsor_names, as_of, reg)$prior_n else if (is.na(sponsor)) NA_real_ else
      sponsor_count_before(norm_sponsor(sponsor), as_of, ref$sponsor_norm, ref$first_post_date),
    sponsor_track = if (length(sponsor_names)) sponsor_record(sponsor_names, as_of, reg)[c("closed", "failed")]
                    else if (is.na(sponsor)) NULL else as.list(sponsor_track(norm_sponsor(sponsor), as_of, ref)),
    start = start,
    # Trials open at a future start are unknown, so the count uses the as-of date.
    compet = open_counts(group_all, min(start, as_of)),
    as_of = as_of
  )
}

.STOP_WORDS <- c("with", "after", "and", "the", "for", "who", "whose", "patients", "adults", "adult",
                 "disease", "cancer", "trial", "study", "phase", "line", "therapy", "treatment", "prior",
                 "stage", "advanced", "or", "not", "than", "more", "from", "have", "has", "been", "any",
                 "previously", "treated", "untreated", "versus", "plus", "alone", "stated")

key_tokens <- function(x) {
  t <- unlist(strsplit(tolower(paste(x, collapse = " ")), "[^a-z0-9]+"))
  unique(t[nchar(t) >= 3 & !t %in% .STOP_WORDS])
}

# Share of the profile's key words found in each candidate's title and
# conditions, each word weighted by how rare it is among the candidates
# (words every candidate shares, such as the disease name, count little).
# Used only to rank candidates for reading, never in the weights.
text_overlap <- function(profile, titles, conditions) {
  pk <- key_tokens(c(profile$indication$value, profile$biomarker$value,
                     profile$line_of_therapy$value, profile$intervention$value))
  if (!length(pk)) return(rep(0, length(titles)))
  ck <- lapply(seq_along(titles), function(i) key_tokens(c(titles[i], conditions[i])))
  df <- vapply(pk, function(t) sum(vapply(ck, function(x) t %in% x, logical(1))), numeric(1))
  idf <- log((length(ck) + 1) / (df + 1))
  if (sum(idf) <= 0) return(rep(0, length(titles)))
  vapply(ck, function(x) sum(idf[pk %in% x]) / sum(idf), numeric(1))
}

# Word rarity for the ranking: search_group() stores it with the trials it finds; for a registry held in
# full it is computed once.
.rank_memo <- new.env()
registry_idf <- function(reg) {
  if (!is.null(reg$idf)) return(reg$idf)
  key <- paste(reg$meta[["data_timestamp"]], nrow(reg$trials))
  if (!identical(.rank_memo$key, key)) { .rank_memo$idf <- rank_idf(reg$trials); .rank_memo$key <- key }
  .rank_memo$idf
}

# Candidates: trials of the condition group whose window has closed and whose
# outcome is known; the top n are read.
# method "key_attributes" (default from 2026-12-19, R/ranking.R): tumour, then setting
#   and line, then biomarker, with design similarity as a tie-break.
# method "legacy": code distances plus word overlap, as used to draw the Q1 and Q2
#   test candidates (kept so those draws can be reproduced).
retrieve_candidates <- function(reg, plan, n = PRECEDENT$n_candidates, profile = NULL,
                                method = c("key_attributes", "legacy"), exclude = character(0), start_years = NULL) {
  method <- match.arg(method)
  group <- setdiff(group_ncts(reg, plan$group_id), exclude)
  tr <- reg$trials[reg$trials$nct %in% group, ]
  in_era <- in_start_years(tr$start_date, start_years)   # precedent era (R/era.R); NULL keeps every year
  counts <- list(group = nrow(tr), window_open = sum(!tr$window_closed),
                 stale = sum(tr$excluded_stale), unknown = sum(tr$window_closed & !tr$at_risk & !tr$excluded_stale),
                 outside_era = sum(tr$at_risk & !in_era))
  cand <- tr[tr$at_risk & in_era, ]
  if (!nrow(cand)) return(list(cand = cand, counts = c(counts, at_risk = 0, read = 0)))
  cand$compet <- open_counts(tr, cand$start_date)
  D <- code_distances(cand, plan)
  S <- NULL
  if (method == "key_attributes" && !is.null(profile)) {
    S <- key_attribute_scores(rank_plan_terms(profile), cand, registry_idf(reg), D = D)
    cand$first_pass <- key_attribute_rank_score(S)
    ord <- order(-cand$first_pass)
  } else {
    attrs <- setdiff(names(D), PRECEDENT$drop_attrs)
    M <- as.matrix(D[, attrs]); M[is.na(M)] <- 0.5
    overlap <- if (is.null(profile)) 0 else text_overlap(profile, cand$title, cand$conditions)
    # The overlap stands in for the three read attributes it approximates.
    cand$first_pass <- as.vector(M %*% THETA[attrs]) + sum(THETA[c("ind", "line", "bio")]) * (1 - overlap)
    ord <- order(cand$first_pass)
  }
  top <- head(ord, n)
  list(cand = cand[top, ], D = D[top, ], rank_scores = if (is.null(S)) NULL else cbind(nct = cand$nct[top], S[top, ]),
       counts = c(counts, at_risk = nrow(cand), read = length(top)), method = method)
}

# Candidate records as plain text, by NCT number.
# `keep = FALSE`, as in the app: the texts as the records stand now. The test scripts keep the texts in
# cache/ctgov, so that a repeated test reads the same words.
fetch_candidate_texts <- function(ncts, keep = TRUE) {
  if (!keep) {
    st <- ctgov_fetch_ids(ncts)
    out <- lapply(st, function(s) gsub("\r\n?", "\n", enc2utf8(format_trial_text(s))))
    names(out) <- vapply(st, function(s) s$protocolSection$identificationModule$nctId, "")
    return(out[intersect(ncts, names(out))])
  }
  dir <- file.path(PRECEDENT$cache_dir, "ctgov")
  dir.create(dir, showWarnings = FALSE, recursive = TRUE)
  f <- file.path(dir, paste0(ncts, ".txt"))
  need <- ncts[!file.exists(f)]
  if (length(need)) {
    studies <- ctgov_fetch_ids(need)
    for (s in studies) {
      id <- s$protocolSection$identificationModule$nctId
      writeLines(enc2utf8(format_trial_text(s)), file.path(dir, paste0(id, ".txt")), useBytes = TRUE)
    }
  }
  out <- lapply(ncts, function(id) {
    p <- file.path(dir, paste0(id, ".txt"))
    if (file.exists(p)) paste(readLines(p, encoding = "UTF-8", warn = FALSE), collapse = "\n") else NA_character_
  })
  names(out) <- ncts
  out[!is.na(out)]
}

refresh_labels <- function(reg, new_rows) {
  if (is.null(new_rows) || !nrow(new_rows)) return(reg)
  apply_labels(reg, rbind(reg$llm, new_rows[, names(reg$llm)]))
}

# Full forecast of the first draft, on a registry held in full; the app builds a dossier (run_dossier,
# R/dossier.R). `progress(stage, value, detail)` reports progress.
run_forecast <- function(reg, profile, group_id, n_candidates = PRECEDENT$n_candidates,
                         n_reads = PRECEDENT$n_reads, progress = function(...) NULL, sponsor_pick = NULL) {
  t0 <- Sys.time()
  progress("Matching the sponsor to the registry", 0.02, "")
  if (is.null(sponsor_pick)) sponsor_pick <- pick_sponsor(.val(profile, "sponsor_name"), reg)
  progress("Retrieving candidates", 0.05, "")
  plan <- plan_from_profile(profile, reg, group_id, sponsor_pick$matches)
  plan$sponsor_pick <- sponsor_pick[c("name", "matches", "related", "reason")]
  rc <- retrieve_candidates(reg, plan, n_candidates, profile)
  if (!nrow(rc$cand)) stop("No candidate trials with a closed window in this condition group.")

  progress("Fetching candidate records", 0.1, sprintf("%d records", nrow(rc$cand)))
  texts <- fetch_candidate_texts(rc$cand$nct)

  progress("Matcher reading candidates", 0.15, "")
  readings <- run_matcher(profile, texts, LLM_ATTRS, n_reads,
                          progress = function(done, total) progress("Matcher reading candidates", 0.15 + 0.7 * done / total,
                                                                     sprintf("%d of %d reads", done, total)))

  progress("Labeller reading stop reasons", 0.88, "")
  stopped <- rc$cand[rc$cand$stopped_in_window & rc$cand$label_source %in% "keyword rule", ]
  new_labels <- run_labeller(stopped$nct, stopped$why_stopped)
  reg <- refresh_labels(reg, new_labels)

  progress("Pooling", 0.95, "")
  base <- registry_base_rates(reg, group_id, plan$area)
  cand <- reg$trials[match(rc$cand$nct, reg$trials$nct), ]
  cand$compet <- rc$cand$compet
  state <- list(
    meta = list(product = "Precedent", version = PRECEDENT$version, prompt_version = PRECEDENT$prompt_version,
                model = if (PRECEDENT$llm_mode == "mock") "mock (no model calls)" else PRECEDENT$model,
                effort = PRECEDENT$effort, as_of = as.character(reg$as_of),
                registry_timestamp = reg$meta[["data_timestamp"]],
                created = format(Sys.time(), "%Y-%m-%d %H:%M:%S"),
                n_reads = n_reads, n_candidates = n_candidates, theta = as.list(THETA),
                dropped_attributes = PRECEDENT$drop_attrs, window_years = PRECEDENT$window_years,
                interval = PRECEDENT$interval, abstain_W = PRECEDENT$abstain_W),
    profile = profile, plan = plan, counts = rc$counts, base = base,
    cand = cand, code_D = rc$D, readings = readings, texts = texts,
    new_labels = new_labels, overrides = list(excluded = character(0), levels = NULL, log = NULL),
    seconds = as.numeric(difftime(Sys.time(), t0, units = "secs"))
  )
  state$result <- compute_pool(state)
  progress("Done", 1, "")
  state
}

# Distances on the read attributes, from the median of valid reads, or from
# one read when `read` is given (used for the noise check).
llm_distance_matrix <- function(readings, ncts, read = NULL, overrides = NULL) {
  if (!is.null(read)) readings <- readings[readings$read == read, ]
  s <- summarise_reads(readings)
  out <- matrix(0.5, nrow = length(ncts), ncol = length(LLM_ATTRS), dimnames = list(ncts, LLM_ATTRS))
  for (k in seq_len(nrow(s))) if (s$nct[k] %in% ncts) out[s$nct[k], s$attr[k]] <- s$d[k]
  if (!is.null(overrides) && nrow(overrides)) {
    for (k in seq_len(nrow(overrides))) if (overrides$nct[k] %in% ncts) out[overrides$nct[k], overrides$attr[k]] <- overrides$d[k]
  }
  out
}

compute_pool <- function(state) {
  cand <- state$cand
  keep <- !cand$nct %in% state$overrides$excluded
  ncts <- cand$nct
  L <- llm_distance_matrix(state$readings, ncts, overrides = state$overrides$levels)
  D <- cbind(as.data.frame(L), state$code_D)
  cluster <- ifelse(is.na(cand$intervention_key), NA, paste(cand$sponsor_norm, cand$intervention_key))
  # Stops without a usable reason have a missing outcome: they are shown, with a
  # similarity, but enter no forecast.
  use <- keep & !is.na(cand$y)
  w_all <- rep(0, nrow(cand))
  w_all[keep] <- candidate_weights(D[keep, , drop = FALSE], THETA, cluster[keep])
  w_all[use] <- candidate_weights(D[use, , drop = FALSE], THETA, cluster[use])
  b <- state$base
  f <- pool_forecast(w_all[use], cand$y[use], b$p0, b$m)
  sub <- cand$subreason
  parts <- split_by_reason(w_all[use], cand$y[use], sub[use], b$p0, b$m, b$SH)

  # Noise check: the forecast from each single read.
  reads <- sort(unique(state$readings$read))
  per_read <- vapply(reads, function(j) {
    Lj <- llm_distance_matrix(state$readings, ncts, read = j, overrides = state$overrides$levels)
    Dj <- cbind(as.data.frame(Lj), state$code_D)
    wj <- candidate_weights(Dj[use, , drop = FALSE], THETA, cluster[use])
    pool_forecast(wj, cand$y[use], b$p0, b$m)$p
  }, numeric(1))

  trials <- data.frame(
    nct = ncts, title = cand$title, weight = w_all, included = keep,
    outcome = ifelse(cand$y_missing %in% TRUE, "Stopped, no usable reason",
                     ifelse(cand$y >= 1, "Failed to recruit",
                            ifelse(cand$stopped_in_window, "Stopped, not for recruitment",
                                   ifelse(cand$status == "COMPLETED", "Completed", "Open at end of window")))),
    y = cand$y, status = cand$status, why_stopped = cand$why_stopped,
    category = ifelse(cand$stopped_in_window, cand$category, NA),
    subreason = ifelse((cand$y > 0) %in% TRUE, sub, ifelse(cand$stopped_in_window %in% TRUE & cand$subreason %in% names(OTHER_DETAILS), cand$subreason, NA)), label_source = ifelse(cand$stopped_in_window, cand$label_source, NA),
    # every stop with its label, in the window or after it, for the outcome breakdown and the dossier
    # (a stop after the window has y = 0 but its reason is still shown)
    stopped_in_window = cand$stopped_in_window %in% TRUE,
    stop_category = ifelse(cand$status %in% c("TERMINATED", "WITHDRAWN"), cand$category, NA),
    stop_subreason = ifelse(cand$status %in% c("TERMINATED", "WITHDRAWN"), cand$subreason, NA),
    purpose = cand$purpose %||% NA_character_,
    start = format(cand$start_date, "%Y-%m"), sponsor = cand$sponsor, sponsor_class = cand$sponsor_class,
    sponsor_type = cand$sponsor_type %||% sponsor_type(cand$sponsor_class, cand$sponsor),
    collaborators = cand$collaborators %||% NA_character_, collab_industry = cand$collab_industry %||% NA,
    resp_party = cand$resp_party %||% NA_character_, enrolled = ifelse(cand$enroll_type %in% "ACTUAL", cand$enroll_n, NA),
    n_criteria = (cand$n_incl %||% NA) + (cand$n_excl %||% NA), max_age = cand$max_age %||% NA, has_dmc = cand$has_dmc %||% NA,
    has_results = cand$has_results %||% NA,
    phase = cand$phase, comparator = cand$comparator, masked = cand$masked, sites = cand$n_sites,
    regions = cand$regions, stringsAsFactors = FALSE)
  # Every other dossier field of the data dictionary, for reference (R/dictionary.R).
  ref_cols <- setdiff(intersect(DOSSIER_FIELDS$column, names(cand)), names(trials))
  trials <- cbind(trials, cand[, ref_cols, drop = FALSE])
  trials <- cbind(trials, setNames(as.data.frame(round(as.matrix(D), 3)), paste0("d_", names(D))))
  trials <- trials[order(-trials$weight), ]
  rownames(trials) <- NULL
  list(forecast = f, parts = parts, per_read = per_read,
       spread = if (length(per_read) > 1) max(per_read) - min(per_read) else NA_real_,
       trials = trials)
}

# User override: exclude a trial or set an attribute level, with a reason;
# reruns the pooling only, no model call.
apply_override <- function(state, nct, type = c("exclude", "include", "level"), attr = NULL, level = NULL, reason = "") {
  type <- match.arg(type)
  ov <- state$overrides
  if (type == "exclude") ov$excluded <- union(ov$excluded, nct)
  if (type == "include") ov$excluded <- setdiff(ov$excluded, nct)
  if (type == "level") {
    row <- data.frame(nct = nct, attr = attr, d = unname(LEVELS[level]), stringsAsFactors = FALSE)
    old <- ov$levels
    if (!is.null(old)) old <- old[!(old$nct == nct & old$attr == attr), ]
    ov$levels <- rbind(old, row)
  }
  ov$log <- rbind(ov$log, data.frame(time = format(Sys.time(), "%Y-%m-%d %H:%M:%S"), nct = nct, type = type,
                                     attr = attr %||% NA_character_, level = level %||% NA_character_,
                                     reason = reason, stringsAsFactors = FALSE))
  state$overrides <- ov
  state$result <- compute_pool(state)
  state
}

# What-if: edit profile fields, reread only the edited attributes, repool.
run_whatif <- function(state, edits, n_reads = state$meta$n_reads, progress = function(...) NULL) {
  fields <- intersect(names(edits), names(ATTR_FROM_FIELD))
  if (!length(fields)) stop("Edit at least one of: ", paste(names(ATTR_FROM_FIELD), collapse = ", "))
  prof2 <- state$profile
  for (f in fields) prof2[[f]]$value <- edits[[f]]
  attrs <- unname(ATTR_FROM_FIELD[fields])
  new_reads <- run_matcher(prof2, state$texts, attrs, n_reads,
                           progress = function(done, total) progress("Rereading edited attributes", done / total,
                                                                      sprintf("%d of %d reads", done, total)))
  s2 <- state
  s2$profile <- prof2
  s2$readings <- rbind(state$readings[!state$readings$attr %in% attrs, ], new_reads)
  s2$result <- compute_pool(s2)
  sm <- summarise_reads(new_reads)
  same <- vapply(attrs, function(a) sum(sm$attr == a & sm$d == 0), numeric(1))
  list(state = s2, attrs = attrs, edits = edits[fields], precedent_same = same,
       change = s2$result$forecast$p - state$result$forecast$p,
       spread = state$result$spread)
}

# Everything needed to rebuild the numbers without calling the model.
export_state <- function(state) {
  x <- state
  x$texts <- NULL
  x$cand <- NULL
  jsonlite::toJSON(x, auto_unbox = TRUE, null = "null", na = "null", digits = NA, pretty = TRUE,
                   dataframe = "rows", Date = "ISO8601")
}
