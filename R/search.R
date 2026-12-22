# Online search of ClinicalTrials.gov (user decision, 2026-12-22). A run needs no registry file: each plan
# is compared with the records as they stand on ClinicalTrials.gov that day. A run asks for:
#   find_groups()            after the plan is read: MeSH terms near the profiler's term, with trial counts
#   search_group()           on the match page: the trials of the condition group, with the fields that the
#                            outcomes, the era chart and the ranking use
#   search_sponsor_names()   names for the sponsor picker to choose from
#   search_sponsors()        the trials of the plan's sponsor and of the sponsors of the trials read, which
#                            give each sponsor's number of earlier trials
#   complete_candidates()    every dossier field of the trials read
# Every search is for interventional phase II trials (not I/II or II/III) of cancer. Results stay in memory
# while the app is open, for at most 12 hours. search_group() returns the list the rest of the code calls
# `reg`: trials, mesh, meta, as_of, llm (labeller labels), idf (word weights), sponsors and search.

SEARCH_CANCER <- "cancer OR neoplasm OR tumor OR carcinoma OR lymphoma OR leukemia OR myeloma OR sarcoma OR melanoma"
SEARCH_PHASE2 <- "AREA[Phase]PHASE2 AND NOT AREA[Phase](PHASE1 OR PHASE3) AND AREA[StudyType]INTERVENTIONAL"
SEARCH_FIELDS <- c("NCTId", "BriefTitle", "OfficialTitle", "OverallStatus", "WhyStopped", "StartDate", "PrimaryCompletionDate",
  "CompletionDate", "StudyFirstPostDate", "LastUpdatePostDate", "LeadSponsorName", "LeadSponsorClass", "Condition", "Phase",
  "DesignMasking", "DesignPrimaryPurpose", "EnrollmentCount", "EnrollmentType", "ArmGroupType", "LocationCountry",
  "ConditionMeshId", "ConditionMeshTerm")
# A group with more trials than this is searched under the term itself: Neoplasms (27,000 trials with every cancer
# below it), Neoplasms by Site and Neoplasms by Histologic Type. The group then holds the trials filed under the
# term, for Neoplasms mostly trials open to several tumours. Every other group is searched in full.
SEARCH_MAX <- 10000

.SEARCH <- new.env(parent = emptyenv())
.fresh <- function() {
  if (is.null(.SEARCH$since) || difftime(Sys.time(), .SEARCH$since, units = "hours") > 12) {
    rm(list = ls(.SEARCH), envir = .SEARCH)
    .SEARCH$since <- Sys.time(); .SEARCH$info <- .SEARCH$groups <- .SEARCH$sponsors <- list()
  }
}
registry_timestamp <- function() { .fresh(); if (is.null(.SEARCH$stamp)) .SEARCH$stamp <- ctgov_data_timestamp(); .SEARCH$stamp }

.query <- function(filter = SEARCH_PHASE2, cond = SEARCH_CANCER, ...) list(query.cond = cond, filter.advanced = filter, ...)
count_trials <- function(queries) ctgov_fetch_many(queries, "NCTId", page_size = 1, max_pages = 1)$total
group_filter <- function(id, direct = FALSE) {
  own <- paste0("AREA[ConditionMeshId]", id)
  paste(SEARCH_PHASE2, "AND", if (direct) own else sprintf("(%s OR AREA[ConditionAncestorId]%s)", own, id))
}

# ---- records to tables ------------------------------------------------------------
# One row per trial from the fields of SEARCH_FIELDS, with the columns parse_struct_study (R/ctgov.R) gives
# them, plus the dates, sponsor type and keyword label the outcomes need. Trials outside the cancer scope
# (R/registry.R) are left out. `mesh`: the condition terms of each trial.
trial_table <- function(studies) {
  P <- lapply(studies, `[[`, "protocolSection")
  chr <- function(f) vapply(P, function(p) .chr(f(p)), "")
  arms <- lapply(P, function(p) .pluck_chr(p$armsInterventionsModule$armGroups, "type"))
  places <- lapply(P, function(p) .pluck_chr(p$contactsLocationsModule$locations, "country"))
  u <- unique(unlist(places)); region <- setNames(lapply(u, to_regions), u)   # each country looked up once
  tr <- data.frame(
    nct = chr(function(p) p$identificationModule$nctId), title = chr(function(p) p$identificationModule$briefTitle),
    official_title = chr(function(p) p$identificationModule$officialTitle), status = chr(function(p) p$statusModule$overallStatus),
    why_stopped = chr(function(p) p$statusModule$whyStopped), start_raw = chr(function(p) p$statusModule$startDateStruct$date),
    pcd_raw = chr(function(p) p$statusModule$primaryCompletionDateStruct$date), cd_raw = chr(function(p) p$statusModule$completionDateStruct$date),
    first_post_raw = chr(function(p) p$statusModule$studyFirstPostDateStruct$date), last_update_raw = chr(function(p) p$statusModule$lastUpdatePostDateStruct$date),
    sponsor = chr(function(p) p$sponsorCollaboratorsModule$leadSponsor$name), sponsor_class = chr(function(p) p$sponsorCollaboratorsModule$leadSponsor$class),
    conditions = vapply(P, function(p) paste(unlist(p$conditionsModule$conditions), collapse = "; "), ""),
    phase = vapply(P, function(p) paste(unlist(p$designModule$phases), collapse = "|"), ""),
    masking = chr(function(p) p$designModule$designInfo$maskingInfo$masking), purpose = chr(function(p) p$designModule$designInfo$primaryPurpose),
    enroll_n = vapply(P, function(p) .int(p$designModule$enrollmentInfo$count), 1L), enroll_type = chr(function(p) p$designModule$enrollmentInfo$type),
    comparator = vapply(arms, comparator_from_arms, ""), n_sites = lengths(places),
    countries = vapply(places, function(x) paste(sort(unique(x)), collapse = "|"), ""),
    regions = vapply(places, function(x) paste(sort(unique(unlist(region[unique(x)]))), collapse = "|"), ""), stringsAsFactors = FALSE)
  m <- lapply(studies, function(s) s$derivedSection$conditionBrowseModule$meshes)
  mesh <- data.frame(nct = rep(tr$nct, lengths(m)), mesh_id = vapply(unlist(m, recursive = FALSE), function(x) .chr(x$id), ""),
                     term = vapply(unlist(m, recursive = FALSE), function(x) .chr(x$term), ""), stringsAsFactors = FALSE)
  mesh$kind <- rep("mesh", nrow(mesh))
  tr <- tr[!duplicated(tr$nct), ]
  keep <- cancer_scope(tr, mesh)
  tr <- prepare_trials(tr[keep, ]); mesh <- mesh[mesh$nct %in% tr$nct, ]
  kw <- kw_label(tr$why_stopped)
  tr$kw_category <- kw$category; tr$kw_subreason <- kw$subreason
  tr$china_only <- tr$countries %in% "China"
  tr$sponsor_prior_n <- rep(NA_real_, nrow(tr))
  rownames(tr) <- NULL
  list(trials = tr, mesh = mesh)
}

# ---- condition groups -------------------------------------------------------------
# MeSH terms the user can choose the condition group from: those whose name is close to the profiler's term
# (`terms`: the term, then the broader one), among the terms of the trials that a search for it finds. A term
# with no such likeness, or an abbreviation, gives the commonest terms of those trials, and words for any cancer
# give Neoplasms. Columns mesh_id, term, n_trials and direct.
ANY_CANCER_RX <- "^((any|all|advanced|metastatic|refractory|recurrent|relapsed|solid|malignant|unresectable|locally|or|and) )*(tumou?rs?|cancers?|malignanc(y|ies)|neoplasms?)$"
find_groups <- function(terms, show = c(5, 3)) {
  .fresh()
  none <- data.frame(mesh_id = character(), term = character(), n_trials = integer(), direct = logical(), stringsAsFactors = FALSE)
  terms <- norm_ws(terms[!is.na(terms)]); terms <- terms[nzchar(terms) & terms != "NOT_STATED"]
  terms[grepl(ANY_CANCER_RX, terms, ignore.case = TRUE)] <- "Neoplasms"; terms <- unique(terms)
  if (!length(terms)) return(none)
  fields <- c("ConditionMeshId", "ConditionMeshTerm", "ConditionAncestorId", "ConditionAncestorTerm")
  look <- function(tt, form) ctgov_fetch_many(lapply(gsub("[^[:alnum:] ,'/-]", " ", tt), function(t)
    .query(cond = sprintf(form, t, SEARCH_CANCER))), fields, page_size = 300, max_pages = 1)$studies
  hits <- look(terms, "\"%s\" AND (%s)")
  few <- which(lengths(hits) < 5)   # not a phrase of the registry: search its words
  if (length(few)) hits[few] <- look(terms[few], "(%s) AND (%s)")
  near <- lapply(seq_along(terms), function(i) {
    b <- lapply(hits[[i]], function(s) s$derivedSection$conditionBrowseModule)
    of <- function(kind) do.call(rbind, lapply(seq_along(b), function(k) { x <- b[[k]][[kind]]
      if (length(x)) data.frame(nct = k, mesh_id = vapply(x, function(z) .chr(z$id), ""), term = vapply(x, function(z) .chr(z$term), ""), stringsAsFactors = FALSE) }))
    own <- of("meshes"); if (is.null(own)) return(NULL)
    v <- match_mesh(terms[i], mesh_vocabulary(list(mesh = rbind(own, of("ancestors")))), rep_len(show, length(terms))[i])
    # Without the exact term, a likeness of names counts only when one in ten of the trials found carries the
    # term, and never for an abbreviation: "GIST" looks like "Histologic".
    if (!any(tolower(v$term) == tolower(terms[i]))) v <- v[v$n_trials >= length(b) / 10 & nchar(terms[i]) > 5, ]
    if (nrow(v)) v else head(mesh_vocabulary(list(mesh = own)), 3)
  })
  near <- do.call(rbind, near)
  if (is.null(near)) return(none)
  near <- near[!duplicated(near$mesh_id), ]
  near$n_trials <- count_trials(lapply(near$mesh_id, function(id) .query(group_filter(id))))
  near$direct <- near$n_trials > SEARCH_MAX
  if (any(near$direct)) near$n_trials[near$direct] <- count_trials(lapply(near$mesh_id[near$direct], function(id) .query(group_filter(id, TRUE))))
  near <- near[near$n_trials > 0, ]; rownames(near) <- NULL
  for (i in seq_len(nrow(near))) .SEARCH$info[[near$mesh_id[i]]] <- list(term = near$term[i], n = near$n_trials[i], direct = near$direct[i])
  near
}
group_info <- function(id) {
  .fresh()
  if (is.null(.SEARCH$info[[id]])) {
    n <- count_trials(list(.query(group_filter(id)), .query(group_filter(id, TRUE)))); direct <- n[1] > SEARCH_MAX
    .SEARCH$info[[id]] <- list(term = NA_character_, n = n[1 + direct], direct = direct)
  }
  .SEARCH$info[[id]]
}

# ---- the trials of a condition group --------------------------------------------------
# Large searches are split by the date a trial was first posted, so that their parts arrive together.
POSTED_RANGES <- local({
  to <- as.Date(c("2006-12-31", "2010-12-31", "2014-12-31", "2018-12-31", "2022-12-31"))
  sprintf("AREA[StudyFirstPostDate]RANGE[%s, %s]", c("MIN", format(to + 1)), c(format(to), "MAX"))
})
# A sample of all phase II cancer trials, for the word weights of the ranking (word_rarity, R/ranking.R):
# those first posted in a March, about one in twelve. Fetched once while the app is open.
word_sample <- function() {
  if (is.null(.SEARCH$sample)) {
    y <- 2000:as.integer(format(Sys.Date(), "%Y"))
    q <- lapply(split(y, cut(y, c(-Inf, 2009, 2017, Inf))), function(v) .query(paste0(SEARCH_PHASE2, " AND (",
      paste(sprintf("AREA[StudyFirstPostDate]RANGE[%d-03-01, %d-03-31]", v, v), collapse = " OR "), ")")))
    st <- ctgov_fetch_many(unname(q), c("NCTId", "Condition", "BriefTitle", "OfficialTitle"))$studies
    P <- lapply(do.call(c, st), `[[`, "protocolSection"); chr <- function(f) vapply(P, function(p) .chr(f(p)), "")
    .SEARCH$sample <- list(nct = chr(function(p) p$identificationModule$nctId), n_all = count_trials(list(.query())),
      words = trial_words(data.frame(conditions = chr(function(p) paste(unlist(p$conditionsModule$conditions), collapse = "; ")),
                                     title = chr(function(p) p$identificationModule$briefTitle), official_title = chr(function(p) p$identificationModule$officialTitle))))
  }
  .SEARCH$sample
}

search_group <- function(mesh_id, progress = function(...) NULL) {
  .fresh()
  g <- .SEARCH$groups[[mesh_id]]; if (!is.null(g)) return(g)
  progress("Counting the trials of the condition group", 0.1)
  info <- group_info(mesh_id)
  if (!info$n) stop("ClinicalTrials.gov lists no phase II cancer trial in this condition group. Choose another group.", call. = FALSE)
  stamp <- registry_timestamp()
  progress(sprintf("Fetching %s trials", format(info$n, big.mark = ",")), 0.25)
  filter <- group_filter(mesh_id, info$direct)
  st <- ctgov_fetch_many(if (info$n > 1000) lapply(paste(filter, "AND", POSTED_RANGES), .query) else list(.query(filter)), SEARCH_FIELDS)$studies
  progress("Reading the records", 0.5)
  tb <- trial_table(do.call(c, unname(st)))
  if (!nrow(tb$trials)) stop("ClinicalTrials.gov lists no phase II cancer trial in this condition group. Choose another group.", call. = FALSE)
  term <- if (is.na(info$term)) tb$mesh$term[match(mesh_id, tb$mesh$mesh_id)] else info$term
  reg <- list(trials = tb$trials, mesh = rbind(tb$mesh, data.frame(nct = tb$trials$nct, mesh_id = mesh_id, term = term, kind = "group", stringsAsFactors = FALSE)),
              meta = c(data_timestamp = stamp))
  reg <- apply_labels(reg, NULL)
  reg$trials$sponsor_prior_closed <- reg$trials$sponsor_prior_failed <- NA_real_   # counted for the trials read (complete_candidates)
  reg$sponsors <- reg$trials[0, ]
  progress("Weighing the words of the records", 0.75)
  s <- word_sample(); out <- !s$nct %in% reg$trials$nct
  reg$idf <- word_rarity(trial_words(reg$trials), s$words[out], max(s$n_all, nrow(reg$trials) + sum(out)))
  reg$search <- list(group = mesh_id, term = term, term_itself_only = info$direct, found = info$n, in_scope = nrow(reg$trials),
                     searched_at = format(Sys.time(), "%Y-%m-%d %H:%M:%S"), condition = SEARCH_CANCER, filter = filter)
  .SEARCH$groups <- c(utils::tail(.SEARCH$groups, 7), setNames(list(reg), mesh_id))
  reg
}

# ---- sponsors ---------------------------------------------------------------------
# Words that many sponsors share; a name is searched by its other words when it has any.
.SP_COMMON <- c("university", "univ", "hospital", "hospitals", "cancer", "center", "centre", "centers", "institute", "institut", "medical", "research",
  "foundation", "group", "college", "national", "clinical", "oncology", "health", "pharmaceuticals", "pharmaceutical", "pharma", "therapeutics",
  "biosciences", "biotech", "sciences", "clinic", "school", "medicine", "comprehensive", "trials", "study", "international", "network",
  "department", "general", "city", "state", "system", "md", "phd", "dr", "prof")
# Lead sponsors that share a word with the stated name, as the sponsor picker's directory (R/sponsor.R). "MD
# Anderson" has to find "M.D. Anderson Cancer Center", so the words are searched one by one.
search_sponsor_names <- function(name) {
  .fresh()
  w <- .sp_words(norm_sponsor(name)); own <- w[!w %in% .SP_COMMON & nchar(w) > 1]
  if (!length(w)) return(sponsor_directory(list(trials = data.frame(sponsor = character(), sponsor_class = character(), sponsor_norm = character()))))
  lead <- if (length(own)) paste(sprintf("\"%s\"", own), collapse = " OR ") else paste(sprintf("\"%s\"", w), collapse = " AND ")
  st <- ctgov_fetch_many(list(.query(query.lead = lead)), c("LeadSponsorName", "LeadSponsorClass"), max_pages = 3)$studies[[1]]
  sp <- lapply(st, function(s) s$protocolSection$sponsorCollaboratorsModule$leadSponsor)
  d <- data.frame(sponsor = vapply(sp, function(x) .chr(x$name), ""), sponsor_class = vapply(sp, function(x) .chr(x$class), ""), stringsAsFactors = FALSE)
  d$sponsor_norm <- norm_sponsor(d$sponsor)
  sponsor_directory(list(trials = d))
}

# Every phase II cancer trial of the sponsors named, with its outcome. A name is searched by its first six
# words, since the registry refuses a search that is too long, and the names found are then compared in full.
# A dossier can do without these counts: when a search fails, its sponsors have none.
search_sponsors <- function(names) {
  .fresh()
  names <- unique(names[!is.na(names) & nzchar(names)]); key <- norm_sponsor(names)
  need <- !key %in% names(.SEARCH$sponsors)
  if (any(need)) {
    first6 <- vapply(strsplit(trimws(gsub("[^[:alnum:]&.,'/()-]+", " ", names[need])), " +"), function(w) paste(utils::head(w, 6), collapse = " "), "")
    for (s in split(which(need), ceiling(seq_len(sum(need)) / 20))) {
      w <- first6[match(s, which(need))]
      q <- lapply(split(w, ceiling(seq_along(w) / 5)), function(p) .query(paste0(SEARCH_PHASE2, " AND (", paste(sprintf("AREA[LeadSponsorName]\"%s\"", p), collapse = " OR "), ")")))
      st <- tryCatch(ctgov_fetch_many(unname(q), SEARCH_FIELDS)$studies, error = function(e) NULL)
      if (is.null(st)) next
      tb <- trial_table(do.call(c, st))
      tr <- apply_labels(c(tb, list(meta = c(data_timestamp = registry_timestamp()))), NULL)$trials
      for (k in unique(key[s])) .SEARCH$sponsors[[k]] <- tr[tr$sponsor_norm %in% k, ]
    }
  }
  out <- do.call(rbind, unname(.SEARCH$sponsors[unique(key)]))
  if (is.null(out)) out <- apply_labels(c(trial_table(list()), list(meta = c(data_timestamp = format(Sys.Date())))), NULL)$trials   # no name, or every search failed
  rownames(out) <- NULL
  out
}
with_sponsors <- function(reg, names) {
  new <- search_sponsors(names)
  reg$sponsors <- rbind(reg$sponsors, new[!new$nct %in% reg$sponsors$nct, ])
  reg
}

# ---- the trials read ----------------------------------------------------------------
# Adds every dossier field to the candidates of retrieve_candidates(), with each sponsor's earlier trials
# (their number, and how many with a closed window failed to recruit), and computes the code distances again:
# the sponsor's size enters the similarity weights. A registry held in full has these columns already.
complete_candidates <- function(rc, plan, reg) {
  if (is.null(reg$sponsors)) return(rc)
  cd <- rc$cand
  full <- prepare_trials(do.call(rbind, lapply(ctgov_fetch_ids(cd$nct, CTGOV_STRUCT_FIELDS), function(s) parse_struct_study(s)$row)))
  add <- setdiff(names(full), names(cd))
  cd[add] <- full[match(cd$nct, full$nct), add]
  ref <- search_sponsors(cd$sponsor)
  from <- cd$start_date; from[is.na(from)] <- cd$first_post_date[is.na(from)]
  cd$sponsor_prior_n <- sponsor_count_before(cd$sponsor_norm, from, ref$sponsor_norm, ref$first_post_date)
  tk <- sponsor_track(cd$sponsor_norm, cd$start_date, ref)
  cd$sponsor_prior_closed <- tk$closed; cd$sponsor_prior_failed <- tk$failed
  rc$cand <- cd; rc$D <- code_distances(cd, plan)
  rc
}
