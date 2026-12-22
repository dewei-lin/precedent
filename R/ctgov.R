# ClinicalTrials.gov API v2 client.

CTGOV_BASE <- "https://clinicaltrials.gov/api/v2"

# Registry fields of a dossier (no long text). The search for a condition group uses a shorter list (R/search.R).
CTGOV_STRUCT_FIELDS <- c(
  "NCTId", "BriefTitle", "OverallStatus", "WhyStopped", "StartDate", "StartDateType",
  "PrimaryCompletionDate", "CompletionDate", "CompletionDateType",
  "StudyFirstPostDate", "LastUpdatePostDate", "LeadSponsorName", "LeadSponsorClass",
  "Condition", "Phase", "DesignAllocation", "DesignMasking", "DesignPrimaryPurpose",
  "EnrollmentCount", "EnrollmentType", "ArmGroupType", "InterventionName",
  "LocationCountry", "ConditionMeshId", "ConditionMeshTerm",
  "ConditionAncestorId", "ConditionAncestorTerm",
  # Added 2026-12-19 for the dossier and the predictor screen. Every field is the record as it
  # stands today; HasResults reflects the outcome and is never used for similarity.
  "CollaboratorName", "CollaboratorClass", "ResponsiblePartyType", "OversightHasDMC", "IsFDARegulatedDrug",
  "MinimumAge", "MaximumAge", "Sex", "HealthyVolunteers", "InterventionType", "DesignInterventionModel",
  "HasResults", "EligibilityCriteria",
  # Reference fields for the dossier (shown to the statistician, not used by the model).
  "Acronym", "OfficialTitle", "PrimaryOutcomeMeasure", "PrimaryOutcomeTimeFrame",
  "SecondaryOutcomeMeasure", "LargeDocHasProtocol", "LargeDocHasSAP", "ReferencePMID", "ReferenceType",
  "OverallOfficialName", "OverallOfficialAffiliation", "OverallOfficialRole", "StatusVerifiedDate",
  "LastKnownStatus", "ResultsFirstPostDate", "LocationFacility"
)

# Text the matcher reads. Status, dates, enrollment and the reason for stopping
# are left out so the matcher never sees how a candidate turned out.
CTGOV_TEXT_FIELDS <- c(
  "NCTId", "BriefTitle", "OfficialTitle", "Condition", "Keyword", "BriefSummary",
  "Phase", "ArmGroupLabel", "ArmGroupType", "ArmGroupDescription",
  "InterventionName", "InterventionType", "EligibilityCriteria",
  "MinimumAge", "MaximumAge", "Sex"
)

ctgov_request <- function(path = "studies") {
  httr2::request(CTGOV_BASE) |>
    httr2::req_url_path_append(path) |>
    httr2::req_user_agent("R httr2") |>
    httr2::req_throttle(capacity = 40, fill_time_s = 60) |>
    httr2::req_retry(max_tries = 5,
                     is_transient = function(r) httr2::resp_status(r) %in% c(429, 500, 502, 503, 504)) |>
    httr2::req_timeout(120)
}

# Sends requests at once and returns the contents of the answers. PRECEDENT_SEARCH_CACHE, a folder, keeps
# every answer and reuses it: for repeated test runs, so that they do not burden the registry.
ctgov_perform <- function(reqs) {
  dir <- Sys.getenv("PRECEDENT_SEARCH_CACHE"); if (nzchar(dir)) dir.create(dir, showWarnings = FALSE, recursive = TRUE)
  f <- if (nzchar(dir)) file.path(dir, paste0(vapply(reqs, function(r) digest::digest(r$url, "xxhash64"), ""), ".json")) else rep("", length(reqs))
  need <- which(!nzchar(f) | !file.exists(f))
  out <- vector("list", length(reqs))
  if (length(need)) {
    res <- tryCatch(httr2::req_perform_parallel(reqs[need], progress = FALSE), error = function(e) stop(ctgov_problem(e), call. = FALSE))
    for (k in seq_along(need)) { i <- need[k]
      if (nzchar(f[i])) writeBin(res[[k]]$body, f[i])
      out[[i]] <- httr2::resp_body_json(res[[k]], simplifyVector = FALSE) }
  }
  for (i in setdiff(seq_along(reqs), need)) out[[i]] <- jsonlite::fromJSON(f[i], simplifyVector = FALSE)
  out
}
# What went wrong, in words for the user.
ctgov_problem <- function(e) {
  code <- if (inherits(e, "httr2_http")) e$status %||% httr2::resp_status(e$resp) else NA
  if (code %in% 429) "ClinicalTrials.gov is receiving too many requests from this computer. Wait a minute, then search again."
  else if (!is.na(code)) sprintf("ClinicalTrials.gov answered with an error (HTTP %s). Search again in a few minutes.", code)
  else "ClinicalTrials.gov could not be reached. Check the internet connection, then search again."
}

ctgov_page_request <- function(query = list(), fields, page_token = NULL, page_size = 1000) {
  q <- c(query, list(fields = paste(fields, collapse = ","), pageSize = page_size,
                     countTotal = "true"))
  if (!is.null(page_token)) q$pageToken <- page_token
  do.call(httr2::req_url_query, c(list(ctgov_request("studies")), q))
}
ctgov_page <- function(...) ctgov_perform(list(ctgov_page_request(...)))[[1]]

# Several searches at once, each followed to its last page or to `max_pages`. `fields`, `page_size` and
# `max_pages` are one value for all searches, or one for each. Returns the studies of each search and the
# number of trials the registry reports for it.
ctgov_fetch_many <- function(queries, fields, page_size = 1000, max_pages = Inf) {
  n <- length(queries); fields <- if (is.list(fields)) fields else rep(list(fields), n)
  page_size <- rep_len(page_size, n); max_pages <- rep_len(max_pages, n)
  out <- rep(list(list()), n); total <- rep(0L, n); token <- vector("list", n); todo <- seq_len(n); page <- 0
  while (length(todo)) {
    page <- page + 1
    res <- ctgov_perform(lapply(todo, function(i) ctgov_page_request(queries[[i]], fields[[i]], token[[i]], page_size[i])))
    for (k in seq_along(todo)) { i <- todo[k]
      out[[i]] <- c(out[[i]], res[[k]]$studies); token[i] <- list(res[[k]]$nextPageToken)
      if (!is.null(res[[k]]$totalCount)) total[i] <- as.integer(res[[k]]$totalCount) }
    todo <- todo[!vapply(token[todo], is.null, TRUE) & page < max_pages[todo]]
  }
  list(studies = out, total = total)
}

# All pages of a query. `on_page` receives the page number and running count.
ctgov_fetch_all <- function(query, fields, page_size = 1000, max_pages = Inf, on_page = NULL) {
  out <- list(); token <- NULL; page <- 0; total <- NA
  repeat {
    page <- page + 1
    res <- ctgov_page(query, fields, token, page_size)
    if (!is.null(res$totalCount)) total <- res$totalCount
    out <- c(out, res$studies)
    if (!is.null(on_page)) on_page(page, length(out), total)
    token <- res$nextPageToken
    if (is.null(token) || page >= max_pages) break
  }
  out
}

ctgov_fetch_ids <- function(ids, fields = CTGOV_TEXT_FIELDS) {
  ids <- unique(ids)
  chunks <- split(ids, ceiling(seq_along(ids) / 100))
  unlist(lapply(chunks, function(ch) {
    ctgov_fetch_all(list(filter.ids = paste(ch, collapse = ",")), fields, page_size = 100)
  }), recursive = FALSE)
}

ctgov_data_timestamp <- function() ctgov_perform(list(ctgov_request("version")))[[1]]$dataTimestamp

# ---- parsing --------------------------------------------------------------

.chr <- function(x) if (is.null(x)) NA_character_ else as.character(x)
.int <- function(x) if (is.null(x)) NA_integer_ else as.integer(x)
.lgl <- function(x) if (is.null(x)) NA else as.logical(x)
# "18 Years", "6 Months" -> years; NA when not stated.
age_years <- function(x) {
  if (is.null(x) || !nzchar(x)) return(NA_real_)
  n <- suppressWarnings(as.numeric(sub(" .*", "", x))); u <- tolower(sub("^[0-9.]+ ", "", x))
  n / ifelse(grepl("^year", u), 1, ifelse(grepl("^month", u), 12, ifelse(grepl("^week", u), 52, ifelse(grepl("^day", u), 365, NA))))
}
# Primary outcomes as "measure [time frame]", joined, at most 600 characters.
outcome_text <- function(o) {
  if (is.null(o) || !length(o)) return(NA_character_)
  v <- vapply(o, function(z) paste0(norm_ws(.s(z$measure)), if (!is.null(z$timeFrame)) paste0(" [", norm_ws(z$timeFrame), "]") else ""), "")
  substr(paste(v, collapse = " || "), 1, 600)
}
# First principal investigator or study chair listed, else the first official.
official_field <- function(off, k) {
  if (is.null(off) || !length(off)) return(NA_character_)
  r <- vapply(off, function(z) .s(z$role), "")
  i <- c(which(r %in% c("PRINCIPAL_INVESTIGATOR", "STUDY_CHAIR")), 1L)[1]
  .chr(off[[i]][[k]])
}
# Approximate number of inclusion and exclusion criteria: list items (numbered or bulleted
# lines) before and after the "Exclusion Criteria" heading. A text with no list items
# counts its non-empty lines instead.
criteria_count <- function(txt) {
  if (is.null(txt) || !nzchar(txt)) return(c(incl = NA_integer_, excl = NA_integer_))
  sp <- regexpr("(?i)exclusion criteria", txt, perl = TRUE)
  inc <- if (sp > 0) substr(txt, 1, sp - 1) else txt; exc <- if (sp > 0) substr(txt, sp, nchar(txt)) else ""
  cnt <- function(t) { l <- trimws(strsplit(t, "\n", fixed = TRUE)[[1]]); l <- l[nzchar(l)]
    l <- l[!grepl("(?i)^(inclusion|exclusion) criteria:?$", l, perl = TRUE)]
    b <- grepl("^([*\\-\u2022]|[0-9]+[.)]|[a-z][.)])\\s*", l, perl = TRUE)
    as.integer(if (any(b)) sum(b) else length(l)) }
  c(incl = cnt(inc), excl = if (nzchar(exc)) cnt(exc) else 0L)
}
.s <- function(x, empty = "") if (is.null(x) || (length(x) == 1 && is.na(x))) empty else as.character(x)
.pluck_chr <- function(lst, name) {
  if (is.null(lst)) return(character(0))
  v <- vapply(lst, function(e) .chr(e[[name]]), character(1))
  v[!is.na(v)]
}

# Which comparator a trial uses, from its arm types.
comparator_from_arms <- function(arm_types) {
  a <- unique(arm_types)
  if ("PLACEBO_COMPARATOR" %in% a) return("placebo")
  if ("SHAM_COMPARATOR" %in% a) return("sham")
  if ("ACTIVE_COMPARATOR" %in% a) return("active")
  if ("NO_INTERVENTION" %in% a) return("no_intervention")
  if (length(arm_types) <= 1) return("none")
  "other"
}

parse_struct_study <- function(s) {
  ps <- s$protocolSection; sm <- ps$statusModule; dm <- ps$designModule
  arms <- .pluck_chr(ps$armsInterventionsModule$armGroups, "type")
  interventions <- .pluck_chr(ps$armsInterventionsModule$interventions, "name")
  countries <- .pluck_chr(ps$contactsLocationsModule$locations, "country")
  phases <- unlist(dm$phases) %||% character(0)
  list(
    row = data.frame(
      nct = .chr(ps$identificationModule$nctId),
      title = .chr(ps$identificationModule$briefTitle),
      status = .chr(sm$overallStatus),
      why_stopped = .chr(sm$whyStopped),
      start_raw = .chr(sm$startDateStruct$date),
      start_type = .chr(sm$startDateStruct$type),
      pcd_raw = .chr(sm$primaryCompletionDateStruct$date),
      cd_raw = .chr(sm$completionDateStruct$date),
      cd_type = .chr(sm$completionDateStruct$type),
      first_post_raw = .chr(sm$studyFirstPostDateStruct$date),
      last_update_raw = .chr(sm$lastUpdatePostDateStruct$date),
      sponsor = .chr(ps$sponsorCollaboratorsModule$leadSponsor$name),
      sponsor_class = .chr(ps$sponsorCollaboratorsModule$leadSponsor$class),
      conditions = paste(unlist(ps$conditionsModule$conditions), collapse = "; "),
      phase = paste(phases, collapse = "|"),
      allocation = .chr(dm$designInfo$allocation),
      masking = .chr(dm$designInfo$maskingInfo$masking),
      purpose = .chr(dm$designInfo$primaryPurpose),
      enroll_n = .int(dm$enrollmentInfo$count),
      enroll_type = .chr(dm$enrollmentInfo$type),
      n_arms = length(arms),
      arm_types = paste(sort(unique(arms)), collapse = "|"),
      comparator = comparator_from_arms(arms),
      intervention_key = if (length(interventions)) tolower(norm_ws(interventions[1])) else NA_character_,
      n_sites = length(countries),
      countries = paste(sort(unique(countries)), collapse = "|"),
      regions = paste(to_regions(unique(countries)), collapse = "|"),
      collaborators = paste(.pluck_chr(ps$sponsorCollaboratorsModule$collaborators, "name"), collapse = " | "),
      collab_classes = paste(.pluck_chr(ps$sponsorCollaboratorsModule$collaborators, "class"), collapse = "|"),
      resp_party = .chr(ps$sponsorCollaboratorsModule$responsibleParty$type),
      has_dmc = .lgl(ps$oversightModule$oversightHasDmc),
      fda_drug = .lgl(ps$oversightModule$isFdaRegulatedDrug),
      min_age = age_years(ps$eligibilityModule$minimumAge),
      max_age = age_years(ps$eligibilityModule$maximumAge),
      sex = .chr(ps$eligibilityModule$sex),
      healthy_vol = .lgl(ps$eligibilityModule$healthyVolunteers),
      intervention_types = paste(sort(unique(.pluck_chr(ps$armsInterventionsModule$interventions, "type"))), collapse = "|"),
      intervention_model = .chr(dm$designInfo$interventionModel),
      has_results = isTRUE(s$hasResults),
      n_incl = criteria_count(ps$eligibilityModule$eligibilityCriteria)[["incl"]],
      n_excl = criteria_count(ps$eligibilityModule$eligibilityCriteria)[["excl"]],
      elig_words = if (is.null(ps$eligibilityModule$eligibilityCriteria)) NA_integer_ else
        length(strsplit(norm_ws(ps$eligibilityModule$eligibilityCriteria), " ", fixed = TRUE)[[1]]),
      acronym = .chr(ps$identificationModule$acronym),
      official_title = .chr(ps$identificationModule$officialTitle),
      interventions = paste(interventions, collapse = "; "),
      primary_outcomes = outcome_text(ps$outcomesModule$primaryOutcomes),
      n_primary = length(ps$outcomesModule$primaryOutcomes %||% list()),
      n_secondary = length(ps$outcomesModule$secondaryOutcomes %||% list()),
      has_protocol_doc = any(vapply(s$documentSection$largeDocumentModule$largeDocs %||% list(), function(d) isTRUE(d$hasProtocol), TRUE)),
      has_sap_doc = any(vapply(s$documentSection$largeDocumentModule$largeDocs %||% list(), function(d) isTRUE(d$hasSap), TRUE)),
      result_pmids = { r <- ps$referencesModule$references %||% list()
        paste(.pluck_chr(Filter(function(z) identical(z$type, "RESULT"), r), "pmid"), collapse = ";") },
      n_references = length(ps$referencesModule$references %||% list()),
      pi_name = official_field(ps$contactsLocationsModule$overallOfficials, "name"),
      pi_affiliation = official_field(ps$contactsLocationsModule$overallOfficials, "affiliation"),
      pi_role = official_field(ps$contactsLocationsModule$overallOfficials, "role"),
      status_verified = .chr(sm$statusVerifiedDate),
      last_known_status = .chr(sm$lastKnownStatus),
      results_first_post = .chr(sm$resultsFirstPostDateStruct$date),
      facilities = { fa <- unique(.pluck_chr(ps$contactsLocationsModule$locations, "facility"))
        if (length(fa) > 20) paste0(paste(fa[1:20], collapse = " | "), " | and ", length(fa) - 20, " more") else paste(fa, collapse = " | ") },
      stringsAsFactors = FALSE
    ),
    mesh = {
      cb <- s$derivedSection$conditionBrowseModule
      m <- cb$meshes %||% list(); a <- cb$ancestors %||% list()
      ids <- c(.pluck_chr(m, "id"), .pluck_chr(a, "id"))
      terms <- c(.pluck_chr(m, "term"), .pluck_chr(a, "term"))
      kind <- c(rep("mesh", length(.pluck_chr(m, "id"))), rep("ancestor", length(.pluck_chr(a, "id"))))
      n <- min(length(ids), length(terms), length(kind))
      if (n == 0) NULL else data.frame(nct = .chr(ps$identificationModule$nctId),
                                        mesh_id = ids[seq_len(n)], term = terms[seq_len(n)],
                                        kind = kind[seq_len(n)], stringsAsFactors = FALSE)
    }
  )
}

# Plain-text record for the matcher: design and eligibility only.
format_trial_text <- function(s) {
  ps <- s$protocolSection
  arms <- ps$armsInterventionsModule$armGroups %||% list()
  arm_lines <- vapply(arms, function(a) {
    paste0("- ", .s(a$label), " [", .s(a$type), "]: ", norm_ws(.s(a$description)))
  }, character(1))
  ints <- .pluck_chr(ps$armsInterventionsModule$interventions, "name")
  em <- ps$eligibilityModule
  parts <- c(
    paste0("Title: ", .chr(ps$identificationModule$briefTitle)),
    if (!is.null(ps$identificationModule$officialTitle)) paste0("Official title: ", ps$identificationModule$officialTitle),
    paste0("Conditions: ", paste(unlist(ps$conditionsModule$conditions), collapse = "; ")),
    if (length(ps$conditionsModule$keywords)) paste0("Keywords: ", paste(unlist(ps$conditionsModule$keywords), collapse = "; ")),
    paste0("Phase: ", paste(unlist(ps$designModule$phases), collapse = ", ")),
    if (!is.null(ps$descriptionModule$briefSummary)) paste0("Brief summary: ", ps$descriptionModule$briefSummary),
    if (length(arm_lines)) paste(c("Arms:", arm_lines), collapse = "\n"),
    if (length(ints)) paste0("Interventions: ", paste(ints, collapse = "; ")),
    paste0("Ages: ", .s(em$minimumAge, "not stated"), " to ", .s(em$maximumAge, "not stated"),
           "; sex: ", .s(em$sex, "not stated")),
    paste0("Eligibility criteria:\n", .s(em$eligibilityCriteria, "not stated"))
  )
  paste(parts[!is.na(parts)], collapse = "\n")
}
