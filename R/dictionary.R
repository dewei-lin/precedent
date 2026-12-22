# Data dictionary of the precedent dossier (user decision, 2026-12-19): gather every
# registry field that helps a statistician read a precedent, and say for each one whether
# it feeds the model or is shown for reference only. `role` values:
#   similarity   enters the similarity weight of a precedent (Table of attributes)
#   base rate    defines the design cells of the reference-class prior
#   advisor      used by code for the advisor's what-if contrasts
#   outcome      defines or describes the outcome
#   reference    shown to the statistician only; never a model input
# `source`: registry (ClinicalTrials.gov record as it stands today), code (computed from the
# registry), matcher or labeller (language model, checked by code).
DOSSIER_FIELDS <- read.csv(text = '
column,label,source,role,note
nct,NCT number,registry,reference,Link to the record
title,Brief title,registry,reference,
official_title,Official title,registry,reference,
acronym,Acronym,registry,reference,
sponsor,Lead sponsor,registry,reference,As registered
sponsor_class,Registry sponsor class,registry,reference,Chosen by the sponsor and inconsistent across cooperative groups
sponsor_type,Sponsor type,code,similarity; base rate,"Industry, NIH or cooperative group, or academic or non-profit; registry class plus a name rule"
sponsor_prior_n,Sponsor\'s earlier phase II cancer trials,code,similarity,Trials the lead sponsor registered before this trial started
sponsor_prior_closed,Sponsor\'s earlier trials with a known outcome,code,reference,Window closed before this trial started
sponsor_prior_failed,Of which failed to recruit,code,reference,Labels as of today
collaborators,Collaborators,registry,reference,
collab_industry,Industry collaborator,code,reference,Associated with no change in failure after adjustment (pool screen)
collab_nih_network,NIH or cooperative-group collaborator,code,reference,Adjusted odds ratio 0.72 in the pool screen
resp_party,Responsible party,registry,reference,"Sponsor, principal investigator or sponsor-investigator"
pi_name,Principal investigator or study chair,registry,reference,
pi_affiliation,Investigator affiliation,registry,reference,
start,Start (year-month),registry,similarity,Era distance
status,Overall status,registry,outcome,
status_verified,Status last verified,registry,reference,
last_known_status,Last known status,registry,reference,For records of unknown status
why_stopped,Stated reason for stopping,registry,outcome,
category,Stop category,labeller,outcome,Recruitment stops are failures
subreason,Sub-reason or detail,labeller,outcome; advisor,Recruitment sub-reason or the detail of an other stop
phase,Phase,registry,similarity,
purpose,Primary purpose,registry,ranking,"Treatment, or supportive care, prevention, screening or diagnosis; the ranking sets non-treatment trials apart"
allocation,Allocation,registry,reference,
intervention_model,Intervention model,registry,reference,
comparator,Comparator,code,similarity; base rate; advisor,From arm types
masked,Masked,code,similarity; base rate; advisor,
interventions,Interventions,registry,reference,
intervention_types,Intervention types,registry,reference,
primary_outcomes,Primary outcomes with time frames,registry,reference,
n_primary,Number of primary outcomes,registry,reference,
n_secondary,Number of secondary outcomes,registry,reference,
enroll_n,Enrollment,registry,reference,Actual for closed trials; the planned number is overwritten in the record
enroll_type,Enrollment type,registry,reference,ACTUAL or ESTIMATED
n_sites,Number of sites listed,registry,similarity; advisor,Final list; a stopped trial may list fewer sites than planned
countries,Countries,registry,reference,
regions,Regions,code,similarity; base rate; advisor,
facilities,Sites (first 20),registry,reference,
min_age,Minimum age (years),registry,reference,
max_age,Maximum age (years),registry,reference,
sex,Sex,registry,reference,
n_incl,Inclusion criteria (count),code,reference,Approximate count of list items
n_excl,Exclusion criteria (count),code,reference,Approximate count of list items
elig_words,Eligibility text length (words),code,reference,
has_dmc,Data monitoring committee,registry,reference,
fda_drug,FDA-regulated drug,registry,reference,Not stated for most records before 2017
has_results,Results posted,registry,reference,Reflects the outcome; never a model input
results_first_post,Results first posted,registry,reference,
has_protocol_doc,Protocol document posted,registry,reference,The protocol may state the sample-size assumptions
has_sap_doc,Statistical analysis plan posted,registry,reference,
result_pmids,PubMed IDs of result publications,registry,reference,
n_references,Number of references,registry,reference,
d_ind,Tumour and setting distance,matcher,similarity,
d_line,Line of therapy distance,matcher,similarity,
d_bio,Biomarker distance,matcher,similarity,
d_elig,Eligibility restriction distance,matcher,similarity; advisor,
', stringsAsFactors = FALSE, strip.white = TRUE)

# Markdown table of the dictionary, for the documents.
dossier_fields_md <- function() {
  d <- DOSSIER_FIELDS
  c("| Column | Label | Source | Role | Note |", "|---|---|---|---|---|",
    sprintf("| `%s` | %s | %s | %s | %s |", d$column, d$label, d$source, d$role, ifelse(is.na(d$note), "", d$note)))
}

# Reference rows of one precedent for the detail panel: label, value and role, for the
# fields the panel does not already show.
dossier_reference_rows <- function(t) {
  shown <- c("nct", "title", "why_stopped", "category", "subreason", "status")
  d <- DOSSIER_FIELDS[DOSSIER_FIELDS$column %in% names(t) & !DOSSIER_FIELDS$column %in% shown & !grepl("^d_", DOSSIER_FIELDS$column), ]
  v <- vapply(d$column, function(k) { x <- t[[k]][1]
    if (is.null(x) || length(x) == 0 || is.na(x) || !nzchar(as.character(x))) "not available"
    else if (k == "purpose") purpose_label(x) else as.character(x) }, "")
  data.frame(label = d$label, value = v, role = d$role, stringsAsFactors = FALSE)
}
