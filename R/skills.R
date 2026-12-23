# The agents' instructions as exported to skills/ by scripts/export_skills.R: for each
# skill, the system prompt the app sends and, where it is fixed, the output schema. The
# export writes them into skills/<name>/; tests/testthat/test-skills.R fails when the
# files no longer match. The advisor's schema lists the fields, contrasts and guidance of
# each dossier, so it has no fixed schema here.
SKILLS <- list(
  `precedent-profiler` = list(agent = "profiler", version = DRAFTS$profiler$version,
    system = function() DRAFTS$profiler$system, schema = function() profiler_schema_v33(),
    source = "R/agents_onc_v4.R: DRAFTS, PROFILER_SYSTEM_V34, profiler_schema_v33(), profiler_body_v33()"),
  `precedent-verifier` = list(agent = "verifier", version = DRAFTS$verifier$version,
    system = function() DRAFTS$verifier$system, schema = function() verifier_schema_v34(),
    source = "R/agents_onc_v4.R: DRAFTS, VERIFIER_SYSTEM_V34, verifier_schema_v34(), verifier_body_v34(); R/agents_notes.R: CHECKER_NOTES"),
  `precedent-matcher` = list(agent = "matcher", version = DRAFTS$matcher$version,
    system = function() DRAFTS$matcher$system, schema = function() matcher_schema_v4(),
    source = "R/agents_onc_v4.R: DRAFTS, MATCHER_SYSTEM_V42, matcher_schema_v4(), matcher_body_v4(), run_matcher_v4()"),
  `precedent-stop-labeller` = list(agent = "labeller", version = "2.4",
    system = function() LABELLER_SYSTEM_V24, schema = function() labeller_schema_v2(other = TRUE),
    source = "R/agents.R: LABELLER_SYSTEM_V24, labeller_schema_v2(), labeller_items_v2(), run_label_workflow()"),
  `precedent-adjudicator` = list(agent = "adjudicator", version = DRAFTS$adjudicator$version,
    system = function() DRAFTS$adjudicator$system, schema = function() labeller_schema_v2(other = TRUE),
    source = "R/agents_onc_v4.R: DRAFTS, ADJUDICATOR_SYSTEM_V25; R/agents_notes.R: ADJUDICATOR_NOTES; R/agents.R: labeller_schema_v2(), labeller_items_v2(), run_label_workflow()"),
  `precedent-advisor` = list(agent = "advisor", version = "3.4",
    system = function() ADVISOR_SYSTEM_V34, schema = NULL,
    source = "R/agents_onc_v4.R: ADVISOR_SYSTEM_V34; R/agents_onc.R: advisor_schema(); R/whatif.R: GUIDANCE, whatif_contrasts(), advisable_contrasts(), restriction_passages(), advisor_memory_text(), advisor_input(), run_advisor(), check_advisor(); R/dossier.R: advisor_evidence(), run_dossier_advisor()"),
  `precedent-sponsor-picker` = list(agent = "sponsor", version = "1",
    system = function() SPONSOR_PICKER_SYSTEM, schema = function() sponsor_picker_schema(),
    source = "R/sponsor.R: SPONSOR_PICKER_SYSTEM, sponsor_picker_schema(), sponsor_picker_body(), pick_sponsor()")
)

skill_schema_json <- function(schema) jsonlite::toJSON(schema, auto_unbox = TRUE, pretty = TRUE, digits = NA, null = "null")
