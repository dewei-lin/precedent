# Common mistakes: the notes given to the agents that check another agent's work, which are the
# checker of the profile (verifier), the second reader of stop reasons (adjudicator) and the judge
# of the matcher (tests only). Each row holds a label, the note as the agent reads it, and where
# the mistake was seen; "Expected" marks one that has not been seen yet.
# To add a mistake, add a row or extend one, run scripts/export_skills.R and the unit tests, and try
# the agent on a few cheap calls: in the trial of 2026-12-22 a first wording made the checker stop
# reporting missing criteria, and a second made it report 22 for one plan.
# Sources of the counts: 90 judged profiles of phase III trials in any disease, written by draft 2 with
# the checker's additions (67 of 1,350 entries not right), and 181 of the checker's flags
# (scripts/profile_verify.R, profile_check_2022.R);
# 100 held-out stop reasons read by Opus and Sonnet under draft 2.2 and by Sonnet under draft 2.4
# (scripts/labeller_tune.R); 129 ratings audited by the judge (scripts/matcher_test_onc_v4.R); the
# registry's 4,627 stop reasons; and the dossier of NCT08000330, checked trial by trial on 2026-12-22.
.nt <- function(about, note, seen) data.frame(about = about, note = note, seen = seen, stringsAsFactors = FALSE)

CHECKER_NOTES <- list(
  list(head = paste("Missing eligibility criteria come first: in an earlier test, the criteria that the checker added were its most useful",
                    "flags. Read the inclusion and exclusion lists line by line. Report a missing criterion when the profile has no item in",
                    "its category, or when the criterion is likely to exclude a sizeable share of patients. A long record can name dozens of",
                    "rare conditions: leave out those that add nothing to a category the profile already covers. Leave out a criterion that",
                    "the category list rules out, such as a QT limit, and one that the profile holds under another entry, such as a limit on",
                    "earlier treatment under line_of_therapy.\nProfiles have also gone wrong on the points below, or are likely to. Check each",
                    "point against the record."),
       labels = TRUE, rows = rbind(
    .nt("purpose", "a drug given for a symptom or a side effect recorded as treatment; a category that the entry's own note contradicts.",
        "Two readings of draft 3.3 gave a category that their own note contradicted."),
    .nt("indication", paste("an age limit in years or a severity threshold, which belong under eligibility; a subtype, a stage, or children or adolescents left out; a label from",
        "the title or the conditions list that the criteria contradict."),
        "10 of 90 profiles: 7 with age limits or thresholds, 2 without a subtype or the children included, 1 with a label that the criteria contradicted."),
    .nt("line_of_therapy", paste("required earlier or background treatment left out, or its dose, duration or response requirement; a limit on",
        "earlier treatment left out, such as \"no prior taxane\"; the line miscounted (at least two regimens for metastatic disease is",
        "third line or later); with several cohorts, the rule for all of them left out or the rule of one given for the whole trial."),
        "16 of 90 profiles: 9 without the required treatment or its details, 5 without a limit, 1 miscounted, 1 with dosing details. The rule for both cohorts was left out for NCT08000330."),
    .nt("biomarker", paste("a threshold or a second required marker left out; a marker that is only measured recorded as required;",
        "\"unselected\" recorded where the record says nothing about markers."),
        "2 of 90 profiles left out a threshold or a marker. The other two are expected."),
    .nt("eligibility", paste("a threshold or an exception that changes who can enter left out of a listed criterion; a limit named inside a general exclusion",
        "missed, such as \"uncontrolled illness, including serious infection\"; \"and\" turned into \"or\", or one of several accepted options",
        "recorded as required; inclusion and exclusion, or the direction or unit of a limit, reversed; an optional or conditional",
        "procedure recorded as required."),
        paste("13 of 90 profiles after the checker's additions: 8 with something left out, 3 with a wrong category, 1 with \"or\" for \"and\", 1 with an option recorded as required.",
        "A rule on biopsy timing was recorded as a required biopsy for NCT08000330, and the matcher once missed a limit inside a general exclusion. Reversed limits are expected.")),
    .nt("intervention", paste("a stated dose, route, schedule or duration left out; a detail added that the record does not give, such as \"daily\";",
        "the dose of another arm."),
        "10 of 90 profiles: 8 with something left out, one of them with another arm's dose, and 2 with a detail added or garbled."),
    .nt("comparator", "a second control arm left out; a placebo arm recorded as other; arms that differ only in dose or schedule recorded as active.",
        "3 of 90 profiles: 2 without a second control arm, 1 with a placebo arm recorded as other. Dose arms are expected."),
    .nt("masking", "a trial called blinded or observer-blind recorded as not stated; blinded central review in an open-label trial recorded as masking.",
        "3 of 90 profiles recorded a blinded trial as not stated. Central review is expected."),
    .nt("statistical_assumptions", paste("a rate from earlier trials given as the plan's own null or alternative; null and alternative exchanged;",
        "one-sided and two-sided exchanged."), "Expected."),
    .nt("enrollment and accrual_months", paste("the number screened, evaluable, or in one cohort or phase given as the total; the treatment,",
        "follow-up or study duration given as the enrollment period."), "Expected."),
    .nt("countries and sponsor_name", paste("the address of a sponsor, a supplier or an investigator given as a trial location; the maker of the",
        "drug or the employer of a medical monitor given as the sponsor."),
        "1 of 90 profiles gave the maker of the product as the sponsor, and 1 of 8 cancer trials the employer of a medical monitor. Locations are expected."))),
  list(head = paste("Flags that ask to change an entry need more care. In an earlier test, 56 of 78 of them fell on entries that were",
                    "right:"),
       labels = TRUE, rows = rbind(
    .nt("every flag", paste("half of those flags said themselves that the entry was acceptable. When your explanation comes to that, set the problem to",
        "none. Make one point per flag, since the user answers it with one choice."),
        "27 of 56 flags on right entries said themselves that the entry was acceptable. Two of five readings of draft 3.3 flagged the primary endpoint and then wrote that the entry stands."),
    .nt("mesh_term", paste("flag it only when it names another disease, or when you can name a more specific descriptor that fits. The broader term in",
        "brackets belongs to the layout."), "10 of 11 flags on the condition term fell on a right term, 7 of them about the broader term."),
    .nt("wrong_category", "use it only when the definitions rule out the category listed, not when two categories fit.",
        "16 of 20 flags on the category of a restriction fell on a right entry."),
    .nt("unsupported", paste("read the title, the arms, the interventions and the outcomes before you use it. When the record supports the value and only",
        "the quote is short, the entry stays as it is."), "Six of the 56 flags on right entries, and the flag on the primary endpoint of NCT08000330."))))

ADJUDICATOR_NOTES <- list(
  list(head = paste("You are the second reader. Code sends you a text when a first reader and a keyword rule disagree, when a quote was not found, or",
                    "when the words touch a rule that readers often misapply. Readers have gone wrong on the points below, or are likely to."),
       labels = FALSE, rows = rbind(
    .nt("A cause ruled out", "A cause that the text rules out is not a reason: \"business decision, not due to safety concerns\" states business_strategic only.",
        "Expected of a reader. 113 of the registry's 4,627 stop reasons rule out safety or efficacy; the keyword rule reads 42 of them as safety, and 75 of them reach the second reader."),
    .nt("Results of other trials", "Results of other trials of the treatment that showed too little effect are efficacy_futility, not business_strategic (rule 6).",
        "Misread by Opus under draft 2.2 and by the labeller under draft 2.4."),
    .nt("Company decisions", paste("A company's decision after a look at interim efficacy data is efficacy_futility. A decision to suspend or stop the drug's",
        "development \"based on its clinical activity\" is business_strategic (rule 3)."),
        "The decision after an interim look was misread by both models, the decision based on clinical activity by Opus."),
    .nt("Stopping rules and early findings", paste("A stopping rule that was met (rule 11) and early findings that the trial was not feasible (rule 12) are",
        "efficacy_futility, although the text names no result."), "Each was misread by both models."),
    .nt("Later stage or phase", "A stop before the second stage or before a later phase, with no cause given, is other, not an empty list (rule 14).",
        "Two texts, both misread by both models."),
    .nt("Withdrawal and insurance", paste("A high withdrawal rate is other, not recruitment (rule 10). Insurance that does not cover the drug is other, not",
        "business_strategic (rule 8)."), "The withdrawal rate was misread by Sonnet, the insurance cover by Opus."),
    .nt("Delays", "A delay caused by a company or a supplier is other: a delay is not a decision.", "Misread by the labeller under draft 2.4."),
    .nt("No accrual", "\"No accrual\" alone gives no reason. \"No accrual in the first months\" is recruitment (rule 2).",
        "\"No accrual\" alone was misread by Haiku and by the keyword rule, \"no accrual in initial period\" by both models."),
    .nt("After the stop", "What happened to the participants or the drug after the stop is not a reason for it.", "Expected."))),
  list(head = paste("A note from a wording check may follow the text. The note names the rules that the words may touch, not the rules that apply: read",
                    "each one, and set it aside when it does not fit the text.")))

JUDGE_NOTES <- list(
  list(head = "The matcher has gone wrong on the points below, or is likely to:",
       labels = TRUE, rows = rbind(
    .nt("Part 2, missed", paste("a category named inside a general exclusion, such as \"uncontrolled illness, including serious infection\"; an interval set",
        "only for investigational drugs (washout); a scan or biopsy done only for the trial (tissue_or_procedure)."),
        "One pair each among the 21 audited pairs of draft 4.1."),
    .nt("Part 2, listed wrongly", paste("an earlier treatment such as a transplant, or a routine safety limit for the drug such as neuropathy before",
        "cisplatin, as prior_or_concurrent_disease."), "One pair each among the 21 audited pairs of draft 4.1."),
    .nt("Part 1", paste("one difference rated under two attributes; treatment that is allowed but not required, or a washout, read as a line requirement; a",
        "trial of several tumour types rated same; a marker that is only measured read as a selection; a rating against a cohort that is",
        "not the nearest one."),
        "Seen for NCT08000330: questions about the plan's other cohort. The rest is expected."))),
  list(head = "Audits have gone wrong too:",
       labels = TRUE, rows = rbind(
    .nt("own_level", paste("give your level for the pair, not your agreement with the matcher; \"same\" there says that the two trials draw on the same",
        "patients. Write the level that your reason supports, and compare the two levels before you give the verdict."),
        "7 of 129 ratings gave \"same\" as the own level while the reason argued for the matcher's level and the verdict was correct."),
    .nt("target_view", "a fact that the full target record gives and the masked profile leaves out is an error of the profile, not of the matcher.",
        "All 3 wrong tumour ratings of draft 4.1 came from the profile."),
    .nt("definition_gap", paste("the author has settled two cases. A trial that sets no line requirement against a trial that sets one is adjacent, and",
        "earlier treatment that is allowed but not required does not make patients untreated."),
        "The judge proposed the opposite of the second, and the author kept the rule."))))

notes_prompt <- function(blocks) paste(c("Common mistakes", unlist(lapply(blocks, function(b) c(b$head,
  if (!is.null(b$rows)) paste0("- ", if (b$labels) paste0(b$rows$about, ": ") else "", b$rows$note))))), collapse = "\n")
# The evidence behind the notes, as a table for the skill files.
notes_table <- function(blocks) { r <- do.call(rbind, lapply(blocks, `[[`, "rows"))
  c("| Note | Seen in this project |", "|---|---|", sprintf("| %s | %s |", gsub("|", "/", r$about, fixed = TRUE), gsub("|", "/", r$seen, fixed = TRUE))) }
