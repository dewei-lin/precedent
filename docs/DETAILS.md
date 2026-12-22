# Precedent in detail

The [README](../README.md) shows how to open the app and what it returns. The pages below cover the screens, the models and their costs, the tests, the code and the known limits. Paths are relative to the project folder.

Precedent takes the synopsis or protocol of a planned phase II cancer trial, typed in or uploaded, and returns a dossier of similar registered trials: how alike each one is on tumour and setting, line of therapy and biomarker selection, its eligibility restrictions, design, planning assumptions and how it ended. An evidence tier says whether the close precedents are numerous enough to show a failure rate, an advisor suggests changes to the parts of the plan the team can change, and a pooled forecast of recruitment failure is kept in the background. Language models read and explain; code computes every number and checks every quote.

## Requirements

- R, built and tested with R 4.6.1, and the packages in `scripts/install_packages.R`:
  `Rscript scripts/install_packages.R` from the project folder. On Linux, install binary packages (for example from Posit Package Manager), because duckdb takes long to build from source; pdftools needs the poppler library.
- The registry file `data/registry_onc2.duckdb` (about 25 MB; 31,294 phase II trials with a cancer condition term before the cancer scope, registry data of 2026-12-18). The file is part of the repository and needs duckdb 2.0 or later. To rebuild it with current data from the ClinicalTrials.gov API v2, with no model calls: `Rscript scripts/build_registry_onc.R`. The cancer scope is applied when the registry is loaded.
- For live runs, an Anthropic API key: `Sys.setenv(ANTHROPIC_API_KEY = "...")` before the app starts, or the line of `.Renviron.example` in `~/.Renviron`. The example dossier and mock mode need no key.

## Run it

From R, in the folder that holds your copy of the repository:

```r
shiny::runApp("precedent")
```

Three ways to use the app:

| Way | API calls | What you see |
|---|---|---|
| **Open the example dossier** (Start, then the fourth choice) | None | A finished dossier of the example lung cancer plan, built on the default models, with the advisor's checked suggestions |
| **Mock mode**: set `PRECEDENT_LLM=mock` before starting R | None | Every screen with synthetic readings, for trying the workflow |
| **Live**: upload or type a synopsis or protocol, or start from a registered trial | About $1.25 to $1.45 per dossier of 20 trials on the default models | A new dossier. The cost estimate is shown before the run and the cost after it |

Uploads may be PDF (with a text layer), Word (.docx), text (.txt) or Markdown (.md), up to 30 MB. The text goes into the plan box to be checked before any model reads it; tables in a Word file become one line per row with the cells joined by " | ". Scanned PDFs, legacy Word (.doc), RTF and OpenDocument files are refused with a message. An NCT number written in the plan keeps that trial out of its own precedents.

A registered trial can serve as the plan. The app fetches its ClinicalTrials.gov record and puts the titles, conditions, phase, summary, detailed description, arms, interventions, eligibility criteria, primary outcomes, sponsor, countries, number of sites, start date and planned enrollment in the plan box. Enrollment is taken only while the record gives it as an estimate. The status, completion dates, results and stop reason are left out, and the trial is left out of its own precedents. The registry has no field for the statistical assumptions or the accrual period. A trial that is not yet recruiting may list only its first site, so the app asks about the number of sites when the text says multicenter and the record lists one. For the evaluation, scripts can ask for the shorter text of the 2026-12-20 run with `nct_plan_text(nct, full = FALSE)` and for the look-back with `registry_as_of()`.

## Screens

0. **Home**: what Precedent does and its workflow as a diagram (hover over or click a box for what the step does); *Start* opens a menu with four choices: upload a document, type or paste, start from a registered trial, or open the example dossier.
1. **Plan**: the plan text, its word count, the cost of reading it and the models in use, with a link to change them; an example plan (a fictional single-arm trial in lung cancer after immunotherapy).
2. **Profile**: the profile is confirmed one section at a time. The left side shows the open section, with the quoted passage under every entry: first the patient pool (purpose, tumour and setting, line, biomarker), then design and planning, then the eligibility restrictions. Entries that are inferred, unquoted or flagged by the checker are listed at the top of their section and must be ticked before *Confirm* moves on. Each confirmed section is kept in a scrollable panel on the right, where *Edit* reopens the section. Confirming the last section opens the match page. Entries written as sentences have a box that grows with the text. Categories are shown in words; sponsors fall into three groups, *Industry*, *NIH or cooperative group* and *Academic or non-profit*, because ClinicalTrials.gov files universities, hospitals and many cooperative groups under "Other" (a cooperative group is recognised by its name). An entry is marked *edited* only when its words change. Reading the plan again starts a fresh form.
3. **Match**: which trials are compared with the plan. The page opens only when the profile is confirmed, because code ranks the trials against the confirmed profile, which stays on the right. A row of counts shows how the condition group narrows: trials in the group, those with a closed four-year window and a known status, those that started in the era, and the trials ranked closest, for the matcher to read (20 by default). The condition group comes first, since the group follows from the plan's tumour; the precedent era then keeps the trials of the group that started in the chosen years (default 2008 to the last year whose four-year window has closed, 2022 at the registry date). A chart shows the group by start year, the era, one dot for each trial the matcher will read, and the years still inside the window. The page follows its controls at no cost; the base rate uses the same years. Before 2008 the registry's failure share is far lower (about 3% for starts up to 2004 against about 10% from 2008 on), which is why the default starts there. A note appears when an open dossier was built from a different selection. *Match and build the dossier* starts the model calls.
4. **Dossier**: one panel with the trial counts (condition group, closed window, read, close) and the evidence tier; a pie of how the close precedents ended (a stop is dated by its primary completion date, never later than the record's last update; a recruitment stop after the four-year window and a trial still open after it are shown apart, since neither counts as a failure); the precedents ranked by weight, with the outcome and its reason, the similarity levels as coloured pills (light blue same, yellow adjacent, pink different), purpose and design. A click on a row opens a pop-up with the matcher's readings and quotes, the stated reason, the registry details and overrides. An override or exclusion reruns the pooling, and once the advisor has been asked, the advisor's gate too: code calls it again only when the green contrasts (below) changed, and withdraws its suggestions when none is left. Downloads: a printable HTML report, the dossier table (CSV), the data dictionary and every reading and number (JSON). Missing registry values read "not available". The pooled forecast is not shown on this screen; it stays in the report and the JSON.
5. **Questions**: ratings and stop labels the models could not settle, put to the user; every answer is logged and reruns the pooling, and the advisor's gate once it has been asked.
6. **What-if**: contrasts between close precedents that kept a feature of the plan and those that changed it. A contrast is read when both sides are at least indicative; its difference is green when the precedents that made the change failed to recruit less often, red when more often. Thin contrasts are listed in one line. The advisor, an LLM with its own skill and a memory of the session (its earlier runs, the overrides and the answers), is called only for green contrasts, one call of about $0.08; with no green contrast there is no button and no call, and when the green contrasts are unchanged since its last run its advice stands without a call. Every suggestion must cite a green contrast; guidance and stop reasons can add to it but cannot carry it. The app shows no change the precedents do not favour.

## Models

Every agent starts on **Claude Opus 5.5** at medium effort. The instructions of five of the seven were tested on smaller models, which cost less:

| Agent | Tested model | Effort | Task |
|---|---|---|---|
| profiler | Claude Haiku 5.5 | low | Profile of the plan, with quotes (draft 3.4) |
| verifier | Claude Sonnet 5.5 | medium | Checks the profile against the plan (draft 3.4) |
| sponsor | Claude Haiku 5.5 | low | Matches the sponsor's name to registry names |
| matcher | Claude Opus 5.5 | medium | Rates each candidate against the plan (draft 4.2) |
| labeller | Claude Sonnet 5.5 | low | Reads why each stopped precedent stopped (draft 2.4) |
| adjudicator | Claude Opus 5.5 | medium | Second reader: settles doubtful stop labels (draft 2.5) |
| advisor | Claude Sonnet 5.5 | medium | What-if suggestions on green contrasts, with session memory (draft 3.3) |

*Change models*, on the Plan, Match and What-if pages, puts any step on Claude Opus 5.5, on Claude Opus 5.6 or on its tested model. The choice holds for the session and applies from the next call, and the dossier records the model of every step. Estimated costs:

| Plan text | | Opus 5.5 (default) | Tested models | Opus 5.6 |
|---|---|---|---|---|
| Synopsis of 142 words | Reading the plan | $0.14 | $0.03 | $0.14 |
| | Dossier of 20 trials | $1.24 | $1.07 | $1.20 |
| Registry record of 2,374 words | Reading the plan | $0.31 | $0.06 | $0.31 |
| | Dossier of 20 trials | $1.42 | $1.10 | $1.37 |

What to know about the choice:

- What was measured on the development pairs holds for the tested models only. On Claude Opus 5.5 the profiler, the verifier, the sponsor match and the advisor have been run on the example plan only, which was built live on 2026-12-22 for $1.24. Claude Opus 5.6 has not been run on the development pairs.
- With one model for every step, the verifier checks a profile written by its own model, and the adjudicator rereads its own model's labels. The two may share mistakes, so read the profile with care before you confirm it.
- Requests to either Opus model turn on Anthropic's server-side fallback: when the model's safety filter declines a request, another Claude model answers it.
- Anthropic serves Claude Opus 5.6 only to API accounts with 30-day data retention.

The profiler and verifier draft 3.4 and the matcher draft 4.2 (2026-12-22) follow the first dossier built on a newly registered plan, NCT08000330. They have been tried on that plan and on the example plan only, the verifier also on NCT02034110 and on a fictional plan with planted mistakes. What was measured on the development pairs belongs to drafts 3.3 and 4.1, which stay in the code. Each `SKILL.md` lists what its draft changed.

The agents that check another agent's work carry notes on common mistakes, seen in this project or expected: the verifier, the adjudicator and, in tests, the judge of the matcher. The notes and the evidence for each are in `R/agents_notes.R`. To add one, add a row, run `scripts/export_skills.R` and the unit tests, and try the agent on a few calls.

`PRECEDENT_CHEAP=1` puts every agent on Claude Haiku 5.5 at low effort, for checking that the code runs; its answers are not fit for use. `PRECEDENT_LLM=cache` reuses cached readings only and never calls the API.

## Tests

| Command (from the project folder) | API calls | What it checks |
|---|---|---|
| `Rscript tests/testthat.R` | None | Unit tests (360 checks): the example dossier against its plan, the choice of models and its costs, readable categories and sponsor groups, the text taken from a registry record, the precedent era, the skill files against the agents' instructions, pooling, ranking and biomarker polarity, profile questions, evidence tier, missing outcomes, target view, advisor checks, the advisor's gate and memory, look-back, text from uploaded documents, outcome groups, stop dating |
| `Rscript scripts/app_test.R` | None | Clicks through every screen in mock mode: the start menu and an upload, the choice of models, a form left untouched (nothing may be marked edited), the advisor's gate (not called, kept without a request, called on green contrasts only), the example dossier and its outcome groups, the report, and two more fictional plans kept as test fixtures (the rare tumour must come out *too few*; in the supportive-care plan the purpose must move trials of other purposes up the ranking) |
| `Rscript scripts/app_test.R --cheap` | About $0.02 | The same with live calls, every agent on Haiku |
| `Rscript scripts/app_test.R --live` | About $1.30 | One dossier on the default models; scripted answers go to the test log |

## Code map

- `app.R`: the screens.
- `R/plan_input.R`: text from uploaded PDF, Word, text and Markdown files; word count and the cost of reading a plan.
- `R/display.R`: outcome and reason labels, the outcome pie, similarity-level pills, read badges and weight bars, shared by the app and the report.
- `R/landing.R`: the workflow diagram of the landing page.
- `R/config.R`: default and tested model of each agent, run sizes, prices, evidence-tier widths.
- `R/models.R`: the choice of models, the names of the steps and the cost of a run on the chosen models.
- `R/ctgov.R`: ClinicalTrials.gov API client; the text of a record as the agents read it (no status, dates, results or stop reason).
- `R/registry.R`: the local registry, cancer scope, condition groups, competing trials, sponsor records.
- `R/labels.R`: keyword rule for stop reasons, stop dates (primary completion date, capped at the last update) and outcomes in the four-year window.
- `R/claude.R`: Claude API over httr2 with structured output, retries, the settings the Opus models need, prompt caching, a disk cache of every reading, a usage log and the Message Batches API.
- `R/agents_onc.R`, `R/agents_onc_v4.R`: instructions and schemas of the oncology agents (profiler and verifier 3.4, matcher 4.2, adjudicator 2.5, advisor 3.3; `DRAFTS` names those the app sends), the earlier drafts, and the mock readings.
- `R/agents_notes.R`: the notes on common mistakes for the agents that check others, with where each mistake was seen.
- `R/ranking.R`: key-attribute ranking of candidates.
- `R/dossier.R`: the dossier pipeline, plans from NCT numbers, the look-back, questions for the user, the wording of the categories and the sponsor groups.
- `R/pooling.R`, `R/forecast.R`: similarity weights and the reference-class estimator of the background forecast.
- `R/whatif.R`: contrasts and their colour (green, red, thin), the advisor's gate, memory and code checks.
- `R/era.R`: the precedent era (start-year range), counts per start year and the era chart.
- `R/report.R`: the printable HTML report.
- `skills/`: each agent as an Agent Skill (its instructions verbatim, its output schema and an example request), written from the code by `scripts/export_skills.R` (`R/skills.R` names the sources). See `skills/README.md`.
- `examples/`: the example plan (fictional), the dossier built from it (`example_dossier.rds`) and its report (`example_dossier_report.html`).
- `scripts/build_example.R`: builds the example dossier again with live calls, by driving the app as a person would.
- `scripts/label_registry_onc.R`: labels the stop reasons of the whole pool with the labeller workflow. Dry run by default (counts and a cost estimate); `--live --max-usd X` or Message Batches (`--submit`, `--collect`), then `--save`.
- `docs/dossier_fields.md`: the data dictionary of the dossier.
- The scripts of the model tests, among them the matcher's test against a judge model, read cached runs that are not in the repository and are left out of it.

## Data sent elsewhere

The plan text goes to the Claude API when the user chooses *Read the plan*; an uploaded file is read on the app's machine and never sent whole. Registry queries go to the ClinicalTrials.gov API. Readings are cached in `cache/`, which is not kept in version control.

## Known limits of this draft

1. Registry fields come from the records as they stand today, not as they stood when each trial started; the site list of a stopped trial may be the final, shorter one.
2. Planned enrollment is left out of the similarity weights, because a finished trial reports its actual enrollment.
3. Trials with every site in China enter no rate, because most of their records end in unknown status.
4. Stopped trials outside the precedents shown are labelled by the keyword rule until the labeller has read the pool's stop reasons (3,099 stopped trials, 2,319 distinct reasons; about $7 live on Claude Opus 5.5, not yet run), so the base rates of the background forecast rest mostly on that rule.
5. The ranking was checked on 259 development pairs from three matcher tests only. The matcher and the labeller were tested on earlier drafts or on the tested models, and the current drafts of the profiler, verifier and matcher have been tried on a few plans only (see [Models](#models)).
6. A dossier runs in the app's R process and takes a few minutes; two users on one process wait for each other.
