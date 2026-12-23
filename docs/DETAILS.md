# Precedent in detail

The [README](../README.md) shows how to open the app and what it returns. The pages below cover the screens, the models and their costs, the tests, the code and the known limits. Paths are relative to the project folder.

Precedent takes the synopsis or protocol of a planned phase II cancer trial, typed in or uploaded, and returns a dossier of similar registered trials: how alike each one is on tumour and setting, line of therapy and biomarker selection, its eligibility restrictions, design, planning assumptions and how it ended. An evidence tier says whether the close precedents are numerous enough to show a failure rate, an advisor suggests changes to the parts of the plan the team can change, and a pooled forecast of recruitment failure is kept in the background. Language models read and explain; code computes every number and checks every quote.

## Requirements

- R, built and tested with R 4.6.1, and the packages in `scripts/install_packages.R`:
  `Rscript scripts/install_packages.R` from the project folder. On Linux, pdftools needs the poppler library.
- Or conda, for a computer without R: `conda env create -f environment.yml` installs R and the same packages from conda-forge (about 400 MB to download, 2 GB on disk). All tests pass in that environment on Windows (conda 26.11, R 4.6.2, shiny 1.14.0). For Mac and Linux, only the choice of package versions has been checked; the app has not been run there. On an Intel Mac, conda installs R 4.5.
- An internet connection. The app searches ClinicalTrials.gov for each plan ([The search](#the-search)) and reads no data file.
- For live runs, an Anthropic API key: `Sys.setenv(ANTHROPIC_API_KEY = "...")` before the app starts, the line of `.Renviron.example` in `~/.Renviron`, or the key pasted when `start.R` asks for it. The example dossier and mock mode need no key.

## Run it

From R, in the folder that holds your copy of the repository:

```r
shiny::runApp("precedent")
```

From a terminal, in the project folder:

```bash
conda activate precedent
Rscript start.R
```

`start.R` asks for an API key when none is set, keeps the key until the app closes and prints the address of the app. With your own R and its packages, `Rscript start.R` works without conda.

Three ways to use the app:

| Way | Claude API calls | What you see |
|---|---|---|
| **Open the example dossier** (Start, then the fourth choice) | None | A finished dossier of the example lung cancer plan, built on the default models, with the advisor's checked suggestions |
| **Mock mode**: set `PRECEDENT_LLM=mock` before starting R | None | Every screen with synthetic readings, for trying the workflow |
| **Live**: upload or type a synopsis or protocol, or start from a registered trial | About $1.30 to $1.45 per dossier of 20 trials on the default models | A new dossier. The cost estimate is shown before the run and the cost after it |

Uploads may be PDF (with a text layer), Word (.docx), text (.txt) or Markdown (.md), up to 30 MB. The text goes into the plan box to be checked before any model reads it; tables in a Word file become one line per row with the cells joined by " | ". Scanned PDFs, legacy Word (.doc), RTF and OpenDocument files are refused with a message. An NCT number written in the plan keeps that trial out of its own precedents.

A registered trial can serve as the plan. The app fetches its ClinicalTrials.gov record and puts the titles, conditions, phase, summary, detailed description, arms, interventions, eligibility criteria, primary outcomes, sponsor, countries, number of sites, start date and planned enrollment in the plan box. Enrollment is taken only while the record gives it as an estimate. The status, completion dates, results and stop reason are left out, and the trial is left out of its own precedents. The registry has no field for the statistical assumptions or the accrual period. A trial that is not yet recruiting may list only its first site, so the app asks about the number of sites when the text says multicenter and the record lists one. For the evaluation, scripts can ask for the shorter text of the 2026-12-20 run with `nct_plan_text(nct, full = FALSE)` and for the look-back with `registry_as_of()`.

## The search

The app reads no data file. For each plan it searches ClinicalTrials.gov through the registry's API v2:

| When | What the app asks for | What it sends |
|---|---|---|
| The plan has been read | MeSH terms close to the plan's tumour, each with its number of trials | The profiler's tumour term and a broader one |
| The match page opens, or another condition is chosen | The interventional phase II trials of the condition group, narrower MeSH terms included, with the fields that the outcomes, the chart and the ranking use | The MeSH term |
| Once while the app is open | A sample of phase II cancer trials (those first posted in a March, about 2,500), from which code learns which words are rare | Nothing from the plan |
| The sponsor is matched | Lead sponsors that share a word with the plan's sponsor | The sponsor's name |
| The dossier is built | The full records of the trials read, and the earlier trials of their sponsors and of the plan's sponsor | NCT numbers and sponsors' names |

- **Scope.** A trial enters when it is interventional, its phase is II alone (I/II and II/III are left out) and its record names a cancer. Code then drops trials of benign tumours and precancerous conditions.
- **Very broad terms.** Three terms cover more than 10,000 trials and are searched under the term itself: *Neoplasms*, *Neoplasms by Site* and *Neoplasms by Histologic Type*. For a plan in any solid tumour, the group then holds the 1,300 trials filed under *Neoplasms*, mostly trials open to several tumours, without those filed only under a narrower cancer.
- **Time.** A group of 2,300 trials takes about 4 seconds the first time and stays in memory while the app is open, for at most 12 hours. The app paces its requests: 40 at once, then 40 a minute.
- **Record.** ClinicalTrials.gov changes every day, so the same plan can find other trials later. Each dossier keeps the day of its search, the search words, the filter and the NCT numbers found.
- **No connection.** The match page says so and offers to search again. The example dossier opens without a connection.

Two numbers come from outside the condition group. The rate of recruitment failure among all phase II cancer trials, which the background forecast uses, is a constant counted on 18 December 2026; `Rscript scripts/background_rates.R` counts it again. A sponsor's earlier trials are counted for the trials read only, so a sponsor's size enters the similarity weights and not the ranking.

The online search replaced a stored copy of the registry on 22 December 2026. On the example plan, both rank the same 20 trials in the same order.

## Screens

Every stage has a *Back* button at the top, which stays in view while the page scrolls and opens the stage before. Going back keeps what was read, confirmed and built. Inside the profile, *Back* reopens the section before, which is then confirmed again.

0. **Home**: what Precedent does and its workflow as a diagram (hover over or click a box for what the step does); *Start* opens a menu with four choices: upload a document, type or paste, start from a registered trial, or open the example dossier.
1. **Plan**: the plan text, its word count, the cost of reading it and the models in use, with a link to change them; an example plan (a fictional single-arm trial in lung cancer after immunotherapy).
2. **Profile**: the profile is confirmed one section at a time. The left side shows the open section, with the quoted passage under every entry: first the patient pool (purpose, tumour and setting, line, biomarker), then design and planning, then the eligibility restrictions. Entries that are inferred, unquoted or flagged by the checker are listed at the top of their section and must be ticked before *Confirm* moves on. Each confirmed section is kept in a scrollable panel on the right, where *Edit* reopens the section. Confirming the last section opens the match page. Entries written as sentences have a box that grows with the text. Categories are shown in words; sponsors fall into three groups, *Industry*, *NIH or cooperative group* and *Academic or non-profit*, because ClinicalTrials.gov files universities, hospitals and many cooperative groups under "Other" (a cooperative group is recognised by its name). An entry is marked *edited* only when its words change. Reading the plan again starts a fresh form.
3. **Match**: which trials are compared with the plan. The page opens only when the profile is confirmed, because code ranks the trials against the confirmed profile, which stays on the right. The app then searches ClinicalTrials.gov for the condition group ([The search](#the-search)). A row of counts shows how the group narrows: trials in the group, those with a closed four-year window and a known status, those that started in the era, and the trials ranked closest, for the matcher to read (20 by default). The condition group comes first, since the group follows from the plan's tumour; when none of the proposed terms fits, another condition can be searched. The precedent era then keeps the trials of the group that started in the chosen years (default 2008 to the last year whose four-year window has closed, now 2022). A chart shows the group by start year, the era, one dot for each trial the matcher will read, and the years still inside the window. The page follows its controls at no cost; the base rate uses the same years. Before 2008 the registry's failure share is far lower (about 3% for starts up to 2004 against about 10% from 2008 on), which is why the default starts there. A note appears when an open dossier was built from a different selection. *Match and build the dossier* starts the model calls.
4. **Dossier**: one panel with the trial counts (condition group, closed window, read, close) and the evidence tier; a pie of how the close precedents ended (a stop is dated by its primary completion date, never later than the record's last update; a recruitment stop after the four-year window and a trial still open after it are shown apart, since neither counts as a failure); the precedents ranked by weight, with the outcome and its reason, the similarity levels as coloured pills (light blue same, yellow adjacent, pink different), purpose and design. A click on a row opens a pop-up with the matcher's readings and quotes, the stated reason, the registry details and overrides. An override or exclusion reruns the pooling, and once the advisor has been asked, the advisor's gate too: code calls it again only when the green contrasts (below) changed, and withdraws its suggestions when none is left. Downloads: a printable HTML report, the dossier table (CSV), the data dictionary and every reading and number (JSON). Missing registry values read "not available". The pooled forecast is not shown on this screen; it stays in the report and the JSON.
5. **Questions**: ratings and stop labels the models could not settle, put to the user; every answer is logged and reruns the pooling, and the advisor's gate once it has been asked. Saving the answers opens What-if; a question left at *Not yet* stays open.
6. **What-if**: contrasts between close precedents that kept a feature of the plan and those that changed it. A row shows what went into the contrast: what the plan has, the restriction or cut-off that splits the trials, and the failures and trials on each side. A fold-out lists every trial with the value or passage that placed it, the number of trials on neither side, and the number on each side with an industry sponsor, which the contrast does not adjust for. Site numbers are split at 2, 10 and 30, so a plan with 6 sites compares trials with 2 to 9 sites against trials with 10 or more. A restriction counts as on record or not, whatever its limit. A contrast is read when both sides are at least indicative; its difference is green when the precedents that made the change failed to recruit less often, red when more often. Thin contrasts are listed in one line.

   The advisor, an LLM with its own skill and a memory of the session (its earlier runs, the overrides and the answers), is called only for green contrasts, one call of about $0.12; with no green contrast there is no button and no call, and when the green contrasts are unchanged since its last run its advice stands without a call. Every suggestion must cite a green contrast; guidance and stop reasons can add to it but cannot carry it. A suggestion states the change in the terms of the contrast, two to four steps, the reason and the cost to weigh, beside the numbers from code. The advisor names no target of its own, such as an exact number of sites, because the contrast supports the cut-off and nothing finer. A limit or threshold did not enter the contrast, so it comes with its source: a trial's record or published guidance. The app shows no change the precedents do not favour.

The last tab, **About**, says how Precedent works, which directions a later benchmark could take, what its known limits are and how to read its wording.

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
| advisor | Claude Sonnet 5.5 | medium | Changes with steps from green contrasts, with session memory (draft 3.4) |

*Change models*, on the Plan, Match and What-if pages, puts any step on Claude Opus 5.5, on Claude Opus 5.6 or on its tested model. The choice holds for the session and applies from the next call, and the dossier records the model of every step. Estimated costs:

| Plan text | | Opus 5.5 (default) | Tested models | Opus 5.6 |
|---|---|---|---|---|
| Synopsis of 142 words | Reading the plan | $0.14 | $0.03 | $0.14 |
| | Dossier of 20 trials | $1.28 | $1.09 | $1.24 |
| Registry record of 2,374 words | Reading the plan | $0.31 | $0.06 | $0.31 |
| | Dossier of 20 trials | $1.46 | $1.11 | $1.41 |

What to know about the choice:

- What was measured on the development pairs holds for the tested models only. On Claude Opus 5.5 the profiler, the verifier, the sponsor match and the advisor have been run on the example plan only, which was built live on 2026-12-22 for $1.24. The advisor was then given new instructions (draft 3.4) and run three times on the same dossier, about $0.12 each; the example shows the last run. Claude Opus 5.6 has not been run on the development pairs.
- With one model for every step, the verifier checks a profile written by its own model, and the adjudicator rereads its own model's labels. The two may share mistakes, so read the profile with care before you confirm it.
- Requests to either Opus model turn on Anthropic's server-side fallback: when the model's safety filter declines a request, another Claude model answers it.
- Anthropic serves Claude Opus 5.6 only to API accounts with 30-day data retention.

The profiler and verifier draft 3.4 and the matcher draft 4.2 (2026-12-22) follow the first dossier built on a newly registered plan, NCT08000330. They have been tried on that plan and on the example plan only, the verifier also on NCT02034110 and on a fictional plan with planted mistakes. What was measured on the development pairs belongs to drafts 3.3 and 4.1, which stay in the code. Each `SKILL.md` lists what its draft changed.

The agents that check another agent's work carry notes on common mistakes, seen in this project or expected: the verifier, the adjudicator and, in tests, the judge of the matcher. The notes and the evidence for each are in `R/agents_notes.R`. To add one, add a row, run `scripts/export_skills.R` and the unit tests, and try the agent on a few calls.

`PRECEDENT_CHEAP=1` puts every agent on Claude Haiku 5.5 at low effort, for checking that the code runs; its answers are not fit for use. `PRECEDENT_LLM=cache` reuses cached readings only and never calls the API.

## Tests

| Command (from the project folder) | Claude API calls | What it checks |
|---|---|---|
| `Rscript tests/testthat.R` | None | Unit tests (560 checks), without a connection: the package lists of the start routes against each other and the code, the online search on a small registry held in memory, the example dossier against its plan, the choice of models and its costs, readable categories and sponsor groups, the text taken from a registry record, the precedent era, the skill files against the agents' instructions, pooling, ranking and biomarker polarity, profile questions, evidence tier, missing outcomes, target view, what goes into a contrast, the source of every number in the advice, the advisor's gate and memory, look-back, text from uploaded documents, outcome groups, stop dating |
| `Rscript scripts/app_test.R` | None | Clicks through every screen in mock mode, with real searches on ClinicalTrials.gov: the start menu and an upload, the condition group (another condition searched, a lost connection reported and recovered), the choice of models, a form left untouched (nothing may be marked edited), the way back from every stage, the jump to What-if after saved answers, the advisor's gate (not called, kept without a request, called on green contrasts only), the example dossier and its outcome groups, the report, and two more fictional plans kept as test fixtures (the rare tumour must come out *too few*; in the supportive-care plan the purpose must move trials of other purposes up the ranking) |
| `Rscript scripts/app_test.R --cheap` | About $0.02 | The same with live calls, every agent on Haiku |
| `Rscript scripts/app_test.R --live` | About $1.30 | One dossier on the default models; scripted answers go to the test log |

For repeated test runs, set `PRECEDENT_SEARCH_CACHE` to a folder: the registry's answers are kept there and used again.

## Code map

- `app.R`: the screens.
- `start.R`: opens the app from a terminal. `environment.yml`: R and the packages for conda.
- `R/plan_input.R`: text from uploaded PDF, Word, text and Markdown files; word count and the cost of reading a plan.
- `R/display.R`: outcome and reason labels, the outcome pie, similarity-level pills, read badges and weight bars, the What-if table and the suggestion cards, shared by the app and the report.
- `R/landing.R`: the workflow diagram of the landing page.
- `R/config.R`: default and tested model of each agent, run sizes, prices, evidence-tier widths.
- `R/models.R`: the choice of models, the names of the steps and the cost of a run on the chosen models.
- `R/search.R`: the online search: condition groups, the trials of a group, sponsors, and the full records of the trials read.
- `R/ctgov.R`: ClinicalTrials.gov API client; the text of a record as the agents read it (no status, dates, results or stop reason).
- `R/registry.R`: the trials found, as the rest of the code reads them: cancer scope, stop labels, sponsor types and counts, competing trials.
- `R/labels.R`: keyword rule for stop reasons, stop dates (primary completion date, capped at the last update) and outcomes in the four-year window.
- `R/claude.R`: Claude API over httr2 with structured output, retries, the settings the Opus models need, prompt caching, a disk cache of every reading, a usage log and the Message Batches API.
- `R/agents_onc.R`, `R/agents_onc_v4.R`: instructions and schemas of the oncology agents (profiler and verifier 3.4, matcher 4.2, adjudicator 2.5, advisor 3.4; `DRAFTS` names those the app sends), the earlier drafts, and the mock readings.
- `R/agents_notes.R`: the notes on common mistakes for the agents that check others, with where each mistake was seen.
- `R/ranking.R`: key-attribute ranking of candidates.
- `R/dossier.R`: the dossier pipeline, plans from NCT numbers, the look-back, questions for the user, the wording of the categories and the sponsor groups.
- `R/pooling.R`, `R/forecast.R`: similarity weights and the reference-class estimator of the background forecast, with the failure counts of all phase II cancer trials as constants.
- `R/whatif.R`: contrasts with what went into them and their colour (green, red, thin), the published guidance, the advisor's gate, memory and code checks.
- `R/era.R`: the precedent era (start-year range), counts per start year and the era chart.
- `R/report.R`: the printable HTML report.
- `skills/`: each agent as an Agent Skill (its instructions verbatim, its output schema and an example request), written from the code by `scripts/export_skills.R` (`R/skills.R` names the sources). See `skills/README.md`.
- `examples/`: the example plan (fictional), the dossier built from it (`example_dossier.rds`) and its report (`example_dossier_report.html`).
- `scripts/build_example.R`: builds the example dossier again with live calls, by driving the app as a person would.
- `scripts/background_rates.R`: counts those constants again on current records.
- `docs/dossier_fields.md`: the data dictionary of the dossier.
- The scripts of the model tests, among them the matcher's test against a judge model, read cached runs and a stored copy of the registry. Neither is in the repository, so the scripts are left out of it.

## Data sent elsewhere

The plan text goes to the Claude API when the user chooses *Read the plan*; an uploaded file is read on the app's machine and never sent whole. ClinicalTrials.gov receives search words: the tumour terms, the sponsor's name and NCT numbers. To keep the sponsor out of the searches, clear its name on the profile page; the dossier then goes without the sponsor's record. Readings are cached in `cache/`, which is not kept in version control.

## Known limits of this draft

1. Registry fields come from the records as they stand on the day of the search, not as they stood when each trial started; the site list of a stopped trial may be the final, shorter one.
2. Planned enrollment is left out of the similarity weights, because a finished trial reports its actual enrollment.
3. Trials with every site in China enter no rate, because most of their records end in unknown status.
4. The labeller reads the stop reasons of the precedents shown only. All other stopped trials are labelled by a keyword rule, so the failure shares on the match page and the base rates of the background forecast rest on that rule.
5. The ranking was checked on 259 development pairs from three matcher tests only. The matcher and the labeller were tested on earlier drafts or on the tested models, and the current drafts of the profiler, verifier and matcher have been tried on a few plans only (see [Models](#models)).
6. A dossier runs in the app's R process and takes a few minutes; two users on one process wait for each other.
