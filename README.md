# Precedent

![Precedent: AI-assisted reviewer for phase II oncology protocols, integrated with statistical tools for uncertainty quantification](docs/img/slide1.png)

Precedent reads the synopsis or protocol of a planned phase II cancer trial and returns a dossier of similar registered trials: how close each one is, how it ended, and which design choices go with failure to recruit. Language models read and quote; R code checks every quote and computes every number.

## Quick start

To read your own plan you need an [Anthropic API key](https://platform.claude.com/settings/keys). The example dossier works without one.

**From a terminal.** R does not have to be on the computer. You need [git](https://git-scm.com/downloads) and [conda](https://conda-forge.org/download/). On Windows, type the lines in the Miniforge or Anaconda Prompt.

```bash
git clone https://github.com/dewei-lin/precedent.git
cd precedent
conda env create -f environment.yml
conda activate precedent
Rscript start.R
```

The third line installs R and every package the app needs (about 400 MB to download) and runs only once. The last line asks for your API key, unless `ANTHROPIC_API_KEY` is already set, and opens the app in your browser. To open the app another day, run the last two lines in the same folder.

**From R** ([4.6.1](https://cran.r-project.org) was used to build and test the app). Paste the key between the empty quotes, then run:

```r
install.packages(c("shiny", "bslib", "DT", "httr2", "jsonlite", "digest", "xml2", "pdftools"))
Sys.setenv(ANTHROPIC_API_KEY = "")   # your key goes here
shiny::runGitHub("precedent", "dewei-lin")
```

In the app, choose **Start**, then upload a protocol, paste a synopsis, or enter the NCT number of a registered trial. For each plan the app searches [ClinicalTrials.gov](https://clinicaltrials.gov) as it stands that day, so there is no data file to download. A dossier of 20 trials costs about $1.30 in Claude API calls; the app shows an estimate before the run and lets you change the model of each step.

**No key yet?** Press Enter when the terminal asks for one, or leave the quotes empty, and choose **Open the example dossier**. The example calls no model.

<details>
<summary>Keep the app and your key on your computer</summary>

<br>

`runGitHub()` removes the app and its saved readings when you close it. The terminal route keeps both in the folder `precedent`. With your own R, clone the repository as above and open the copy:

```r
shiny::runApp("precedent")
```

To avoid pasting the key each time, add the line of [`.Renviron.example`](.Renviron.example), with your key, to `~/.Renviron` and restart R. For `Rscript start.R`, a file `.Renviron` in the folder `precedent` works too; git ignores that file. The app sends the key to Anthropic's API and nowhere else. Never commit a file that holds your key.

</details>

## Introduction

**The problem.** About one in ten phase II cancer trials stops for recruitment. Of 11,847 trials started from 2008 to 2022, 1,173 (9.9%) gave a recruitment reason for stopping within four years. Poor accrual is associated with design choices, such as more eligibility criteria and fewer sites ([Carlisle et al., 2015](https://doi.org/10.1177/1740774514558307)).

![One in ten phase II cancer trials stops for recruitment: 9.9% of trials started 2008 to 2022; about 20% of phase II to III adult cancer trials started 2005 to 2011 did not complete within seven years](docs/img/slide2.png)

**The gap.** A statistician's hand search is rarely recorded and hard to scale. Statistical models reach an AUC near 0.74 ([Bennette et al., 2016](https://doi.org/10.1093/jnci/djv324); [Ma et al., 2025](https://doi.org/10.1038/s41598-025-88400-x)) but return a score without the trials behind it. A general-purpose language model gives an answer that a reviewer cannot check.

![Each current approach to recruitment risk leaves a gap: hand review, structured prediction and LLM prediction, with where each falls short](docs/img/slide3.png)

**The idea.** Language models can read trial records at registry scale. A review can then start from every registered trial, not only the few a reviewer recalls, and point to assumptions worth relaxing where similar trials that relaxed them failed less often.

![An evidence-based reviewer for phase II oncology protocols: review at volume, screen for similarity, summarize trials, suggest relaxations, with statistical pooling in addition](docs/img/slide4.png)

**The workflow.** You confirm the profile of the plan before any trial is matched, and you can override every reading afterwards. Each change reruns the numbers.

![Precedent reviews a protocol against past trials. Outputs: similar trials, failure forecast, design advice. Steps: profiler, you confirm, matcher, labeller, pooling, advisor, dossier, you decide](docs/img/slide5.png)

## Agent skills you can reuse

Each agent is also a standalone skill in the open [Agent Skills](https://agentskills.io) format. A skill is a folder of plain text: `SKILL.md` holds the instructions, `schema.json` the shape of the answer, and `example-input.md` a sample request. The skills need neither the app nor R, so you can take one into another project. The app runs all seven on Claude Opus 5.5; the header of each `SKILL.md` also names the model the instructions were tested with, which for five of them is smaller and costs less.

| Skill | What it does | Where else it helps |
|---|---|---|
| [`precedent-profiler`](skills/precedent-profiler/SKILL.md) | Turns a free-text trial plan into fields, each with its quote | Structuring protocols for a search or a database |
| [`precedent-verifier`](skills/precedent-verifier/SKILL.md) | Checks the fields against the text they came from | Quality control of extracted trial data |
| [`precedent-sponsor-picker`](skills/precedent-sponsor-picker/SKILL.md) | Matches a sponsor to its names in the registry | Cleaning organization names |
| [`precedent-matcher`](skills/precedent-matcher/SKILL.md) | Rates how close a registered trial is to a plan on tumour, line of therapy and biomarker | Screening trials for a literature review or external controls |
| [`precedent-stop-labeller`](skills/precedent-stop-labeller/SKILL.md) | Codes why a trial stopped, with quotes | Coding termination reasons across a registry |
| [`precedent-adjudicator`](skills/precedent-adjudicator/SKILL.md) | Settles the stop reasons the first reader could not | Double coding |
| [`precedent-advisor`](skills/precedent-advisor/SKILL.md) | Turns a comparison between trials into a change to the plan, with steps and the source of every value | Drafting a design review from a finished dossier |

To use a skill in [Claude Code](https://code.claude.com/docs/en/skills), copy its folder and call it by name:

```bash
git clone https://github.com/dewei-lin/precedent.git
mkdir -p ~/.claude/skills
cp -r precedent/skills/precedent-stop-labeller ~/.claude/skills/
```

```text
/precedent-stop-labeller Slow accrual; enrollment was closed after 14 of 28 planned participants.
```

Through the API, send `SKILL.md` as the system prompt and `schema.json` as the output format. The code that looks up each quote stays in the app, so check the quotes yourself when you use a skill elsewhere.

## The dossier

The dossier is the final output. The one below comes with the app: a fictional single-arm trial in non-small-cell lung cancer after chemotherapy and immunotherapy. The picture stops after 8 of the 20 trials.

![Dossier of the example plan. 2,346 trials in the condition group, 818 started 2008 to 2022 with a known outcome, 20 read, 20 close; evidence tier indicative. Of the close trials, 15 completed, 2 failed to recruit, 2 stopped for efficacy or futility and 1 was still open. Below, the plan as profiled and a table of trials ranked by weight, with outcomes and ratings on tumour, line and biomarker](docs/img/dossier.png)

Of the 818 phase II trials in non-small-cell lung cancer that started from 2008 to 2022 and whose four-year outcome is known, the matcher read the 20 ranked closest. All 20 are *close*, meaning the same or adjacent on tumour and line of therapy, and 2 of them failed to recruit. The evidence tier, *indicative*, says the close trials support a rough rate and no more. A click on a trial opens the quotes behind its ratings, where you can override them.

## What-if

Which choices in the plan go with failure? Precedent compares the close trials that share a feature of the plan with the close trials that differ. Each row gives the cut-off or restriction that splits the trials, what the plan has, and how many trials failed on each side. A fold-out lists every trial with its value.

![What-if table of the example, trials that failed to recruit as planned against with the change. Organ function restriction, where the plan excludes a creatinine clearance below 60 mL/min: 2 of 11 trials against 0 of 9. Infection restriction, where the plan excludes known HIV: 2 of 14 against 0 of 6. More sites, where the plan has 6: 1 of 8 trials with 2 to 9 sites against 1 of 11 with 10 or more, with the trials on each side listed. More than one region: 0 of 6 against 0 of 10](docs/img/whatif.png)

In the example, 2 of the 11 close trials with an organ-function limit failed to recruit, against 0 of the 9 without one. The 95% interval, -41 to +10 points, includes no difference, so the comparison is a lead to discuss, not proof.

Only green rows go to the advisor. A suggestion says what to change, in the terms of the comparison, and which steps to take. Beside it stand the numbers it rests on, from code. The advisor works out no number of its own: a limit comes from a trial's record or published guidance, and code looks every value up.

![Suggestion on the number of sites: plan for 10 or more sites instead of 6. Steps: count eligible patients at each of the 6 sites, prepare further sites before the first one opens, and open them if accrual is below 50% of the projected rate from the end of the second quarter. Beside it: 1 of 8 trials with 2 to 9 sites failed against 1 of 11 with 10 or more, 95% interval -33 to +25 points, and industry sponsors in 1 of 8 against 9 of 11, which the comparison does not adjust for](docs/img/advice.png)

## Limits

- Precedent is a research prototype. A statistician should read the evidence before acting on it.
- Comparisons between trials are associations: trials that differ on one feature differ on others.
- Registry records are read as they stand on the day of the search. The same plan can find other trials later, and a stopped trial may list fewer sites than it planned. Each dossier keeps its search and the trials found.
- The current instructions have been tried on a few plans only, and most agents were tested on smaller models than the default. See [the details](docs/DETAILS.md#models).
- When you choose *Read the plan*, the text of your plan goes to the Claude API. The plan's condition and its sponsor's name go to ClinicalTrials.gov as search words.

## In the repository

| Path | Content |
|---|---|
| `app.R`, `R/` | The app: screens, search, agents, ranking, pooling and report |
| `environment.yml`, `start.R` | R with every package for conda, and the start from a terminal |
| `skills/` | The seven agent skills |
| `examples/` | A fictional plan, the dossier built from it and its printable report |
| `tests/` | 560 unit checks, no API calls |
| [`docs/DETAILS.md`](docs/DETAILS.md) | Screens, models and costs, tests, code map and known limits |

## Data and sources

Trial data come from [ClinicalTrials.gov](https://clinicaltrials.gov) (U.S. National Library of Medicine). The app searches its [public interface](https://clinicaltrials.gov/data-api/api) for interventional phase II trials with a cancer condition, keeps the answers in memory while it is open, and adds derived fields, such as the category of a stop reason. The example dossier was built from the records of 18 December 2026. The registry's [terms and conditions](https://clinicaltrials.gov/about-site/terms-conditions) apply to the data.

The 9.9% in the introduction is counted from all phase II cancer trials on ClinicalTrials.gov on 18 December 2026, with stop reasons coded by a keyword rule; `Rscript scripts/background_rates.R` counts it again on current records. The published guidance that the advisor can cite is listed with its sources in [`R/whatif.R`](R/whatif.R) (`GUIDANCE`). Other published sources:

- Bennette CS, Ramsey SD, McDermott CL, et al. Predicting low accrual in the National Cancer Institute's Cooperative Group clinical trials. *J Natl Cancer Inst* 2016;108(2):djv324. [doi:10.1093/jnci/djv324](https://doi.org/10.1093/jnci/djv324)
- Bowling H, Cocucci A, Koo DCE, Harrison RK. Analysis of phase II and phase III clinical trial terminations from 2013 to 2023. *Nat Rev Drug Discov* 2026;25(5):345-346. [doi:10.1038/d41573-025-00208-6](https://doi.org/10.1038/d41573-025-00208-6)
- Carlisle B, Kimmelman J, Ramsay T, MacKinnon N. Unsuccessful trial accrual and human subjects protections: an empirical analysis of recently closed trials. *Clin Trials* 2015;12(1):77-83. [doi:10.1177/1740774514558307](https://doi.org/10.1177/1740774514558307)
- Ma S, Wang Y, Wagner J, et al. Predicting accrual success for better clinical trial resource allocation. *Sci Rep* 2025;15:3879. [doi:10.1038/s41598-025-88400-x](https://doi.org/10.1038/s41598-025-88400-x)
- Stensland KD, McBride RB, Latif A, et al. Adult cancer clinical trials that fail to complete: an epidemic? *J Natl Cancer Inst* 2014;106(9):dju229. [doi:10.1093/jnci/dju229](https://doi.org/10.1093/jnci/dju229)

## Licence

The code, the agent skills and the documents are released under the [MIT licence](LICENSE). The licence does not cover the trial data, which come from ClinicalTrials.gov under the registry's own terms.
