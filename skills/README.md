# Precedent agent skills

The instructions of the seven agents in the Precedent workflow, one folder each, in the Agent Skills layout: `SKILL.md` (what the agent does, its input and output, the checks code runs on its answer, and its instructions verbatim), `schema.json` (the structured-output schema) and `example-input.md` (a request built from the example plan).

| Order | Skill | Draft | Reads | Returns |
|---|---|---|---|---|
| 1 | `precedent-profiler` | 3.4 | The plan text | A profile with a quote behind every entry |
| 2 | `precedent-verifier` | 3.4 | The plan text and the profile | Flags on the profile |
| 3 | `precedent-sponsor-picker` | 1 | The plan's sponsor and registry names | The matching and related names |
| 4 | `precedent-matcher` | 4.2 | The plan and one registered trial | Levels for tumour, line and biomarker; eligibility categories |
| 5 | `precedent-stop-labeller` | 2.4 | A registered trial's stated reason for stopping | The reasons stated, with quotes |
| 6 | `precedent-adjudicator` | 2.5 | A stop reason that the labeller and code could not settle | The reasons stated, with quotes |
| 7 | `precedent-advisor` | 3.4 | The finished dossier | Changes to the plan with steps, their evidence and strength |

The agents only read. Code ranks the candidates, turns the levels into weights, computes every rate, interval and contrast, and checks each answer: quotes are looked up in the text they cite, and the advisor's suggestions are checked against the dossier. Each `SKILL.md` names the R functions that do so, and says what the current draft changed and what it was tried on.

The app runs every agent on Claude Opus 5.5. The instructions of the matcher and the adjudicator were tested on that model; the other five were tested on Claude Haiku 5.5 or Claude Sonnet 5.5, which cost less. The header of each `SKILL.md` names both.

The verifier and the adjudicator check other agents' work. Their instructions carry notes on common mistakes, kept in `R/agents_notes.R` with where each was seen; the judge of the matcher, which runs in tests only, has its own notes there. To add a mistake, add a row to that file and export again.

The files are generated from the code by `Rscript scripts/export_skills.R`; edit the instructions in R/ and export again. `tests/testthat/test-skills.R` fails when a file no longer matches the instructions or schema the app sends.

