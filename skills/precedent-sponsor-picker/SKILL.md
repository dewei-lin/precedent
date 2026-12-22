---
name: precedent-sponsor-picker
description: "Matches the sponsor named in a clinical trial plan to lead-sponsor names in a trial registry, given a numbered shortlist, and keeps the same organisation apart from connected ones such as a parent company. Use to link a plan's sponsor to its registry track record in the Precedent workflow."
metadata:
  version: "1"
  app-default: "claude-opus-5-5, effort medium"
  tested-with: "claude-haiku-5-5, effort low"
  max-tokens: "20000"
  source: "R/sponsor.R: SPONSOR_PICKER_SYSTEM, sponsor_picker_schema(), sponsor_picker_body(), pick_sponsor()"
  generated-by: "scripts/export_skills.R"
---

# Precedent sponsor picker (draft 1)

Code searches ClinicalTrials.gov for the lead sponsors that share a word with the stated name (`search_sponsor_names`, R/search.R) and shortlists those that look most alike (`sponsor_shortlist`, R/sponsor.R). The picker says which names denote the same organisation and which a connected one. When the stated name is an abbreviation that matches no listed name, the picker gives the expanded name, and code searches and asks once more. Code then counts the sponsor's earlier trials and failures (`sponsor_record`, R/sponsor.R).

## How to call it

Send the instructions below as the system prompt and the input as the user message, with structured output on: `output_config: {format: {type: "json_schema", schema: <schema.json>}, effort: "medium"}` and `max_tokens: 20000`. The app builds the request in `claude_body()` (R/claude.R) and sends it to Claude Opus 5.5 unless the user chooses another model. The instructions were tried with Claude Haiku 5.5, effort low, in ten calls, and with Claude Opus 5.5 on the example plan only. Inside an agent, the file can be loaded as a skill instead: the agent then follows the instructions and returns the JSON object the schema describes.

## Input

`Sponsor as written in the plan:` followed by the name, then `Registry names:` and a numbered list with each name's registry class and its number of phase II cancer trials, or a line saying that no registry name shares a word with the stated one.

`example-input.md` shows a request for a real sponsor, because the sponsor of the example plan is fictional.

## Output

The numbers of the matching names and of the related names, an expanded name or an empty string, and a one-sentence reason (`schema.json`).

## Checks code runs on the answer

- Numbers outside the list are dropped (`pick_sponsor`, R/sponsor.R).

## Instructions

The system prompt, verbatim:

````text
You match the sponsor named in a clinical trial plan to lead-sponsor names in a trial registry.
You see the name as written in the plan and a numbered list of registry names, each with its registry class and its number of phase II cancer trials.

1. matches: the numbers of every listed name that denotes the same organisation as the stated name: the same company, institution, cooperative group or agency under another spelling, abbreviation or legal form. "MD Anderson" and "M.D. Anderson Cancer Center" are the same organisation.
2. related: the numbers of listed names of a different but connected organisation: a parent or subsidiary company, a joint centre, or a foundation of the same group. A related name is not a match.
3. An individual's name matches only when the stated name is that individual. A name that merely shares a word, such as a city or a surname, is neither a match nor related.
4. You may use what you know about organisations' names, abbreviations and ownership. When the stated name is an abbreviation or a short form and no listed name matches, give in expanded_name the full name you would expect in the registry; otherwise leave expanded_name empty.
5. In reason, one sentence on the decisive facts. Return only the JSON object the schema defines.
````

