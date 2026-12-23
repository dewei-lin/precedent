# Example request: Precedent advisor

Built by scripts/export_skills.R from the example plan (examples/example_synopsis_onc.txt) and the example dossier (examples/example_dossier.rds). The plan and its sponsor are fictional; candidate records and stop reasons come from ClinicalTrials.gov.

## Request

Block 1 of the user message:

````text
1. PLAN PROFILE
indication: Metastatic non-squamous non-small-cell lung cancer
  marked: stated
  quotes: "metastatic non-squamous non-small-cell lung cancer"
mesh_term: Carcinoma, Non-Small-Cell Lung (broader: Lung Neoplasms)
line_of_therapy: Previously treated: progression after platinum-based chemotherapy and a PD-1 or PD-L1 inhibitor
  marked: stated
  quotes: "progressed after platinum-based chemotherapy and a PD-1 or PD-L1 inhibitor"
  note: No number of prior lines is set.
biomarker: No known EGFR or ALK alteration (EGFR/ALK negative)
  marked: stated
  quotes: "Patients must have no known EGFR or ALK alteration"
  note: Testing method not stated.
eligibility:
  marked: stated
  - [cns_metastases] Excluded if brain metastases are untreated or symptomatic; quotes: "untreated or symptomatic brain metastases"
  - [organ_function] Excluded if creatinine clearance is below 60 mL/min; quotes: "creatinine clearance < 60 mL/min"
  - [performance_status] Excluded if ECOG performance status is 2 or more; quotes: "ECOG performance status of 2 or more"
  - [prior_or_concurrent_disease] Excluded if prior malignancy within 5 years; quotes: "prior malignancy within 5 years"
  - [infection] Excluded if known HIV infection; quotes: "known HIV infection"
  - [washout] Excluded if anticancer therapy within 4 weeks before the first dose; quotes: "anticancer therapy within 4 weeks before the first dose"
  - [tissue_or_procedure] Fresh tumour biopsy required at screening; quotes: "A fresh tumour biopsy is required at screening"
intervention: ZX-101
  marked: stated
  quotes: "single-arm study of ZX-101"
  note: Dose and schedule not stated.
phase: PHASE2
  marked: stated
  quotes: "Phase II"
comparator: none
  marked: stated
  quotes: "single-arm"
masking: NONE
  marked: stated
  quotes: "open-label"
primary_endpoint: Objective response rate by RECIST 1.1
  marked: stated
  quotes: "objective response rate by RECIST 1.1"
statistical_assumptions: Simon two-stage design; null response rate 10% vs alternative 25%; one-sided alpha 0.05; 80% power; 18 patients in stage 1, 43 in total
  marked: stated
  quotes: "Simon two-stage design tests a null response rate of 10% against an alternative of 25% with one-sided alpha 0.05 and 80% power" | "18 patients in stage 1 and 43 in total"
  note: No dropout allowance stated.
enrollment: 43
  marked: stated
  quotes: "43 in total"
accrual_months: 24
  marked: stated
  quotes: "Enrollment is expected to take 24 months"
sites: 6
  marked: stated
  quotes: "6 sites"
countries: United States
  marked: stated
  quotes: "6 sites in the United States"
sponsor_name: Example University Cancer Center
  marked: stated
  quotes: "Sponsor: Example University Cancer Center"
sponsor_class: OTHER
  marked: inferred
  quotes: "Sponsor: Example University Cancer Center"
  note: The sponsor is named as a university cancer centre, an academic institution.
planned_start: 2027-03
  marked: stated
  quotes: "Planned start: March 2027"
````

Block 2 of the user message:

````text
2. FIELDS (code)
field | class | note
indication | fixed_question | Defines the population the drug is meant for.
biomarker | fixed_question | The marker is fixed by the drug's rationale; how it is tested (local or central, archival or fresh tissue) can change.
intervention | fixed_question | The drug under study.
phase | fixed_question | Phase II scope.
sponsor_name | fixed_context | The sponsor's identity.
sponsor_class | fixed_context | Industry or other; associated with recruitment in published cohorts.
planned_start | fixed_context | The calendar; competing trials change over time.
cns_metastases | modifiable_eligibility | Brain or leptomeningeal metastases.
organ_function | modifiable_eligibility | Kidney, liver, heart or marrow thresholds.
infection | modifiable_eligibility | HIV, hepatitis B or C, active infection.
prior_or_concurrent_disease | modifiable_eligibility | Earlier or concurrent cancer, autoimmune disease, other comorbidity.
performance_status | modifiable_eligibility | ECOG or Karnofsky limits.
washout | modifiable_eligibility | Intervals since earlier treatment; prohibited concomitant medications.
sites | modifiable_operational | Number of sites.
countries | modifiable_operational | Countries and regions where the trial recruits.
accrual_months | modifiable_operational | Planned enrollment period.
line_of_therapy | modifiable_with_scientific_cost | Widening the allowed lines changes the population; see the guidance on available therapy.
comparator | modifiable_with_scientific_cost | A single arm against a randomized control changes what the trial can show.
masking | modifiable_with_scientific_cost | Open-label against blinded design.
primary_endpoint | modifiable_with_scientific_cost | The endpoint sets measurability requirements and the sample size.
statistical_assumptions | modifiable_with_scientific_cost | Null and alternative values, alpha and power set the sample size.
enrollment | modifiable_with_scientific_cost | Follows from the statistical assumptions.
tissue_or_procedure | modifiable_with_scientific_cost | Fresh biopsies may serve translational endpoints.

3. EVIDENCE SUMMARY (code)
Precedents read: 20; close precedents with a known outcome (tumour and setting, and line, rated same or adjacent), each counted once: 20.
Share of the close precedents that failed to recruit: 0.10 (95% interval 0.02 to 0.28); evidence tier: indicative.
How the close precedents ended (share; number of trials):
- Failed to recruit: no detail given: 0.10; 2
- Completed: 0.75; 15
- Stopped for efficacy or futility: 0.10; 2
- Still open after the window: 0.05; 1

4. PRECEDENTS, closest first
1. NCT02823990 | weight 0.13 | tumour same, line adjacent, biomarker same | eligibility categories: cns_metastases;infection;organ_function;performance_status;prior_or_concurrent_disease;washout | comparator none, open label | sites 4 | regions NA_ | sponsor Academic or non-profit with an industry collaborator | started 2016-12 | enrolled 13 | outcome: Completed
2. NCT03083808 | weight 0.08 | tumour adjacent, line same, biomarker adjacent | eligibility categories: cns_metastases;infection;other_specific;performance_status;prior_or_concurrent_disease;washout | comparator none, open label | sites 5 | regions NA_ | sponsor Academic or non-profit with an industry collaborator | started 2017-03 | enrolled 35 | outcome: Completed
3. NCT03242915 | weight 0.06 | tumour same, line adjacent, biomarker different | eligibility categories: cns_metastases;infection;performance_status;prior_or_concurrent_disease;washout | comparator none, open label | sites 7 | regions NA_ | sponsor Academic or non-profit with an industry collaborator | started 2017-10 | enrolled 33 | outcome: Completed
4. NCT01948141 | weight 0.05 | tumour adjacent, line adjacent, biomarker same | eligibility categories: cns_metastases;infection;organ_function;other_specific;performance_status;prior_or_concurrent_disease;washout | comparator none, open label | sites 2 | regions NA_ | sponsor Academic or non-profit with an industry collaborator | started 2014-01 | enrolled 6 | outcome: Completed
5. NCT01702844 | weight 0.04 | tumour adjacent, line adjacent, biomarker adjacent | eligibility categories: age;cns_metastases;infection;organ_function;other_specific;performance_status;prior_or_concurrent_disease;washout | comparator none, open label | sites 8 | regions NA_ | sponsor Academic or non-profit with an industry collaborator | started 2013-06 | enrolled 42 | outcome: Completed
6. NCT05477615 | weight 0.04 | tumour adjacent, line adjacent, biomarker different | eligibility categories: infection;organ_function;other_specific;performance_status;prior_or_concurrent_disease;washout | comparator none, open label | sites 6 | regions EA | sponsor Academic or non-profit | started 2022-08 | enrolled 14 | outcome: Failed to recruit (no_detail) | stated reason: "Slow accrual; enrollment was closed after 14 of 28 planned participants."
7. NCT02047344 | weight 0.04 | tumour same, line adjacent, biomarker adjacent | eligibility categories: cns_metastases;infection;organ_function;performance_status;prior_or_concurrent_disease;washout | comparator none, open label | sites 10 | regions EA|NA_ | sponsor Industry with an industry collaborator | started 2013-10 | enrolled 31 | outcome: Completed
8. NCT00749567 | weight 0.03 | tumour same, line adjacent, biomarker adjacent | eligibility categories: cns_metastases;infection;organ_function;other_specific;performance_status;prior_or_concurrent_disease;washout | comparator none, open label | sites 10 | regions EU | sponsor NIH or cooperative group | started 2008-07 | enrolled 13 | outcome: Failed to recruit (no_detail) | stated reason: "Poor accrual"
9. NCT03647488 | weight 0.03 | tumour adjacent, line same, biomarker same | eligibility categories: cns_metastases;other_specific;washout | comparator active, open label | sites 8 | regions EU|MEA|NA_ | sponsor Industry | started 2018-12 | enrolled 18 | outcome: Completed
10. NCT01620190 | weight 0.03 | tumour adjacent, line adjacent, biomarker different | eligibility categories: cns_metastases;organ_function;performance_status;prior_or_concurrent_disease;washout | comparator none, open label | sites 12 | regions NA_ | sponsor Academic or non-profit with an industry collaborator | started 2012-12 | enrolled 26 | outcome: Completed
11. NCT02454842 | weight 0.02 | tumour same, line adjacent, biomarker different | eligibility categories: cns_metastases;infection;performance_status;prior_or_concurrent_disease;tissue_or_procedure;washout | comparator none, open label | sites 12 | regions NA_|OC | sponsor Industry | started 2015-06 | enrolled 21 | outcome: Stopped, not for recruitment | stated reason: "Lack of efficacy"
12. NCT01922583 | weight 0.02 | tumour adjacent, line adjacent, biomarker different | eligibility categories: cns_metastases;infection;organ_function;performance_status;prior_or_concurrent_disease;washout | comparator none, open label | sites 3 | regions EA | sponsor Academic or non-profit | started 2014-01 | enrolled 31 | outcome: Completed
13. NCT02625168 | weight 0.02 | tumour same, line adjacent, biomarker different | eligibility categories: cns_metastases;organ_function;other_specific;performance_status;prior_or_concurrent_disease | comparator other, open label | sites 1 | regions EA | sponsor Academic or non-profit | started 2013-01 | enrolled 25 | outcome: Completed
14. NCT04606771 | weight 0.01 | tumour same, line adjacent, biomarker different | eligibility categories: cns_metastases;infection;performance_status;prior_or_concurrent_disease;tissue_or_procedure;washout | comparator other, masked | sites 21 | regions EA|LA|NA_|SA | sponsor Industry | started 2020-09 | enrolled 30 | outcome: Open at end of window
15. NCT01529112 | weight 0.01 | tumour same, line adjacent, biomarker adjacent | eligibility categories: cns_metastases;infection;organ_function;performance_status;prior_or_concurrent_disease;washout | comparator placebo, masked | sites 50 | regions EA|EU|NA_ | sponsor Industry with an industry collaborator | started 2011-11 | enrolled 135 | outcome: Completed
16. NCT04681131 | weight 0.01 | tumour adjacent, line adjacent, biomarker adjacent | eligibility categories: cns_metastases;infection;performance_status;prior_or_concurrent_disease;washout | comparator other, open label | sites 60 | regions EA|EU|NA_ | sponsor Industry | started 2021-03 | enrolled 85 | outcome: Completed
17. NCT03940703 | weight 0.01 | tumour same, line adjacent, biomarker different | eligibility categories: cns_metastases;other_specific;performance_status;prior_or_concurrent_disease;tissue_or_procedure | comparator other, open label | sites 179 | regions EA|EU|NA_|SA | sponsor Industry with an industry collaborator | started 2019-09 | enrolled 140 | outcome: Completed
18. NCT01138163 | weight 0.01 | tumour same, line adjacent, biomarker adjacent | eligibility categories: cns_metastases;organ_function;other_specific;performance_status;prior_or_concurrent_disease;washout | comparator placebo, masked | sites 53 | regions EU|NA_|SA | sponsor Industry | started 2010-06 | enrolled 121 | outcome: Completed
19. NCT02093962 | weight 0.01 | tumour same, line adjacent, biomarker adjacent | eligibility categories: cns_metastases;infection;other_specific;performance_status;prior_or_concurrent_disease;washout | comparator active, masked | sites 80 | regions EU|NA_ | sponsor Industry with an industry collaborator | started 2014-06 | enrolled 265 | outcome: Stopped, not for recruitment | stated reason: "At the interim analysis, the futility boundary was not met and the study was stopped due to insufficient efficacy."
20. NCT02450539 | weight 0.01 | tumour adjacent, line adjacent, biomarker adjacent | eligibility categories: cns_metastases;other_specific;performance_status;washout | comparator active, open label | sites 51 | regions EA|EU|NA_|OC | sponsor Industry | started 2015-08 | enrolled 159 | outcome: Completed

5. CONTRASTS (code), with what went into each
C_organ_function | field organ_function | change: Relax or drop the organ function restriction
- The plan: Excluded if creatinine clearance is below 60 mL/min
- As planned = trials with a restriction on kidney, liver, heart or marrow function on record: 11 close precedents; failure share 0.18 (0.04 to 0.47); failure reasons: no_detail 2
- Changed = trials with none of this kind on record: 9 close precedents; failure share 0.00 (0.00 to 0.24); failure reasons: none
- Industry sponsor: 3 of the precedents as planned, 7 of those changed; the calculation does not adjust for it
- Difference, changed minus as planned: -0.16 (-0.41 to 0.10); tier indicative
- What the precedents on the planned side have on record, closest first (passages you may quote):
  - NCT02823990, Completed: "Glomerular Filtration Rate >= 60 mL/min"
  - NCT01948141, Completed: "Calculated or measured creatinine clearance >= 45 mL/min"
  - NCT01702844, Completed: "Absolute neutrophil count greater than or equal to 1500 cells/mm3"
  - NCT05477615, Failed to recruit: "Neutrophils < 1.0 x 109/L vi. Platelets < 100 x 109/L"
  - NCT02047344, Completed: "Bilirubin and creatinine less than 2 × upper limit of normal (ULN) for the institution"
  - NCT00749567, Failed to recruit: "adequate renal function (serum creatinine <1.5 times the upper normal limit)"
  - NCT01620190, Completed: "Absolute neutrophil count >= 1,500/uL"
  - NCT01922583, Completed: "Absolute neutrophil count (ANC) >=1500/uL"
  - NCT02625168, Completed: "Adequate renal function (with estimated creatinine clearance >=50ml/min as determined by Cockcroft-Gault formula)"
  - NCT01529112, Completed: "Participants must have adequate bone marrow function as evidenced by absolute neutrophil count (ANC) greater than or equal to 1.5 x 109/L, hemoglobin greater than or equal to 9.0 g/dL, and platelet count greater than or equal to 100 x 109/L;"
  - NCT01138163, Completed: "PT/INR ≤ 1.5 × ULN; aPTT time ≤ 1.5 × ULN."

C_infection | field infection | change: Relax or drop the infection restriction
- The plan: Excluded if known HIV infection
- As planned = trials with a restriction on HIV, hepatitis or active infection on record: 14 close precedents; failure share 0.14 (0.03 to 0.38); failure reasons: no_detail 2
- Changed = trials with none of this kind on record: 6 close precedents; failure share 0.00 (0.00 to 0.33); failure reasons: none
- Industry sponsor: 6 of the precedents as planned, 4 of those changed; the calculation does not adjust for it
- Difference, changed minus as planned: -0.10 (-0.35 to 0.16); tier indicative
- What the precedents on the planned side have on record, closest first (passages you may quote):
  - NCT02823990, Completed: "Positive serology for human immunodeficiency virus (HIV) or hepatitis C virus (HCV)"
  - NCT03083808, Completed: "Known history of human immunodeficiency virus (HIV) infection or chronic hepatitis B or C."
  - NCT03242915, Completed: "Has a known history of Human Immunodeficiency Virus (HIV) (HIV 1/2 antibodies)."
  - NCT01948141, Completed: "Human immunodeficiency virus (HIV)-positive patients receiving combination anti-retroviral therapy are excluded because of possible pharmacokinetic interactions with oral investigational agents"
  - NCT01702844, Completed: "ongoing or active infection requiring IV antibiotics"
  - NCT05477615, Failed to recruit: "Known human immunodeficiency virus (HIV) infection"
  - NCT02047344, Completed: "Patients with known human immunodeficiency virus, active hepatitis B or active hepatitis C"
  - NCT00749567, Failed to recruit: "Active infection"
  - NCT02454842, Stopped, not for recruitment: "clinically significant active infection (e.g., tuberculosis, viral hepatitis, human immunodeficiency virus [HIV])"
  - NCT01922583, Completed: "Active hepatitis B or C; positive HIV test result."
  - NCT04606771, Open at end of window: "Active HBV (positive HBsAg result) or HCV."
  - NCT01529112, Completed: "Known positive human immunodeficiency virus (HIV), known hepatitis B surface antigen, or hepatitis C positive;"
  - NCT04681131, Completed: "Patients must not have known human immunodeficiency virus (HIV) infection, active hepatitis B and/or hepatitis C."
  - NCT02093962, Stopped, not for recruitment: "Clinically significant active infection (e.g. tuberculosis, viral hepatitis, HIV)"

C_sites | field sites | change: More sites (10 or more)
- The plan: 6 sites
- As planned = trials with 2 to 9 sites: 8 close precedents, 2 to 8 sites, median 5.5; failure share 0.12 (0.01 to 0.45); failure reasons: no_detail 1
- Changed = trials with 10 or more sites: 11 close precedents, 10 to 179 sites, median 50; failure share 0.09 (0.01 to 0.35); failure reasons: no_detail 1
- On neither side: 1 (fewer sites, or no count on record)
- Industry sponsor: 1 of the precedents as planned, 9 of those changed; the calculation does not adjust for it
- Site numbers are those on the record today: a trial that stopped early may list fewer than it planned
- Difference, changed minus as planned: -0.04 (-0.33 to 0.25); tier indicative

6. GUIDANCE
G_organ | applies to organ_function | Lichtman et al. (2017) recommend including patients with a creatinine clearance above 30 mL/min when kidney toxicity and kidney clearance are not of direct concern for the treatment. FDA (2020) recommends a criterion based on an estimated or measured glomerular filtration rate rather than serum creatinine, and including patients with reduced kidney function when the data indicate no unreasonable risk; while the main routes of elimination in humans are not well understood, it is reasonable to enroll only patients with relatively preserved kidney and liver function. FDA (2026) recommends laboratory limits only as restrictive as the clinical risk requires, and not carrying them over automatically from earlier trials. | Source: FDA, Cancer Clinical Trial Eligibility Criteria: Patients with Organ Dysfunction or Prior or Concurrent Malignancies, final guidance, July 2020; FDA, Laboratory Values, final guidance, July 2026; Lichtman et al. 2017, J Clin Oncol, doi 10.1200/JCO.2017.74.4102
G_infection | applies to infection | FDA (2020): patients with HIV should generally be eligible with a CD4 count of 350 cells/uL or more and no AIDS-defining opportunistic infection in the past 12 months. In advanced cancer without curative intent they should be on established antiretroviral therapy for at least 4 weeks, with a viral load below 400 copies/mL before enrollment. Specific antiretroviral drugs can be excluded because of drug interactions or overlapping toxicity. Patients with active chronic hepatitis B should be on suppressive antiviral therapy before cancer treatment starts; in incurable cancers, patients with untreated but stable hepatitis C may be enrolled when they are not at risk of hepatic decompensation. A strong rationale for exclusion should be given in the protocol. | Source: FDA, Cancer Clinical Trial Eligibility Criteria: Patients with HIV, Hepatitis B Virus, or Hepatitis C Virus Infections, final guidance, July 2020; Kim et al. 2017, J Clin Oncol, doi 10.1200/JCO.2017.73.7916
G_accrual_sites | applies to sites | The National Cancer Institute monitors accrual of the early phase trials it supports from the end of the second quarter, and asks for a corrective action plan when a trial accrues less than 50% of its projected rate. Massett et al. (2016) analyzed such plans: adding institutions was the action proposed most often for phase II trials, and the authors suggest that earlier accrual planning may be more beneficial than later correction. | Source: NCI Cancer Therapy Evaluation Program, Early Phase Trial Slow Accrual Guidelines, revised March 2015; Massett et al. 2016, Clin Cancer Res, doi 10.1158/1078-0432.CCR-16-0338

7. SESSION MEMORY (code)
Earlier runs, oldest first:
- Run 1, asked by the user; called; contrasts listed: C_organ_function, C_infection, C_sites; suggested: organ_function: Lower the exclusion threshold of creatinine clearance below 60 mL/min, or drop the kidney restriction if ZX-101's safety and elimination data allow. | infection: Replace the exclusion of known HIV infection with eligibility for patients with controlled HIV on established antiretroviral therapy. | sites: Plan for 10 or more sites instead of 6.
Changes by the user, oldest first:
No change by the user.
````

Block 3 of the user message:

````text
Write your suggestions, context notes and questions.
````

