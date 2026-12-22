# Example request: Precedent verifier

Built by scripts/export_skills.R from the example plan (examples/example_synopsis_onc.txt) and the example dossier (examples/example_dossier.rds). The plan and its sponsor are fictional; candidate records and stop reasons come from ClinicalTrials.gov.

## Request

Block 1 of the user message:

````text
Trial record:
Phase II, open-label, single-arm study of ZX-101 in adults with metastatic non-squamous non-small-cell lung cancer that progressed after platinum-based chemotherapy and a PD-1 or PD-L1 inhibitor. Patients must have no known EGFR or ALK alteration. Primary endpoint: objective response rate by RECIST 1.1. A Simon two-stage design tests a null response rate of 10% against an alternative of 25% with one-sided alpha 0.05 and 80% power; 18 patients in stage 1 and 43 in total. Enrollment is expected to take 24 months at 6 sites in the United States. Key exclusions: untreated or symptomatic brain metastases; creatinine clearance < 60 mL/min; ECOG performance status of 2 or more; prior malignancy within 5 years; known HIV infection; anticancer therapy within 4 weeks before the first dose. A fresh tumour biopsy is required at screening. Sponsor: Example University Cancer Center. Planned start: March 2027.
````

Block 2 of the user message:

````text
Profile to check:
purpose: treatment
  marked: stated
  quotes: "single-arm study of ZX-101"
  note: Tests the anticancer agent ZX-101.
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

