# Example request: Precedent matcher

Built by scripts/export_skills.R from the example plan (examples/example_synopsis_onc.txt) and the example dossier (examples/example_dossier.rds). The plan and its sponsor are fictional; candidate records and stop reasons come from ClinicalTrials.gov.

## Request

Block 1 of the user message:

````text
Target profile:
- Trial purpose: tests an anticancer treatment
- Indication and population: Metastatic non-squamous non-small-cell lung cancer
- Treatment stage: Previously treated: progression after platinum-based chemotherapy and a PD-1 or PD-L1 inhibitor
- Biomarker selection: No known EGFR or ALK alteration (EGFR/ALK negative)
````

Block 2 of the user message:

````text
Candidate record NCT02454842:
Title: Study for Treatment With TH-4000 (Tarloxotinib) in Epidermal Growth Factor Receptor (EGFR) Mutant, T790M-negative Non-small Cell Lung Cancer (NSCLC) Patients
Official title: A Phase 2 Study of TH-4000 (Tarloxotinib) in Patients With EGFR-Mutant, T790M-Negative, Advanced Non-Small Cell Lung Cancer Progressing on an EGFR Tyrosine Kinase Inhibitor
Conditions: Non-small Cell Lung Cancer; NSCLC; Non-squamous NSCLC
Keywords: TH-4000; low-oxygen conditions; hypoxia; non-small cell lung cancer; NSCLC; squamous cell carcinoma; Tarloxotinib
Phase: PHASE2
Brief summary: This phase 2 study is designed to evaluate the safety and activity of TH-4000 a hypoxia-activated prodrug, in patients with EGFR-Mutant, T790M-Negative, Advanced NSCLC.
Arms:
- TH-4000 (Tarloxotinib) [EXPERIMENTAL]: TH-4000 (Tarloxotinib), 150 mg/m2 will be administered by IV infusion on Days 1, 8, 15, and 22 of each 28-day cycle until progressive disease (PD) or unacceptable toxicity
Interventions: TH-4000 (Tarloxotinib)
Ages: 18 Years to not stated; sex: ALL
Eligibility criteria:
Key Eligibility Criteria:

* Eastern Cooperative Oncology Group (ECOG) performance status 0-1
* Confirmed recurrent Stage IV NSCLC which progressed while on treatment with EGFR TKI
* Measurable disease according to Response Evaluation Criteria in Solid Tumors version 1.1 (RECIST 1.1)
* Documented evidence of an EGFR mutation known to be associated with an EGFR TKI sensitivity
* No T790M mutation or small cell transformation including an assessment from tumor biopsy obtained while on or subsequent to the most recent EGFR TKI therapy
* Acceptable laboratory results as indicated by protocol
* Acceptable cardiac function as indicated by protocol

Key Exclusion Criteria:

* Receiving medication that prolongs QT interval, with a risk of causing Torsades de Pointes (TdP) unless ECG meets inclusion criteria while on a stable dose of the medication
* Family history of long corrected QT interval (QTc) syndrome
* Symptomatic central nervous system (CNS) lesions
* Radiation therapy within 2 weeks prior to the first dose of study medication
* Major surgery within 4 weeks or minor surgery within 2 weeks prior to the first dose of study medication
* Concurrent active malignancy requiring systemic treatment
* Any other serious uncontrolled medical disorders or psychological conditions that may interfere with study conduct including but not limited to: clinically significant active infection (e.g., tuberculosis, viral hepatitis, human immunodeficiency virus \[HIV\]), recent (within 6 months) myocardial infarction or unstable angina, congestive heart failure, poorly-controlled hypertension or diabetes, concurrent active malignancy, or psychiatric condition that may interfere with the patient's ability to follow study procedures
* Pregnant or breast-feeding
````

Block 3 of the user message:

````text
Rate ind, line and bio, then list the candidate's eligibility restriction categories.
````

