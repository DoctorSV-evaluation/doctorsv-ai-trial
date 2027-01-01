# DoctorSV AI-assistant trial: analysis code

Statistical analysis code for the pragmatic randomized trial of an AI diagnostic assistant in DoctorSV, El Salvador's national telemedicine primary care program. Physicians were randomized, stratified by experience, to the AI assistant enabled (standard of care) or disabled. The primary outcome is the accuracy of the treating physician's diagnosis against an expert reference diagnosis, analyzed by intention to treat with mixed-effects logistic regression (random intercept for physician).

- **Protocol:** *Ensayo Clínico Aleatorizado Pragmático sobre Telemedicina Asistida por IA*, version 7, 3 February 2026
- **Trial registration:** ClinicalTrials.gov [NCT07406919](https://clinicaltrials.gov/study/NCT07406919)
- **Article:** manuscript in preparation

## Contents

| Path | What it is |
|---|---|
| `trial_analysis.R` | The full analysis: input checks, participant flow, fidelity of the allocation, baseline characteristics, primary outcome, mixed models, subgroups, diagnostic agreement, sensitivity analyses, CONSORT diagram and manuscript tables |
| `exploratory_outcomes.R` | The post hoc exploratory outcomes (Table 5): antibiotic prescribing for viral respiratory infections, referrals and physicians' use of AI suggestions |
| `make_synthetic_data.R` | Generates `data/synthetic_example.csv` |
| `data/README.md` | The columns and codes the analysis expects |
| `data/synthetic_example.csv` | Simulated data for trying the code (not trial data) |

## Requirements

R 4.3 or later and four CRAN packages:

```r
install.packages(c("readxl", "lme4", "flextable", "officer"))
```

Tested with R 4.3.3 (lme4 1.1-35.1, flextable 0.9.4, officer 0.6.4, readxl 1.4.3) and R 4.5.3 (lme4 2.0.6, flextable 0.10.3, officer 0.7.7, readxl 1.6.0). Every run writes its full session information at the end of `analysis_log.txt`.

R must run in a UTF-8 locale, the default on current macOS, Windows and Linux systems. On a server with a plain C locale, start the scripts with `LANG=C.UTF-8 Rscript ...`.

## Running the analysis

Run the scripts from the repository folder. In RStudio, open `doctorsv-ai-trial.Rproj` first so the working directory is set.

**With the synthetic example data** (anyone):

```sh
Rscript trial_analysis.R data/synthetic_example.csv results_synthetic
```

This takes about a minute. The synthetic data are random values with the structure of the trial dataset, so these results say nothing about the trial.

**With the trial data** (authorized users): save the intention-to-treat dataset in `data/` as `Intent to Treat dataset.xlsx` (sheet "Intent to Treat analysis") or as its CSV export, then run

```sh
Rscript trial_analysis.R
```

Results are written to `results/`. Another input file or output folder can be given on the command line: `Rscript trial_analysis.R <input file> [output folder]`.

A profile-likelihood confidence interval for the primary odds ratio can be added to the log and `mixed_models.csv` by setting `profile_ci <- TRUE` at the top of the script. It is off by default because it can take very long on the trial data; Table 3 reports the Wald interval.

### Post hoc exploratory outcomes

The three exploratory outcomes were defined after the primary result was known and approved by CNEIS as an amendment to the ethics approval (CNEIS/2025/32). They need two more columns in the dataset, `any_j01_antibiotic_prescribed` and `any_non_cancelled_referral` (see `data/README.md`), and run separately:

```sh
Rscript exploratory_outcomes.R data/synthetic_example.csv results_exploratory_synthetic   # synthetic example
Rscript exploratory_outcomes.R                                                           # trial data in data/
```

Results are written to `results_exploratory/` unless another folder is given. The script reports:

- **Antibiotic prescribing** (any systemic antibacterial, WHO ATC group J01) in consultations whose reference diagnosis is a viral respiratory infection. The ICD-11 codes are listed at the top of the script.
- **Referral** (any non-cancelled referral to another level of care, a specialty or emergency services) in all trial consultations.
- **Physicians' use of AI suggestions** in the AI-enabled group: correct suggestions kept or overridden, and incorrect suggestions caught or not, split by whether the physician's final code equals the AI's top suggestion. This part is descriptive, with physician-level bootstrap confidence intervals.

Antibiotic prescribing and referral use the primary-analysis model (random intercept for physician, adjusted for experience stratum) with Holm's correction across the two tests, and the same cluster bootstrap as the primary outcome for the difference and risk ratio. A sensitivity analysis excludes unspecified bronchitis (CA20.Z). Outputs: `exploratory_between_group.csv`, `exploratory_ai_suggestion_use.csv`, `exploratory_viral_rti_composition.csv` and `exploratory_log.txt` (with session information).

The cluster bootstrap and the simulated p-values use a fixed random seed, so repeated runs on the same data give identical results. Mixed-model estimates can differ between computers in the sixth or seventh significant digit (numerical optimization), well below the precision reported.

## Outputs

`tables.docx` holds the display items for the manuscript, all built in the same run: Figure 1 (CONSORT flow diagram), Table 1 (baseline characteristics), Table 2 (fidelity of the allocation), Table 3 (primary and secondary outcomes), Table 4 (sensitivity analyses) and Figure 2 (forest plot). The CSV files hold the underlying numbers. Their numbering follows the sections of the script, not the tables in `tables.docx`.

| File | Content | In `tables.docx` |
|---|---|---|
| `figure1_consort.png`, `.pdf` | CONSORT flow diagram | Figure 1 |
| `table1_flow.csv` | Physicians and consultations by group | Figure 1 |
| `table2_physicians.csv`, `table3_consultations.csv` | Baseline characteristics | Table 1 |
| `fidelity_by_arm.csv`, `fidelity_*_physicians_*.csv` | Consultations with a stored AI suggestion; crossover by physician | Table 2 |
| `table4_primary.csv`, `mixed_models.csv`, `table5_system.csv` | Diagnostic accuracy overall, by experience stratum and by organ system | Table 3 |
| `table6_kappa.csv`, `table6_kappa_diff.csv` | Agreement with the reference diagnosis (Cohen's κ) | Table 3 |
| `sensitivity.csv`, `cace.csv` | Sensitivity analyses and complier average causal effect | Table 4 |
| `sensitivity_adherence.csv` | Post hoc adherence analyses: adherence only, and systematic AI use excluded | (Results text) |
| `figure2_forest.png`, `.pdf`, `figure_forest_data.csv` | Risk ratios by experience stratum and organ system | Figure 2 |
| `analysis_log.txt` | Everything printed during the run, model summaries and session information | |

The results include physician identifiers and the internal scorers' names, so results folders are kept out of the repository by `.gitignore`.

### CONSORT counts entered by hand

Counts before randomization (physicians assessed and excluded), the consultations flagged by the automated filters and withdrawals are not in the trial dataset. They are entered from the trial records in `consort_in` (section 13 of `trial_analysis.R`), together with the notes printed under the diagram; everything else in Figure 1 is counted from the data. A missing count shows as "n = ?" in a box shaded yellow, and the log flags counts that do not add up. With the synthetic data, Figure 1 combines these trial counts with simulated ones, so the log warns that they do not match.

## Analysis overview

`trial_analysis.R` runs from top to bottom in numbered sections:

1. Data preparation and input checks (required columns, outcome and covariate codes, allocation)
2. Participant flow
3. Fidelity of the intervention: consultations with a stored AI suggestion and crossover by physician
4. Baseline characteristics of physicians and consultations
5. Primary outcome, bivariate: accuracy by group with Wilson confidence intervals; risk difference and risk ratio with cluster bootstrap confidence intervals
6. Mixed-effects logistic regression with a random intercept for physician, adjusted for experience stratum, and the group-by-stratum interaction
7. Prespecified subgroups by organ system
8. Agreement with the reference diagnosis (Cohen's κ)
9. Sensitivity analyses: per protocol (physicians who kept to their allocation and had at least 40 consultations with an evaluable outcome); worst and best case for consultations without an evaluable outcome; covariate adjustment; exclusion of unusually long consultations; and, post hoc, exclusion of irritable bowel syndrome reference diagnoses, first visits only, a random intercept for the adjudicator pair, the complier average causal effect, and two adherence analyses (adherence alone, and exclusion of only the AI-disabled physicians with systematic AI use)
10. Adjudication process (descriptive)
11. Forest plot
12. Accuracy of the AI assistant alone in the AI-enabled group (descriptive)
13. CONSORT flow diagram
14. Manuscript tables (Word)

## Data availability

The trial dataset holds consultation-level records and is not included in this repository. Access will be described in the data sharing statement of the article.

## License

The code is released under the MIT License (see `LICENSE`). The license covers the code only, not the trial data.

## Citation

The article is in preparation, and its citation will be added here once it is published. Until then, please cite this repository and the trial registration (ClinicalTrials.gov NCT07406919). `CITATION.cff` holds the citation details, which GitHub shows under "Cite this repository"; each release is archived on Zenodo with its own DOI. Version 1.0.1, which corrects the per-protocol analysis and adds the adherence analyses: [doi.org/10.5281/zenodo.25856921](https://doi.org/10.5281/zenodo.25856921). Version 1.0.0, the code for the submitted manuscript: [doi.org/10.5281/zenodo.25855576](https://doi.org/10.5281/zenodo.25855576).
