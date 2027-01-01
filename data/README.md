# Data

The trial dataset is **not** in this repository. Authorized users save it in this folder as either

- `Intent to Treat dataset.xlsx`, sheet "Intent to Treat analysis", or
- its CSV export, `Intent to Treat dataset.xlsx - Intent to Treat analysis.csv`.

`.gitignore` keeps both out of version control. `synthetic_example.csv` is simulated data with the same structure, made by `make_synthetic_data.R`; it contains no trial data.

## Required columns

One row per consultation. Every column is read as text, and `trial_analysis.R` stops with a message if a required column is missing or holds an unexpected code.

| Column | Content | Codes |
|---|---|---|
| `consultation_id` | Consultation identifier, unique | numeric |
| `doctor_id` | Physician identifier (unit of randomization) | |
| `group` | Randomized group | `1` = AI enabled, `0` = AI disabled; the words enabled/disabled or habilitada/deshabilitada also work, and other labels can be mapped with `group_map` in the script |
| `experience` | Randomization stratum | `1` = high, `0` = low |
| `doctor_edad` | Physician age, years | |
| `doctor_sexo` | Physician sex | `F`, `M` |
| `paciente_edad` | Patient age, years | `6m` is read as 0.5 years |
| `paciente_sexo` | Patient sex | `Femenino`, `Masculino` (or `F`, `M`) |
| `primera_cita` | Visit type | `p` = first visit, `r` = subsequent visit |
| `int_system` | Organ system | `Respiratorio`, `Digestivo`, `Urinario`, `Infecciones Oftalmicas`, `No aplica` |
| `codigo_fhir` | ICD-11 code of the treating physician's diagnosis | |
| `apiresponse_ia` | AI assistant called for the consultation | `1` = called, `0` or blank = not called (1.0/0.0, TRUE/FALSE and yes/no also work). If the column contradicts the stored suggestions, the called / not-called counts show as "?" and the log explains why |
| `codigo_diagnostico_ia` | ICD-11 code of the AI assistant's top suggestion | blank = no suggestion stored |
| `ext1_user_id`, `ext2_user_id` | The two local expert adjudicators | |
| `filtrado_decision` | Filter step comparing the two experts' diagnoses | `pasa_revision` = experts disagreed and the auditor set the reference; any other value = experts agreed |
| `codigo_cie11_final` | ICD-11 code of the reference diagnosis | |
| `dx_auditado_final` | Reference diagnosis, as text | |
| `int_user_id`, `int_nombre` | Internal scorer: identifier and name | |
| `int_accuracy_final` | **Primary outcome**: the physician's diagnosis scored against the reference | `De Acuerdo` = correct, `No estoy de acuerdo` = incorrect, `No aplica` = not evaluable |
| `int_accuracy_ia` | The AI suggestion scored against the reference | same codes |

**For `exploratory_outcomes.R` only:**

| Column | Content | Codes |
|---|---|---|
| `any_j01_antibiotic_prescribed` | At least one systemic antibacterial (WHO ATC group J01) prescribed in the consultation | `Yes`, `No` |
| `any_non_cancelled_referral` | At least one referral to another level of care, a specialty or emergency services that was not cancelled | `Yes`, `No` |

Both must be filled for every consultation: a blank stops the script, so that a missing record is never counted as "No".

**Optional:** consultation duration, taken from the first column whose name contains `dura`, `tiempo` or `minut`, in minutes or as `mm:ss` or `hh:mm:ss`. Without it, the sensitivity analysis that excludes unusually long consultations is skipped.

**Excel artefacts handled by the script:** the ICD-11 code 1E32 stored as `1.00E+32` is repaired, and physician IDs turned into scientific notation (such as `0.00E+00`) are kept as distinct physicians and listed in the log.
