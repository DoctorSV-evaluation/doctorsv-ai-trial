# =============================================================================
# Synthetic example data for trial_analysis.R and exploratory_outcomes.R
#
# Writes data/synthetic_example.csv: a SIMULATED dataset with the same columns
# and codes as the trial's intention-to-treat (ITT) dataset, so the analysis can
# be run end to end without access to the trial data. Every value is generated at
# random below. Nothing is derived from trial data, and results obtained from
# this file have no clinical or scientific meaning.
#
# Usage, from the repository folder:
#   Rscript make_synthetic_data.R
#   Rscript trial_analysis.R data/synthetic_example.csv results_synthetic
#   Rscript exploratory_outcomes.R data/synthetic_example.csv results_exploratory_synthetic
# =============================================================================
set.seed(20261026)
n_doc <- 100                                        # physicians

# ---- Physicians: randomized 1:1 in blocks of two within experience stratum -----
doc <- data.frame(doctor_id = as.character(1000 + seq_len(n_doc)), experience = rbinom(n_doc, 1, 0.4))
doc$group <- NA_integer_
for (s in 0:1) {
  i <- which(doc$experience == s)
  doc$group[i] <- as.vector(replicate(ceiling(length(i) / 2), sample(0:1)))[seq_along(i)]
}
doc$doctor_edad <- ifelse(doc$experience == 1, sample(36:62, n_doc, TRUE), sample(25:38, n_doc, TRUE))
doc$doctor_sexo <- sample(c("F", "M"), n_doc, TRUE, prob = c(0.6, 0.4))
doc$n_cons <- sample(25:65, n_doc, TRUE)            # some fall below the per-protocol minimum of 40
doc$u <- rnorm(n_doc, 0, 0.35)                      # physician effect on accuracy (logit scale)
# Share of consultations with a stored AI suggestion: high in the AI-enabled group,
# zero in the AI-disabled group except for a few physicians with crossover
doc$p_ai <- ifelse(doc$group == 1, pmin(1, runif(n_doc, 0.80, 1.05)), 0)
doc$p_ai[sample(which(doc$group == 0), 8)] <- c(0.05, 0.05, 0.08, 0.10, 0.25, 0.40, 0.75, 0.90)

# ---- Consultations and patients --------------------------------------------------
d <- doc[rep(seq_len(n_doc), doc$n_cons), ]
rownames(d) <- NULL
n <- nrow(d)
d$consultation_id <- as.character(sample(100000:199999, n))
age <- ifelse(runif(n) < 0.2, sample(1:17, n, TRUE), sample(18:88, n, TRUE))
d$paciente_edad <- as.character(age)
d$paciente_edad[sample(n, 4)] <- "6m"               # infants recorded in months
d$paciente_sexo <- sample(c("Femenino", "Masculino"), n, TRUE, prob = c(0.62, 0.38))
d$primera_cita <- sample(c("p", "r"), n, TRUE, prob = c(0.97, 0.03))
mins <- rlnorm(n, log(12), 0.45)
secs <- round(mins * 60)
d$duracion_consulta <- sprintf("%d:%02d", secs %/% 60, secs %% 60)
d$duracion_consulta[runif(n) < 0.01] <- ""          # a few durations missing

# ---- Reference diagnosis (ICD-11) by organ system ---------------------------------
# (text without accents, so the file reads the same under any locale)
dx <- data.frame(
  system = c(rep("Respiratorio", 7), rep("Digestivo", 4), rep("Urinario", 2), rep("Infecciones Oftalmicas", 2),
             rep("No aplica", 2)),
  code = c("CA00", "CA01", "CA02", "CA03", "CA08.0", "1E32", "CA42",
           "1A40", "DA42", "DA22", "DD91.0",
           "GC08", "GB51",
           "9A60", "9A01.2",
           "8A81", "ME84.2"),
  text = c("Rinofaringitis aguda", "Sinusitis aguda", "Faringitis aguda", "Amigdalitis aguda", "Rinitis alergica",
           "Influenza, virus no identificado", "Bronquitis aguda",
           "Gastroenteritis infecciosa", "Gastritis", "Enfermedad por reflujo gastroesofagico",
           "Sindrome de intestino irritable",
           "Infeccion de vias urinarias", "Pielonefritis aguda",
           "Conjuntivitis", "Orzuelo",
           "Cefalea tensional", "Lumbalgia"),
  w = c(14, 8, 12, 6, 5, 5, 5,   12, 6, 4, 3,   8, 2,   5, 2,   1.5, 1.5))
ref <- sample(nrow(dx), n, TRUE, prob = dx$w)
d$int_system <- dx$system[ref]
d$codigo_cie11_final <- dx$code[ref]
d$dx_auditado_final <- dx$text[ref]

# Consultations without an evaluable outcome: insufficient information, or a
# reference diagnosis outside the eligible conditions
nonev <- runif(n) < 0.04
insuff <- nonev & runif(n) < 0.6
d$codigo_cie11_final[insuff] <- "No aplica"
d$dx_auditado_final[insuff] <- "Datos insuficientes para establecer el diagnostico"
inel <- which(nonev & !insuff)
other <- data.frame(code = c("BA00", "EA80", "5A11"),
                    text = c("Hipertension esencial", "Dermatitis atopica", "Diabetes mellitus tipo 2"))
k <- sample(nrow(other), length(inel), TRUE)
d$codigo_cie11_final[inel] <- other$code[k]
d$dx_auditado_final[inel] <- other$text[k]
d$int_system[inel] <- "No aplica"

# ---- Physician's diagnosis and primary outcome -----------------------------------
other_code <- function(code) vapply(code, function(cd) {   # a different code, usually from the same system
  s <- dx$system[match(cd, dx$code)]
  pool <- setdiff(if (!is.na(s) && runif(1) < 0.7) dx$code[dx$system == s] else dx$code, cd)
  pool[sample.int(length(pool), 1)]
}, "", USE.NAMES = FALSE)
sys_eff <- c(Respiratorio = 0, Digestivo = -0.3, Urinario = 0.2, "Infecciones Oftalmicas" = 0.3, "No aplica" = -0.2)
lp <- qlogis(0.70) + 0.20 * d$group + 0.30 * d$experience + d$u + sys_eff[d$int_system]
correct <- runif(n) < plogis(lp)
d$int_accuracy_final <- ifelse(nonev, "No aplica", ifelse(correct, "De Acuerdo", "No estoy de acuerdo"))
d$codigo_fhir <- ifelse(correct & !nonev, d$codigo_cie11_final, other_code(d$codigo_cie11_final))

# ---- AI assistant: suggestion stored, call status and internal scoring -------------
ai <- runif(n) < d$p_ai
ai_right <- runif(n) < 0.65 & !nonev
d$codigo_diagnostico_ia <- ifelse(ai, ifelse(ai_right, d$codigo_cie11_final, other_code(d$codigo_cie11_final)), "")
d$apiresponse_ia <- ifelse(ai, "1", ifelse(d$group == 1 & runif(n) < 0.5, "1", "0"))
d$int_accuracy_ia <- ifelse(!ai | nonev, "No aplica", ifelse(ai_right, "De Acuerdo", "No estoy de acuerdo"))
d$int_accuracy_ia[ai & !nonev & runif(n) < 0.03] <- "No aplica"   # a few suggestions not scored

# ---- Adjudication trail -------------------------------------------------------------
d$filtrado_decision <- sample(c("dx1", "dx2", "pasa_revision"), n, TRUE, prob = c(0.45, 0.35, 0.20))
pairs <- rbind(c("E01", "E02"), c("E03", "E04"), c("E05", "E06"))
p <- sample(nrow(pairs), n, TRUE)
d$ext1_user_id <- pairs[p, 1]
d$ext2_user_id <- pairs[p, 2]
s <- sample(3, n, TRUE)
d$int_user_id <- c("S01", "S02", "S03")[s]
d$int_nombre <- c("Scorer A", "Scorer B", "Scorer C")[s]

# ---- Prescribing and referral flags (for exploratory_outcomes.R) ---------------------
# Drawn after every other column, so the columns above are the same as without them
doc_abx <- rnorm(n_doc, 0, 0.8)                     # physician effect on prescribing (logit scale)
bacterial <- d$codigo_cie11_final %in% c("CA01", "CA03", "GC08", "GB51")
p_abx <- plogis(qlogis(ifelse(bacterial, 0.60, 0.15)) + doc_abx[match(d$doctor_id, doc$doctor_id)])
d$any_j01_antibiotic_prescribed <- ifelse(runif(n) < p_abx, "Yes", "No")
d$any_non_cancelled_referral <- ifelse(runif(n) < 0.045, "Yes", "No")

# ---- Two Excel artefacts that trial_analysis.R repairs or flags ---------------------
d$codigo_cie11_final[d$codigo_cie11_final == "1E32"][1:3] <- "1.00E+32"
d$doctor_id[d$doctor_id == doc$doctor_id[n_doc]] <- "0.00E+00"

# ---- Write ----------------------------------------------------------------------------
cols <- c("consultation_id", "doctor_id", "group", "experience", "doctor_edad", "doctor_sexo", "paciente_edad",
          "paciente_sexo", "primera_cita", "duracion_consulta", "int_system", "codigo_fhir", "apiresponse_ia",
          "codigo_diagnostico_ia", "ext1_user_id", "ext2_user_id", "filtrado_decision", "codigo_cie11_final",
          "dx_auditado_final", "int_user_id", "int_nombre", "int_accuracy_final", "int_accuracy_ia",
          "any_j01_antibiotic_prescribed", "any_non_cancelled_referral")
d <- d[order(as.numeric(d$consultation_id)), cols]
dir.create("data", showWarnings = FALSE)
write.csv(d, file.path("data", "synthetic_example.csv"), row.names = FALSE, na = "", fileEncoding = "UTF-8")
cat("Wrote data/synthetic_example.csv:", nrow(d), "simulated consultations,", length(unique(d$doctor_id)), "physicians\n")
