# =============================================================================
# DoctorSV AI-assistant pragmatic randomized trial: statistical analysis
#
# DoctorSV telemedicine physicians (El Salvador) were randomized, stratified by
# experience, to the AI diagnostic assistant enabled (standard of care) or
# disabled. The primary outcome is the accuracy of the treating physician's
# diagnosis against the expert reference diagnosis. Primary analysis set:
# intention to treat, i.e. every consultation with an evaluable outcome, analysed
# in the group its physician was randomized to.
#
# Protocol: "Ensayo Clínico Aleatorizado Pragmático sobre Telemedicina Asistida
#   por IA ..." v7, 3 Feb 2026 (Section X, Análisis de resultados).
# Input:    the intention-to-treat dataset, one row per consultation, with the
#   full adjudication trail (trial: 7,200 consultations, 152 randomized
#   physicians): "Intent to Treat dataset.xlsx", sheet "Intent to Treat analysis",
#   or its CSV export. Required columns and codes: data/README.md.
# Usage:    Rscript trial_analysis.R [input file] [output folder]
#   Run from the repository folder. Defaults: the dataset in data/ and results/.
#   Synthetic example: Rscript trial_analysis.R data/synthetic_example.csv results_synthetic
# Outputs:  CSV tables, figures (PNG and PDF), tables.docx (Figure 1, Tables 1-4
#   and Figure 2) and analysis_log.txt, all in the output folder.
# Requires: R >= 4.3 and the packages readxl, lme4, flextable and officer.
# =============================================================================
pkgs <- c("readxl", "lme4", "flextable", "officer")
missing_pkgs <- pkgs[!vapply(pkgs, requireNamespace, logical(1), quietly = TRUE)]
if (length(missing_pkgs)) stop("Install the missing R packages first: install.packages(c(",
                               paste0("\"", missing_pkgs, "\"", collapse = ", "), "))", call. = FALSE)
suppressPackageStartupMessages({
  library(readxl); library(lme4); library(flextable); library(officer); library(grid)   # grid ships with R
})

# ---- Settings ------------------------------------------------------------------
args <- commandArgs(trailingOnly = TRUE)
default_in <- file.path("data", c("Intent to Treat dataset.xlsx",
                                  "Intent to Treat dataset.xlsx - Intent to Treat analysis.csv"))
infile <- if (length(args) >= 1) args[1] else c(default_in[file.exists(default_in)], default_in[1])[1]
outdir <- if (length(args) >= 2) args[2] else "results"
xlsx_sheet <- "Intent to Treat analysis"
# Allocation key, only needed if the 'group' column is not coded 1 = AI enabled / 0 = AI disabled
# (for example, masked labels): group_map <- c(A = "AI enabled", B = "AI disabled")
group_map <- NULL
B_BOOT <- 2000                                     # cluster bootstrap resamples
profile_ci <- FALSE      # TRUE adds a profile-likelihood CI for the primary OR (log, mixed_models.csv); can take very long
set.seed(09022024)

if (!file.exists(infile)) stop("Input file not found: ", infile, "\nPut the trial dataset in data/ (see data/README.md) ",
                               "or give its path: Rscript trial_analysis.R <input file> [output folder]", call. = FALSE)
dir.create(outdir, showWarnings = FALSE, recursive = TRUE)
log_file <- file(file.path(outdir, "analysis_log.txt"), open = "wt")
say <- function(...) { txt <- paste0(...); cat(txt, "\n"); cat(txt, "\n", file = log_file) }
fmtp <- function(p) ifelse(p < 0.001, "<0.001", sprintf("%.3f", p))
logcap <- function(...) capture.output(..., file = log_file, append = TRUE)

# ---- 1. Data preparation -----------------------------------------------------
# ITT dataset; every column read as text
if (grepl("\\.xlsx?$", infile, ignore.case = TRUE)) {
  d <- as.data.frame(read_excel(infile, sheet = xlsx_sheet, col_types = "text"))
} else {
  d <- read.csv(infile, colClasses = "character", encoding = "UTF-8", check.names = FALSE, na.strings = "")
}
names(d) <- trimws(names(d))
blank <- function(x) is.na(x) | trimws(x) == ""

# Excel damage: an ICD-11 code read as a number, and one physician ID
d$codigo_cie11_final[d$codigo_cie11_final == "1.00E+32"] <- "1E32"   # influenza, virus not identified
# Input checks: stop with a clear message if a column is missing or coded differently
need <- c("consultation_id", "doctor_id", "group", "experience", "doctor_edad", "doctor_sexo", "paciente_edad",
          "paciente_sexo", "int_system", "primera_cita", "int_accuracy_final", "int_accuracy_ia", "codigo_diagnostico_ia",
          "apiresponse_ia", "filtrado_decision", "codigo_cie11_final", "dx_auditado_final", "codigo_fhir",
          "ext1_user_id", "ext2_user_id", "int_user_id", "int_nombre")
miss <- setdiff(need, names(d))
if (length(miss)) stop("Columns missing from ", infile, ": ", paste(miss, collapse = ", "))
show_vals <- function(x) { tb <- table(x, useNA = "ifany"); paste(sprintf("'%s' (n = %d)", names(tb), as.vector(tb)), collapse = ", ") }
check_vals <- function(col, allowed) {
  d[[col]] <<- trimws(d[[col]])
  if (!all(d[[col]] %in% allowed)) stop("Unexpected values in column '", col, "': ", show_vals(d[[col]][!d[[col]] %in% allowed]),
                                        ". Expected: ", paste(allowed, collapse = ", "))
}
check_vals("int_accuracy_final", c("De Acuerdo", "No estoy de acuerdo", "No aplica"))
check_vals("primera_cita", c("p", "r"))
check_vals("doctor_sexo", c("F", "M"))
check_vals("paciente_sexo", c("Femenino", "Masculino", "F", "M"))   # exports code it in words or as F/M
# DATASET CODING (protocol p.41; confirmed by the study team):
# group 1 = AI ENABLED (standard of care), 0 = AI DISABLED. Decoded robustly ("1", "1.0", " 1"
# or the words habilitada/deshabilitada, enabled/disabled), or through group_map; anything else stops.
if (!exists("group_map")) group_map <- NULL   # default if the group_map line near the top was not run
decode_group <- function(g) {
  g0 <- trimws(as.character(g)); gl <- tolower(g0); num <- suppressWarnings(as.numeric(g0))
  out <- if (is.null(group_map)) rep(NA_character_, length(g0)) else unname(group_map[g0])
  out[is.na(out) & !is.na(num) & num == 1] <- "AI enabled"
  out[is.na(out) & !is.na(num) & num == 0] <- "AI disabled"
  out[is.na(out) & grepl("deshabilit|disabl", gl)] <- "AI disabled"
  out[is.na(out) & grepl("habilit|enabl", gl)] <- "AI enabled"
  out
}
arm_chr <- decode_group(d$group)
if (anyNA(arm_chr) || length(unique(arm_chr)) != 2)
  stop("Could not decode the allocation column 'group' into the two arms. Values found: ", show_vals(d$group),
       ". Expected 1 = AI enabled and 0 = AI disabled; for other labels set group_map near the top of the script.")
d$arm <- factor(arm_chr, levels = c("AI disabled", "AI enabled"))
arms_per_doc <- tapply(as.character(d$arm), d$doctor_id, function(v) length(unique(v)))
if (any(arms_per_doc > 1)) stop("Physicians recorded in both arms: ", paste(names(arms_per_doc)[arms_per_doc > 1], collapse = ", "))
expn <- suppressWarnings(as.numeric(trimws(d$experience)))
if (anyNA(expn) || !all(expn %in% c(0, 1)))
  stop("Column 'experience' should be coded 1 = high, 0 = low. Values found: ", show_vals(d$experience))
d$stratum <- factor(ifelse(expn == 1, "High", "Low"), levels = c("Low", "High"))
d$doc_age <- as.numeric(d$doctor_edad)
d$doc_male <- as.integer(d$doctor_sexo == "M")
d$pat_age <- suppressWarnings(as.numeric(d$paciente_edad)); d$pat_age[d$paciente_edad == "6m"] <- 0.5
d$pat_agecat <- cut(d$pat_age, c(-Inf, 17.99, 40.99, 65.99, Inf), labels = c("<18", "18-40", "41-65", ">65"))
d$pat_male <- as.integer(d$paciente_sexo %in% c("Masculino", "M"))
d$system <- d$int_system
d$first_visit <- d$primera_cita == "p"
# Consultation duration, in minutes: first column whose name mentions duration
to_min <- function(x) { x <- trimws(as.character(x)); out <- suppressWarnings(as.numeric(x))
  hms <- grepl("^\\d+:\\d{1,2}(:\\d{1,2})?$", x)
  out[hms] <- sapply(strsplit(x[hms], ":"), function(p) { p <- as.numeric(p); if (length(p) == 3) p[1] * 60 + p[2] + p[3] / 60 else p[1] + p[2] / 60 })
  out }
dur_col <- grep("dura|tiempo|minut", names(d), ignore.case = TRUE, value = TRUE)[1]
if (!is.na(dur_col)) d$duration_min <- to_min(d[[dur_col]])
# Outcome: internal scoring of the treating physician's diagnosis against the reference
# ("De Acuerdo" = correct; "No aplica" = no evaluable outcome)
d$evaluable <- d$int_accuracy_final != "No aplica"
d$correct <- as.integer(d$int_accuracy_final == "De Acuerdo")
# Intervention received: an AI diagnostic suggestion was generated and stored
d$ai_received <- as.integer(!blank(d$codigo_diagnostico_ia))
# Assistant called (apiresponse_ia): 1 / 0, also read as 1.0 / 0.0, TRUE / FALSE or yes / no; blank = not
# called. A stored suggestion means the assistant was called, so if the column contradicts the stored
# suggestions or holds other codes it is not used, and the called / not-called counts show as "?".
api <- tolower(trimws(d$apiresponse_ia)); api_num <- suppressWarnings(as.numeric(api))
d$ai_called <- ifelse(is.na(api) | api %in% c("", "false", "no") | api_num %in% 0, 0L,
                      ifelse(api %in% c("true", "yes", "si", "sí") | api_num %in% 1, 1L, NA_integer_))
api_bad <- is.na(d$ai_called); api_conflict <- d$ai_received == 1 & d$ai_called %in% 0
if (any(api_bad) || any(api_conflict)) {
  api_vals <- show_vals(d$apiresponse_ia); if (nchar(api_vals) > 300) api_vals <- paste(substr(api_vals, 1, 300), "...")
  say("WARNING: column 'apiresponse_ia' not used: ", sum(api_conflict), " consultations with a stored AI suggestion are coded as not called",
      if (any(api_bad)) paste0(", and ", sum(api_bad), " values are not 1/0") else "", ". Values found: ", api_vals,
      ". The counts of consultations with the assistant called / not called are shown as '?'.")
  d$ai_called <- NA_integer_
}
# Reference-standard path
d$ref_path <- factor(ifelse(d$filtrado_decision == "pasa_revision", "Auditor (experts disagreed)", "Experts agreed"))
# Irritable bowel syndrome (IBS, post hoc sensitivity analysis): reference code DD91.x or IBS named in the reference text
ibs_re <- "(INTESTIN[OI]|COLON)\\s*(IRRITABLE|IRRATABLE|IRRTABLE|IRITABLE)"
d$ibs <- grepl("^DD91", toupper(gsub("\\s", "", d$codigo_cie11_final))) |
         grepl(ibs_re, toupper(gsub("\\s+", " ", d$dx_auditado_final)))
d <- d[order(d$doctor_id, as.numeric(d$consultation_id)), ]
bad_id <- grepl("E\\+", d$doctor_id)        # flagged after sorting so the index stays aligned

a <- subset(d, evaluable)                          # PRIMARY: ITT, evaluable outcome
a$system <- factor(a$system, levels = c("Respiratorio", "Digestivo", "Urinario", "Infecciones Oftalmicas", "No aplica"))

say("=== DATA ===")
say("Input file: ", infile)
say("Consultations: ", nrow(d), "; physicians: ", length(unique(d$doctor_id)),
    " (", paste(sprintf("%s %d", levels(d$arm), tapply(d$doctor_id, d$arm, function(v) length(unique(v)))), collapse = ", "), ")")
if (any(bad_id)) {
  say("Excel-damaged physician ID kept as a distinct physician: ", paste(unique(d$doctor_id[bad_id]), collapse = ", "),
      " (", sum(bad_id), " consultations, arm ", paste(unique(as.character(d$arm[bad_id])), collapse = "/"), ")")
} else say("Excel-damaged physician IDs (scientific notation): none")
say("Outcome: correct ", sum(d$int_accuracy_final == "De Acuerdo"), "; incorrect ", sum(d$int_accuracy_final == "No estoy de acuerdo"),
    "; not evaluable ('No aplica') ", sum(!d$evaluable))
say("Reference path: experts agreed (filter chose dx1/dx2) ", sum(d$filtrado_decision != "pasa_revision"),
    "; sent to auditor ", sum(d$filtrado_decision == "pasa_revision"))
say("Subsequent (non-first) visits: ", paste(sprintf("%s %d", levels(d$arm), tapply(!d$first_visit, d$arm, sum)), collapse = "; "))
say("IBS reference diagnoses: ", sum(d$ibs), " (", paste(sprintf("%s %d", levels(d$arm), tapply(d$ibs, d$arm, sum)), collapse = "; "), ")")

# ---- 2. Flow (Table 1 / Figure 1) --------------------------------------------
docs <- do.call(rbind, lapply(split(d, d$doctor_id), function(x) data.frame(
  doctor_id = x$doctor_id[1], arm = x$arm[1], stratum = x$stratum[1], doc_age = x$doc_age[1], doc_male = x$doc_male[1],
  n = nrow(x), n_eval = sum(x$evaluable), n_ai = sum(x$ai_received), n_called = sum(x$ai_called),
  n_eval_correct = sum(x$correct[x$evaluable]))))
docs$pct_ai <- 100 * docs$n_ai / docs$n
flow <- data.frame(
  arm = levels(d$arm),
  physicians = as.vector(table(docs$arm)),
  phys_low = as.vector(table(docs$arm[docs$stratum == "Low"])),
  phys_high = as.vector(table(docs$arm[docs$stratum == "High"])),
  consults = as.vector(table(d$arm)),
  not_evaluable = as.vector(tapply(!d$evaluable, d$arm, sum)),
  consults_analysed = as.vector(table(a$arm)),
  phys_analysed = as.vector(tapply(docs$n_eval > 0, docs$arm, sum)))
write.csv(flow, file.path(outdir, "table1_flow.csv"), row.names = FALSE)
say("\n=== FLOW ==="); print(flow); logcap(print(flow))
say("Not-evaluable rate by arm: chi2 p = ", fmtp(chisq.test(table(d$arm, d$evaluable), correct = FALSE)$p.value))
say("Subsequent-visit rate by arm: Fisher p = ", fmtp(fisher.test(table(d$arm, d$first_visit))$p.value))
say("IBS rate by arm: chi2 p = ", fmtp(chisq.test(table(d$arm, d$ibs), correct = FALSE)$p.value))

# ---- 3. Fidelity of the intervention (crossover) ------------------------------
say("\n=== FIDELITY: AI SUGGESTION RECEIVED, BY ARM ===")
fid <- data.frame(
  arm = levels(d$arm),
  consults = as.vector(table(d$arm)),
  ai_received = as.vector(tapply(d$ai_received, d$arm, sum)),
  ai_called_no_suggestion = as.vector(tapply(d$ai_called == 1 & d$ai_received == 0, d$arm, sum)),
  ai_not_called = as.vector(tapply(d$ai_called == 0, d$arm, sum)),
  phys_any_ai = as.vector(tapply(docs$n_ai > 0, docs$arm, sum)),
  phys_all_ai = as.vector(tapply(docs$n_ai == docs$n, docs$arm, sum)),
  phys_no_ai = as.vector(tapply(docs$n_ai == 0, docs$arm, sum)))
fid$pct_received <- 100 * fid$ai_received / fid$consults
print(fid); logcap(print(fid)); write.csv(fid, file.path(outdir, "fidelity_by_arm.csv"), row.names = FALSE)
ctrl <- docs[docs$arm == "AI disabled", ]
ctrl$pattern <- cut(ctrl$pct_ai, c(-Inf, 0, 10, 50, 100), labels = c("None", "Occasional (<=10%)", "Partial (10-50%)", "Systematic (>50%)"))
say("Control physicians by AI pattern: ", paste(sprintf("%s %d", levels(ctrl$pattern), table(ctrl$pattern)), collapse = "; "))
for (lv in levels(ctrl$pattern)[-1]) say("  ", lv, ": ", sum(ctrl$n_ai[ctrl$pattern == lv]), " consultations with AI")
syst_ids <- ctrl$doctor_id[ctrl$pattern == "Systematic (>50%)"]
any_ai_ctrl_ids <- ctrl$doctor_id[ctrl$n_ai > 0]
write.csv(ctrl[ctrl$n_ai > 0, c("doctor_id", "stratum", "n", "n_ai", "n_called", "pct_ai", "pattern")][order(-ctrl$pct_ai[ctrl$n_ai > 0]), ],
          file.path(outdir, "fidelity_control_physicians_with_AI.csv"), row.names = FALSE)
en <- docs[docs$arm == "AI enabled", ]
say("AI-enabled physicians: % consultations with AI suggestion median ", sprintf("%.1f", median(en$pct_ai)),
    " (range ", sprintf("%.1f-%.1f", min(en$pct_ai), max(en$pct_ai)), "); with >= 1 consultation without: ", sum(en$n_ai < en$n))
write.csv(en[en$n_ai < en$n, c("doctor_id", "stratum", "n", "n_ai", "n_called", "pct_ai")][order(en$pct_ai[en$n_ai < en$n]), ],
          file.path(outdir, "fidelity_enabled_physicians_without_AI.csv"), row.names = FALSE)
say("Systematic crossover by stratum: ", paste(sprintf("%s %d", levels(d$stratum), table(ctrl$stratum[ctrl$pattern == "Systematic (>50%)"])), collapse = "; "))

# ---- 4. Baseline tables (Tables 2 and 3) -------------------------------------
say("\n=== TABLE 2: PHYSICIANS ===")
t2 <- do.call(rbind, lapply(c("All", levels(d$arm)), function(g) {
  x <- if (g == "All") docs else docs[docs$arm == g, ]
  data.frame(group = g, n = nrow(x), row.names = NULL,
             age_mean = mean(x$doc_age), age_sd = sd(x$doc_age),
             age_med = median(x$doc_age), age_q1 = quantile(x$doc_age, .25), age_q3 = quantile(x$doc_age, .75),
             male_n = sum(x$doc_male), male_pct = 100 * mean(x$doc_male),
             high_n = sum(x$stratum == "High"), high_pct = 100 * mean(x$stratum == "High"),
             cons_med = median(x$n), cons_q1 = quantile(x$n, .25), cons_q3 = quantile(x$n, .75),
             cons_min = min(x$n), cons_max = max(x$n),
             eval_med = median(x$n_eval), eval_min = min(x$n_eval), eval_max = max(x$n_eval))
}))
t2_p <- c(age_MW = wilcox.test(doc_age ~ arm, docs, exact = FALSE)$p.value,
          male = chisq.test(table(docs$arm, docs$doc_male), correct = FALSE)$p.value,
          stratum = chisq.test(table(docs$arm, docs$stratum), correct = FALSE)$p.value,
          consults_MW = wilcox.test(n ~ arm, docs, exact = FALSE)$p.value)
write.csv(t2, file.path(outdir, "table2_physicians.csv"), row.names = FALSE)
print(t2); print(round(t2_p, 3)); logcap(print(t2), print(t2_p))

say("\n=== TABLE 3: CONSULTATIONS (ITT analysis set) ===")
t3 <- do.call(rbind, lapply(c("All", levels(a$arm)), function(g) {
  x <- if (g == "All") a else a[a$arm == g, ]
  data.frame(group = g, n = nrow(x), row.names = NULL,
             age_med = median(x$pat_age), age_q1 = quantile(x$pat_age, .25), age_q3 = quantile(x$pat_age, .75),
             male_pct = 100 * mean(x$pat_male),
             t(sapply(levels(a$pat_agecat), function(k) sum(x$pat_agecat == k))),
             t(sapply(levels(a$system), function(k) sum(x$system == k))),
             auditor = sum(x$filtrado_decision == "pasa_revision"), check.names = FALSE)
}))
t3_p <- c(age_MW = wilcox.test(pat_age ~ arm, a, exact = FALSE)$p.value,
          sex = chisq.test(table(a$arm, a$pat_male))$p.value,
          agecat = chisq.test(table(a$arm, a$pat_agecat))$p.value,
          system = chisq.test(table(a$arm, droplevels(a$system)))$p.value,
          auditor = chisq.test(table(a$arm, a$filtrado_decision == "pasa_revision"))$p.value,
          expert_pair = chisq.test(table(a$arm, paste(a$ext1_user_id, a$ext2_user_id)))$p.value,
          scorer = chisq.test(table(a$arm, a$int_user_id), simulate.p.value = TRUE, B = 5000)$p.value)
write.csv(t3, file.path(outdir, "table3_consultations.csv"), row.names = FALSE)
print(t3); print(round(t3_p, 4)); logcap(print(t3), print(t3_p))

# ---- 5. Primary outcome: bivariate (Table 4) ---------------------------------
wilson <- function(k, n) as.numeric(prop.test(k, n, correct = FALSE)$conf.int)
compare <- function(x, label) {
  k1 <- sum(x$correct[x$arm == "AI enabled"]); n1 <- sum(x$arm == "AI enabled")
  k0 <- sum(x$correct[x$arm == "AI disabled"]); n0 <- sum(x$arm == "AI disabled")
  p1 <- k1 / n1; p0 <- k0 / n0; w1 <- wilson(k1, n1); w0 <- wilson(k0, n0)
  rd <- p1 - p0
  rr <- p1 / p0; se <- sqrt(1/k1 - 1/n1 + 1/k0 - 1/n0)
  tab <- matrix(c(k1, n1 - k1, k0, n0 - k0), 2, byrow = TRUE)
  cs <- suppressWarnings(chisq.test(tab, correct = FALSE))
  fisher <- any(cs$expected < 5)
  pval <- if (fisher) fisher.test(tab)$p.value else cs$p.value
  data.frame(subset = label, n_on = n1, k_on = k1, p_on = p1, lo_on = w1[1], hi_on = w1[2],
             n_off = n0, k_off = k0, p_off = p0, lo_off = w0[1], hi_off = w0[2],
             rd = rd, rd_lo_newc = rd - sqrt((p1 - w1[1])^2 + (w0[2] - p0)^2),
             rd_hi_newc = rd + sqrt((w1[2] - p1)^2 + (p0 - w0[1])^2),
             rr = rr, rr_lo_naive = exp(log(rr) - 1.96 * se), rr_hi_naive = exp(log(rr) + 1.96 * se),
             chi2 = unname(cs$statistic), p = pval, test = ifelse(fisher, "Fisher", "Chi-square"))
}
# Cluster bootstrap (resampling physicians within arm x stratum) for RD / RR
boot_rd <- function(x, B = B_BOOT) {
  u <- unique(x[, c("doctor_id", "arm", "stratum")])
  ids <- split(u$doctor_id, interaction(u$arm, u$stratum, drop = TRUE))
  per <- tapply(x$correct, x$doctor_id, sum); nn <- tapply(x$correct, x$doctor_id, length)
  arm_of <- tapply(as.character(x$arm), x$doctor_id, `[`, 1)
  res <- replicate(B, {
    s <- unlist(lapply(ids, function(v) v[sample.int(length(v), length(v), replace = TRUE)]))
    on <- s[arm_of[s] == "AI enabled"]; off <- s[arm_of[s] == "AI disabled"]
    p1 <- sum(per[on]) / sum(nn[on]); p0 <- sum(per[off]) / sum(nn[off]); c(p1 - p0, p1 / p0)
  })
  c(rd_lo = unname(quantile(res[1, ], .025)), rd_hi = unname(quantile(res[1, ], .975)),
    rr_lo = unname(quantile(res[2, ], .025)), rr_hi = unname(quantile(res[2, ], .975)))
}
t4 <- rbind(compare(a, "Overall"), compare(a[a$stratum == "High", ], "High experience"),
            compare(a[a$stratum == "Low", ], "Low experience"))
t4 <- cbind(t4, rbind(boot_rd(a), boot_rd(a[a$stratum == "High", ]), boot_rd(a[a$stratum == "Low", ])))
write.csv(t4, file.path(outdir, "table4_primary.csv"), row.names = FALSE)
say("\n=== TABLE 4 (ITT) ==="); print(t4); logcap(print(t4))

# ---- 6. Primary outcome: multilevel logistic model ---------------------------
ctl <- glmerControl(optimizer = "bobyqa", optCtrl = list(maxfun = 2e5))
fitm <- function(f, dat, agq = 10) glmer(f, family = binomial, data = dat, nAGQ = agq, control = ctl)
orci <- function(m, term = "armAI enabled") { b <- fixef(m)[term]; se <- sqrt(vcov(m)[term, term])
  c(OR = unname(exp(b)), lo = unname(exp(b - 1.96 * se)), hi = unname(exp(b + 1.96 * se)), p = unname(2 * pnorm(-abs(b / se)))) }
icc <- function(m) { v <- as.numeric(VarCorr(m)$doctor_id); v / (v + pi^2 / 3) }

m_main <- fitm(correct ~ arm + stratum + (1 | doctor_id), a)
m_int  <- fitm(correct ~ arm * stratum + (1 | doctor_id), a)
g_main <- glm(correct ~ arm + stratum, family = binomial, data = a)
lrt_re <- as.numeric(2 * (logLik(m_main) - logLik(g_main)))
say("\n=== MIXED MODELS (nAGQ = 10) ===")
print(summary(m_main)); logcap(summary(m_main), summary(m_int))
# Optional profile-likelihood CI for the primary OR (setting profile_ci). Table 3 reports the Wald CI.
prof_method <- "profile likelihood"; prof <- c(NA_real_, NA_real_)
if (profile_ci)
  prof <- tryCatch(confint(m_main, parm = "armAI enabled", method = "profile"),
                   error = function(e) { prof_method <<- paste0("Wald (profile failed: ", conditionMessage(e), ")")
                     confint(m_main, parm = "armAI enabled", method = "Wald") })
b <- fixef(m_int); V <- vcov(m_int); tt <- c("armAI enabled", "armAI enabled:stratumHigh")
hi_b <- sum(b[tt]); hi_se <- sqrt(sum(V[tt, tt]))
lrt_int <- anova(m_main, m_int)
mm <- rbind(main_OR_AI = orci(m_main), main_OR_highexp = orci(m_main, "stratumHigh"),
            int_OR_AI_low = orci(m_int),
            int_OR_AI_high = c(exp(hi_b), exp(hi_b - 1.96 * hi_se), exp(hi_b + 1.96 * hi_se), 2 * pnorm(-abs(hi_b / hi_se))),
            int_ratio_ORs = orci(m_int, "armAI enabled:stratumHigh"))
mm <- cbind(mm, prof_lo = c(exp(prof[1]), rep(NA, 4)), prof_hi = c(exp(prof[2]), rep(NA, 4)))
write.csv(mm, file.path(outdir, "mixed_models.csv"))
print(round(mm, 4))
say("Primary OR(AI enabled vs disabled) = ", sprintf("%.3f (Wald 95%% CI %.3f-%.3f), p = %s", mm[1, 1], mm[1, 2], mm[1, 3], fmtp(mm[1, 4])))
if (profile_ci) say("95% CI for OR(AI) [", prof_method, "]: ", paste(sprintf("%.3f", exp(prof)), collapse = " to "))
say("ICC (latent scale) = ", round(icc(m_main), 4), "; physician RE variance = ", round(as.numeric(VarCorr(m_main)$doctor_id), 4))
say("LRT random intercept vs none: stat = ", round(lrt_re, 2), ", p (0.5*chi2_0 + 0.5*chi2_1) = ", fmtp(0.5 * pchisq(lrt_re, 1, lower.tail = FALSE)))
say("Interaction (arm x experience) LRT: chi2 = ", round(lrt_int$Chisq[2], 2), ", p = ", fmtp(lrt_int$`Pr(>Chisq)`[2]))
pr <- residuals(m_main, type = "pearson")
say("Pearson residuals |r|>3: ", sum(abs(pr) > 3), " of ", length(pr), "; max |r| = ", round(max(abs(pr)), 2))

# ---- 7. Pre-specified subgroups: organ system ---------------------------------
say("\n=== SUBGROUP: ORGAN SYSTEM (Table 5) ===")
asy <- droplevels(subset(a, system != "No aplica"))
say("Consultations with evaluable outcome but no organ system assigned (excluded from this analysis): ", sum(a$system == "No aplica"))
t5 <- do.call(rbind, lapply(levels(asy$system), function(s) compare(asy[asy$system == s, ], s)))
lr <- log(t5$rr); se_lr <- (log(t5$rr_hi_naive) - log(t5$rr_lo_naive)) / (2 * 1.96); w <- 1 / se_lr^2
Q <- sum(w * (lr - sum(w * lr) / sum(w))^2); I2 <- max(0, (Q - (length(lr) - 1)) / Q)
m_sys0 <- fitm(correct ~ arm + stratum + system + (1 | doctor_id), asy)
m_sys1 <- fitm(correct ~ arm * system + stratum + (1 | doctor_id), asy)
lrt_sys <- anova(m_sys0, m_sys1)
t5 <- cbind(t5, t(sapply(levels(asy$system), function(s) boot_rd(asy[asy$system == s, ]))))
write.csv(t5, file.path(outdir, "table5_system.csv"), row.names = FALSE)
print(t5); logcap(print(t5))
say("Cochran Q = ", round(Q, 2), " (df ", length(lr) - 1, "), p = ", fmtp(pchisq(Q, length(lr) - 1, lower.tail = FALSE)),
    "; I2 = ", round(100 * I2, 1), "%; arm x system LRT chi2 = ", round(lrt_sys$Chisq[2], 2),
    " (df ", lrt_sys$Df[2], "), p = ", fmtp(lrt_sys$`Pr(>Chisq)`[2]))

# ---- 8. Secondary: diagnostic concordance (Cohen's kappa, Table 6) -----------
dx_cat <- function(code) {
  c <- toupper(gsub("\\s", "", sub("&.*$", "", code)))
  ifelse(c %in% c("", "NOAPLICA") | is.na(c), "Other/not classifiable",
  ifelse(grepl("^CA01", c), "Sinusitis",
  ifelse(grepl("^CA08", c), "Rhinitis",
  ifelse(grepl("^(CA0|1B51|A02|1E3)", c), "Upper respiratory infection",
  ifelse(grepl("^CA(2|4)", c), "Bronchitis/bronchiolitis",
  ifelse(grepl("^(1A|1F6)", c), "Gastroenteritis/intestinal infection",
  ifelse(grepl("^DD91", c), "Irritable bowel",
  ifelse(grepl("^DA", c), "Acid-peptic disease",
  ifelse(grepl("^(GC|GB)", c), "Urinary tract infection",
  ifelse(grepl("^9A60", c), "Conjunctivitis",
  ifelse(grepl("^9A0", c), "Eyelid disorder", "Other/not classifiable")))))))))))
}
d$doc_cat <- dx_cat(d$codigo_fhir); d$ref_cat <- dx_cat(d$codigo_cie11_final)
d$cat_match <- as.integer(d$doc_cat == d$ref_cat)
a$doc_cat <- dx_cat(a$codigo_fhir); a$ref_cat <- dx_cat(a$codigo_cie11_final); a$cat_match <- as.integer(a$doc_cat == a$ref_cat)
kappa_fn <- function(r, c) {
  lv <- sort(unique(c(r, c))); tb <- table(factor(r, lv), factor(c, lv)); n <- sum(tb)
  po <- sum(diag(tb)) / n; pe <- sum(rowSums(tb) * colSums(tb)) / n^2
  c(kappa = (po - pe) / (1 - pe), po = po, pe = pe)
}
kappa_boot <- function(x, B = B_BOOT) {
  k <- kappa_fn(x$doc_cat, x$ref_cat)
  by_doc <- split(seq_len(nrow(x)), x$doctor_id)
  kb <- replicate(B, { idx <- unlist(by_doc[sample(names(by_doc), replace = TRUE)])
    kappa_fn(x$doc_cat[idx], x$ref_cat[idx])[1] })
  c(k, se = sd(kb), lo = unname(quantile(kb, .025)), hi = unname(quantile(kb, .975)), n = nrow(x))
}
zdiff <- function(k1, k2) { s <- sqrt(k1["se"]^2 + k2["se"]^2); dk <- unname(k1["kappa"] - k2["kappa"])
  c(diff = dk, lo = unname(dk - 1.96 * s), hi = unname(dk + 1.96 * s), z = unname(dk / s), p = unname(2 * pnorm(-abs(dk / s)))) }
kk <- list(on = a[a$arm == "AI enabled", ], off = a[a$arm == "AI disabled", ],
           hi_on = a[a$arm == "AI enabled" & a$stratum == "High", ], hi_off = a[a$arm == "AI disabled" & a$stratum == "High", ],
           lo_on = a[a$arm == "AI enabled" & a$stratum == "Low", ], lo_off = a[a$arm == "AI disabled" & a$stratum == "Low", ])
kres <- lapply(kk, kappa_boot)
t6 <- do.call(rbind, kres)
t6d <- rbind(overall = zdiff(kres$on, kres$off), high = zdiff(kres$hi_on, kres$hi_off), low = zdiff(kres$lo_on, kres$lo_off))
write.csv(t6, file.path(outdir, "table6_kappa.csv")); write.csv(t6d, file.path(outdir, "table6_kappa_diff.csv"))
say("\n=== TABLE 6 (kappa, physician vs reference, ", length(unique(c(a$doc_cat, a$ref_cat))), " categories) ===")
print(round(t6, 4)); print(round(t6d, 4)); logcap(print(t6), print(t6d))

# ---- 9. Sensitivity analyses (the set described in the Methods) --------------
say("\n=== SENSITIVITY ===")
fit_or <- function(dat, f = correct ~ arm + stratum + (1 | doctor_id), agq = 10) orci(fitm(f, dat, agq))
acc_by_arm <- function(x) c(k_on = sum(x$correct[x$arm == "AI enabled"]), n_on = sum(x$arm == "AI enabled"),
                            k_off = sum(x$correct[x$arm == "AI disabled"]), n_off = sum(x$arm == "AI disabled"),
                            phys = length(unique(x$doctor_id)))
full_pess <- d; full_pess$correct[!full_pess$evaluable] <- 0L
full_opt  <- d; full_opt$correct[!full_opt$evaluable] <- 1L
# Per protocol (protocol Section X): physicians who kept to their allocation (no AI suggestion
# stored for any consultation of an AI-disabled physician) AND >= 40 consultations with an
# evaluable outcome. Every physician had >= 40 enrolled consultations, so counting all of
# them would exclude no one; the count is of consultations in the primary analysis set.
n_eval_doc <- table(factor(a$doctor_id, levels = unique(d$doctor_id)))
pp_ids <- setdiff(names(n_eval_doc)[n_eval_doc >= 40], any_ai_ctrl_ids)
say("Per-protocol set: ", length(pp_ids), " physicians (",
    paste(sprintf("%s %d", levels(d$arm), table(docs$arm[docs$doctor_id %in% pp_ids])), collapse = ", "),
    "); excluded: ", length(any_ai_ctrl_ids), " AI-disabled physicians with any AI suggestion; ",
    sum(n_eval_doc < 40), " physicians with < 40 consultations with an evaluable outcome (",
    length(intersect(names(n_eval_doc)[n_eval_doc < 40], any_ai_ctrl_ids)), " of them also excluded for AI use)")
# Unusually long consultations (protocol Sensitivity 3): duration > mean + 2 SD
if (!is.na(dur_col)) {
  dur_cut <- mean(d$duration_min, na.rm = TRUE) + 2 * sd(d$duration_min, na.rm = TRUE)
  d$long <- !is.na(d$duration_min) & d$duration_min > dur_cut
  a$long <- d$long[match(a$consultation_id, d$consultation_id)]
  say("Duration (minutes, column '", dur_col, "'): mean ", sprintf("%.1f", mean(d$duration_min, na.rm = TRUE)),
      ", SD ", sprintf("%.1f", sd(d$duration_min, na.rm = TRUE)), ", median ", sprintf("%.1f", median(d$duration_min, na.rm = TRUE)),
      "; missing ", sum(is.na(d$duration_min)), "; cut-off ", sprintf("%.1f", dur_cut), " min; long consultations: ",
      paste(sprintf("%s %d", levels(d$arm), tapply(d$long, d$arm, sum)), collapse = "; "),
      " (chi2 p = ", fmtp(chisq.test(table(d$arm, d$long), correct = FALSE)$p.value), ")")
  say("Duration by arm, median (IQR): ", paste(tapply(d$duration_min, d$arm, function(v) sprintf("%.1f (%.1f-%.1f)",
      median(v, na.rm = TRUE), quantile(v, .25, na.rm = TRUE), quantile(v, .75, na.rm = TRUE))), collapse = " vs "),
      "; Mann-Whitney p = ", fmtp(wilcox.test(duration_min ~ arm, d, exact = FALSE)$p.value))
}
sets <- list(
  "Primary: ITT, evaluable outcome"                       = list(a),
  "Per protocol (adherent physicians, >=40 evaluable)"    = list(subset(a, doctor_id %in% pp_ids)),
  "Worst case: not-evaluable counted incorrect"           = list(full_pess),
  "Best case: not-evaluable counted correct"              = list(full_opt),
  # physician age standardized: the group effect is the same, but with age in years the model is
  # badly scaled and can take hours to converge
  "Adjusted: physician age/sex, system, patient age/sex"  = list(a, correct ~ arm + stratum + scale(doc_age) + doc_male + system + pat_agecat + pat_male + (1 | doctor_id)))
if (!is.na(dur_col)) sets[["Unusually long consultations excluded (> mean + 2 SD)"]] <- list(subset(a, !long))
sets <- c(sets, list(
  "IBS reference diagnoses excluded (post hoc)"           = list(subset(a, !ibs)),
  "First visits only (post hoc)"                          = list(subset(a, first_visit)),
  "Crossed RE: physician + adjudicator pair (post hoc)"   = list(transform(a, pair = paste(ext1_user_id, ext2_user_id)), correct ~ arm + stratum + (1 | doctor_id) + (1 | pair), 1)))
sens <- do.call(rbind, lapply(names(sets), function(nm) { s <- sets[[nm]]
  cat("  fitting:", nm, "\n")                            # progress, console only
  est <- if (length(s) == 1) fit_or(s[[1]]) else if (length(s) == 2) fit_or(s[[1]], s[[2]]) else fit_or(s[[1]], s[[2]], s[[3]])
  c(est, acc_by_arm(s[[1]])) }))
rownames(sens) <- names(sets)
sens <- as.data.frame(sens)
sens$acc_on <- sens$k_on / sens$n_on; sens$acc_off <- sens$k_off / sens$n_off; sens$rd <- sens$acc_on - sens$acc_off
write.csv(sens, file.path(outdir, "sensitivity.csv"))
print(round(sens, 4)); logcap(print(sens))

# Post hoc adherence analyses reported in the Results text (not in Table 4): adherence alone,
# with no minimum number of consultations, and excluding only the AI-disabled physicians with
# systematic use (AI suggestion stored in > 50% of their consultations; section 3)
adh_sets <- list(
  "Adherence only: AI-disabled physicians with any AI suggestion excluded (post hoc)" = subset(a, !doctor_id %in% any_ai_ctrl_ids),
  "AI-disabled physicians with systematic AI use excluded (post hoc)"                 = subset(a, !doctor_id %in% syst_ids))
sens_adh <- as.data.frame(do.call(rbind, lapply(adh_sets, function(x) c(fit_or(x), acc_by_arm(x)))))
sens_adh$acc_on <- sens_adh$k_on / sens_adh$n_on; sens_adh$acc_off <- sens_adh$k_off / sens_adh$n_off
write.csv(sens_adh, file.path(outdir, "sensitivity_adherence.csv"))
for (nm in rownames(sens_adh)) say(nm, ": ", sens_adh[nm, "phys"], " physicians; OR ",
  sprintf("%.2f (%.2f-%.2f), p = %s", sens_adh[nm, "OR"], sens_adh[nm, "lo"], sens_adh[nm, "hi"], fmtp(sens_adh[nm, "p"])))

# Complier average causal effect (CACE): Wald IV estimator at the consultation level,
# instrument = randomized arm, treatment = AI suggestion received; 95% CI by cluster bootstrap.
cace_fn <- function(x) {
  on <- x$arm == "AI enabled"
  itt <- mean(x$correct[on]) - mean(x$correct[!on])
  upt <- mean(x$ai_received[on]) - mean(x$ai_received[!on])
  c(itt = itt, uptake_diff = upt, cace = itt / upt)
}
cace <- cace_fn(a)
u <- unique(a[, c("doctor_id", "arm", "stratum")]); ids <- split(u$doctor_id, interaction(u$arm, u$stratum, drop = TRUE))
rows <- split(seq_len(nrow(a)), a$doctor_id)
cb <- replicate(B_BOOT, { s <- unlist(lapply(ids, function(v) v[sample.int(length(v), length(v), replace = TRUE)]))
  cace_fn(a[unlist(rows[s]), ]) })
cace_ci <- apply(cb, 1, quantile, c(.025, .975))
say("ITT (evaluable): AI received in ", sprintf("%.1f%%", 100 * mean(a$ai_received[a$arm == "AI enabled"])), " of AI-enabled and ",
    sprintf("%.1f%%", 100 * mean(a$ai_received[a$arm == "AI disabled"])), " of AI-disabled consultations")
say("CACE (effect of receiving an AI suggestion among compliers): ", sprintf("%.2f percentage points (95%% CI %.2f to %.2f)",
    100 * cace["cace"], 100 * cace_ci[1, "cace"], 100 * cace_ci[2, "cace"]),
    "; ITT RD ", sprintf("%.2f", 100 * cace["itt"]), " pp / uptake difference ", sprintf("%.3f", cace["uptake_diff"]))
write.csv(rbind(estimate = cace, cace_ci), file.path(outdir, "cace.csv"))

# ---- 10. Adjudication process (descriptive) ------------------------------------
say("\n=== ADJUDICATION ===")
say("Internal scorers (consultations): ", paste(sprintf("%s %d", names(table(d$int_nombre)), table(d$int_nombre)), collapse = "; "))
say("Accuracy by reference path (ITT set): ", paste(sprintf("%s %.1f%% (n=%d)", levels(a$ref_path),
    100 * tapply(a$correct, a$ref_path, mean), as.vector(table(a$ref_path))), collapse = "; "))
say("Not-evaluable by reference path: ", paste(sprintf("%s %d", levels(d$ref_path), tapply(!d$evaluable, d$ref_path, sum)), collapse = "; "))

# ---- 11. Forest plot (protocol Figure 3): RR with cluster-bootstrap 95% CI --------
sys_en <- c(Respiratorio = "Respiratory", Digestivo = "Digestive", Urinario = "Urinary", "Infecciones Oftalmicas" = "Ophthalmic infections")
fp <- data.frame(label = c("Overall", "High experience", "Low experience", unname(sys_en[t5$subset])),
                 k_on = c(t4$k_on, t5$k_on), n_on = c(t4$n_on, t5$n_on), k_off = c(t4$k_off, t5$k_off), n_off = c(t4$n_off, t5$n_off),
                 rr = c(t4$rr, t5$rr), lo = c(t4$rr_lo, t5$rr_lo), hi = c(t4$rr_hi, t5$rr_hi))
write.csv(fp, file.path(outdir, "figure_forest_data.csv"), row.names = FALSE)
draw_forest <- function() {
  op <- par(mar = c(3.2, 0.5, 0.8, 0.5)); on.exit(par(op))
  n <- 10; yy <- n - c(1, 3, 4, 6, 7, 8, 9)
  xl <- c(0.85, 1.15); px <- c(60, 86)
  lx <- function(v) px[1] + (log(pmin(pmax(v, xl[1]), xl[2])) - log(xl[1])) / diff(log(xl)) * diff(px)
  plot(NA, xlim = c(0, 100), ylim = c(0, n), axes = FALSE, xlab = "", ylab = "", xaxs = "i")
  segments(lx(1), 0.4, lx(1), n - 0.5, lty = 2, col = "grey50")
  segments(lx(fp$lo), yy, lx(fp$hi), yy, lwd = 1.6)
  points(lx(fp$rr), yy, pch = 15, cex = ifelse(seq_len(nrow(fp)) == 1, 1.5, 1.1))
  text(0.5, yy, fp$label, adj = 0, cex = 0.8, font = ifelse(seq_len(nrow(fp)) == 1, 2, 1))
  text(0.5, n - c(2, 5), c("Experience stratum", "Organ system"), adj = 0, cex = 0.8, font = 3)
  text(32, yy, sprintf("%d/%d (%.1f%%)", fp$k_on, fp$n_on, 100 * fp$k_on / fp$n_on), cex = 0.75)
  text(48, yy, sprintf("%d/%d (%.1f%%)", fp$k_off, fp$n_off, 100 * fp$k_off / fp$n_off), cex = 0.75)
  text(93.5, yy, sprintf("%.2f (%.2f-%.2f)", fp$rr, fp$lo, fp$hi), cex = 0.75)
  text(c(32, 48, 93.5), n, c("AI enabled", "AI disabled", "RR (95% CI)"), cex = 0.78, font = 2)
  ticks <- c(0.85, 0.90, 0.95, 1.00, 1.05, 1.10, 1.15)
  axis(1, at = lx(ticks), labels = sprintf("%.2f", ticks), cex.axis = 0.72, pos = 0.2, mgp = c(3, 0.45, 0))
  text(lx(0.93), -1.25, "Favors AI disabled", cex = 0.72, xpd = NA)
  text(lx(1.07), -1.25, "Favors AI enabled", cex = 0.72, xpd = NA)
}
png(file.path(outdir, "figure2_forest.png"), width = 2700, height = 1300, res = 300); draw_forest(); dev.off()
pdf(file.path(outdir, "figure2_forest.pdf"), width = 9, height = 4.3); draw_forest(); dev.off()

# ---- 12. Descriptive: accuracy of the AI assistant alone (AI-enabled arm only) ----
# Scored by the internal team against the same reference (int_accuracy_ia). Suggestions stored
# for AI-disabled consultations are NOT analysed here (CNEIS amendment, section 6).
say("\n=== AI-ONLY (descriptive, AI-enabled arm) ===")
e <- subset(d, arm == "AI enabled")
e_s <- subset(e, ai_received == 1)
e_sc <- subset(e_s, int_accuracy_ia != "No aplica")
k_ai <- sum(e_sc$int_accuracy_ia == "De Acuerdo"); n_ai <- nrow(e_sc); ci_ai <- wilson(k_ai, n_ai)
k_wc <- k_ai; n_wc <- nrow(e); ci_wc <- wilson(k_wc, n_wc)
say("AI-enabled consultations: ", nrow(e), "; with an AI suggestion: ", nrow(e_s), "; suggestion scored: ", n_ai)
say("AI-only accuracy: ", k_ai, "/", n_ai, " = ", sprintf("%.1f%% (Wilson 95%% CI %.1f-%.1f%%)", 100 * k_ai / n_ai, 100 * ci_ai[1], 100 * ci_ai[2]))
say("Worst case (no or unscored suggestion = incorrect): ", k_wc, "/", n_wc, " = ",
    sprintf("%.1f%% (%.1f-%.1f%%)", 100 * k_wc / n_wc, 100 * ci_wc[1], 100 * ci_wc[2]))
same <- toupper(gsub("\\s", "", e_s$codigo_diagnostico_ia)) == toupper(gsub("\\s", "", e_s$codigo_fhir))
say("Physician's final ICD-11 code identical to the AI's top suggestion: ", sum(same), "/", nrow(e_s), " = ", sprintf("%.1f%%", 100 * mean(same)))
pboth <- subset(e_sc, evaluable)
say("Same consultations (AI-enabled, both scored): physician accuracy ", sprintf("%.1f%%", 100 * mean(pboth$correct)),
    " vs AI-only ", sprintf("%.1f%%", 100 * mean(pboth$int_accuracy_ia == "De Acuerdo")), " (n = ", nrow(pboth), ")")

# ---- 13. CONSORT flow diagram (Figure 1) --------------------------------------------
# Everything from randomization onward is counted from the data. Counts before randomization,
# the consultation screening counts and withdrawals are not in the trial dataset; they are
# entered below from the trial records (data cut 13 Oct 2026; "not recorded" entered as 0).
# A missing count (NA) is shown as "n = ?" in a box shaded yellow.
consort_in <- list(
  phys_assessed   = 180,                                        # physicians in the study allocation table
  phys_ineligible = 0,                                          # excluded: not meeting inclusion criteria
  phys_declined   = 0,                                          # excluded: declined to participate
  phys_other      = 28,                                         # excluded: other reasons (phys_other_why)
  phys_other_why  = "no consultations in the study period",
  withdrawn       = c("AI enabled" = 0,   "AI disabled" = 0),   # randomized physicians withdrawn or lost
  # Included consultations that the automated filters flag as meeting at least one protocol
  # exclusion criterion (one consultation can meet several), by criterion; then how many of
  # them were excluded at the eligibility check
  flagged         = c("AI enabled" = 249, "AI disabled" = 157),
  flag_emergency  = c("AI enabled" = 177, "AI disabled" = 152), #   emergency or referral
  flag_technical  = c("AI enabled" = 0,   "AI disabled" = 0),   #   technical failure
  flag_admin      = c("AI enabled" = 5,   "AI disabled" = 2),   #   administrative
  flag_followup   = c("AI enabled" = 69,  "AI disabled" = 3),   #   not a first visit
  excluded        = c("AI enabled" = 0,   "AI disabled" = 0),   # flagged consultations excluded at the eligibility check
  not_extracted   = c("AI enabled" = NA,  "AI disabled" = NA),  # eligible but not extracted (only shown if entered)
  notes = c(                                                    # printed under the diagram (NULL for none)
    "Assessed for eligibility: the 180 physicians in the study allocation table; the 28 excluded had no consultations in the study period.",
    "Flagged: consultations of the sample meeting at least one protocol exclusion criterion (one consultation can meet more than one).",
    "None of them was excluded at the eligibility check: all remained in the included sample. Data cut 2026-10-13."))
cnt <- function(x) ifelse(is.na(x), "?", format(x, big.mark = ",", trim = TRUE))
sum_or_na <- function(...) { v <- c(...); if (anyNA(v)) NA else sum(v) }
H_ <- function(x) list(type = "h", text = x)    # bold line
T_ <- function(x) list(type = "t", text = x)    # plain line
B_ <- function(x) list(type = "b", text = x)    # bullet line
arm_cols <- c("AI enabled", "AI disabled")       # left and right columns of the diagram

# Reasons a consultation had no evaluable outcome, read from the reference-diagnosis text
insuff_re <- "DATOS|DAOS|INFORMACI|INSUF|INCOMPLET|INESPEC|INCOHEREN|NO COHERENTE|INCONEX"
nonev_lv <- c("Insufficient information for a reference diagnosis", "Reference diagnosis not an eligible condition")
d$nonev_reason <- factor(ifelse(d$evaluable, NA, ifelse(grepl(insuff_re, toupper(d$dx_auditado_final)), nonev_lv[1], nonev_lv[2])), levels = nonev_lv)
say("\n=== CONSORT ===")
nonev_tab <- table(d$nonev_reason, d$arm); print(nonev_tab); logcap(print(nonev_tab))

excl_phys <- sum_or_na(consort_in$phys_ineligible, consort_in$phys_declined, consort_in$phys_other)
if (!is.na(consort_in$phys_assessed) && !is.na(excl_phys) && consort_in$phys_assessed - excl_phys != nrow(docs))
  say("WARNING (CONSORT): physicians assessed minus excluded (", consort_in$phys_assessed - excl_phys,
      ") does not equal physicians randomized in the dataset (", nrow(docs), ")")
st <- table(docs$arm, docs$stratum)
box_assessed <- list(H_(sprintf("Physicians assessed for eligibility (n = %s)", cnt(consort_in$phys_assessed))))
box_excluded <- list(H_(sprintf("Excluded (n = %s)", cnt(excl_phys))),
                     B_(sprintf("Not meeting inclusion criteria (n = %s)", cnt(consort_in$phys_ineligible))),
                     B_(sprintf("Declined to participate (n = %s)", cnt(consort_in$phys_declined))),
                     B_(sprintf("Other reasons%s (n = %s)", if (is.null(consort_in$phys_other_why)) "" else
                                paste0(": ", consort_in$phys_other_why), cnt(consort_in$phys_other))))
box_random <- list(H_(sprintf("Randomized (n = %s physicians)", cnt(nrow(docs)))),
                   T_(sprintf("Stratified by experience: low n = %s, high n = %s",
                              cnt(sum(docs$stratum == "Low")), cnt(sum(docs$stratum == "High")))))
arm_title <- c("AI enabled" = "Allocated to AI assistant enabled (standard of care)",
               "AI disabled" = "Allocated to AI assistant disabled")
box_alloc <- lapply(arm_cols, function(g) list(H_(arm_title[[g]]),
  T_(sprintf("%s physicians (%s low, %s high experience)", cnt(sum(docs$arm == g)), cnt(st[g, "Low"]), cnt(st[g, "High"])))))
box_cons <- lapply(arm_cols, function(g) {
  incl <- sum(d$arm == g); nd <- docs$n[docs$arm == g]
  fl <- consort_in$flagged[[g]]; ex <- consort_in$excluded[[g]]; extra <- consort_in$not_extracted[[g]]
  rs <- c(consort_in$flag_emergency[[g]], consort_in$flag_technical[[g]], consort_in$flag_admin[[g]], consort_in$flag_followup[[g]])
  # Checks: every flagged consultation meets at least one criterion (one can meet several); flagged
  # consultations that were not excluded are among those included; and, with none excluded, the
  # 'not a first visit' count equals the subsequent visits in the dataset (Table 1)
  if (!is.na(fl) && !anyNA(rs)) {
    if (max(rs) > fl || sum(rs) < fl)
      say("WARNING (CONSORT, ", g, "): flagged consultations (", fl, ") do not fit the counts by criterion (", paste(rs, collapse = ", "), ")")
    else if (sum(rs) > fl)
      say("CONSORT (", g, "): the criteria add up to ", sum(rs), " for ", fl, " flagged consultations; some meet more than one criterion")
  }
  if (!is.na(fl) && !is.na(ex) && fl - ex > incl)
    say("WARNING (CONSORT, ", g, "): flagged and not excluded (", fl - ex, ") exceeds the consultations included (", incl, ")")
  n_subseq <- sum(!d$first_visit[d$arm == g])
  if (!is.na(ex) && ex == 0 && !is.na(rs[4]) && rs[4] != n_subseq)
    say("WARNING (CONSORT, ", g, "): 'Not a first visit' entered as ", rs[4], ", but the dataset has ", n_subseq, " subsequent visits")
  c(list(H_(sprintf("Consultations flagged by automated filters (n = %s)", cnt(fl))),
         B_(sprintf("Emergency or referral (n = %s)", cnt(rs[1]))),
         B_(sprintf("Technical failure (n = %s)", cnt(rs[2]))),
         B_(sprintf("Administrative (n = %s)", cnt(rs[3]))),
         B_(sprintf("Not a first visit (n = %s)", cnt(rs[4]))),
         T_(sprintf("Excluded at eligibility check (n = %s)", cnt(ex)))),
    if (!is.na(extra)) list(T_(sprintf("Eligible but not extracted after the target was reached (n = %s)", cnt(extra)))),
    list(H_(sprintf("Eligible consultations included (n = %s)", cnt(incl))),
         T_(sprintf("Per physician: median %s, range %d–%d", format(median(nd)), min(nd), max(nd)))))
})
f_on <- fid[fid$arm == "AI enabled", ]; f_off <- fid[fid$arm == "AI disabled", ]
n_on <- sum(docs$arm == "AI enabled")
box_recv <- list(
  list(H_("Received allocated intervention"),
       T_(sprintf("%s physicians; AI suggestion stored in %s of %s consultations (%.1f%%)",
                  if (f_on$phys_any_ai == n_on) paste("All", cnt(n_on)) else paste(cnt(f_on$phys_any_ai), "of", cnt(n_on)),
                  cnt(f_on$ai_received), cnt(f_on$consults), 100 * f_on$ai_received / f_on$consults)),
       T_(sprintf("No suggestion stored (n = %s)", cnt(f_on$consults - f_on$ai_received))),
       B_(sprintf("Assistant called, no suggestion returned (n = %s)", cnt(f_on$ai_called_no_suggestion))),
       B_(sprintf("Assistant not called (n = %s)", cnt(f_on$ai_not_called)))),
  list(H_("Received allocated intervention"),
       T_(sprintf("%s physicians with no AI suggestion in any consultation", cnt(f_off$phys_no_ai))),
       H_("Did not fully receive allocated intervention"),
       T_(sprintf("%s physicians with ≥1 stored AI suggestion (%s of %s consultations, %.1f%%)",
                  cnt(f_off$phys_any_ai), cnt(f_off$ai_received), cnt(f_off$consults), 100 * f_off$ai_received / f_off$consults))))
box_fu <- lapply(arm_cols, function(g) list(H_(sprintf("Physicians withdrawn or lost to follow-up (n = %s)", cnt(consort_in$withdrawn[[g]])))))
box_an <- lapply(arm_cols, function(g) {
  ne <- docs$n_eval[docs$arm == g]; ex <- table(d$nonev_reason[d$arm == g])
  c(list(H_("Analysed (intention to treat)"),
         T_(sprintf("%s physicians; %s consultations (per physician: median %s, range %d–%d)",
                    cnt(sum(ne > 0)), cnt(sum(a$arm == g)), format(median(ne)), min(ne), max(ne))),
         T_(sprintf("Excluded from analysis: %s consultations without an evaluable outcome", cnt(sum(!d$evaluable[d$arm == g]))))),
    lapply(names(ex), function(r) B_(sprintf("%s (n = %s)", r, cnt(ex[[r]])))))
})

# Drawing (grid graphics, sizes in inches measured from the top of the page)
consort_draw <- function(W = 7.4, fs = 8.5, notes = consort_in$notes) {
  grid.newpage()
  Hpg <- convertHeight(unit(1, "npc"), "in", valueOnly = TRUE)
  lh <- fs / 72 * 1.32; pad <- 0.06; bul <- 0.13; vgap <- 0.24
  strip_l <- 0.05; strip_w <- 0.27; L <- 0.42; R <- W - 0.05
  colw <- (R - L - 0.3) / 2; xcol <- c(L + colw / 2, R - colw / 2); xc <- (L + R) / 2
  tw <- function(s, face) convertWidth(grobWidth(textGrob(s, gp = gpar(fontsize = fs, fontface = face))), "in", valueOnly = TRUE)
  wrap <- function(items, w) {
    out <- list()
    for (it in items) {
      face <- if (it$type == "h") "bold" else "plain"; ind <- if (it$type == "b") bul else 0
      words <- strsplit(it$text, " ", fixed = TRUE)[[1]]; cur <- ""; first <- TRUE
      for (wd in words) {
        cand <- if (nzchar(cur)) paste(cur, wd) else wd
        if (nzchar(cur) && tw(cand, face) > w - 2 * pad - ind) {
          out[[length(out) + 1]] <- list(text = cur, face = face, ind = ind, bullet = it$type == "b" && first)
          cur <- wd; first <- FALSE
        } else cur <- cand
      }
      out[[length(out) + 1]] <- list(text = cur, face = face, ind = ind, bullet = it$type == "b" && first)
    }
    out
  }
  box <- function(items, xcen, top, w) {
    ln <- wrap(items, w); h <- 2 * pad + length(ln) * lh
    ph <- any(grepl("?", vapply(items, `[[`, "", "text"), fixed = TRUE))
    grid.rect(unit(xcen, "in"), unit(Hpg - top - h / 2, "in"), unit(w, "in"), unit(h, "in"),
              gp = gpar(fill = if (ph) "#FFF2CC" else "white", col = "black", lwd = 0.7))
    x0 <- xcen - w / 2 + pad
    for (i in seq_along(ln)) {
      yy <- Hpg - top - pad - (i - 0.5) * lh
      if (ln[[i]]$bullet) grid.text("•", unit(x0, "in"), unit(yy, "in"), just = "left", gp = gpar(fontsize = fs))
      grid.text(ln[[i]]$text, unit(x0 + ln[[i]]$ind, "in"), unit(yy, "in"), just = "left",
                gp = gpar(fontsize = fs, fontface = ln[[i]]$face))
    }
    list(top = top, bot = top + h, h = h, left = xcen - w / 2)
  }
  seg <- function(x0, y0, x1, y1, head = TRUE)
    grid.segments(unit(x0, "in"), unit(Hpg - y0, "in"), unit(x1, "in"), unit(Hpg - y1, "in"),
                  arrow = if (head) arrow(length = unit(0.06, "in"), type = "closed") else NULL,
                  gp = gpar(lwd = 0.7, fill = "black"))
  strip <- function(lab, y0, y1) {
    grid.roundrect(unit(strip_l + strip_w / 2, "in"), unit(Hpg - (y0 + y1) / 2, "in"), unit(strip_w, "in"), unit(y1 - y0, "in"),
                   r = unit(0.04, "in"), gp = gpar(fill = "#DCE6F2", col = "#7F9DB9", lwd = 0.7))
    grid.text(lab, unit(strip_l + strip_w / 2, "in"), unit(Hpg - (y0 + y1) / 2, "in"), rot = 90,
              gp = gpar(fontsize = fs, fontface = "bold"))
  }
  # Enrollment: physicians assessed -> excluded (side) -> randomized
  bw <- 2.7; sl <- xc + 0.45
  b1 <- box(box_assessed, xc, 0.1, bw)
  b2 <- box(box_excluded, sl + (R - sl) / 2, b1$bot + 0.14, R - sl)
  b3 <- box(box_random, xc, b2$bot + 0.14, bw)
  seg(xc, b1$bot, xc, b3$top); seg(xc, b2$top + b2$h / 2, sl, b2$top + b2$h / 2)
  # Split into the two groups
  ys <- b3$bot + 0.14; top <- ys + 0.16
  seg(xc, b3$bot, xc, ys, FALSE); seg(xcol[1], ys, xcol[2], ys, FALSE)
  seg(xcol[1], ys, xcol[1], top); seg(xcol[2], ys, xcol[2], top)
  rows <- list(box_alloc, box_cons, box_recv, box_fu, box_an)
  # the one-line follow-up row gets wider gaps so its rotated stage label fits beside it
  bh <- function(items) 2 * pad + length(wrap(items, colw)) * lh
  g_fu <- max(vgap, (tw("Follow-up", "bold") + 0.26 - max(bh(box_fu[[1]]), bh(box_fu[[2]]))) / 2)
  gaps <- c(vgap, vgap, g_fu, g_fu)
  tops <- bots <- numeric(length(rows))
  for (r in seq_along(rows)) {
    bl <- box(rows[[r]][[1]], xcol[1], top, colw); br <- box(rows[[r]][[2]], xcol[2], top, colw)
    tops[r] <- top; bots[r] <- max(bl$bot, br$bot)
    if (r < length(rows)) { nt <- bots[r] + gaps[r]; seg(xcol[1], bl$bot, xcol[1], nt); seg(xcol[2], br$bot, xcol[2], nt); top <- nt }
  }
  strip("Enrollment", b1$top, b3$bot); strip("Allocation", ys - 0.04, bots[3])
  strip("Follow-up", bots[3] + 0.06, tops[5] - 0.06); strip("Analysis", tops[5], bots[5])
  # Notes under the diagram, word-wrapped to its full width
  fs_n <- fs - 1.5; lh_n <- fs_n / 72 * 1.3
  wrap_note <- function(s, w) {
    words <- strsplit(s, " ", fixed = TRUE)[[1]]; out <- character(0); cur <- ""
    for (wd in words) {
      cand <- if (nzchar(cur)) paste(cur, wd) else wd
      if (nzchar(cur) && convertWidth(grobWidth(textGrob(cand, gp = gpar(fontsize = fs_n))), "in", valueOnly = TRUE) > w) {
        out <- c(out, cur); cur <- wd
      } else cur <- cand
    }
    c(out, cur)
  }
  y <- bots[length(rows)] + if (length(notes)) 0.12 else 0
  for (ln in unlist(lapply(notes, wrap_note, w = R - strip_l))) {
    grid.text(ln, unit(strip_l, "in"), unit(Hpg - y - lh_n / 2, "in"), just = "left", gp = gpar(fontsize = fs_n, col = "grey30"))
    y <- y + lh_n
  }
  y + 0.1                                                  # total height used, in inches
}
consort_render <- function(stem, W = 7.4) {
  tmp <- tempfile(fileext = ".png")                        # first pass measures the height on the same device type
  png(tmp, width = W, height = 14, units = "in", res = 100); h <- consort_draw(W); dev.off()
  png(paste0(stem, ".png"), width = W, height = h, units = "in", res = 300); consort_draw(W); dev.off()
  pdf_dev <- if (capabilities("cairo")) cairo_pdf else pdf   # pdf() prints dots for the –, ≥ and • characters
  pdf_dev(tempfile(fileext = ".pdf"), width = W, height = 14); hp <- consort_draw(W); dev.off()
  pdf_dev(paste0(stem, ".pdf"), width = W, height = hp); consort_draw(W); dev.off()
  h
}
consort_h <- consort_render(file.path(outdir, "figure1_consort"))
say("Figure 1 (CONSORT flow diagram) written to ", file.path(outdir, "figure1_consort.png"), " and .pdf; ",
    sum(is.na(unlist(consort_in[c("phys_assessed", "phys_ineligible", "phys_declined", "phys_other", "withdrawn",
                                  "flagged", "flag_emergency", "flag_technical", "flag_admin", "flag_followup", "excluded")]))),
    " counts still to be entered in consort_in")

# ---- 14. Manuscript tables (Word), built from the objects above ---------------------
n_ <- function(x) format(x, big.mark = ",", trim = TRUE)
minus <- function(x) gsub("(^|[ (])-", "\\1\u2212", x)   # typographic minus signs
p1 <- function(x) sprintf("%.1f", x)
np_ <- function(k, n) sprintf("%s (%s)", n_(k), p1(100 * k / n))
knp <- function(k, n) sprintf("%s/%s (%s)", n_(k), n_(n), p1(100 * k / n))
ci2 <- function(e, lo, hi, d = 2) minus(sprintf(paste0("%.", d, "f (%.", d, "f–%.", d, "f)"), e, lo, hi))
cipp <- function(e, lo, hi) minus(sprintf("%.1f (%.1f to %.1f)", 100 * e, 100 * lo, 100 * hi))
cik <- function(e, lo, hi) sprintf("%.3f (%.3f–%.3f)", e, lo, hi)
medq <- function(v) sprintf("%s (%s–%s)", format(median(v)), format(round(quantile(v, .25))), format(round(quantile(v, .75))))
pfmt <- function(p) ifelse(p < 0.001, "<0.001", sprintf("%.2f", p))
arms <- levels(d$arm)                                   # "AI disabled", "AI enabled"
by_arm <- function(f) vapply(arms, f, character(1))

make_ft <- function(df, sections = character(0), widths = NULL, footer = NULL, title = NULL) {
  sec <- which(df[[1]] %in% sections)
  for (i in sec) df[i, -1] <- ""
  ft <- flextable(df)
  ft <- font(ft, fontname = "Times New Roman", part = "all"); ft <- fontsize(ft, size = 9, part = "all")
  ft <- bold(ft, part = "header"); ft <- bg(ft, bg = "#E7E6E6", part = "header")
  if (length(sec)) { ft <- merge_h_range(ft, i = sec, j1 = 1, j2 = ncol(df)); ft <- bold(ft, i = sec); ft <- italic(ft, i = sec) }
  ft <- border_remove(ft)
  ft <- hline_top(ft, border = fp_border(width = 1), part = "header"); ft <- hline_bottom(ft, border = fp_border(width = 1), part = "header")
  ft <- hline_bottom(ft, border = fp_border(width = 1), part = "body")
  ft <- align(ft, j = 1, align = "left", part = "all"); ft <- align(ft, j = -1, align = "center", part = "all")
  ft <- padding(ft, padding.top = 1, padding.bottom = 1, part = "all")
  if (!is.null(widths)) ft <- width(ft, width = widths)
  if (!is.null(footer)) { ft <- add_footer_lines(ft, footer); ft <- fontsize(ft, size = 8, part = "footer"); ft <- font(ft, fontname = "Times New Roman", part = "footer") }
  if (!is.null(title)) ft <- set_caption(ft, caption = as_paragraph(as_chunk(title, props = fp_text(bold = TRUE, font.family = "Times New Roman", font.size = 10))))
  ft
}

# Table 1. Baseline characteristics
docs_arm <- split(docs, docs$arm); d_arm <- split(d, d$arm); a_arm <- split(a, a$arm)
sys_lab <- c(Respiratorio = "Organ system: respiratory", Digestivo = "Digestive", Urinario = "Urinary",
             "Infecciones Oftalmicas" = "Ophthalmic infection", "No aplica" = "Not assigned")
tab1 <- rbind(
  c("Physicians", "", ""),
  c("Randomized, n", by_arm(function(g) n_(nrow(docs_arm[[g]])))),
  c("Age, years, median (IQR)", by_arm(function(g) medq(docs_arm[[g]]$doc_age))),
  c("Men, n (%)", by_arm(function(g) np_(sum(docs_arm[[g]]$doc_male), nrow(docs_arm[[g]])))),
  c("High experience stratum, n (%)", by_arm(function(g) np_(sum(docs_arm[[g]]$stratum == "High"), nrow(docs_arm[[g]])))),
  c("Consultations per physician, median (range)", by_arm(function(g) sprintf("%s (%d–%d)", format(median(docs_arm[[g]]$n)), min(docs_arm[[g]]$n), max(docs_arm[[g]]$n)))),
  c("Consultations", "", ""),
  c("Randomized, n", by_arm(function(g) n_(nrow(d_arm[[g]])))),
  c("Subsequent (non-first) visits, n", by_arm(function(g) n_(sum(!d_arm[[g]]$first_visit)))),
  c("Outcome not evaluable, n (%)", by_arm(function(g) np_(sum(!d_arm[[g]]$evaluable), nrow(d_arm[[g]])))),
  c("Analyzed (intention to treat), n", by_arm(function(g) n_(nrow(a_arm[[g]])))),
  if (!is.na(dur_col)) c("Consultation duration, minutes, median (IQR)", by_arm(function(g) { v <- d_arm[[g]]$duration_min
    sprintf("%.1f (%.1f–%.1f)", median(v, na.rm = TRUE), quantile(v, .25, na.rm = TRUE), quantile(v, .75, na.rm = TRUE)) })),
  c("Patient age, years, median (IQR)", by_arm(function(g) medq(a_arm[[g]]$pat_age))),
  c("Patient age <18 / 18–40 / 41–65 / >65 years, %", by_arm(function(g) paste(p1(100 * prop.table(table(a_arm[[g]]$pat_agecat))), collapse = " / "))),
  c("Male patients, n (%)", by_arm(function(g) np_(sum(a_arm[[g]]$pat_male), nrow(a_arm[[g]])))),
  do.call(rbind, lapply(names(sys_lab), function(s) c(paste0(sys_lab[[s]], ", n (%)"),
    by_arm(function(g) np_(sum(a_arm[[g]]$system == s), nrow(a_arm[[g]])))))),
  c("Reference set by third physician (adjudicators disagreed), n (%)",
    by_arm(function(g) np_(sum(a_arm[[g]]$filtrado_decision == "pasa_revision"), nrow(a_arm[[g]])))))
tab1 <- setNames(as.data.frame(tab1, stringsAsFactors = FALSE), c(" ", arms))
ft1 <- make_ft(tab1, c("Physicians", "Consultations"), c(3.6, 1.45, 1.45),
               sprintf("Consultation characteristics other than counts refer to the %s analyzed consultations.", n_(nrow(a))),
               "Table 1. Baseline characteristics of physicians and consultations")

# Table 2. Fidelity of the allocation
cpat <- table(ctrl$pattern); cn <- tapply(ctrl$n_ai, ctrl$pattern, sum)
pat_rng <- function(lv) { v <- ctrl$pct_ai[ctrl$pattern == lv]; if (!length(v)) "" else sprintf("%.0f–%.0f%%", min(v), max(v)) }
tab2 <- rbind(
  c("Consultations", "", ""),
  c("With a stored AI suggestion, n (%)", np_(fid$ai_received, fid$consults)),
  c("Assistant called, no suggestion returned, n", cnt(fid$ai_called_no_suggestion)),
  c("Assistant not called, n", cnt(fid$ai_not_called)),
  c("Physicians", "", ""),
  c("With ≥1 consultation with a suggestion, n", n_(fid$phys_any_ai)),
  c("Suggestion in every consultation, n", n_(fid$phys_all_ai)),
  c("AI-disabled physicians by share of consultations with a suggestion", "", ""),
  c("None", n_(cpat[["None"]]), "–"),
  do.call(rbind, lapply(levels(ctrl$pattern)[-1], function(lv) c(
    sprintf("%s (range %s; %s consultations)", sub(" \\(.*", "", lv), pat_rng(lv), n_(ifelse(is.na(cn[[lv]]), 0, cn[[lv]]))),
    n_(cpat[[lv]]), "–"))),
  c("AI-enabled physicians, % of consultations with a suggestion, median (range)", "–",
    sprintf("%.1f (%.1f–%.1f)", median(en$pct_ai), min(en$pct_ai), max(en$pct_ai))))
tab2 <- setNames(as.data.frame(tab2, stringsAsFactors = FALSE), c(" ", arms))
ft2 <- make_ft(tab2, c("Consultations", "Physicians", "AI-disabled physicians by share of consultations with a suggestion"),
               c(3.6, 1.45, 1.45), title = "Table 2. Fidelity of the allocation: consultations with a stored AI suggestion")

# Table 3. Primary and secondary outcomes
row3 <- function(lab, r, or = "") c(lab, knp(r$k_on, r$n_on), knp(r$k_off, r$n_off), cipp(r$rd, r$rd_lo, r$rd_hi), ci2(r$rr, r$rr_lo, r$rr_hi), or)
sys_en3 <- c(Respiratorio = "Respiratory", Digestivo = "Digestive", Urinario = "Urinary", "Infecciones Oftalmicas" = "Ophthalmic infection")
kr <- function(lab, on, off, dd) c(lab, cik(on["kappa"], on["lo"], on["hi"]), cik(off["kappa"], off["lo"], off["hi"]),
                                  minus(sprintf("%.3f (%.3f to %.3f)", dd["diff"], dd["lo"], dd["hi"])), "", "")
tab3 <- rbind(
  c("Diagnostic accuracy", "", "", "", "", ""),
  row3("Overall", t4[1, ], ci2(mm["main_OR_AI", "OR"], mm["main_OR_AI", "lo"], mm["main_OR_AI", "hi"])),
  row3("High experience", t4[2, ], ci2(mm["int_OR_AI_high", 1], mm["int_OR_AI_high", 2], mm["int_OR_AI_high", 3])),
  row3("Low experience", t4[3, ], ci2(mm["int_OR_AI_low", "OR"], mm["int_OR_AI_low", "lo"], mm["int_OR_AI_low", "hi"])),
  do.call(rbind, lapply(seq_len(nrow(t5)), function(i) row3(sys_en3[[t5$subset[i]]], t5[i, ]))),
  c("Agreement with reference diagnosis, Cohen's κ (95% CI)", "", "", "", "", ""),
  kr("Overall", kres$on, kres$off, t6d["overall", ]),
  kr("High experience", kres$hi_on, kres$hi_off, t6d["high", ]),
  kr("Low experience", kres$lo_on, kres$lo_off, t6d["low", ]))
tab3 <- setNames(as.data.frame(tab3, stringsAsFactors = FALSE),
                 c(" ", "AI enabled, n/N (%)", "AI disabled, n/N (%)", "Difference, pp (95% CI)*", "RR (95% CI)*", "OR (95% CI)†"))
ft3 <- make_ft(tab3, c("Diagnostic accuracy", "Agreement with reference diagnosis, Cohen's κ (95% CI)"), c(1.3, 1.25, 1.25, 1.3, 1.0, 1.0),
  c(sprintf("pp = percentage points. *Cluster bootstrap (%d resamples of physicians within group and stratum); for κ, difference in κ with z-test 95%% CI.", B_BOOT),
    sprintf("†Mixed effects logistic regression with a random intercept for physician, adjusted for experience stratum; stratum-specific ORs from the model with a group-by-stratum interaction (interaction p=%s). Group-by-organ-system interaction p=%s; %s consultations without an organ system are not in the organ system rows.",
            pfmt(lrt_int$`Pr(>Chisq)`[2]), pfmt(lrt_sys$`Pr(>Chisq)`[2]), n_(sum(a$system == "No aplica")))),
  "Table 3. Primary and secondary outcomes (intention to treat)")

# Table 4. Sensitivity analyses
lab4 <- c("Primary: ITT, evaluable outcome" = "Primary: intention to treat, evaluable outcome",
          "Per protocol (adherent physicians, >=40 evaluable)" = "Per protocol (adherent physicians with ≥40 evaluable consultations)",
          "Worst case: not-evaluable counted incorrect" = "Worst case: non-evaluable counted incorrect",
          "Best case: not-evaluable counted correct" = "Best case: non-evaluable counted correct",
          "Adjusted: physician age/sex, system, patient age/sex" = "Adjusted for physician age and sex, organ system, patient age group and sex",
          "Unusually long consultations excluded (> mean + 2 SD)" = "Unusually long consultations (>2 SD above the mean) excluded",
          "IBS reference diagnoses excluded (post hoc)" = "IBS reference diagnoses excluded*",
          "First visits only (post hoc)" = "First visits only*",
          "Crossed RE: physician + adjudicator pair (post hoc)" = "Random intercept for adjudicator pair added*")
same_data <- rownames(sens) %in% c("Adjusted: physician age/sex, system, patient age/sex", "Crossed RE: physician + adjudicator pair (post hoc)")
tab4 <- data.frame(
  a = unname(lab4[rownames(sens)]), b = n_(sens$phys),
  c = ifelse(same_data, "", knp(sens$k_on, sens$n_on)), d = ifelse(same_data, "", knp(sens$k_off, sens$n_off)),
  e = ci2(sens$OR, sens$lo, sens$hi), f = pfmt(sens$p), stringsAsFactors = FALSE)
tab4 <- rbind(tab4, c("Complier average causal effect, difference in accuracy, pp (95% CI)*", n_(length(unique(a$doctor_id))), "", "",
                      cipp(cace["cace"], cace_ci[1, "cace"], cace_ci[2, "cace"]), ""))
names(tab4) <- c("Analysis", "Physicians", "AI enabled, n/N (%)", "AI disabled, n/N (%)", "OR (95% CI)", "p")
ft4 <- make_ft(tab4, widths = c(2.4, 0.75, 1.3, 1.3, 1.15, 0.5),
  footer = "*Post hoc. Unless stated, models are mixed effects logistic regressions with a random intercept for physician and adjustment for experience stratum. Rows without counts use the primary analysis set. pp = percentage points.",
  title = "Table 4. Sensitivity analyses")

doc <- read_docx()
doc <- body_set_default_section(doc, prop_section(page_size = page_size(orient = "portrait"),
                                                   page_margins = page_mar(left = 0.8, right = 0.8)))
fig1_w <- min(6.9, 8.6 * 7.4 / consort_h)                  # fit the CONSORT diagram on one page
doc <- body_add_par(doc, "Figure 1. Trial profile (CONSORT flow diagram)", style = "Normal")
doc <- body_add_img(doc, file.path(outdir, "figure1_consort.png"), width = fig1_w, height = fig1_w * consort_h / 7.4)
doc <- body_add_break(doc)
for (ft in list(ft1, ft2, ft3, ft4)) doc <- body_add_par(body_add_flextable(doc, ft), "")
doc <- body_add_par(doc, "Figure 2. Diagnostic accuracy by experience stratum and organ system (RR with cluster bootstrap 95% CI)", style = "Normal")
doc <- body_add_img(doc, file.path(outdir, "figure2_forest.png"), width = 6.9, height = 6.9 * 1300 / 2700)
print(doc, target = file.path(outdir, "tables.docx"))
say("\nFigure 1, Tables 1-4 and Figure 2 written to ", file.path(outdir, "tables.docx"))

capture.output(sessionInfo(), file = log_file, append = TRUE)
close(log_file)
