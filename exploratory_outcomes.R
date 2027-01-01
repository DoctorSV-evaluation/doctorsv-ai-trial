# =============================================================================
# DoctorSV AI-assistant pragmatic randomized trial: post hoc exploratory outcomes
#
# The three exploratory analyses approved by the National Health Research Ethics
# Committee of El Salvador (CNEIS) as an amendment to CNEIS/2025/32, defined after
# the primary result was known and reported in the article's exploratory section
# (Table 5):
#   H1  Antibiotic prescribing: any systemic antibacterial (WHO ATC group J01) in
#       consultations whose reference diagnosis is a viral respiratory infection
#       (ICD-11 codes in VIRAL_RTI_CODES below).
#   H2  Referral: any non-cancelled referral to another level of care, a specialty
#       or emergency services, in all trial consultations.
#       H1 and H2 use the primary-analysis model (mixed effects logistic regression,
#       random intercept for physician, fixed effects for group and experience
#       stratum) with Wald 95% CIs and Holm's correction across the two tests, plus
#       absolute difference and risk ratio with cluster bootstrap 95% CIs
#       (physicians resampled within group and stratum).
#   O3  Physicians' use of AI suggestions, AI-enabled group, descriptive: correct
#       suggestions kept or overridden; incorrect suggestions caught or not, split
#       by whether the physician's final ICD-11 code equals the AI's top suggestion.
#       Physician-level bootstrap 95% CIs, no hypothesis tests.
#
# Input:    the intention-to-treat dataset used by trial_analysis.R, with two added
#   columns, any_j01_antibiotic_prescribed and any_non_cancelled_referral (Yes/No).
#   Required columns and codes: data/README.md.
# Usage:    Rscript exploratory_outcomes.R [input file] [output folder]
#   Run from the repository folder. Defaults: the dataset in data/ and
#   results_exploratory/.
#   Synthetic example: Rscript exploratory_outcomes.R data/synthetic_example.csv results_exploratory_synthetic
# Outputs:  CSV tables and exploratory_log.txt (with session information) in the
#   output folder.
# Requires: R >= 4.3 and the packages readxl and lme4.
# =============================================================================
pkgs <- c("readxl", "lme4")
missing_pkgs <- pkgs[!vapply(pkgs, requireNamespace, logical(1), quietly = TRUE)]
if (length(missing_pkgs)) stop("Install the missing R packages first: install.packages(c(",
                               paste0("\"", missing_pkgs, "\"", collapse = ", "), "))", call. = FALSE)
suppressPackageStartupMessages({ library(readxl); library(lme4) })

# ---- Settings ------------------------------------------------------------------
args <- commandArgs(trailingOnly = TRUE)
default_in <- file.path("data", c("Intent to Treat dataset.xlsx",
                                  "Intent to Treat dataset.xlsx - Intent to Treat analysis.csv"))
infile <- if (length(args) >= 1) args[1] else c(default_in[file.exists(default_in)], default_in[1])[1]
outdir <- if (length(args) >= 2) args[2] else "results_exploratory"
xlsx_sheet <- "Intent to Treat analysis"
# Allocation key, only needed if the 'group' column is not coded 1 = AI enabled / 0 = AI disabled
# (for example, masked labels): group_map <- c(A = "AI enabled", B = "AI disabled")
group_map <- NULL
B_BOOT <- 2000                                     # bootstrap resamples
SEED <- 20261230                                   # the reported results use this seed and the order of sections below

# ICD-11 codes of a viral respiratory infection reference diagnosis (CNEIS amendment, section 3)
VIRAL_RTI_CODES <- list(
  common_cold       = c("CA00"),
  acute_bronchitis  = c("CA42", "CA42.1", "CA42.2", "CA42.3", "CA42.Z", "CA20.Z"),
  laryngitis        = c("CA05.0", "CA05.2", "CA04"),
  bronchiolitis     = c("CA41.Z"),
  viral_pharyngitis = c("CA02.1", "CA02.10", "CA02.1Z", "CA02.1Y"),
  influenza         = c("1E30", "1E31", "1E32")
)

if (!file.exists(infile)) stop("Input file not found: ", infile, "\nPut the trial dataset in data/ (see data/README.md) ",
                               "or give its path: Rscript exploratory_outcomes.R <input file> [output folder]", call. = FALSE)
dir.create(outdir, showWarnings = FALSE, recursive = TRUE)
log_file <- file(file.path(outdir, "exploratory_log.txt"), open = "wt")
say <- function(...) { txt <- paste0(...); cat(txt, "\n"); cat(txt, "\n", file = log_file) }

# ---- 1. Data preparation -----------------------------------------------------
# ITT dataset; every column read as text
if (grepl("\\.xlsx?$", infile, ignore.case = TRUE)) {
  raw <- as.data.frame(suppressMessages(read_excel(infile, sheet = xlsx_sheet, col_types = "text")))
} else {
  raw <- read.csv(infile, colClasses = "character", encoding = "UTF-8", check.names = FALSE, na.strings = "")
}
names(raw) <- trimws(names(raw))
need <- c("consultation_id", "doctor_id", "group", "experience", "codigo_fhir", "codigo_cie11_final",
          "codigo_diagnostico_ia", "int_accuracy_final", "int_accuracy_ia",
          "any_j01_antibiotic_prescribed", "any_non_cancelled_referral")
miss <- setdiff(need, names(raw))
if (length(miss)) stop("Columns missing from ", infile, ": ", paste(miss, collapse = ", "),
                       ". See data/README.md.", call. = FALSE)

# ICD-11 codes: drop spaces, upper case, and repair Excel's scientific notation for
# influenza codes ("1.00E+32" -> "1E32")
norm_code <- function(x) {
  x <- toupper(gsub("\\s+", "", x))
  x[is.na(x) | x %in% c("", "NA", "NAN")] <- NA
  sub("^1(\\.0+)?E\\+?(3[0-2])$", "1E\\2", x)
}
yes_no <- function(x, col) {
  v <- tolower(trimws(x))
  out <- ifelse(v %in% c("yes", "si", "sí", "1", "true"), 1L, ifelse(v %in% c("no", "0", "false"), 0L, NA_integer_))
  if (anyNA(out)) stop("Unexpected values in column '", col, "': ",
                       paste(unique(x[is.na(out)]), collapse = ", "), ". Expected Yes or No.", call. = FALSE)
  out
}
score <- function(x, col) {
  v <- trimws(x)
  out <- c("De Acuerdo" = "agree", "No estoy de acuerdo" = "disagree", "No aplica" = "na")[v]
  if (anyNA(out)) stop("Unexpected values in column '", col, "': ", paste(unique(v[is.na(out)]), collapse = ", "), call. = FALSE)
  unname(out)
}
grp <- sub("^([01])\\.0+$", "\\1", trimws(raw$group))   # readxl can return 1 and 0 as "1.0" and "0.0"
if (!is.null(group_map)) grp <- unname(group_map[grp])
grp <- ifelse(tolower(grp) %in% c("1", "ai enabled", "enabled", "habilitada"), 1L,
              ifelse(tolower(grp) %in% c("0", "ai disabled", "disabled", "deshabilitada"), 0L, NA_integer_))
if (anyNA(grp)) stop("Unexpected values in column 'group'; set group_map at the top of the script.", call. = FALSE)

d <- data.frame(
  consultation_id = trimws(raw$consultation_id),
  doctor_id  = factor(trimws(raw$doctor_id)),
  group      = grp,                                   # 1 = AI enabled, 0 = AI disabled
  experience = as.integer(trimws(raw$experience)),    # 1 = high, 0 = low experience stratum
  ref_code   = norm_code(raw$codigo_cie11_final),
  md_code    = norm_code(raw$codigo_fhir),
  ai_code    = norm_code(raw$codigo_diagnostico_ia),
  md_state   = score(raw$int_accuracy_final, "int_accuracy_final"),
  ai_state   = score(raw$int_accuracy_ia, "int_accuracy_ia"),
  abx        = yes_no(raw$any_j01_antibiotic_prescribed, "any_j01_antibiotic_prescribed"),
  referral   = yes_no(raw$any_non_cancelled_referral, "any_non_cancelled_referral"),
  stringsAsFactors = FALSE
)
if (anyDuplicated(d$consultation_id)) stop("consultation_id is not unique.", call. = FALSE)
if (!all(d$experience %in% 0:1)) stop("Unexpected values in column 'experience'.", call. = FALSE)
d$viral_rti <- d$ref_code %in% unlist(VIRAL_RTI_CODES)
d$ca20z     <- d$ref_code %in% "CA20.Z"
say("Input: ", infile)
say("Consultations: ", nrow(d), "; physicians: ", nlevels(d$doctor_id),
    "; viral respiratory infection reference diagnoses: ", sum(d$viral_rti))

# ---- Helpers ---------------------------------------------------------------------
wilson <- function(k, n, conf = 0.95) {
  z <- qnorm(1 - (1 - conf) / 2); p <- k / n
  centre <- (p + z^2 / (2 * n)) / (1 + z^2 / n)
  half   <- z * sqrt(p * (1 - p) / n + z^2 / (4 * n^2)) / (1 + z^2 / n)
  c(lower = centre - half, upper = centre + half)
}
# Primary-analysis model: y ~ group + experience + (1 | physician), Laplace approximation
fit_glmm <- function(df, y) {
  f <- as.formula(paste(y, "~ group + experience + (1 | doctor_id)"))
  m <- glmer(f, data = df, family = binomial, control = glmerControl(optimizer = "bobyqa"))
  b  <- unname(fixef(m)["group"]); se <- sqrt(vcov(m)["group", "group"])
  v  <- as.numeric(VarCorr(m)$doctor_id)
  list(or = exp(b), or_lo = exp(b - qnorm(0.975) * se), or_hi = exp(b + qnorm(0.975) * se),
       p = 2 * pnorm(-abs(b / se)), icc = v / (v + pi^2 / 3), singular = isSingular(m))
}
# Cluster bootstrap of the difference and risk ratio: physicians resampled within group x stratum
cluster_boot <- function(df, y, B = B_BOOT) {
  agg <- aggregate(df[[y]], by = list(doctor_id = df$doctor_id, group = df$group, experience = df$experience),
                   FUN = function(v) c(k = sum(v), n = length(v)))
  agg <- data.frame(agg[1:3], k = agg$x[, "k"], n = agg$x[, "n"])
  cells <- split(agg, list(agg$group, agg$experience), drop = TRUE)
  rd <- rr <- numeric(B)
  for (b in seq_len(B)) {
    k <- c(`0` = 0, `1` = 0); n <- c(`0` = 0, `1` = 0)
    for (cl in cells) {
      s <- cl[sample.int(nrow(cl), nrow(cl), replace = TRUE), ]
      g <- as.character(cl$group[1])
      k[g] <- k[g] + sum(s$k); n[g] <- n[g] + sum(s$n)
    }
    p1 <- k["1"] / n["1"]; p0 <- k["0"] / n["0"]
    rd[b] <- p1 - p0; rr[b] <- p1 / p0
  }
  list(rd = quantile(rd, c(0.025, 0.975), names = FALSE), rr = quantile(rr, c(0.025, 0.975), names = FALSE))
}
# Physician-level bootstrap of a pooled proportion (num / den)
physician_boot <- function(df, num, den, B = B_BOOT) {
  agg <- aggregate(cbind(num = num, den = den), by = list(doctor_id = df$doctor_id), FUN = sum)
  bs <- replicate(B, { i <- sample.int(nrow(agg), nrow(agg), replace = TRUE); sum(agg$num[i]) / sum(agg$den[i]) })
  c(k = sum(agg$num), n = sum(agg$den), p = sum(agg$num) / sum(agg$den),
    lo = quantile(bs, 0.025, names = FALSE), hi = quantile(bs, 0.975, names = FALSE))
}

set.seed(SEED)

# ---- 2. H1 and H2: comparisons between groups ---------------------------------------
analyse_binary <- function(df, y, label) {
  k1 <- sum(df[[y]][df$group == 1]); n1 <- sum(df$group == 1)
  k0 <- sum(df[[y]][df$group == 0]); n0 <- sum(df$group == 0)
  w1 <- wilson(k1, n1); w0 <- wilson(k0, n0)
  bt <- cluster_boot(df, y)
  gm <- fit_glmm(df, y)
  data.frame(outcome = label, physicians = nlevels(droplevels(df$doctor_id)),
             k_ai_enabled = k1, n_ai_enabled = n1, pct_ai_enabled = 100 * k1 / n1,
             wilson_lo_enabled = 100 * w1[[1]], wilson_hi_enabled = 100 * w1[[2]],
             k_ai_disabled = k0, n_ai_disabled = n0, pct_ai_disabled = 100 * k0 / n0,
             wilson_lo_disabled = 100 * w0[[1]], wilson_hi_disabled = 100 * w0[[2]],
             diff_pp = 100 * (k1 / n1 - k0 / n0), diff_lo = 100 * bt$rd[1], diff_hi = 100 * bt$rd[2],
             rr = (k1 / n1) / (k0 / n0), rr_lo = bt$rr[1], rr_hi = bt$rr[2],
             or = gm$or, or_lo = gm$or_lo, or_hi = gm$or_hi, p = gm$p, icc = gm$icc, singular_fit = gm$singular)
}
h1  <- analyse_binary(d[d$viral_rti, ], "abx", "H1: antibiotic (ATC J01), viral respiratory infection")
h2  <- analyse_binary(d, "referral", "H2: non-cancelled referral, all trial consultations")
h1s <- analyse_binary(d[d$viral_rti & !d$ca20z, ], "abx", "H1 sensitivity: excluding unspecified bronchitis (CA20.Z)")
between <- rbind(h1, h2, h1s)
between$p_holm <- NA_real_
between$p_holm[1:2] <- p.adjust(between$p[1:2], method = "holm")
write.csv(between, file.path(outdir, "exploratory_between_group.csv"), row.names = FALSE)

composition <- t(sapply(VIRAL_RTI_CODES, function(cc) c(ai_enabled = sum(d$ref_code %in% cc & d$group == 1),
                                                        ai_disabled = sum(d$ref_code %in% cc & d$group == 0))))
write.csv(composition, file.path(outdir, "exploratory_viral_rti_composition.csv"))

# ---- 3. O3: physicians' use of AI suggestions (AI-enabled group) ----------------------
e <- d[d$group == 1 & !is.na(d$ai_code) & d$ai_state != "na" & d$md_state != "na", ]
ai_ok <- e$ai_state == "agree"; md_ok <- e$md_state == "agree"
same  <- !is.na(e$md_code) & e$md_code == e$ai_code
measures <- list(
  "AI top suggestion correct"                            = list(ai_ok,                  rep(TRUE, nrow(e))),
  "Physician correct, same consultations"                = list(md_ok,                  rep(TRUE, nrow(e))),
  "Correct suggestion: physician also correct (kept)"    = list(ai_ok & md_ok,          ai_ok),
  "Correct suggestion: physician incorrect (overridden)" = list(ai_ok & !md_ok,         ai_ok),
  "Incorrect suggestion: physician correct (caught)"     = list(!ai_ok & md_ok,         !ai_ok),
  "Incorrect suggestion: physician incorrect, any"       = list(!ai_ok & !md_ok,        !ai_ok),
  "Incorrect suggestion: physician's code identical"     = list(!ai_ok & !md_ok & same,  !ai_ok),
  "Incorrect suggestion: different incorrect diagnosis"  = list(!ai_ok & !md_ok & !same, !ai_ok)
)
o3 <- do.call(rbind, lapply(names(measures), function(nm) {
  r <- physician_boot(e, as.integer(measures[[nm]][[1]]), as.integer(measures[[nm]][[2]]))
  data.frame(measure = nm, k = r[["k"]], n = r[["n"]], pct = 100 * r[["p"]], boot_lo = 100 * r[["lo"]], boot_hi = 100 * r[["hi"]])
}))
write.csv(o3, file.path(outdir, "exploratory_ai_suggestion_use.csv"), row.names = FALSE)

# ---- 4. Log ---------------------------------------------------------------------------
pct <- function(x) sprintf("%.1f", x)
for (i in seq_len(nrow(between))) {
  r <- between[i, ]
  say(sprintf("%s | enabled %d/%d (%s%%) vs disabled %d/%d (%s%%) | difference %s pp (%s to %s) | RR %.2f (%.2f-%.2f) | OR %.2f (%.2f-%.2f), p=%.3f%s | ICC %.3f",
              r$outcome, r$k_ai_enabled, r$n_ai_enabled, pct(r$pct_ai_enabled), r$k_ai_disabled, r$n_ai_disabled,
              pct(r$pct_ai_disabled), pct(r$diff_pp), pct(r$diff_lo), pct(r$diff_hi), r$rr, r$rr_lo, r$rr_hi,
              r$or, r$or_lo, r$or_hi, r$p, if (is.na(r$p_holm)) "" else sprintf(", Holm p=%.3f", r$p_holm), r$icc))
}
say("O3: ", nrow(e), " consultations, ", nlevels(droplevels(e$doctor_id)), " physicians")
for (i in seq_len(nrow(o3))) say(sprintf("  %s: %d/%d (%.1f%%; %.1f-%.1f)", o3$measure[i], o3$k[i], o3$n[i],
                                         o3$pct[i], o3$boot_lo[i], o3$boot_hi[i]))
cat("\n", file = log_file)
writeLines(capture.output(sessionInfo()), log_file)
close(log_file)
