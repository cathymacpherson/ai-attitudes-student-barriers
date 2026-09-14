# Residual diagnostics and a cluster-robust sensitivity check: attitudes and
# intentions are bounded 1-7 composites, so ceiling effects can skew residuals
# and shrink residual variance near the top of the scale, which can bias
# model-based standard errors more than it biases the point estimates.
#
# Covers all three tool-type-interaction model families -- Model 0 (concern/
# treatment-seeking history, H1), Model severity (H2), and Model A (BACE,
# H3-H4) -- not just Model A: the outcomes (and therefore any ceiling-effect
# skew) are the same two ATAMHS subscales throughout, so the concern that
# motivated checking Model A applies just as much to the other two families.
#
# The standard p compared against is each family's own *_coefficients$p_fdr
# (that model's own BH correction, within outcome and effect); the robust p is
# put through the identical per-family-per-outcome correction, so a changed
# conclusion reflects the SE estimator, not a mismatched multiplicity
# adjustment on one side only.

if (!exists("PAPER2_SETUP")) {
  .p <- normalizePath(getwd(), winslash = "/", mustWork = TRUE)
  while (!file.exists(file.path(.p, "R", "_setup.R"))) {
    if (identical(dirname(.p), .p)) stop("Run from inside the repository.")
    .p <- dirname(.p)
  }
  source(file.path(.p, "R", "_setup.R"))
}
paper2_require_data()

if (!exists("model_0_coefficients", envir = globalenv())) {
  source(file.path(PAPER2_R_DIR, "04_model_0.R"), local = globalenv())
}
if (!exists("model_severity_coefficients", envir = globalenv())) {
  source(file.path(PAPER2_R_DIR, "04_model_severity.R"), local = globalenv())
}
if (!exists("model_a_coefficients", envir = globalenv())) {
  source(file.path(PAPER2_R_DIR, "04_model_a.R"), local = globalenv())
}

suppressPackageStartupMessages(library(clubSandwich))

message("07_diagnostics")

skewness <- function(x) { x <- x[!is.na(x)]; mean((x - mean(x))^3) / stats::sd(x)^3 }
kurtosis_excess <- function(x) { x <- x[!is.na(x)]; mean((x - mean(x))^4) / stats::sd(x)^4 - 3 }

# One family at a time: refits the tool-type interaction model for every
# outcome x predictor combination in that family, computing residual
# diagnostics and a cluster-robust re-estimate of the interaction term.
# term_of/label_of/is_factor_term/key_col let this cover Model 0's factor
# (Yes/No) predictors, Model severity's and Model A's continuous (centred)
# ones, and each family's own *_key column, without three near-duplicate
# copies of the same loop.
run_diagnostics_family <- function(family_label, predictor_keys, term_of, label_of,
                                   is_factor_term, coefficients_df, key_col,
                                   interaction_effect_label) {
  residual_rows <- list()
  robust_rows <- list()

  for (outcome in MODEL_OUTCOMES) {
    outcome_label <- ANALYSIS_SCALES[[outcome]]$label

    for (key in predictor_keys) {
      term <- term_of(key)
      label <- label_of(key)

      model_vars <- c(outcome, "ai_type", term, ADJUSTMENT_COVARIATES, "participant_id")
      dat <- long[stats::complete.cases(long[, model_vars]), , drop = FALSE]
      if (is_factor_term) dat[[term]] <- droplevels(dat[[term]])

      form <- stats::as.formula(paste(
        outcome, "~ ai_type *", term, "+", paste(ADJUSTMENT_COVARIATES, collapse = " + "),
        "+ (1 | participant_id)"
      ))
      fit <- lmerTest::lmer(form, data = dat, REML = TRUE)

      res <- stats::residuals(fit)
      ranef_vals <- lme4::ranef(fit)$participant_id[, 1]
      sw_resid <- stats::shapiro.test(if (length(res) > 5000) sample(res, 5000) else res)
      het_p <- summary(stats::lm(abs(res) ~ stats::fitted(fit)))$coefficients[2, 4]
      residual_rows[[length(residual_rows) + 1L]] <- data.frame(
        family = family_label, outcome = outcome_label,
        predictor_label = label, predictor_key = key, n_obs = length(res),
        dv_skew = skewness(dat[[outcome]]), dv_kurtosis_excess = kurtosis_excess(dat[[outcome]]),
        resid_skew = skewness(res), resid_kurtosis_excess = kurtosis_excess(res),
        shapiro_resid_p = sw_resid$p.value,
        shapiro_ranef_p = stats::shapiro.test(ranef_vals)$p.value,
        heteroscedasticity_p = het_p, singular = lme4::isSingular(fit, tol = 1e-4),
        stringsAsFactors = FALSE
      )

      main_term <- if (is_factor_term) paste0(term, "Yes") else term
      interaction_term <- paste0("ai_typeBespoke AI:", main_term)
      ct_std <- coefficient_table(fit)
      ct_rob <- clubSandwich::coef_test(fit, vcov = "CR2", cluster = dat$participant_id)

      p_fdr_std <- coefficients_df$p_fdr[
        coefficients_df$outcome == outcome_label &
          coefficients_df[[key_col]] == key &
          coefficients_df$effect == interaction_effect_label
      ]
      rob_row <- ct_rob[ct_rob$Coef == interaction_term, ]
      std_row <- ct_std[ct_std$term == interaction_term, ]
      crit_rob <- stats::qt(0.975, rob_row$df_Satt)

      robust_rows[[length(robust_rows) + 1L]] <- data.frame(
        family = family_label, outcome = outcome_label,
        predictor_label = label, predictor_key = key,
        estimate = std_row$estimate,
        p_standard_raw = std_row$p, p_standard = p_fdr_std,
        se_robust = rob_row$SE, p_robust_raw = rob_row$p_Satt,
        ci_low_robust = rob_row$beta - crit_rob * rob_row$SE,
        ci_high_robust = rob_row$beta + crit_rob * rob_row$SE,
        stringsAsFactors = FALSE
      )
    }
  }

  list(residual = do.call(rbind, residual_rows), robust = do.call(rbind, robust_rows))
}

res_0 <- run_diagnostics_family(
  "Model 0 (concern/treatment-seeking history)", names(CONCERN_PREDICTORS),
  term_of = function(k) CONCERN_PREDICTORS[[k]]$var,
  label_of = function(k) CONCERN_PREDICTORS[[k]]$label,
  is_factor_term = TRUE,
  coefficients_df = model_0_coefficients, key_col = "predictor_key",
  interaction_effect_label = "Tool type x predictor"
)
res_severity <- run_diagnostics_family(
  "Model severity", names(SEVERITY_TERM),
  term_of = function(k) SEVERITY_TERM[[k]],
  label_of = function(k) SEVERITY_LABEL[[k]],
  is_factor_term = FALSE,
  coefficients_df = model_severity_coefficients, key_col = "severity_key",
  interaction_effect_label = "Tool type x severity"
)
res_a <- run_diagnostics_family(
  "Model A (BACE)", names(BACE_SUBSCALES),
  term_of = function(k) BACE_TERM[[k]],
  label_of = function(k) BACE_SUBSCALES[[k]]$short_label,
  is_factor_term = FALSE,
  coefficients_df = model_a_coefficients, key_col = "bace_key",
  interaction_effect_label = "Tool type x BACE"
)

residual_diagnostics <- rbind(res_0$residual, res_severity$residual, res_a$residual)

robust_se_comparison <- rbind(res_0$robust, res_severity$robust, res_a$robust)
robust_se_comparison$p_robust <- NA_real_
# Grouped by family x outcome, matching how each family's own p_standard was
# already corrected within that same family and outcome (see each *_model.R's
# own BH-adjustment loop) -- families are never pooled together here, so a
# family with fewer predictors (e.g. Model severity's two) isn't diluted by
# one with more (Model A's six).
for (fam in unique(robust_se_comparison$family)) {
  for (oc in unique(robust_se_comparison$outcome)) {
    mask <- robust_se_comparison$family == fam & robust_se_comparison$outcome == oc
    robust_se_comparison$p_robust[mask] <- stats::p.adjust(
      robust_se_comparison$p_robust_raw[mask], method = P_ADJUST_METHOD
    )
  }
}
robust_se_comparison$p_robust_raw <- NULL
robust_se_comparison$p_standard_raw <- NULL
robust_se_comparison$sig_standard <- robust_se_comparison$p_standard < ALPHA
robust_se_comparison$sig_robust <- robust_se_comparison$p_robust < ALPHA
robust_se_comparison$conclusion_changes <- robust_se_comparison$sig_standard != robust_se_comparison$sig_robust

write_result_csv(residual_diagnostics, "07_residual_diagnostics")
write_result_csv(robust_se_comparison, "07_robust_se_comparison")

# Header rows split the three model families, the same "\quad"-indented
# group-row convention as bace_subscales.tex (r2/R/02_reliability.R).
with_family_headers <- function(df, value_cols) {
  out <- list()
  last_family <- NA
  for (i in seq_len(nrow(df))) {
    if (!identical(df$family[i], last_family)) {
      header <- as.list(rep("", length(value_cols) + 2))
      names(header) <- c("Outcome", "Predictor", value_cols)
      header[["Outcome"]] <- df$family[i]
      out[[length(out) + 1L]] <- as.data.frame(header, stringsAsFactors = FALSE, check.names = FALSE)
      last_family <- df$family[i]
    }
    row <- as.list(df[i, c("outcome", "predictor_label", value_cols)])
    names(row)[1:2] <- c("Outcome", "Predictor")
    row[["Predictor"]] <- paste0("\\quad ", row[["Predictor"]])
    out[[length(out) + 1L]] <- as.data.frame(row, stringsAsFactors = FALSE, check.names = FALSE)
  }
  do.call(rbind, out)
}

residual_table <- with_family_headers(
  data.frame(
    family = residual_diagnostics$family, outcome = residual_diagnostics$outcome,
    predictor_label = residual_diagnostics$predictor_label,
    resid_skew = fmt_num(residual_diagnostics$resid_skew, 2),
    resid_kurt = fmt_num(residual_diagnostics$resid_kurtosis_excess, 2),
    het_p = fmt_p(residual_diagnostics$heteroscedasticity_p),
    stringsAsFactors = FALSE
  ),
  value_cols = c("resid_skew", "resid_kurt", "het_p")
)

write_apa_table(
  residual_table,
  file = file.path(TEX_DIR, "residual_diagnostics.tex"),
  caption = "Residual diagnostics for the ai\\_type x predictor interaction models",
  label = "tab:residual-diagnostics",
  align = "llrrr",
  header = c("Outcome", "Predictor", "Resid. skew", "Resid. kurtosis", "Heterosc. $p$")
)

robust_table <- with_family_headers(
  data.frame(
    family = robust_se_comparison$family, outcome = robust_se_comparison$outcome,
    predictor_label = robust_se_comparison$predictor_label,
    b = fmt_num(robust_se_comparison$estimate, 2),
    p_std = fmt_p(robust_se_comparison$p_standard),
    ci_rob = fmt_ci(robust_se_comparison$ci_low_robust, robust_se_comparison$ci_high_robust, 2),
    p_rob = fmt_p(robust_se_comparison$p_robust),
    stringsAsFactors = FALSE
  ),
  value_cols = c("b", "p_std", "ci_rob", "p_rob")
)

write_apa_table(
  robust_table,
  file = file.path(TEX_DIR, "robust_se_comparison.tex"),
  caption = "Sensitivity of the ai\\_type x predictor interaction to cluster-robust standard errors",
  label = "tab:robust-se",
  align = "llrcrr",
  header = c("Outcome", "Predictor", "$b$", "Model-based $p$", "Cluster-robust 95\\% CI", "Cluster-robust $p$"),
  note = paste0(
    "Cluster-robust (CR2, clustered on participant) via \\texttt{clubSandwich}. ",
    "Both $p$ columns are Benjamini-Hochberg adjusted within outcome, separately ",
    "within each model family, across that family's own predictors -- the same ",
    "correction applied to each, so they differ only in the standard-error ",
    "estimator."
  )
)

n_changed <- sum(robust_se_comparison$conclusion_changes)
message("  ", nrow(residual_diagnostics), " models checked for residual diagnostics")
message("  ", n_changed, " of ", nrow(robust_se_comparison),
        " interaction terms change significance conclusion under cluster-robust SEs")
