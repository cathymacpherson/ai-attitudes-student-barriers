# Model 0-severity: does self-rated distress/interference severity relate to
# -- or change the general-vs-purpose-built gap in -- attitudes and intentions
# toward AI mental health tools? The same question as Model 0
# (04_model_0.R), but with a CONTINUOUS current-severity operationalisation
# rather than the binary reported_concern/sought_support/unmet_need history
# markers, matching the construct Li, Peng & Rheu (2024) and Kosyluk et al.
# (2024) used (psychological distress / symptom severity) rather than a
# lifetime yes/no indicator.
#
#   outcome ~ ai_type * severity_c + age_c + gender_adj + education_c
#             + (1 | participant_id)
#
# Two components, each its own model (same reasoning as Model 0's three
# predictors and Model A's six BACE components: entering them together would
# answer a different, muddier question):
#   mhs_distress_c     -- self-rated distress caused by the concern (1-10)
#   mhs_interference_c -- self-rated interference with daily life (1-10)
# Both are asked only of respondents reporting a concern (same skip logic as
# BACE and sought_support/unmet_need -- see 01_load_prepare.R), and both are
# single Qualtrics items rather than validated multi-item scales like Li et
# al.'s PHQ-2+GAD-2 composite, so treat them as approximate, not exact,
# analogues of "psychological distress" in that literature.
#
# Restricted to MODEL_OUTCOMES (attitudes, intentions) -- Model 0's own
# outcome scope, not Model A's full eight-subscale sweep -- since this is a
# continuous-severity variant of Model 0's question, not of Model A's.
#
# Code structure mirrors Model A's continuous-predictor handling exactly
# (marginal main effect via emtrends, per-condition slopes via emtrends,
# simple slopes at -1SD/mean/+1SD) rather than Model 0's categorical-specific
# handling (revpairwise contrasts on a Yes/No factor), since severity is
# continuous the way BACE is, not binary the way reported_concern is.
#
# Random intercept only, matching every mixed model in this pipeline: two
# observations per participant cannot identify a random slope for ai_type.

if (!exists("SETUP_DONE")) {
  .p <- normalizePath(getwd(), winslash = "/", mustWork = TRUE)
  while (!file.exists(file.path(.p, "R", "_setup.R"))) {
    if (identical(dirname(.p), .p)) stop("Run from inside the repository.")
    .p <- dirname(.p)
  }
  source(file.path(.p, "R", "_setup.R"))
}
require_data()

message("04_model_severity")

emmeans::emm_options(lmer.df = "satterthwaite", lmerTest.limit = 5000, pbkrtest.limit = 5000)

SEVERITY_TERM <- c(
  distress     = "mhs_distress_c",
  interference = "mhs_interference_c"
)
SEVERITY_LABEL <- c(
  distress     = "Distress",
  interference = "Interference"
)

coef_rows <- list()
all_coef_rows <- list()
slope_rows <- list()
fit_rows <- list()
main_rows <- list()
condition_slope_rows <- list()

for (outcome in MODEL_OUTCOMES) {
  outcome_label <- ANALYSIS_SCALES[[outcome]]$label

  for (skey in names(SEVERITY_TERM)) {
    sterm <- SEVERITY_TERM[[skey]]
    slabel <- SEVERITY_LABEL[[skey]]

    model_vars <- c(outcome, "ai_type", sterm, ADJUSTMENT_COVARIATES, "participant_id")
    dat <- long[stats::complete.cases(long[, model_vars]), , drop = FALSE]

    form <- stats::as.formula(paste(
      outcome, "~ ai_type *", sterm, "+", paste(ADJUSTMENT_COVARIATES, collapse = " + "),
      "+ (1 | participant_id)"
    ))
    res <- fit_lmer(form, dat)
    fit <- res$fit

    fit_rows[[length(fit_rows) + 1L]] <- data.frame(
      outcome = outcome_label, outcome_key = outcome,
      severity_scale = slabel, severity_key = skey,
      n_observations = nrow(dat), n_participants = length(unique(dat$participant_id)),
      singular = is_singular(fit),
      messages = paste(unique(res$messages), collapse = "; "),
      stringsAsFactors = FALSE
    )
    if (is.null(fit)) next

    ct <- coefficient_table(fit, outcome = outcome_label, outcome_key = outcome,
                            severity_scale = slabel, severity_key = skey)
    interaction_term <- paste0("ai_typePurpose-built AI:", sterm)
    keep_terms <- c("ai_typePurpose-built AI", sterm, interaction_term)
    ct$effect <- c(
      "ai_typePurpose-built AI" = "Tool type (purpose-built - general)",
      "Interaction" = "Tool type x severity"
    )[ifelse(ct$term == interaction_term, "Interaction", ct$term)]
    ct$effect[ct$term == sterm] <- "Severity (simple effect, general-purpose AI only)"
    # Every term, including the intercept and the age/gender/education
    # covariates -- see 04_model_0.R's identical comment for why this is kept
    # separately from the focal-term table below.
    all_coef_rows[[length(all_coef_rows) + 1L]] <- ct
    coef_rows[[length(coef_rows) + 1L]] <- ct[ct$term %in% keep_terms, , drop = FALSE]

    # Marginal main effect, averaged equally over both ai_type levels via
    # emtrends -- same fix as Model 0's/Model A's own main effects, since
    # the raw sterm coefficient above is the simple effect among
    # general-purpose-AI ratings only.
    main_trend <- emmeans::emtrends(fit, ~1, var = sterm)
    main_trend_sm <- summary(main_trend, infer = c(TRUE, TRUE))
    main_rows[[length(main_rows) + 1L]] <- data.frame(
      outcome = outcome_label, outcome_key = outcome, severity_scale = slabel, severity_key = skey,
      estimate = main_trend_sm[[paste0(sterm, ".trend")]],
      ci95_low = main_trend_sm$lower.CL, ci95_high = main_trend_sm$upper.CL,
      t = main_trend_sm$t.ratio, df = main_trend_sm$df, p = main_trend_sm$p.value,
      stringsAsFactors = FALSE
    )

    # Severity slope WITHIN each ai_type condition separately.
    cond_trend <- emmeans::emtrends(fit, "ai_type", var = sterm)
    cond_trend_sm <- summary(cond_trend, infer = c(TRUE, TRUE))
    condition_slope_rows[[length(condition_slope_rows) + 1L]] <- data.frame(
      outcome = outcome_label, outcome_key = outcome, severity_scale = slabel, severity_key = skey,
      ai_type = as.character(cond_trend_sm$ai_type),
      estimate = cond_trend_sm[[paste0(sterm, ".trend")]],
      ci95_low = cond_trend_sm$lower.CL, ci95_high = cond_trend_sm$upper.CL,
      t = cond_trend_sm$t.ratio, df = cond_trend_sm$df, p = cond_trend_sm$p.value,
      stringsAsFactors = FALSE
    )

    # Simple slopes: the tool-type gap at low/typical/high severity
    # (-1SD, mean, +1SD).
    s_sd <- stats::sd(dat[[sterm]], na.rm = TRUE)
    at_vals <- stats::setNames(list(c(-s_sd, 0, s_sd)), sterm)
    spec_formula <- stats::as.formula(paste("~ai_type |", sterm))
    emm <- suppressMessages(emmeans::emmeans(fit, spec_formula, at = at_vals))
    slope <- emmeans::contrast(emm, "revpairwise")
    slope_ci <- as.data.frame(stats::confint(slope))
    slope_df <- as.data.frame(slope)
    slope_rows[[length(slope_rows) + 1L]] <- data.frame(
      outcome = outcome_label, outcome_key = outcome, severity_scale = slabel, severity_key = skey,
      severity_level = c("-1 SD", "Mean", "+1 SD"),
      estimate = slope_df$estimate, ci95_low = slope_ci$lower.CL, ci95_high = slope_ci$upper.CL,
      t = slope_df$t.ratio, df = slope_df$df, p = slope_df$p.value,
      stringsAsFactors = FALSE
    )
  }
}

model_severity_fits <- do.call(rbind, fit_rows)
model_severity_coefficients <- do.call(rbind, coef_rows)
model_severity_all_coefficients <- do.call(rbind, all_coef_rows)
model_severity_slopes <- do.call(rbind, slope_rows)
model_severity_main_effect <- do.call(rbind, main_rows)
model_severity_condition_slopes <- do.call(rbind, condition_slope_rows)

# ---- Multiplicity: BH within outcome, separately per effect -----------------

model_severity_coefficients$p_fdr <- NA_real_
families <- unique(model_severity_coefficients[, c("outcome", "effect")])
for (i in seq_len(nrow(families))) {
  mask <- model_severity_coefficients$outcome == families$outcome[i] &
    model_severity_coefficients$effect == families$effect[i]
  model_severity_coefficients$p_fdr[mask] <- stats::p.adjust(model_severity_coefficients$p[mask], method = P_ADJUST_METHOD)
}

model_severity_main_effect$p_fdr <- NA_real_
for (oc in unique(model_severity_main_effect$outcome)) {
  mask <- model_severity_main_effect$outcome == oc
  model_severity_main_effect$p_fdr[mask] <- stats::p.adjust(model_severity_main_effect$p[mask], method = P_ADJUST_METHOD)
}

model_severity_condition_slopes$p_fdr <- NA_real_
for (oc in unique(model_severity_condition_slopes$outcome)) {
  mask <- model_severity_condition_slopes$outcome == oc
  model_severity_condition_slopes$p_fdr[mask] <- stats::p.adjust(model_severity_condition_slopes$p[mask], method = P_ADJUST_METHOD)
}

write_result_csv(model_severity_fits, "04_model_severity_fit_summary")
write_result_csv(model_severity_coefficients, "04_model_severity_coefficients")
# Every term (intercept, age/gender/education covariates included) from every
# fit -- not multiplicity-corrected; see 04_model_0.R's identical note.
write_result_csv(model_severity_all_coefficients, "04_model_severity_coefficients_full")
write_result_csv(model_severity_slopes, "04_model_severity_simple_slopes")
write_result_csv(model_severity_main_effect, "04_model_severity_main_effect")
write_result_csv(model_severity_condition_slopes, "04_model_severity_condition_slopes")

# ---- Table: main effect (H2, confirmatory) and interaction (exploratory), combined ----
# Same rationale and group-header-row convention as Model 0's combined table
# (04_model_0.R): the marginal main effect (does severity relate to
# attitudes/intentions overall, averaged equally across tool types -- H2, the
# paper's confirmatory question) and the ai_type x severity interaction (does
# that relationship ALSO differ by tool type -- exploratory, per the Present
# Study section's treatment of general-purpose-vs-purpose-built comparisons) are
# genuinely different quantities -- an emtrends marginal slope vs. a raw
# interaction coefficient -- so they're kept as one table with two labelled
# blocks rather than either two separate tables or a naive merge into
# ordinary coefficient rows.

group_header <- function(label) {
  data.frame(Outcome = label, "Severity measure" = "", b = "", ci = "", t = "",
            df = "", p = "", r = "", check.names = FALSE, stringsAsFactors = FALSE)
}
effect_block <- function(rows) {
  data.frame(
    Outcome = rows$outcome, "Severity measure" = rows$severity_scale,
    b = fmt_num(rows$estimate, 2),
    ci = fmt_ci(rows$ci95_low, rows$ci95_high, 2),
    t = fmt_num(rows$t, 2), df = as.character(round(rows$df, 1)),
    p = fmt_p(rows$p_fdr),
    r = fmt_r(effect_r(rows$t, rows$df), 2),
    check.names = FALSE, stringsAsFactors = FALSE
  )
}

interaction_rows <- model_severity_coefficients[model_severity_coefficients$effect == "Tool type x severity", ]

write_apa_table(
  rbind(
    group_header("Marginal main effect"),
    effect_block(model_severity_main_effect),
    group_header("Interaction: does the effect differ by tool type?"),
    effect_block(interaction_rows)
  ),
  file = file.path(TEX_DIR, "model_severity.tex"),
  caption = "Does self-rated severity/distress relate to attitudes and intentions in general, and does that relationship differ by tool type?",
  label = "tab:model-severity",
  align = "llrcrrcr",
  header = c("Outcome", "Severity measure", "$b$", "95\\% CI", "$t$", "$df$", "$p$", "$r$"),
  note = paste0(
    "Marginal main effect: $b$ is the estimated slope of the severity item (1--10 ",
    "scale) on the outcome, averaged equally over general-purpose and purpose-built AI ",
    "ratings. Interaction: $b$ is the change in the purpose-built-minus-general gap per unit ",
    "increase in the severity item. $r$ is the effect size $t/\\sqrt{t^2+df}$. $p$ ",
    "values are Benjamini-Hochberg adjusted within outcome, separately within each ",
    "block, across the two severity measures."
  )
)

# No printed table for the severity slope within each tool-type condition, or
# for the tool-type gap at each severity level: both are decompositions of
# the ai_type x severity interaction above, sliced two different ways, and
# every one of those interactions is null. Printing either breakdown invites
# comparing which condition/level happens to clear p < .05 as evidence of a
# real difference, which the null interaction already rules out. The
# underlying numbers (with t/df) are still in
# 04_model_severity_condition_slopes.csv and
# 04_model_severity_simple_slopes.csv for anyone who wants them.

message("  fitted ", nrow(model_severity_fits), " models across ", length(MODEL_OUTCOMES),
        " outcomes x ", length(SEVERITY_TERM), " severity measures")
message("  main effect (BH-adjusted p < .05): ", {
  sig <- model_severity_main_effect[model_severity_main_effect$p_fdr < ALPHA, ]
  if (nrow(sig) == 0) "none" else paste(sprintf("%s / %s", sig$outcome, sig$severity_scale), collapse = "; ")
})
if (any(model_severity_fits$singular, na.rm = TRUE)) {
  message("  NOTE: singular fit in: ", paste(
    unique(paste(model_severity_fits$outcome[model_severity_fits$singular], model_severity_fits$severity_scale[model_severity_fits$singular])),
    collapse = ", "
  ))
}

# ---- Exploratory: does severity's effect depend on prior AI use? -------------
# Li, Peng & Rheu (2024) report that distress predicts chatbot-use intentions
# specifically AMONG those who have not yet used one. The H2 models above test
# severity marginally, which cannot speak to that conditional claim, so it is
# tested directly here:
#
#   outcome ~ ai_type + severity_c * ai_mh_use + covariates + (1 | participant_id)
#
# ai_type enters additively rather than interactively: the question is whether
# prior use moderates severity, and crossing all three would ask a different
# (three-way) question that this sample cannot support. The focal quantities
# are the severity x prior-use interaction and, because Li's claim is about
# non-users specifically, the severity slope within each prior-use group.

pu_interaction_rows <- list()
pu_slope_rows <- list()
pu_fit_rows <- list()

for (outcome in MODEL_OUTCOMES) {
  outcome_label <- ANALYSIS_SCALES[[outcome]]$label

  for (skey in names(SEVERITY_TERM)) {
    sterm <- SEVERITY_TERM[[skey]]
    slabel <- SEVERITY_LABEL[[skey]]

    model_vars <- c(outcome, "ai_type", sterm, "ai_mh_use", ADJUSTMENT_COVARIATES, "participant_id")
    dat <- long[stats::complete.cases(long[, model_vars]), , drop = FALSE]

    form <- stats::as.formula(paste(
      outcome, "~ ai_type +", sterm, "* ai_mh_use +",
      paste(ADJUSTMENT_COVARIATES, collapse = " + "), "+ (1 | participant_id)"
    ))
    res <- fit_lmer(form, dat)
    fit <- res$fit

    pu_fit_rows[[length(pu_fit_rows) + 1L]] <- data.frame(
      outcome = outcome_label, outcome_key = outcome,
      severity_scale = slabel, severity_key = skey,
      n_observations = nrow(dat), n_participants = length(unique(dat$participant_id)),
      singular = is_singular(fit),
      messages = paste(unique(res$messages), collapse = "; "),
      stringsAsFactors = FALSE
    )
    if (is.null(fit)) next

    ct <- coefficient_table(fit, outcome = outcome_label, outcome_key = outcome,
                            severity_scale = slabel, severity_key = skey)
    int_term <- paste0(sterm, ":ai_mh_useYes")
    pu_interaction_rows[[length(pu_interaction_rows) + 1L]] <-
      ct[ct$term == int_term, , drop = FALSE]

    trend <- emmeans::emtrends(fit, "ai_mh_use", var = sterm)
    trend_sm <- summary(trend, infer = c(TRUE, TRUE))
    pu_slope_rows[[length(pu_slope_rows) + 1L]] <- data.frame(
      outcome = outcome_label, outcome_key = outcome,
      severity_scale = slabel, severity_key = skey,
      ai_mh_use = as.character(trend_sm$ai_mh_use),
      estimate = trend_sm[[paste0(sterm, ".trend")]],
      ci95_low = trend_sm$lower.CL, ci95_high = trend_sm$upper.CL,
      t = trend_sm$t.ratio, df = trend_sm$df, p = trend_sm$p.value,
      stringsAsFactors = FALSE
    )
  }
}

model_severity_prior_use_fits <- do.call(rbind, pu_fit_rows)
model_severity_prior_use_interaction <- do.call(rbind, pu_interaction_rows)
model_severity_prior_use_slopes <- do.call(rbind, pu_slope_rows)

# BH within outcome across the two severity measures, separately for the
# interaction and the within-group slopes -- the same family structure the
# H2 models above use, applied to this separate set of fits.
model_severity_prior_use_interaction$p_fdr <- NA_real_
for (oc in unique(model_severity_prior_use_interaction$outcome)) {
  mask <- model_severity_prior_use_interaction$outcome == oc
  model_severity_prior_use_interaction$p_fdr[mask] <-
    stats::p.adjust(model_severity_prior_use_interaction$p[mask], method = P_ADJUST_METHOD)
}
model_severity_prior_use_slopes$p_fdr <- NA_real_
for (oc in unique(model_severity_prior_use_slopes$outcome)) {
  mask <- model_severity_prior_use_slopes$outcome == oc
  model_severity_prior_use_slopes$p_fdr[mask] <-
    stats::p.adjust(model_severity_prior_use_slopes$p[mask], method = P_ADJUST_METHOD)
}

write_result_csv(model_severity_prior_use_fits, "04_model_severity_prior_use_fit_summary")
write_result_csv(model_severity_prior_use_interaction, "04_model_severity_prior_use_interaction")
write_result_csv(model_severity_prior_use_slopes, "04_model_severity_prior_use_slopes")

pu_header <- function(label) {
  data.frame(Outcome = label, "Severity measure" = "", "Prior use" = "", b = "",
             ci = "", t = "", df = "", p = "", r = "",
             check.names = FALSE, stringsAsFactors = FALSE)
}
pu_block <- function(rows, group = rep("", nrow(rows))) {
  data.frame(
    Outcome = rows$outcome, "Severity measure" = rows$severity_scale,
    "Prior use" = group,
    b = fmt_num(rows$estimate, 2),
    ci = fmt_ci(rows$ci95_low, rows$ci95_high, 2),
    t = fmt_num(rows$t, 2), df = as.character(round(rows$df, 1)),
    p = fmt_p(rows$p_fdr),
    r = fmt_r(effect_r(rows$t, rows$df), 2),
    check.names = FALSE, stringsAsFactors = FALSE
  )
}

write_apa_table(
  rbind(
    pu_header("Interaction: does the severity effect differ by prior use?"),
    pu_block(model_severity_prior_use_interaction),
    pu_header("Severity slope within each prior-use group"),
    pu_block(model_severity_prior_use_slopes, model_severity_prior_use_slopes$ai_mh_use)
  ),
  file = file.path(TEX_DIR, "model_severity_prior_use.tex"),
  caption = paste0("Does the relationship between symptom severity and attitudes ",
                   "or intentions depend on prior use of generative AI for one's ",
                   "own mental health?"),
  label = "tab:model-severity-prior-use",
  align = "lllrcrrcr",
  header = c("Outcome", "Severity measure", "Prior use", "$b$", "95\\% CI",
             "$t$", "$df$", "$p$", "$r$"),
  note = paste0(
    "Prior use = prior use of generative AI for one's own mental health. ",
    "Interaction: $b$ is the change in the severity slope when prior use is Yes ",
    "rather than No. Slopes: $b$ is the estimated slope of the severity item ",
    "(1--10 scale) within that group. $r$ is the effect size $t/\\sqrt{t^2+df}$. ",
    "$p$ values are Benjamini-Hochberg adjusted within outcome, separately within ",
    "each block, across the two severity measures."
  )
)

message("  prior-use moderation: fitted ", nrow(model_severity_prior_use_fits), " models")
message("  severity x prior use (BH-adjusted p < .05): ", {
  sig <- model_severity_prior_use_interaction[model_severity_prior_use_interaction$p_fdr < ALPHA, ]
  if (nrow(sig) == 0) "none" else paste(sprintf("%s / %s", sig$outcome, sig$severity_scale), collapse = "; ")
})
