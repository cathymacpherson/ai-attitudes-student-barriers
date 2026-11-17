# Model 0: does having a mental health concern, having sought professional
# support, or having an unmet need for support relate to attitudes and
# intentions toward AI mental health tools -- i.e. do people whose care needs
# went unmet turn toward AI as an alternative? This is the paper's primary
# question about mental health and barriers to care (H1); whether it ALSO
# changes the general-vs-purpose-built preference gap (moderation) is exploratory,
# not a hypothesis this paper tests -- see the note on the main-effect
# estimate below.
#
#   outcome ~ ai_type * predictor + age_c + gender_adj + education_c
#             + (1 | participant_id)
#
# Three predictors, each its own model (same reasoning as Model A's three
# BACE components: entering them together would answer a different, muddier
# question):
#   reported_concern -- ever had a mental health concern (full sample; the
#     only one of the three not gated behind the concern skip-logic, so the
#     only one that can use everyone).
#   sought_support    -- ever received an assessment/treatment for it,
#     current or past (concern-reporters only).
#   unmet_need        -- ever wanted/considered support but didn't or
#     couldn't get it (concern-reporters only; respondents who preferred not
#     to say on mhs_seek are excluded).
# Per-predictor n grows with each sample refresh -- see
# 04_model_0_fit_summary.csv for the current counts rather than a number
# fixed at whatever n this comment was last edited at.
#
# sought_support and unmet_need are NOT mutually exclusive -- a substantial
# share of respondents who sought support also report an unmet need (e.g.
# wanting more than they are currently receiving; see the note on
# model_0.tex for the current overlap count), which is why they
# are two separate binary predictors rather than one combined category --
# folding them together would force an arbitrary priority ordering onto a real,
# substantial overlap. See 01_load_prepare.R for the derivation.
#
# ai_type is within-participant; each predictor is a purely between-
# participant characteristic, so no within/between decomposition is needed,
# the same as Model A. Random intercept only, matching every mixed model in
# this pipeline: two observations per participant cannot identify a random
# slope for ai_type.
#
# The model formula still includes the ai_type x predictor interaction, so
# that the (exploratory) moderation question can be tested from the same fit
# without double-fitting -- but with that interaction present, the raw
# "predictor" coefficient is the simple effect AMONG GENERAL-PURPOSE-AI
# RATINGS ONLY (ai_type's reference level), not an overall effect. The
# headline main-effect estimate is instead the emmeans marginal contrast of
# the predictor, averaged equally over both ai_type levels -- the properly
# population-averaged quantity, which is what "does this relate to AI
# attitudes in general" actually asks. BH-corrected within outcome,
# separately for each of the three families of tests (main effect, ai_type
# effect, interaction).

if (!exists("SETUP_DONE")) {
  .p <- normalizePath(getwd(), winslash = "/", mustWork = TRUE)
  while (!file.exists(file.path(.p, "R", "_setup.R"))) {
    if (identical(dirname(.p), .p)) stop("Run from inside the repository.")
    .p <- dirname(.p)
  }
  source(file.path(.p, "R", "_setup.R"))
}
require_data()

message("04_model_0")

emmeans::emm_options(lmer.df = "satterthwaite", lmerTest.limit = 5000, pbkrtest.limit = 5000)

CONCERN_PREDICTORS <- list(
  concern = list(var = "reported_concern", label = "Reported a mental health concern"),
  sought  = list(var = "sought_support",   label = "Sought professional support"),
  unmet   = list(var = "unmet_need",       label = "Unmet need for support")
)

main_eff_rows <- list()
coef0_rows <- list()
all_coef0_rows <- list()
slope0_rows <- list()
fit0_rows <- list()

for (outcome in MODEL_OUTCOMES) {
  outcome_label <- ANALYSIS_SCALES[[outcome]]$label

  for (pkey in names(CONCERN_PREDICTORS)) {
    pvar <- CONCERN_PREDICTORS[[pkey]]$var
    plabel <- CONCERN_PREDICTORS[[pkey]]$label

    model_vars <- c(outcome, "ai_type", pvar, ADJUSTMENT_COVARIATES, "participant_id")
    dat <- long[stats::complete.cases(long[, model_vars]), , drop = FALSE]
    dat[[pvar]] <- droplevels(dat[[pvar]])

    form <- stats::as.formula(paste(
      outcome, "~ ai_type *", pvar, "+", paste(ADJUSTMENT_COVARIATES, collapse = " + "),
      "+ (1 | participant_id)"
    ))
    res <- fit_lmer(form, dat)
    fit <- res$fit

    fit0_rows[[length(fit0_rows) + 1L]] <- data.frame(
      outcome = outcome_label, outcome_key = outcome,
      predictor = plabel, predictor_key = pkey,
      n_observations = nrow(dat), n_participants = length(unique(dat$participant_id)),
      singular = is_singular(fit),
      messages = paste(unique(res$messages), collapse = "; "),
      stringsAsFactors = FALSE
    )
    if (is.null(fit)) next

    main_term <- paste0(pvar, "Yes")
    interaction_term <- paste0("ai_typePurpose-built AI:", main_term)
    keep_terms <- c("ai_typePurpose-built AI", main_term, interaction_term)

    ct <- coefficient_table(fit, outcome = outcome_label, outcome_key = outcome,
                            predictor = plabel, predictor_key = pkey)
    ct$effect <- c(
      "ai_typePurpose-built AI" = "Tool type (purpose-built - general)",
      "Interaction" = "Tool type x predictor"
    )[ifelse(ct$term == interaction_term, "Interaction", ct$term)]
    ct$effect[ct$term == main_term] <- "Predictor (simple effect, general-purpose AI only)"
    # Every term, including the intercept and the age/gender/education
    # covariates -- discarded from coef0_rows (the focal-term table below)
    # but kept here so covariate coefficients aren't silently lost, even
    # though the printed table only shows a subset.
    all_coef0_rows[[length(all_coef0_rows) + 1L]] <- ct
    coef0_rows[[length(coef0_rows) + 1L]] <- ct[ct$term %in% keep_terms, , drop = FALSE]

    # Headline main effect: the predictor's marginal contrast (Yes vs No),
    # averaged equally over both ai_type levels via emmeans, rather than the
    # ai_type-reference-only coefficient above.
    main_emm <- suppressMessages(emmeans::emmeans(fit, stats::as.formula(paste("~", pvar))))
    main_contrast <- emmeans::contrast(main_emm, "revpairwise")
    main_ci <- as.data.frame(stats::confint(main_contrast))
    main_df <- as.data.frame(main_contrast)
    main_eff_rows[[length(main_eff_rows) + 1L]] <- data.frame(
      outcome = outcome_label, outcome_key = outcome, predictor = plabel, predictor_key = pkey,
      estimate = main_df$estimate, ci95_low = main_ci$lower.CL, ci95_high = main_ci$upper.CL,
      t = main_df$t.ratio, df = main_df$df, p = main_df$p.value,
      stringsAsFactors = FALSE
    )

    # Purpose-built-vs-general gap at each level of the (binary) predictor -- the
    # two-level analogue of Model A's -1SD/mean/+1SD simple slopes; there is
    # no "typical level" to interpolate since the predictor only has two
    # observed levels.
    spec_formula <- stats::as.formula(paste("~ai_type |", pvar))
    emm <- suppressMessages(emmeans::emmeans(fit, spec_formula))
    slope <- emmeans::contrast(emm, "revpairwise")
    slope_ci <- as.data.frame(stats::confint(slope))
    slope_df <- as.data.frame(slope)
    slope0_rows[[length(slope0_rows) + 1L]] <- data.frame(
      outcome = outcome_label, outcome_key = outcome, predictor = plabel, predictor_key = pkey,
      predictor_level = as.character(slope_df[[pvar]]),
      estimate = slope_df$estimate, ci95_low = slope_ci$lower.CL, ci95_high = slope_ci$upper.CL,
      t = slope_df$t.ratio, df = slope_df$df, p = slope_df$p.value,
      stringsAsFactors = FALSE
    )
  }
}

model_0_fits <- do.call(rbind, fit0_rows)
model_0_main_effects <- do.call(rbind, main_eff_rows)
model_0_coefficients <- do.call(rbind, coef0_rows)
model_0_all_coefficients <- do.call(rbind, all_coef0_rows)
model_0_slopes <- do.call(rbind, slope0_rows)

# ---- Multiplicity: BH within outcome, separately per effect -----------------

model_0_main_effects$p_fdr <- NA_real_
for (oc in unique(model_0_main_effects$outcome)) {
  mask <- model_0_main_effects$outcome == oc
  model_0_main_effects$p_fdr[mask] <- stats::p.adjust(model_0_main_effects$p[mask], method = P_ADJUST_METHOD)
}

model_0_coefficients$p_fdr <- NA_real_
families <- unique(model_0_coefficients[, c("outcome", "effect")])
for (i in seq_len(nrow(families))) {
  mask <- model_0_coefficients$outcome == families$outcome[i] &
    model_0_coefficients$effect == families$effect[i]
  model_0_coefficients$p_fdr[mask] <- stats::p.adjust(model_0_coefficients$p[mask], method = P_ADJUST_METHOD)
}

write_result_csv(model_0_fits, "04_model_0_fit_summary")
write_result_csv(model_0_main_effects, "04_model_0_main_effects")
write_result_csv(model_0_coefficients, "04_model_0_coefficients")
# Every term (intercept, age/gender/education covariates included) from every
# fit -- not multiplicity-corrected, since covariates aren't part of any
# family-of-tests here; for anyone checking what the adjustment covariates
# actually did, since they're never printed in a manuscript table.
write_result_csv(model_0_all_coefficients, "04_model_0_coefficients_full")
write_result_csv(model_0_slopes, "04_model_0_simple_slopes")

# ---- Table: main effect (H1, confirmatory) and interaction (exploratory), combined ----
# One table, two labelled blocks, rather than two separate tables: the
# marginal main effect (does concern/treatment-seeking relate to
# attitudes/intentions overall, averaged equally across general-purpose and
# purpose-built ratings -- H1, the paper's confirmatory question) and the ai_type x
# predictor interaction (does that relationship ALSO differ by tool type --
# exploratory, per the Present Study section's treatment of general-purpose-
# vs-purpose-built comparisons). Kept as one block-labelled table rather than a naive merge
# into a single generic coefficient table: the two blocks are genuinely
# different quantities (an emmeans marginal contrast vs. a raw interaction
# coefficient), and collapsing them into ordinary coefficient rows would risk
# a reader mistaking the interaction row for the population-averaged effect,
# or vice versa. The group-header-row convention matches the demographic
# tables' own block-labelling (03_descriptives.R).

group_header <- function(label) {
  data.frame(Outcome = label, Predictor = "", b = "", ci = "", t = "", df = "",
            p = "", r = "", check.names = FALSE, stringsAsFactors = FALSE)
}
effect_block <- function(rows) {
  data.frame(
    Outcome = rows$outcome, Predictor = rows$predictor,
    b = fmt_num(rows$estimate, 2),
    ci = fmt_ci(rows$ci95_low, rows$ci95_high, 2),
    t = fmt_num(rows$t, 2), df = as.character(round(rows$df, 1)),
    p = fmt_p(rows$p_fdr),
    r = fmt_r(effect_r(rows$t, rows$df), 2),
    check.names = FALSE, stringsAsFactors = FALSE
  )
}

interaction0_rows <- model_0_coefficients[model_0_coefficients$effect == "Tool type x predictor", ]

write_apa_table(
  rbind(
    group_header("Marginal main effect"),
    effect_block(model_0_main_effects),
    group_header("Interaction: does the effect differ by tool type?"),
    effect_block(interaction0_rows)
  ),
  file = file.path(TEX_DIR, "model_0.tex"),
  caption = "Does concern or treatment-seeking history relate to attitudes and intentions toward AI mental health tools, and does that relationship differ by tool type?",
  label = "tab:model-0",
  align = "llrcrrcrr",
  header = c("Outcome", "Predictor", "$b$", "95\\% CI", "$t$", "$df$", "$p$", "$r$"),
  note = paste0(
    "Marginal main effect: $b$ is the estimated marginal difference (Yes minus No) in ",
    "scale points (1--7), averaged equally over general-purpose and purpose-built AI ratings. ",
    "Interaction: $b$ is the change in the purpose-built-minus-general gap when the predictor ",
    "is Yes rather than No. $r$ is the effect size $t/\\sqrt{t^2+df}$. $p$ values are ",
    "Benjamini-Hochberg adjusted within outcome, separately within each block, across ",
    "the three predictors."
  )
)

# No printed table for the purpose-built-vs-general gap at each predictor level:
# every ai_type x predictor interaction above is decisively null (p = .797,
# .879), so a per-subgroup breakdown invites exactly the fallacy the null
# interaction rules out -- a reader comparing which subgroup's gap happens to
# clear p < .05 and concluding the gap differs by group, when the interaction
# test already says it doesn't. The underlying numbers are still available in
# 04_model_0_simple_slopes.csv (written above) for anyone who wants them.

message("  fitted ", nrow(model_0_fits), " models across ", length(MODEL_OUTCOMES),
        " outcomes x ", length(CONCERN_PREDICTORS), " predictors")
message("  main effects (BH-adjusted p < .05): ", {
  sig <- model_0_main_effects[model_0_main_effects$p_fdr < ALPHA, ]
  if (nrow(sig) == 0) "none" else paste(sprintf("%s / %s", sig$outcome, sig$predictor), collapse = "; ")
})
if (any(model_0_fits$singular, na.rm = TRUE)) {
  message("  NOTE: singular fit in: ", paste(
    unique(paste(model_0_fits$outcome[model_0_fits$singular], model_0_fits$predictor[model_0_fits$singular])),
    collapse = ", "
  ))
}

# ---- Exploratory extension of H1: prior GenAI use for own mental health -----
#
# Same model structure as the three concern/treatment-seeking predictors
# above (ai_type * predictor + age_c + gender_adj + education_c, by-participant
# random intercept), but a separate predictor and a separate multiplicity
# family, per the Data Analysis section: this is a single predictor tested
# once per outcome, not one of the three CONCERN_PREDICTORS, so it is
# BH-adjusted across the two outcomes alone -- not pooled with the three
# concern/treatment-seeking predictors' within-outcome family above -- and
# reported in its own table rather than as a fourth row in model_0.tex.
#
# ai_mh_use ("prior use of generative AI for one's own mental health") is not
# gated behind the concern skip-logic (see 01_load_prepare.R), so this model
# uses the full sample, like reported_concern above.

PRIOR_AI_VAR <- "ai_mh_use"
PRIOR_AI_LABEL <- "Has used GenAI for own mental health (vs not)"

prior_fit_rows <- list()
prior_main_rows <- list()
prior_coef_rows <- list()
prior_all_coef_rows <- list()
prior_slope_rows <- list()

for (outcome in MODEL_OUTCOMES) {
  outcome_label <- ANALYSIS_SCALES[[outcome]]$label

  model_vars <- c(outcome, "ai_type", PRIOR_AI_VAR, ADJUSTMENT_COVARIATES, "participant_id")
  dat <- long[stats::complete.cases(long[, model_vars]), , drop = FALSE]
  dat[[PRIOR_AI_VAR]] <- droplevels(dat[[PRIOR_AI_VAR]])

  form <- stats::as.formula(paste(
    outcome, "~ ai_type *", PRIOR_AI_VAR, "+", paste(ADJUSTMENT_COVARIATES, collapse = " + "),
    "+ (1 | participant_id)"
  ))
  res <- fit_lmer(form, dat)
  fit <- res$fit

  prior_fit_rows[[length(prior_fit_rows) + 1L]] <- data.frame(
    outcome = outcome_label, outcome_key = outcome,
    predictor = PRIOR_AI_LABEL,
    n_observations = nrow(dat), n_participants = length(unique(dat$participant_id)),
    singular = is_singular(fit),
    messages = paste(unique(res$messages), collapse = "; "),
    stringsAsFactors = FALSE
  )
  if (is.null(fit)) next

  main_term <- paste0(PRIOR_AI_VAR, "Yes")
  interaction_term <- paste0("ai_typePurpose-built AI:", main_term)
  keep_terms <- c("ai_typePurpose-built AI", main_term, interaction_term)

  ct <- coefficient_table(fit, outcome = outcome_label, outcome_key = outcome,
                          predictor = PRIOR_AI_LABEL, predictor_key = "prior_ai_use")
  ct$effect <- c(
    "ai_typePurpose-built AI" = "Tool type (purpose-built - general)",
    "Interaction" = "Tool type x predictor"
  )[ifelse(ct$term == interaction_term, "Interaction", ct$term)]
  ct$effect[ct$term == main_term] <- "Predictor (simple effect, general-purpose AI only)"
  prior_all_coef_rows[[length(prior_all_coef_rows) + 1L]] <- ct
  prior_coef_rows[[length(prior_coef_rows) + 1L]] <- ct[ct$term %in% keep_terms, , drop = FALSE]

  # Headline main effect: the predictor's marginal contrast (Yes vs No),
  # averaged equally over both ai_type levels, exactly as for the three
  # concern/treatment-seeking predictors above.
  main_emm <- suppressMessages(emmeans::emmeans(fit, stats::as.formula(paste("~", PRIOR_AI_VAR))))
  main_contrast <- emmeans::contrast(main_emm, "revpairwise")
  main_ci <- as.data.frame(stats::confint(main_contrast))
  main_df <- as.data.frame(main_contrast)
  prior_main_rows[[length(prior_main_rows) + 1L]] <- data.frame(
    outcome = outcome_label, outcome_key = outcome, predictor = PRIOR_AI_LABEL,
    estimate = main_df$estimate, ci95_low = main_ci$lower.CL, ci95_high = main_ci$upper.CL,
    t = main_df$t.ratio, df = main_df$df, p = main_df$p.value,
    stringsAsFactors = FALSE
  )

  # Purpose-built-vs-general gap at each level of prior use, the same two-level
  # decomposition as CONCERN_PREDICTORS' simple slopes above.
  spec_formula <- stats::as.formula(paste("~ai_type |", PRIOR_AI_VAR))
  emm <- suppressMessages(emmeans::emmeans(fit, spec_formula))
  slope <- emmeans::contrast(emm, "revpairwise")
  slope_ci <- as.data.frame(stats::confint(slope))
  slope_df <- as.data.frame(slope)
  prior_slope_rows[[length(prior_slope_rows) + 1L]] <- data.frame(
    outcome = outcome_label, outcome_key = outcome, predictor = PRIOR_AI_LABEL,
    predictor_level = as.character(slope_df[[PRIOR_AI_VAR]]),
    estimate = slope_df$estimate, ci95_low = slope_ci$lower.CL, ci95_high = slope_ci$upper.CL,
    t = slope_df$t.ratio, df = slope_df$df, p = slope_df$p.value,
    stringsAsFactors = FALSE
  )
}

model_0_prior_ai_fits <- do.call(rbind, prior_fit_rows)
model_0_prior_ai_main_effects <- do.call(rbind, prior_main_rows)
model_0_prior_ai_coefficients <- do.call(rbind, prior_coef_rows)
model_0_prior_ai_all_coefficients <- do.call(rbind, prior_all_coef_rows)
model_0_prior_ai_slopes <- do.call(rbind, prior_slope_rows)

# BH across the two outcomes, separately for the main effect and the
# interaction -- two independent two-member families, not the three-predictor,
# within-outcome families used for CONCERN_PREDICTORS above.
model_0_prior_ai_main_effects$p_fdr <- stats::p.adjust(
  model_0_prior_ai_main_effects$p, method = P_ADJUST_METHOD
)
model_0_prior_ai_coefficients$p_fdr <- NA_real_
interaction_prior_mask <- model_0_prior_ai_coefficients$effect == "Tool type x predictor"
model_0_prior_ai_coefficients$p_fdr[interaction_prior_mask] <- stats::p.adjust(
  model_0_prior_ai_coefficients$p[interaction_prior_mask], method = P_ADJUST_METHOD
)

write_result_csv(model_0_prior_ai_fits, "04_model_0_prior_ai_use_fit_summary")
write_result_csv(model_0_prior_ai_main_effects, "04_model_0_prior_ai_use_main_effects")
write_result_csv(model_0_prior_ai_coefficients, "04_model_0_prior_ai_use_coefficients")
write_result_csv(model_0_prior_ai_all_coefficients, "04_model_0_prior_ai_use_coefficients_full")
write_result_csv(model_0_prior_ai_slopes, "04_model_0_prior_ai_use_simple_slopes")

write_apa_table(
  rbind(
    group_header("Marginal main effect"),
    effect_block(model_0_prior_ai_main_effects),
    group_header("Interaction: does the effect differ by tool type?"),
    effect_block(model_0_prior_ai_coefficients[interaction_prior_mask, ])
  ),
  file = file.path(TEX_DIR, "model_0_prior_ai_use.tex"),
  caption = paste0(
    "Exploratory extension of H1: does prior use of generative AI for one's ",
    "own mental health relate to attitudes and intentions toward AI mental ",
    "health tools, and does that relationship differ by tool type?"
  ),
  label = "tab:model-0-prior-ai-use",
  align = "llrcrrcrr",
  header = c("Outcome", "Predictor", "$b$", "95\\% CI", "$t$", "$df$", "$p$", "$r$"),
  note = paste0(
    "Marginal main effect: $b$ is the estimated marginal difference (Yes minus No) in ",
    "scale points (1--7), averaged equally over general-purpose and purpose-built AI ratings. ",
    "Interaction: $b$ is the change in the purpose-built-minus-general gap when the predictor ",
    "is Yes rather than No. $r$ is the effect size $t/\\sqrt{t^2+df}$. $p$ values are ",
    "Benjamini-Hochberg adjusted across the two outcomes, for the main effect and ",
    "interaction separately."
  )
)

message("  prior GenAI use for own mental health: fitted ", nrow(model_0_prior_ai_fits),
        " models across ", length(MODEL_OUTCOMES), " outcomes")
message("  prior GenAI use main effects (BH-adjusted p < .05): ", {
  sig <- model_0_prior_ai_main_effects[model_0_prior_ai_main_effects$p_fdr < ALPHA, ]
  if (nrow(sig) == 0) "none" else paste(sig$outcome, collapse = "; ")
})
if (any(model_0_prior_ai_fits$singular, na.rm = TRUE)) {
  message("  NOTE: singular fit in: ", paste(
    model_0_prior_ai_fits$outcome[model_0_prior_ai_fits$singular], collapse = ", "
  ))
}
