# Model A: does barrier-to-care severity relate to -- or change the
# general-vs-purpose-built gap in -- attitudes towards, and intentions to use, AI
# mental health tools?
#
#   outcome ~ ai_type * bace_component + age_c + gender_adj + education_c
#             + (1 | participant_id)
#
# Scoped to MODEL_A_OUTCOMES (attitudes, intentions -- see 00_config.R), the
# same two outcomes Model 0/severity, the figures, power simulation and
# diagnostics focus on.
#
# ai_type is within-participant (everyone rates both tools); each BACE
# component is a purely between-participant score (barriers to care are not
# tool-specific), so no within/between decomposition is needed.
#
# The marginal BACE main effect -- not the interaction -- is the confirmatory
# hypothesis test (H3: stigma; H4: non-stigma-related; BACE total under Aim
# 3 generally): the hypotheses are all stated as "X relates to
# attitudes/intentions [towards both tool types]", not as claims about tool
# type itself. The ai_type x BACE interaction is exploratory (no prior
# research to hypothesise a direction from). Six BACE components (total,
# stigma, practical, practical's exploratory instrumental/attitudinal split,
# and stigma's exploratory label-avoidance subset -- see BACE_SUBSCALES in
# 00_config.R) are run in parallel per outcome, BH-corrected within outcome,
# separately for each family of tests, so a family only ever competes with
# itself.
#
# Random intercept only: two observations per participant cannot identify a
# random slope for ai_type.

if (!exists("SETUP_DONE")) {
  .p <- normalizePath(getwd(), winslash = "/", mustWork = TRUE)
  while (!file.exists(file.path(.p, "R", "_setup.R"))) {
    if (identical(dirname(.p), .p)) stop("Run from inside the repository.")
    .p <- dirname(.p)
  }
  source(file.path(.p, "R", "_setup.R"))
}
require_data()

message("04_model_a")

emmeans::emm_options(lmer.df = "satterthwaite", lmerTest.limit = 5000, pbkrtest.limit = 5000)

BACE_TERM <- c(
  total = "bace_total_c", stigma = "bace_stigma_c", practical = "bace_practical_c",
  instrumental = "bace_instrumental_c", attitudinal = "bace_attitudinal_c",
  label_avoidance = "bace_label_avoidance_c"
)

coef_rows <- list()
all_coef_rows <- list()
slope_rows <- list()
fit_rows <- list()
main_bace_rows <- list()
condition_slope_rows <- list()

for (outcome in MODEL_A_OUTCOMES) {
  outcome_label <- ANALYSIS_SCALES[[outcome]]$label

  for (bkey in names(BACE_SUBSCALES)) {
    bterm <- BACE_TERM[[bkey]]
    blabel <- BACE_SUBSCALES[[bkey]]$label

    model_vars <- c(outcome, "ai_type", bterm, ADJUSTMENT_COVARIATES, "participant_id")
    dat <- long[stats::complete.cases(long[, model_vars]), , drop = FALSE]

    form <- stats::as.formula(paste(
      outcome, "~ ai_type *", bterm, "+", paste(ADJUSTMENT_COVARIATES, collapse = " + "),
      "+ (1 | participant_id)"
    ))
    res <- fit_lmer(form, dat)
    fit <- res$fit

    fit_rows[[length(fit_rows) + 1L]] <- data.frame(
      outcome = outcome_label, outcome_key = outcome,
      bace_scale = blabel, bace_key = bkey,
      n_observations = nrow(dat), n_participants = length(unique(dat$participant_id)),
      singular = is_singular(fit),
      messages = paste(unique(res$messages), collapse = "; "),
      stringsAsFactors = FALSE
    )
    if (is.null(fit)) next

    ct <- coefficient_table(fit, outcome = outcome_label, outcome_key = outcome,
                            bace_scale = blabel, bace_key = bkey)
    interaction_term <- paste0("ai_typePurpose-built AI:", bterm)
    keep_terms <- c("ai_typePurpose-built AI", bterm, interaction_term)
    ct$effect <- c(
      "ai_typePurpose-built AI" = "Tool type (purpose-built - general)",
      "Interaction" = "Tool type x BACE"
    )[ifelse(ct$term == interaction_term, "Interaction", ct$term)]
    ct$effect[ct$term == bterm] <- "BACE (simple effect, general-purpose AI only)"
    # Every term, including the intercept and the age/gender/education
    # covariates -- see 04_model_0.R's identical comment for why this is kept
    # separately from the focal-term table below.
    all_coef_rows[[length(all_coef_rows) + 1L]] <- ct
    coef_rows[[length(coef_rows) + 1L]] <- ct[ct$term %in% keep_terms, , drop = FALSE]

    # Does BACE relate to the outcome AT ALL, regardless of tool type? With
    # the interaction in the model, the raw bterm coefficient above is the
    # simple effect among general-purpose-AI ratings only -- the marginal
    # effect, averaged equally over both ai_type levels via emtrends, is the
    # properly population-averaged answer to "does barrier severity relate
    # to attitudes/intentions in general" (same fix as Model 0's main
    # effects; see 04_model_0.R).
    main_trend <- emmeans::emtrends(fit, ~1, var = bterm)
    main_trend_sm <- summary(main_trend, infer = c(TRUE, TRUE))
    main_bace_rows[[length(main_bace_rows) + 1L]] <- data.frame(
      outcome = outcome_label, outcome_key = outcome, bace_scale = blabel, bace_key = bkey,
      estimate = main_trend_sm[[paste0(bterm, ".trend")]],
      ci95_low = main_trend_sm$lower.CL, ci95_high = main_trend_sm$upper.CL,
      t = main_trend_sm$t.ratio, df = main_trend_sm$df, p = main_trend_sm$p.value,
      stringsAsFactors = FALSE
    )

    # BACE slope WITHIN each ai_type condition separately -- the complementary
    # decomposition of the same interaction to the simple-slopes table below:
    # that table fixes a BACE level and asks how big the general-vs-purpose-built
    # gap is; this asks, within general-purpose ratings alone and within
    # purpose-built ratings alone, how strongly BACE predicts the outcome.
    cond_trend <- emmeans::emtrends(fit, "ai_type", var = bterm)
    cond_trend_sm <- summary(cond_trend, infer = c(TRUE, TRUE))
    condition_slope_rows[[length(condition_slope_rows) + 1L]] <- data.frame(
      outcome = outcome_label, outcome_key = outcome, bace_scale = blabel, bace_key = bkey,
      ai_type = as.character(cond_trend_sm$ai_type),
      estimate = cond_trend_sm[[paste0(bterm, ".trend")]],
      ci95_low = cond_trend_sm$lower.CL, ci95_high = cond_trend_sm$upper.CL,
      t = cond_trend_sm$t.ratio, df = cond_trend_sm$df, p = cond_trend_sm$p.value,
      stringsAsFactors = FALSE
    )

    # Simple slopes: the tool-type gap at low/typical/high BACE (-1SD, mean,
    # +1SD), so the interaction's practical meaning doesn't require reading a
    # raw regression coefficient on a 0-3 scale.
    b_sd <- stats::sd(dat[[bterm]], na.rm = TRUE)
    at_vals <- stats::setNames(list(c(-b_sd, 0, b_sd)), bterm)
    spec_formula <- stats::as.formula(paste("~ai_type |", bterm))
    emm <- suppressMessages(emmeans::emmeans(fit, spec_formula, at = at_vals))
    slope <- emmeans::contrast(emm, "revpairwise")
    slope_ci <- as.data.frame(stats::confint(slope))
    slope_df <- as.data.frame(slope)
    slope_rows[[length(slope_rows) + 1L]] <- data.frame(
      outcome = outcome_label, outcome_key = outcome, bace_scale = blabel, bace_key = bkey,
      bace_level = c("-1 SD", "Mean", "+1 SD"),
      estimate = slope_df$estimate, ci95_low = slope_ci$lower.CL, ci95_high = slope_ci$upper.CL,
      t = slope_df$t.ratio, df = slope_df$df, p = slope_df$p.value,
      stringsAsFactors = FALSE
    )
  }
}

model_a_fits <- do.call(rbind, fit_rows)
model_a_coefficients <- do.call(rbind, coef_rows)
model_a_all_coefficients <- do.call(rbind, all_coef_rows)
model_a_slopes <- do.call(rbind, slope_rows)
model_a_main_effect <- do.call(rbind, main_bace_rows)
model_a_condition_slopes <- do.call(rbind, condition_slope_rows)

# core (total/stigma/practical -- published, hypothesis-driven) vs.
# exploratory (instrumental/attitudinal/label_avoidance -- our own
# regroupings) components are corrected as two SEPARATE families, not pooled
# into one family of six: a confirmatory test shouldn't be diluted by, or
# dilute, a post-hoc one. See BACE_SUBSCALES in 00_config.R for which is
# which.
BACE_EXPLORATORY <- vapply(BACE_SUBSCALES, function(s) isTRUE(s$exploratory), logical(1))

# Printed tables below use short_label ("Total", "Stigma-related", ...)
# instead of the bace_scale column's full label ("BACE total", ...): the
# "BACE scale" column header and the core/exploratory table split already
# say what these are, so repeating "BACE"/"(exploratory)" on every row is
# redundant -- same convention as bace_subscales.tex (r2/R/02_reliability.R).
# bace_scale itself (full label) is left alone since the CSVs it feeds are
# meant to stand on their own.
BACE_SHORT_LABEL <- setNames(vapply(BACE_SUBSCALES, function(s) s$short_label, character(1)),
                             names(BACE_SUBSCALES))
model_a_fits$exploratory <- BACE_EXPLORATORY[model_a_fits$bace_key]
model_a_coefficients$exploratory <- BACE_EXPLORATORY[model_a_coefficients$bace_key]
model_a_slopes$exploratory <- BACE_EXPLORATORY[model_a_slopes$bace_key]
model_a_main_effect$exploratory <- BACE_EXPLORATORY[model_a_main_effect$bace_key]
model_a_condition_slopes$exploratory <- BACE_EXPLORATORY[model_a_condition_slopes$bace_key]

# ---- Multiplicity: BH within outcome, separately per effect, separately for
# core vs. exploratory components ---------------------------------------------

model_a_coefficients$p_fdr <- NA_real_
families <- unique(model_a_coefficients[, c("outcome", "effect", "exploratory")])
for (i in seq_len(nrow(families))) {
  mask <- model_a_coefficients$outcome == families$outcome[i] &
    model_a_coefficients$effect == families$effect[i] &
    model_a_coefficients$exploratory == families$exploratory[i]
  model_a_coefficients$p_fdr[mask] <- stats::p.adjust(model_a_coefficients$p[mask], method = P_ADJUST_METHOD)
}

model_a_main_effect$p_fdr <- NA_real_
families <- unique(model_a_main_effect[, c("outcome", "exploratory")])
for (i in seq_len(nrow(families))) {
  mask <- model_a_main_effect$outcome == families$outcome[i] &
    model_a_main_effect$exploratory == families$exploratory[i]
  model_a_main_effect$p_fdr[mask] <- stats::p.adjust(model_a_main_effect$p[mask], method = P_ADJUST_METHOD)
}

# BACE x ai_type condition: within outcome, across the (now three, not six)
# BACE components in that family x 2 conditions -- its own family, since it
# is a different question (does BACE predict within this condition alone)
# from both the interaction test above and the marginal main effect just
# above.
model_a_condition_slopes$p_fdr <- NA_real_
families <- unique(model_a_condition_slopes[, c("outcome", "exploratory")])
for (i in seq_len(nrow(families))) {
  mask <- model_a_condition_slopes$outcome == families$outcome[i] &
    model_a_condition_slopes$exploratory == families$exploratory[i]
  model_a_condition_slopes$p_fdr[mask] <- stats::p.adjust(model_a_condition_slopes$p[mask], method = P_ADJUST_METHOD)
}

write_result_csv(model_a_fits, "04_model_a_fit_summary")
write_result_csv(model_a_coefficients, "04_model_a_coefficients")
# Every term (intercept, age/gender/education covariates included) from every
# fit -- not multiplicity-corrected; see 04_model_0.R's identical note.
write_result_csv(model_a_all_coefficients, "04_model_a_coefficients_full")
write_result_csv(model_a_slopes, "04_model_a_simple_slopes")
write_result_csv(model_a_main_effect, "04_model_a_main_effect")
write_result_csv(model_a_condition_slopes, "04_model_a_condition_slopes")

# Every table below is printed twice -- once for the three core (published,
# hypothesis-driven) BACE components, once for the three exploratory (our own
# regroupings) ones -- rather than mixed together, so a reader is never left
# to work out which rows were confirmatory and which were a post-hoc look.
# BH correction was already split the same way above.
BACE_GROUPS <- list(
  core        = list(suffix = "", label_suffix = "", label = "core, hypothesis-driven"),
  exploratory = list(suffix = "_exploratory", label_suffix = "-exploratory", label = "exploratory")
)

# ---- Table: main effect (confirmatory) and interaction (exploratory), combined ----
# Same rationale and group-header-row convention as Model 0's and Model
# severity's combined tables: the marginal main effect (does BACE relate to
# the outcome overall, averaged equally across tool types -- H3/H4, the
# confirmatory test) and the ai_type x BACE interaction (does that
# relationship ALSO differ by tool type -- exploratory here, the same as
# Model 0/severity) are kept as one table with two labelled blocks rather
# than two separate tables or a naive merge into ordinary coefficient rows.

group_header <- function(label) {
  data.frame(Outcome = label, "BACE scale" = "", b = "", ci = "", t = "",
            df = "", p = "", r = "", check.names = FALSE, stringsAsFactors = FALSE)
}
effect_block <- function(rows) {
  data.frame(
    Outcome = rows$outcome, "BACE scale" = BACE_SHORT_LABEL[rows$bace_key],
    b = fmt_num(rows$estimate, 2),
    ci = fmt_ci(rows$ci95_low, rows$ci95_high, 2),
    t = fmt_num(rows$t, 2), df = as.character(round(rows$df, 1)),
    p = fmt_p(rows$p_fdr),
    r = fmt_r(effect_r(rows$t, rows$df), 2),
    check.names = FALSE, stringsAsFactors = FALSE
  )
}

interaction_rows <- model_a_coefficients[model_a_coefficients$effect == "Tool type x BACE", ]

for (grp in names(BACE_GROUPS)) {
  is_expl <- grp == "exploratory"
  spec <- BACE_GROUPS[[grp]]
  main_sub <- model_a_main_effect[model_a_main_effect$exploratory == is_expl, ]
  inter_sub <- interaction_rows[interaction_rows$exploratory == is_expl, ]

  write_apa_table(
    rbind(
      group_header("Marginal main effect"),
      effect_block(main_sub),
      group_header("Interaction: does the effect differ by tool type?"),
      effect_block(inter_sub)
    ),
    file = file.path(TEX_DIR, paste0("model_a", spec$suffix, ".tex")),
    caption = sprintf(
      "Does barrier severity relate to attitudes and intentions in general, and does that relationship differ by tool type? (%s BACE components)",
      spec$label
    ),
    label = paste0("tab:model-a", spec$label_suffix),
    align = "llrcrrcr",
    header = c("Outcome", "BACE scale", "$b$", "95\\% CI", "$t$", "$df$", "$p$", "$r$"),
    note = paste0(
      "Marginal main effect: $b$ is the estimated slope of the BACE score (0--3 scale) ",
      "on the outcome, averaged equally over general-purpose and purpose-built AI ratings. ",
      "Interaction: $b$ is the change in the purpose-built-minus-general gap per unit ",
      "increase in the BACE score. $r$ is the effect size $t/\\sqrt{t^2+df}$. $p$ ",
      "values are Benjamini-Hochberg adjusted within outcome, separately within each ",
      "block, across these three ",
      if (is_expl) "exploratory" else "core",
      " BACE components."
    )
  )
}

# ---- Table: BACE slope within each tool-type condition separately ----------

for (grp in names(BACE_GROUPS)) {
  is_expl <- grp == "exploratory"
  spec <- BACE_GROUPS[[grp]]
  sub <- model_a_condition_slopes[model_a_condition_slopes$exploratory == is_expl, ]

  write_apa_table(
    data.frame(
      Outcome = sub$outcome, "BACE scale" = BACE_SHORT_LABEL[sub$bace_key],
      "Tool type" = sub$ai_type,
      b = fmt_num(sub$estimate, 2),
      ci = fmt_ci(sub$ci95_low, sub$ci95_high, 2),
      t = fmt_num(sub$t, 2),
      df = as.character(round(sub$df, 1)),
      p = fmt_p(sub$p_fdr),
      r = fmt_r(effect_r(sub$t, sub$df), 2),
      check.names = FALSE, stringsAsFactors = FALSE
    ),
    file = file.path(TEX_DIR, paste0("model_a_condition_slopes", spec$suffix, ".tex")),
    caption = sprintf("BACE slope within each AI tool type (%s BACE components)", spec$label),
    label = paste0("tab:model-a-condition-slopes", spec$label_suffix),
    align = "lllrcrrcr",
    header = c("Outcome", "BACE scale", "Tool type", "$b$", "95\\% CI", "$t$", "$df$", "$p$", "$r$"),
    note = paste0(
      "$b$ is the estimated slope of the BACE score (0--3 scale) on the outcome within ",
      "ratings of that tool type alone. $r$ is the effect size $t/\\sqrt{t^2+df}$. $p$ ",
      "values are Benjamini-Hochberg adjusted within outcome, across these three BACE ",
      "scales x two tool types, corrected separately from the ",
      if (is_expl) "core" else "exploratory",
      " components."
    )
  )
}

# ---- Table: simple slopes ---------------------------------------------------

for (grp in names(BACE_GROUPS)) {
  is_expl <- grp == "exploratory"
  spec <- BACE_GROUPS[[grp]]
  sub <- model_a_slopes[model_a_slopes$exploratory == is_expl, ]

  write_apa_table(
    data.frame(
      Outcome = sub$outcome, "BACE scale" = BACE_SHORT_LABEL[sub$bace_key],
      "BACE level" = sub$bace_level,
      b = fmt_num(sub$estimate, 2),
      ci = fmt_ci(sub$ci95_low, sub$ci95_high, 2),
      t = fmt_num(sub$t, 2), df = as.character(round(sub$df, 1)),
      p = fmt_p(sub$p),
      r = fmt_r(effect_r(sub$t, sub$df), 2),
      check.names = FALSE, stringsAsFactors = FALSE
    ),
    file = file.path(TEX_DIR, paste0("model_a_simple_slopes", spec$suffix, ".tex")),
    caption = sprintf("Purpose-built-vs-general gap at low, typical, and high barrier severity (%s BACE components)", spec$label),
    label = paste0("tab:model-a-slopes", spec$label_suffix),
    align = "lllrcrrcr",
    header = c("Outcome", "BACE scale", "BACE level", "$b$", "95\\% CI", "$t$", "$df$", "$p$", "$r$"),
    note = paste0(
      "$b$ is the purpose-built-minus-general difference in scale points (1--7) at that ",
      "level of the BACE score (-1 $SD$/mean/+1 $SD$ from the sample mean). $r$ is the ",
      "effect size $t/\\sqrt{t^2+df}$."
    )
  )
}

message("  fitted ", nrow(model_a_fits), " models across ", length(MODEL_A_OUTCOMES),
        " outcomes x ", length(BACE_SUBSCALES), " BACE components")
message("  main effect (BH-adjusted p < .05): ", {
  sig <- model_a_main_effect[model_a_main_effect$p_fdr < ALPHA, ]
  if (nrow(sig) == 0) "none" else paste(sprintf("%s / %s", sig$outcome, sig$bace_scale), collapse = "; ")
})
if (any(model_a_fits$singular, na.rm = TRUE)) {
  message("  NOTE: singular fit in: ", paste(
    unique(paste(model_a_fits$outcome[model_a_fits$singular], model_a_fits$bace_scale[model_a_fits$singular])),
    collapse = ", "
  ))
}
