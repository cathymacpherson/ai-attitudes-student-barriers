# Sample characteristics, ATAMHS descriptives, BACE intercorrelations, and
# BACE x ATAMHS correlations.
# BACE descriptives live in 02_reliability.R instead (combined with BACE
# reliability into one table).

if (!exists("SETUP_DONE")) {
  .p <- normalizePath(getwd(), winslash = "/", mustWork = TRUE)
  while (!file.exists(file.path(.p, "R", "_setup.R"))) {
    if (identical(dirname(.p), .p)) stop("Run from inside the repository.")
    .p <- dirname(.p)
  }
  source(file.path(.p, "R", "_setup.R"))
}
require_data()

message("03_descriptives")

count_pct <- function(x, denom = sum(!is.na(x))) {
  n <- sum(x, na.rm = TRUE)
  sprintf("%d (%s\\%%)", n, fmt_num(100 * n / denom, 1))
}

# ---- Sample characteristics --------------------------------------------------
# Cultural background, GenAI use frequency, digital technology confidence and
# prior GenAI-for-mental-health use are descriptive here, not model
# covariates (04_model_a.R only adjusts for age/gender/education).

DEMOGRAPHIC_SPEC <- c(
  list(
    list(label = "$n$", fn = function(p) as.character(nrow(p))),
    list(label = "Age, $M$ ($SD$)", fn = function(p) mean_sd(p$age, 1)),
    list(label = "\\quad Range", fn = function(p) {
      sprintf("%s--%s", fmt_num(min(p$age, na.rm = TRUE), 0),
              fmt_num(max(p$age, na.rm = TRUE), 0))
    })
  ),
  lapply(GENDER_LEVELS, function(lv) {
    list(label = paste0("\\quad ", lv),
         fn = function(p) count_pct(p$gender == lv, nrow(p)),
         group = "Gender, $n$ (\\%)")
  }),
  lapply(levels(participants$cultural_group), function(lv) {
    list(label = paste0("\\quad ", lv),
         fn = function(p) count_pct(p$cultural_group == lv, nrow(p)),
         group = "Cultural background, $n$ (\\%)")
  }),
  lapply(names(EDUCATION_SCORES), function(lv) {
    score <- EDUCATION_SCORES[[lv]]
    list(label = paste0("\\quad ", lv),
         fn = function(p) count_pct(p$education == score, nrow(p)),
         group = "Education, $n$ (\\%)")
  }),
  list(
    # Not part of EDUCATION_SCORES (see 01_load_prepare.R): tracked via the raw
    # string so these respondents show up as a category instead of vanishing
    # into education's NAs alongside genuinely missing responses.
    list(label = "\\quad Prefer not to say",
         fn = function(p) count_pct(p$education_raw == "Prefer not to say", nrow(p)),
         group = "Education, $n$ (\\%)")
  ),
  lapply(levels(participants$income), function(lv) {
    # Income brackets contain literal "$", which must be escaped for LaTeX by
    # hand here rather than via escape = TRUE, which would also mangle the
    # "\quad" indentation used throughout this table.
    list(label = paste0("\\quad ", gsub("$", "\\$", lv, fixed = TRUE)),
         fn = function(p) count_pct(p$income == lv, nrow(p)),
         group = "Household income (annual), $n$ (\\%)")
  }),
  list(
    # Generative AI use is reported here because the Results characterise this
    # sample's exposure to these tools, and prior GenAI-for-mental-health use
    # is the exploratory predictor in 04_model_0.R. Frequency bands are cut
    # from genai_freq (GENAI_FREQUENCY_SCORES in 00_config.R): >= 3 is "about
    # once per week" or more often, >= 4 is "several times per week" or more.
    # Respondents who had never used GenAI are scored 0 and so fall below both
    # cuts. Digital technology confidence is still not shown: it is near
    # ceiling, is used in no model, and is no longer described in the
    # manuscript's Measures section.
    list(label = "\\quad Ever used generative AI",
         fn = function(p) count_pct(p$genai_freq > 0, nrow(p)),
         group = "Generative AI use, $n$ (\\%)"),
    list(label = "\\quad Uses at least weekly",
         fn = function(p) count_pct(p$genai_freq >= 3, nrow(p)),
         group = "Generative AI use, $n$ (\\%)"),
    list(label = "\\quad Uses several times per week or more",
         fn = function(p) count_pct(p$genai_freq >= 4, nrow(p)),
         group = "Generative AI use, $n$ (\\%)"),
    list(label = "\\quad Used generative AI for own mental health",
         fn = function(p) count_pct(p$used_ai_mh, nrow(p)),
         group = "Generative AI use, $n$ (\\%)"),
    list(label = "Reported a mental health concern, $n$ (\\%)",
         fn = function(p) count_pct(p$reported_concern == "Yes", nrow(p)))
  )
)

demo_rows <- list()
last_group <- ""
for (spec in DEMOGRAPHIC_SPEC) {
  group <- if (is.null(spec$group)) "" else spec$group
  if (nzchar(group) && !identical(group, last_group)) {
    demo_rows[[length(demo_rows) + 1L]] <- data.frame(
      Characteristic = group, Value = "", stringsAsFactors = FALSE
    )
    last_group <- group
  }
  demo_rows[[length(demo_rows) + 1L]] <- data.frame(
    Characteristic = spec$label, Value = spec$fn(participants), stringsAsFactors = FALSE
  )
}
demographics <- do.call(rbind, demo_rows)

# Categories nobody fell into add nothing to the table.
empty <- grepl("^\\\\quad ", demographics$Characteristic) & grepl("^0 \\(0\\.0", demographics$Value)
demographics <- demographics[!empty, , drop = FALSE]

write_result_csv(demographics, "03_demographics")
write_apa_table(
  demographics,
  file = file.path(TEX_DIR, "demographics.tex"),
  caption = "Sample characteristics",
  label = "tab:demographics",
  align = "lr",
  header = c("Characteristic", "Value")
)

# ---- Mental health characteristics -------------------------------------------
# Separate from the sample-characteristics table above: conditions, service
# use and impairment, rather than demographics.
#
# Multi-select items (conditions, support history, service types) are
# checkbox exports: a column holds its own option text when checked, NA when
# not. The denominator for each block is "answered" -- respondents with a
# non-missing value in any of that block's own columns -- and is not simply
# "reported a concern" (Qualtrics display logic for service_types in
# particular is not a clean function of the support_history answer).

raw_mh <- utils::read.csv(DATA_FILE, stringsAsFactors = FALSE, check.names = FALSE)
raw_mh <- raw_mh[raw_mh$ResponseId %in% participants$participant_id, , drop = FALSE]
raw_mh <- raw_mh[match(participants$participant_id, raw_mh$ResponseId), , drop = FALSE]

CONDITIONS_LABELS <- c(
  "Anxiety", "Depression", "ADHD / attention difficulties",
  "Autism spectrum condition", "Eating disorder", "Bipolar disorder",
  "Other mental health condition", "Prefer not to say"
)
SUPPORT_HISTORY_LABELS <- c(
  "Yes, I'm currently receiving an assessment",
  "Yes, I'm currently receiving treatment",
  "Yes, I have received a mental health assessment in the past",
  "Yes, I have received mental health treatment in the past",
  "No", "Prefer not to say"
)
SERVICE_TYPES_LABELS <- c(
  "Psychologist", "Psychiatrist", "General practitioner (GP)",
  "School counsellor / university counsellor",
  "Online therapy or digital mental health program", "Support group",
  "Social worker",
  "Other allied health services",
  "Other", "Prefer not to say"
)
# "None" (originally column 11) is dropped entirely: this item is shown only
# to respondents who already indicated using a service, so "None" is not a
# reachable response -- confirmed empirically at 0% -- not merely an empty
# category to prune.

multiselect_block <- function(prefix, n_items, item_labels, group_label, reorder = FALSE) {
  cols <- paste0(prefix, "_", seq_len(n_items))
  cols <- cols[cols %in% names(raw_mh)]
  # Qualtrics checkbox export: unchecked cells are blank -- most columns as ""
  # but at least one (service_types' "None", excluded above) as a genuine NA
  # -- checked cells hold the option's own label text. nzchar(NA) is TRUE by
  # default, so NA must be excluded explicitly rather than relying on
  # nzchar(trimws()) alone.
  checked <- apply(raw_mh[, cols, drop = FALSE], c(1, 2),
                   function(v) !is.na(v) && nzchar(trimws(v)))
  answered_n <- sum(apply(checked, 1, any))

  # Descending by prevalence reads more naturally for these two blocks than
  # questionnaire order; catch-all categories (CATEGORY_LAST) still go last
  # regardless of their count, matching the convention ordered_levels() uses
  # elsewhere (R/utils.R).
  item_order <- seq_len(ncol(checked))
  if (reorder) {
    is_last <- item_labels %in% CATEGORY_LAST
    item_order <- order(is_last, -colSums(checked))
  }

  rows <- lapply(item_order, function(j) {
    list(label = paste0("\\quad ", item_labels[j]),
         fn = function(p) count_pct(checked[, j], answered_n))
  })
  rows[[1]]$group <- group_label
  list(rows = rows, answered_n = answered_n)
}

singleselect_block <- function(col, categories, group_label) {
  x <- trimws(as.character(raw_mh[[col]]))
  answered_n <- sum(!is.na(raw_mh[[col]]) & nzchar(x))
  rows <- lapply(seq_along(categories), function(j) {
    list(label = paste0("\\quad ", categories[j]),
         fn = function(p) count_pct(x == categories[j], answered_n))
  })
  rows[[1]]$group <- group_label
  list(rows = rows, answered_n = answered_n)
}

numeric_row <- function(x, label, asked = NULL) {
  # parse_likert (R/utils.R) rather than as.numeric: mhs_distress/
  # mhs_interference are Qualtrics-labelled ("1 - Not at all" ... "10 -
  # Extremely"), and plain as.numeric() silently drops both labelled
  # endpoints to NA, understating the mean by excluding the most extreme
  # responses at both ends of the scale.
  x <- parse_likert(x)
  # days_unable/days_reduced are a choice-plus-text pair, the same Qualtrics
  # pattern as demo_age: the wrapper choice ("Number of days:" vs "Prefer not
  # to say") is answered by everyone who reached the question, but the text
  # sub-field -- x here -- is blank for anyone who chose "Prefer not to say"
  # rather than skipped the question outright. n must come from the wrapper
  # (asked), not from sum(!is.na(x)), or "declined to give a number" gets
  # misreported as "never asked". distress/interference have no such wrapper
  # (no decline option separate from the 1-10 scale itself), so they fall
  # back to counting non-missing x directly.
  n_asked <- if (is.null(asked)) sum(!is.na(x)) else {
    sum(!is.na(asked) & nzchar(trimws(as.character(asked))))
  }
  list(label = label, fn = function(p) mean_sd(x, 2), n = n_asked)
}

conditions <- multiselect_block("mhs_conditions", 8, CONDITIONS_LABELS,
                                "Mental health concerns experienced, $n$ (\\%)", reorder = TRUE)
support_history <- multiselect_block("mhs_support_history", 6, SUPPORT_HISTORY_LABELS,
                                     "Assessment/treatment history, $n$ (\\%)")
service_types <- multiselect_block("mhs_service_types", 10, SERVICE_TYPES_LABELS,
                                   "Service types used, $n$ (\\%)", reorder = TRUE)
seek <- singleselect_block("mhs_seek", c("Yes", "No", "Prefer not to say"),
                           "Considered support but did not/could not seek it, $n$ (\\%)")
medication <- singleselect_block(
  "mhs_medication",
  c("No", "Yes, currently taking medication", "Yes, in the past", "Prefer not to say"),
  "Prescribed medication, $n$ (\\%)"
)

distress <- numeric_row(raw_mh$mhs_distress, "Distress from mental health difficulty, $M$ ($SD$)")
interference <- numeric_row(raw_mh$mhs_interference, "Interference with life, $M$ ($SD$)")
days_unable <- numeric_row(raw_mh$mhs_days_unable_1_TEXT, "Days unable in past 30 days, $M$ ($SD$)",
                           asked = raw_mh$mhs_days_unable)
days_reduced <- numeric_row(raw_mh$mhs_days_reduced_1_TEXT, "Days reduced in past 30 days, $M$ ($SD$)",
                            asked = raw_mh$mhs_days_reduced)

mh_spec <- c(
  list(list(label = "$n$",
            fn = function(p) as.character(sum(p$reported_concern == "Yes", na.rm = TRUE)))),
  conditions$rows, support_history$rows, service_types$rows, seek$rows, medication$rows,
  list(distress, interference, days_unable, days_reduced)
)

mh_rows <- list()
last_group <- ""
for (spec in mh_spec) {
  group <- if (is.null(spec$group)) "" else spec$group
  if (nzchar(group) && !identical(group, last_group)) {
    mh_rows[[length(mh_rows) + 1L]] <- data.frame(
      Characteristic = group, Value = "", stringsAsFactors = FALSE
    )
    last_group <- group
  }
  mh_rows[[length(mh_rows) + 1L]] <- data.frame(
    Characteristic = spec$label, Value = spec$fn(participants), stringsAsFactors = FALSE
  )
}
mental_health_characteristics <- do.call(rbind, mh_rows)

write_result_csv(mental_health_characteristics, "03_mental_health_characteristics")
write_apa_table(
  mental_health_characteristics,
  file = file.path(TEX_DIR, "mental_health_characteristics.tex"),
  caption = "Mental health characteristics",
  label = "tab:mental-health-characteristics",
  align = "lr",
  header = c("Characteristic", "Value"),
  note = "Distress and interference were rated 1 (\\textit{Not at all}) -- 10 (\\textit{Extremely})."
)

# BACE descriptives are combined with BACE reliability into a single table
# (bace_subscales.tex), written by R/02_reliability.R rather than here --
# both draw on the same six-subscale loop and the same core/exploratory
# grouping, and reliability already needs the item-level data descriptives
# would otherwise duplicate.

# ---- ATAMHS descriptives (this sample) --------------------------------------

atamhs_desc_rows <- list()
for (key in MODEL_OUTCOMES) {
  gen <- long[[key]][long$ai_type == "General-purpose AI"]
  besp <- long[[key]][long$ai_type == "Purpose-built AI"]
  atamhs_desc_rows[[length(atamhs_desc_rows) + 1L]] <- data.frame(
    Subscale = ANALYSIS_SCALES[[key]]$label,
    General = mean_sd(gen, 2), Purpose_built = mean_sd(besp, 2),
    stringsAsFactors = FALSE
  )
}
atamhs_desc <- do.call(rbind, atamhs_desc_rows)
write_result_csv(atamhs_desc, "03_atamhs_descriptives")
write_apa_table(
  atamhs_desc,
  file = file.path(TEX_DIR, "atamhs_descriptives.tex"),
  caption = "ATAMHS subscale means and standard deviations by AI tool type",
  label = "tab:atamhs-descriptives",
  align = "lrr",
  header = c("Subscale", "General-purpose AI", "Purpose-built AI"),
  note = "Cells are $M$ ($SD$); all subscales are scored 1--7."
)

# ---- Descriptive baselines: scale position and tool type ---------------------
# Two questions, one model per outcome:
#   (a) are attitudes/intentions favourable at all, overall and within each
#       prior-GenAI-use group, relative to the scale midpoint?
#   (b) does either differ between general-purpose and purpose-built tools?
#
#   (outcome - 4) ~ ai_type + ai_mh_use + age_c + gender_adj + education_c
#                   + (1 | participant_id)
#
# Fitting these together rather than as separate models keeps one estimation
# sample and one variance estimate. ai_mh_use is included because the
# group-level midpoint means need it; its own coefficient is NOT reported here
# -- that effect is the exploratory extension of H1 in 04_model_0.R, and
# printing it twice would state one finding in two places.
#
# Estimated marginal means use weights = "proportional". The default (equal
# weighting of covariate levels) would average over gender as if the sample
# were half male, when it is 73% female, shifting every mean by ~0.3 of a
# scale point and reversing the prior-use midpoint result. Proportional
# weighting reproduces the sample's own composition.
#
# No ai_type x ai_mh_use term: that interaction is null on both outcomes
# (04_model_0.R), and all three reported quantities are estimable without it.

SCALE_MIDPOINT <- 4

# Cohen's dz for the tool-type contrast: ai_type is within-participant, so the
# paired difference is the right denominator. The midpoint comparisons are not
# paired and take a plain d against the unadjusted total SD, computed from an
# intercept-only fit so that covariates do not shrink the denominator.
cohens_dz_ai_type <- function(dat, outcome) {
  gen <- dat[dat$ai_type == TOOLS$gen, c("participant_id", outcome)]
  besp <- dat[dat$ai_type == TOOLS$besp, c("participant_id", outcome)]
  paired <- merge(gen, besp, by = "participant_id", suffixes = c("_gen", "_besp"))
  diff <- paired[[paste0(outcome, "_besp")]] - paired[[paste0(outcome, "_gen")]]
  diff <- diff[!is.na(diff)]
  mean(diff) / stats::sd(diff)
}

baseline_rows <- list()
for (outcome in MODEL_OUTCOMES) {
  outcome_label <- ANALYSIS_SCALES[[outcome]]$label
  model_vars <- c(outcome, "ai_type", "ai_mh_use", ADJUSTMENT_COVARIATES, "participant_id")
  dat <- long[stats::complete.cases(long[, model_vars]), , drop = FALSE]
  dat$centred <- dat[[outcome]] - SCALE_MIDPOINT

  sd_total <- sqrt(sum(as.data.frame(lme4::VarCorr(
    fit_lmer(stats::as.formula("centred ~ 1 + (1 | participant_id)"), dat)$fit))$vcov))

  form <- stats::as.formula(paste(
    "centred ~ ai_type + ai_mh_use +", paste(ADJUSTMENT_COVARIATES, collapse = " + "),
    "+ (1 | participant_id)"
  ))
  fit <- fit_lmer(form, dat)$fit
  if (is.null(fit)) next

  overall <- summary(emmeans::emmeans(fit, ~1, weights = "proportional"),
                     infer = c(TRUE, TRUE), null = 0)
  groups <- summary(emmeans::emmeans(fit, ~ai_mh_use, weights = "proportional"),
                    infer = c(TRUE, TRUE), null = 0)
  tool <- summary(emmeans::contrast(
    emmeans::emmeans(fit, ~ai_type, weights = "proportional"), "revpairwise"),
    infer = c(TRUE, TRUE))

  add <- function(comparison, est, lo, hi, t, df, p, eff, eff_type, family) {
    baseline_rows[[length(baseline_rows) + 1L]] <<- data.frame(
      outcome = outcome_label, outcome_key = outcome, comparison = comparison,
      n_participants = length(unique(dat$participant_id)),
      estimate = est, ci95_low = lo, ci95_high = hi, t = t, df = df, p = p,
      effect = eff, effect_type = eff_type, family = family,
      stringsAsFactors = FALSE
    )
  }
  add("Overall, vs scale midpoint",
      overall$emmean + SCALE_MIDPOINT, overall$lower.CL + SCALE_MIDPOINT,
      overall$upper.CL + SCALE_MIDPOINT, overall$t.ratio, overall$df,
      overall$p.value, overall$emmean / sd_total, "d", "midpoint_overall")
  for (j in seq_len(nrow(groups))) {
    add(sprintf("Prior GenAI use for own mental health: %s, vs scale midpoint",
                as.character(groups$ai_mh_use[j])),
        groups$emmean[j] + SCALE_MIDPOINT, groups$lower.CL[j] + SCALE_MIDPOINT,
        groups$upper.CL[j] + SCALE_MIDPOINT, groups$t.ratio[j], groups$df[j],
        groups$p.value[j], groups$emmean[j] / sd_total, "d", "midpoint_group")
  }
  add("Purpose-built $-$ general-purpose", tool$estimate, tool$lower.CL, tool$upper.CL,
      tool$t.ratio, tool$df, tool$p.value, cohens_dz_ai_type(dat, outcome),
      "dz", "tool_type")
}
baseline <- do.call(rbind, baseline_rows)

# BH within each family, across the two outcomes -- the three sets answer
# three different questions, so they are not pooled.
baseline$p_fdr <- NA_real_
for (fam in unique(baseline$family)) {
  idx <- which(baseline$family == fam)
  baseline$p_fdr[idx] <- stats::p.adjust(baseline$p[idx], method = P_ADJUST_METHOD)
}
write_result_csv(baseline, "03_descriptive_baselines")

baseline_table_rows <- list()
for (o in MODEL_OUTCOMES) {
  label <- ANALYSIS_SCALES[[o]]$label
  baseline_table_rows[[length(baseline_table_rows) + 1L]] <- data.frame(
    Comparison = label, est = "", ci = "", t = "", df = "", p = "", eff = "",
    stringsAsFactors = FALSE
  )
  for (i in which(baseline$outcome_key == o)) {
    baseline_table_rows[[length(baseline_table_rows) + 1L]] <- data.frame(
      Comparison = paste0("\\quad ", baseline$comparison[i]),
      est = fmt_num(baseline$estimate[i], 2),
      ci = fmt_ci(baseline$ci95_low[i], baseline$ci95_high[i], 2),
      t = fmt_num(baseline$t[i], 2),
      df = fmt_num(baseline$df[i], 1),
      p = fmt_p(baseline$p_fdr[i]),
      eff = fmt_num(baseline$effect[i], 2),
      stringsAsFactors = FALSE
    )
  }
}

write_apa_table(
  do.call(rbind, baseline_table_rows),
  file = file.path(TEX_DIR, "descriptive_baselines.tex"),
  caption = paste0(
    "Attitudes and intentions relative to the scale midpoint, and the ",
    "purpose-built-versus-general-purpose contrast"
  ),
  label = "tab:descriptive-baselines",
  align = "lrcrrrr",
  size = "\\small",
  header = c("Comparison", "$M$ or $b$", "95\\% CI", "$t$", "$df$", "$p$",
             "Effect size"),
  note = paste0(
    "Midpoint comparisons report $M$ on the 1--7 scale (midpoint = 4) with ",
    "$d$; the tool-type contrast reports $b$ with $d_z$."
  )
)

message("  descriptive baselines: ", paste(
  sprintf("%s %s %s p=%s", baseline$outcome_key, baseline$comparison,
          fmt_num(baseline$estimate, 2), fmt_p_plain(baseline$p_fdr)),
  collapse = "; "
))

# ---- BACE x ATAMHS correlations ----------------------------------------------
# Computed per AI type, since perceptions are measured separately for each,
# but printed as one combined table (below the loop). Attitudes and
# intentions only (MODEL_OUTCOMES): the other six ATAMHS subscales are
# neither computed nor tested here, rather than computed, tested, and then
# just not displayed. BH correction is applied across every cell shown, in
# one family per AI type.

atamhs_vars <- MODEL_OUTCOMES
bace_vars <- paste0("bace_", names(BACE_SUBSCALES))
# Same short_label / core-vs-exploratory split as bace_subscales.tex
# (R/02_reliability.R), applied to the printed table below.
bace_short_labels <- setNames(vapply(BACE_SUBSCALES, function(s) s$short_label, character(1)), bace_vars)
bace_exploratory <- setNames(vapply(BACE_SUBSCALES, function(s) s$exploratory, logical(1)), bace_vars)
outcome_short_labels <- c(att = "Attitudes", intent = "Intentions")[atamhs_vars]

focal_matrices <- list()
focal_n <- list()

for (at in levels(long$ai_type)) {
  suffix <- if (at == "Purpose-built AI") "purpose_built" else "general"
  block <- long[long$ai_type == at, , drop = FALSE]

  # ATAMHS subscales as rows, BACE scales as columns: the outer loop is over
  # atamhs_vars so pair_r comes out in row-major order for that shape.
  pair_r <- numeric(0); pair_p <- numeric(0)
  for (av in atamhs_vars) {
    for (bv in bace_vars) {
      x <- block[[bv]]; y <- block[[av]]
      test <- stats::cor.test(x, y)
      pair_r <- c(pair_r, unname(test$estimate)); pair_p <- c(pair_p, test$p.value)
    }
  }
  pair_p_fdr <- stats::p.adjust(pair_p, method = P_ADJUST_METHOD)

  cell_text <- paste0(fmt_r(pair_r, 2), star(pair_p_fdr))
  cell_matrix <- matrix(cell_text, nrow = length(atamhs_vars), ncol = length(bace_vars), byrow = TRUE)

  write_result_csv(
    data.frame(atamhs_subscale = atamhs_vars, cell_matrix, stringsAsFactors = FALSE) |>
      setNames(c("atamhs_subscale", bace_vars)),
    paste0("03_correlations_bace_atamhs_", suffix)
  )

  # BACE components as rows instead of columns, matching bace_subscales.tex.
  focal_matrices[[suffix]] <- t(cell_matrix)
  focal_n[[suffix]] <- sum(!is.na(block$bace_total))
}

# One table for both AI types (general-purpose and purpose-built measured the same
# BACE components against the same two outcomes) rather than two identical-
# shape tables side by side -- multicolumn header, same convention as
# atamhs_reliability.tex above. Header rows and short_label split original
# vs. exploratory BACE components, matching bace_subscales.tex
# (R/02_reliability.R) -- not escape = TRUE here (that would mangle the
# "\quad" indentation), same tradeoff as the income rows in demographics.tex.
focal_rows <- list()
last_exploratory <- NA
for (i in seq_along(bace_vars)) {
  bv <- bace_vars[i]
  if (!identical(bace_exploratory[[bv]], last_exploratory)) {
    group_label <- if (bace_exploratory[[bv]]) "Exploratory BACE subscales" else "Original BACE subscales"
    focal_rows[[length(focal_rows) + 1L]] <- data.frame(
      `BACE component` = group_label, gen1 = "", gen2 = "", besp1 = "", besp2 = "",
      stringsAsFactors = FALSE, check.names = FALSE
    )
    last_exploratory <- bace_exploratory[[bv]]
  }
  focal_rows[[length(focal_rows) + 1L]] <- data.frame(
    `BACE component` = paste0("\\quad ", bace_short_labels[[bv]]),
    gen1 = focal_matrices[["general"]][i, 1], gen2 = focal_matrices[["general"]][i, 2],
    besp1 = focal_matrices[["purpose_built"]][i, 1], besp2 = focal_matrices[["purpose_built"]][i, 2],
    stringsAsFactors = FALSE, check.names = FALSE
  )
}
focal_tab <- do.call(rbind, focal_rows)
# Short column labels -- this table already scopes each pair to its AI type
# via the multicolumn header, so the full ATAMHS subscale names (used
# elsewhere, e.g. atamhs_descriptives.tex) would be redundant here.
names(focal_tab) <- c("BACE component", outcome_short_labels, outcome_short_labels)

write_apa_table(
  focal_tab,
  file = file.path(TEX_DIR, "correlations_bace_atamhs.tex"),
  caption = "Correlations between BACE components and attitudes/intentions, by AI type",
  label = "tab:correlations-bace-atamhs",
  align = "lrrrr",
  header = paste(
    "BACE component &",
    "\\multicolumn{2}{c}{General-purpose AI} & \\multicolumn{2}{c}{Purpose-built AI} \\\\",
    "\\cmidrule(lr){2-3} \\cmidrule(lr){4-5}",
    paste(c("", outcome_short_labels, outcome_short_labels), collapse = " & ")
  ),
  note = "None of these effects reached significance."
)

# ---- BACE intercorrelations --------------------------------------------------
# How far the six BACE components are distinguishable from one another in
# this sample. Model A fits each component in its own model, so a result that
# holds "across components" is only as much corroboration as the components
# are separable: total contains both of its own subscales by construction,
# and the exploratory regroupings are drawn from the same items again.
# Pairwise-complete, matching the BACE reliability helpers (R/utils.R):
# "Not applicable" is a valid BACE response and listwise deletion would drop
# respondents inconsistently across components of different lengths.

bace_cor <- stats::cor(participants[, bace_vars], use = "pairwise.complete.obs")

# Lower triangle only -- the matrix is symmetric, and a full square invites
# reading the same coefficient twice.
bace_cor_rows <- list()
last_exploratory <- NA
for (i in seq_along(bace_vars)) {
  if (!identical(bace_exploratory[[i]], last_exploratory)) {
    group_label <- if (bace_exploratory[[i]]) "Exploratory BACE subscales" else "Original BACE subscales"
    bace_cor_rows[[length(bace_cor_rows) + 1L]] <- as.data.frame(
      c(list(Component = group_label),
        stats::setNames(as.list(rep("", length(bace_vars))), paste0("c", seq_along(bace_vars)))),
      stringsAsFactors = FALSE
    )
    last_exploratory <- bace_exploratory[[i]]
  }
  cells <- vapply(seq_along(bace_vars), function(j) {
    if (j > i) "" else if (j == i) "--" else fmt_r(bace_cor[i, j], 2)
  }, character(1))
  bace_cor_rows[[length(bace_cor_rows) + 1L]] <- as.data.frame(
    c(list(Component = sprintf("\\quad %d. %s", i, bace_short_labels[[i]])),
      stats::setNames(as.list(cells), paste0("c", seq_along(bace_vars)))),
    stringsAsFactors = FALSE
  )
}
bace_cor_table <- do.call(rbind, bace_cor_rows)

write_result_csv(
  data.frame(component = bace_short_labels, bace_cor, row.names = NULL,
             stringsAsFactors = FALSE),
  "03_bace_intercorrelations"
)

write_apa_table(
  bace_cor_table,
  file = file.path(TEX_DIR, "bace_intercorrelations.tex"),
  caption = "Intercorrelations among the BACE components",
  label = "tab:bace-intercorrelations",
  align = paste0("l", strrep("r", length(bace_vars))),
  header = c("Component", as.character(seq_along(bace_vars))),
  note = paste0(
    "Pairwise-complete correlations. Column numbers correspond to the ",
    "numbered components in the first column."
  )
)

message("  wrote demographics, ATAMHS descriptives, BACE intercorrelations ",
        "and BACE x ATAMHS correlations")
