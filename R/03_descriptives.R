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
    # GenAI use frequency, digital technology confidence and prior GenAI-for-
    # mental-health use are deliberately NOT shown here: none of the three is
    # used anywhere in the analysis pipeline (ADJUSTMENT_COVARIATES is age_c/
    # gender_adj/education_c only; see 00_config.R), so listing them in the
    # sample-characteristics table would misleadingly imply they matter to
    # the models that follow.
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
  "Other allied health services (e.g. behaviour support, occupational therapy)",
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
  besp <- long[[key]][long$ai_type == "Bespoke AI"]
  atamhs_desc_rows[[length(atamhs_desc_rows) + 1L]] <- data.frame(
    Subscale = ANALYSIS_SCALES[[key]]$label,
    General = mean_sd(gen, 2), Bespoke = mean_sd(besp, 2),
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
  header = c("Subscale", "General-purpose AI", "Bespoke AI"),
  note = "Cells are $M$ ($SD$); all subscales are scored 1--7."
)

# ---- Comparison against the scale midpoint ----------------------------------
# Are attitudes and intentions favourable at all, irrespective of tool type?
# Each outcome is centred on the scale midpoint (4, on the 1--7 ATAMHS scale) and
# fit as an intercept-only mixed model with a by-participant random
# intercept, so the two ratings per participant (general-purpose, bespoke)
# are not treated as independent. The intercept of the centred outcome is
# then exactly the test of the mean against the midpoint, with the same
# Satterthwaite df used throughout the rest of the paper. Deliberately no
# age/gender/education covariates here, unlike the tool-type-overall model
# below: this is the unconditional "does this look favourable at all"
# question, not a covariate-adjusted one.

SCALE_MIDPOINT <- 4

midpoint_rows <- list()
for (outcome in MODEL_OUTCOMES) {
  outcome_label <- ANALYSIS_SCALES[[outcome]]$label
  dat <- long[!is.na(long[[outcome]]), c(outcome, "participant_id"), drop = FALSE]
  dat$centred <- dat[[outcome]] - SCALE_MIDPOINT

  res <- fit_lmer(stats::as.formula("centred ~ 1 + (1 | participant_id)"), dat)
  fit <- res$fit
  if (is.null(fit)) next

  ct <- coefficient_table(fit)
  sd_total <- sqrt(random_intercept_var(fit) + residual_var(fit))

  midpoint_rows[[length(midpoint_rows) + 1L]] <- data.frame(
    outcome = outcome_label, outcome_key = outcome,
    n_participants = length(unique(dat$participant_id)),
    n_observations = nrow(dat),
    mean = ct$estimate + SCALE_MIDPOINT,
    ci95_low = ct$ci95_low + SCALE_MIDPOINT,
    ci95_high = ct$ci95_high + SCALE_MIDPOINT,
    t = ct$t, df = ct$df, p = ct$p,
    d = ct$estimate / sd_total,
    stringsAsFactors = FALSE
  )
}
midpoint_comparison <- do.call(rbind, midpoint_rows)
write_result_csv(midpoint_comparison, "03_midpoint_comparison")

write_apa_table(
  data.frame(
    Outcome = midpoint_comparison$outcome,
    n = midpoint_comparison$n_participants,
    M = fmt_num(midpoint_comparison$mean, 2),
    ci = fmt_ci(midpoint_comparison$ci95_low, midpoint_comparison$ci95_high, 2),
    t = fmt_num(midpoint_comparison$t, 2),
    df = as.character(round(midpoint_comparison$df)),
    p = fmt_p(midpoint_comparison$p),
    d = fmt_num(midpoint_comparison$d, 2),
    stringsAsFactors = FALSE
  ),
  file = file.path(TEX_DIR, "midpoint_comparison.tex"),
  caption = "Attitudes and intentions relative to the scale midpoint, irrespective of AI tool type",
  label = "tab:midpoint-comparison",
  align = "lrrcrrrr",
  header = c("Outcome", "$n$", "$M$", "95\\% CI", "$t$", "$df$", "$p$", "$d$"),
  note = paste0(
    "$M$ and 95\\% CI are estimated from an intercept-only mixed-effects model ",
    "with a by-participant random intercept, on the 1--7 scale (midpoint = 4), ",
    "pooling ratings of both AI tool types. $d$ is the standardised mean ",
    "difference from the midpoint, using the model's total (random-intercept ",
    "plus residual) variance."
  )
)

# ---- Tool type: does attitude/intention differ overall? --------------------
# Models 0, severity and A all include ai_type too, but only as a moderator
# of a different question -- does concern/severity/BACE change the size of
# the gap -- and never print the plain, unconditional bespoke-vs-general
# contrast on its own; it exists as a byproduct term in each interaction
# model (kept in 04_model_{0,severity,a}_coefficients_full.csv) but is never
# reported. This section reports it directly instead.
#
# ai_type is within-participant -- every respondent rates both tool types --
# so this is a genuine paired contrast and Cohen's dz applies directly here.
# That is different from the marginal main effects in Models 0/severity/A,
# which mix paired and between-groups comparisons within the same table and
# so use the general t-to-r effect size instead (see effect_r in utils.R).

cohens_dz_ai_type <- function(outcome) {
  d <- long[, c("participant_id", "ai_type", outcome)]
  gen <- d[d$ai_type == "General-purpose AI", c("participant_id", outcome)]
  besp <- d[d$ai_type == "Bespoke AI", c("participant_id", outcome)]
  paired <- merge(gen, besp, by = "participant_id", suffixes = c("_gen", "_besp"))
  diff <- paired[[paste0(outcome, "_besp")]] - paired[[paste0(outcome, "_gen")]]
  diff <- diff[!is.na(diff)]
  mean(diff) / stats::sd(diff)
}

tool_type_rows <- list()
for (outcome in MODEL_OUTCOMES) {
  outcome_label <- ANALYSIS_SCALES[[outcome]]$label
  model_vars <- c(outcome, "ai_type", ADJUSTMENT_COVARIATES, "participant_id")
  dat <- long[stats::complete.cases(long[, model_vars]), , drop = FALSE]

  form <- stats::as.formula(paste(
    outcome, "~ ai_type +", paste(ADJUSTMENT_COVARIATES, collapse = " + "),
    "+ (1 | participant_id)"
  ))
  res <- fit_lmer(form, dat)
  fit <- res$fit
  if (is.null(fit)) next

  row <- coefficient_table(fit)
  row <- row[row$term == "ai_typeBespoke AI", ]
  tool_type_rows[[length(tool_type_rows) + 1L]] <- data.frame(
    outcome = outcome_label, outcome_key = outcome,
    n_participants = length(unique(dat$participant_id)),
    estimate = row$estimate, ci95_low = row$ci95_low, ci95_high = row$ci95_high,
    t = row$t, df = row$df, p = row$p,
    dz = cohens_dz_ai_type(outcome),
    stringsAsFactors = FALSE
  )
}
tool_type_overall <- do.call(rbind, tool_type_rows)
tool_type_overall$p_fdr <- stats::p.adjust(tool_type_overall$p, method = P_ADJUST_METHOD)
write_result_csv(tool_type_overall, "03_tool_type_overall")

write_apa_table(
  data.frame(
    Outcome = tool_type_overall$outcome,
    n = tool_type_overall$n_participants,
    b = fmt_num(tool_type_overall$estimate, 2),
    ci = fmt_ci(tool_type_overall$ci95_low, tool_type_overall$ci95_high, 2),
    t = fmt_num(tool_type_overall$t, 2),
    df = as.character(round(tool_type_overall$df, 1)),
    p = fmt_p(tool_type_overall$p_fdr),
    dz = fmt_num(tool_type_overall$dz, 2),
    stringsAsFactors = FALSE
  ),
  file = file.path(TEX_DIR, "tool_type_overall.tex"),
  caption = "Do attitudes and intentions differ overall between bespoke and general-purpose AI in this sample?",
  label = "tab:tool-type-overall",
  align = "lrrcrrrr",
  header = c("Outcome", "$n$", "$b$", "95\\% CI", "$t$", "$df$", "$p$", "$d_z$"),
  note = paste0(
    "$b$ is the estimated difference (bespoke minus general-purpose) in scale points ",
    "(1--7). $p$ values are Benjamini-Hochberg adjusted across the two outcomes."
  )
)

message("  tool type overall: ", paste(
  sprintf("%s b=%s dz=%s p_fdr=%s", tool_type_overall$outcome,
          fmt_num(tool_type_overall$estimate, 2), fmt_num(tool_type_overall$dz, 2),
          fmt_p_plain(tool_type_overall$p_fdr)),
  collapse = "; "
))

# ---- Direct comparison item -------------------------------------------------
# The tool-type contrast above is inferred from two separately rated ATAMHS
# blocks. This item asks for the same comparison directly, in one judgement,
# so it tests the bespoke-versus-general preference with a different question
# format rather than re-using the same ratings.
#
# Tested against the scale's own no-preference midpoint ("about the same"),
# mirroring how attitudes and intentions are tested against the ATAMHS
# midpoint above. A one-sample t test treats the five ordered categories as
# interval; the Wilcoxon signed-rank test is recorded alongside it in the CSV
# as a distribution-free check that does not rest on that assumption.

comparison <- participants$comfort
comparison_answered <- comparison[!is.na(comparison)]

comparison_test <- stats::t.test(comparison_answered, mu = COMPARISON_SCALE_MIDPOINT)
comparison_wilcox <- suppressWarnings(stats::wilcox.test(
  comparison_answered, mu = COMPARISON_SCALE_MIDPOINT, exact = FALSE
))

comparison_summary <- data.frame(
  n_total = length(comparison),
  n_answered = length(comparison_answered),
  mean = mean(comparison_answered),
  sd = stats::sd(comparison_answered),
  ci95_low = comparison_test$conf.int[1],
  ci95_high = comparison_test$conf.int[2],
  t = unname(comparison_test$statistic),
  df = unname(comparison_test$parameter),
  p = comparison_test$p.value,
  d = (mean(comparison_answered) - COMPARISON_SCALE_MIDPOINT) / stats::sd(comparison_answered),
  wilcox_V = unname(comparison_wilcox$statistic),
  wilcox_p = comparison_wilcox$p.value,
  # Over everyone shown the item, matching the distribution table's
  # denominator, so a percentage quoted in prose cannot disagree with the
  # same percentage read off the table.
  pct_below_midpoint = 100 * sum(comparison < COMPARISON_SCALE_MIDPOINT, na.rm = TRUE) / length(comparison),
  pct_at_midpoint = 100 * sum(comparison == COMPARISON_SCALE_MIDPOINT, na.rm = TRUE) / length(comparison),
  pct_above_midpoint = 100 * sum(comparison > COMPARISON_SCALE_MIDPOINT, na.rm = TRUE) / length(comparison),
  stringsAsFactors = FALSE
)
write_result_csv(comparison_summary, "03_comparison_item_summary")

# Percentages are over everyone shown the item (the whole sample), so the
# non-responding category is visible rather than silently dropped -- the same
# convention the demographic tables use.
comparison_counts <- vapply(seq_along(COMPARISON_LABELS),
                            function(i) sum(comparison == i, na.rm = TRUE), integer(1))
comparison_distribution <- data.frame(
  response = c(COMPARISON_LABELS, "Prefer not to say / missing"),
  n = c(comparison_counts, sum(is.na(comparison))),
  stringsAsFactors = FALSE
)
comparison_distribution$percent <- 100 * comparison_distribution$n / length(comparison)
write_result_csv(comparison_distribution, "03_comparison_item_distribution")

write_apa_table(
  data.frame(
    Response = comparison_distribution$response,
    n = comparison_distribution$n,
    pct = fmt_num(comparison_distribution$percent, 1),
    stringsAsFactors = FALSE
  ),
  file = file.path(TEX_DIR, "comparison_item.tex"),
  caption = paste0(
    "Direct comparison of bespoke with general-purpose AI tools: ",
    "comfort using a tool designed specifically for mental health care"
  ),
  label = "tab:comparison-item",
  align = "lrr",
  header = c("Response", "$n$", "\\%"),
  note = paste0(
    "Rated 1 (\\textit{much less comfortable}) to 5 (\\textit{much more ",
    "comfortable}); 3 = \\textit{about the same}."
  )
)

message(sprintf("  comparison item: M = %.2f (SD %.2f), n = %d; %.1f%% favour bespoke, %.1f%% general",
                comparison_summary$mean, comparison_summary$sd, comparison_summary$n_answered,
                comparison_summary$pct_above_midpoint, comparison_summary$pct_below_midpoint))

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
  suffix <- if (at == "Bespoke AI") "bespoke" else "general"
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

  cell_text <- paste0(fmt_num(pair_r, 2), star(pair_p_fdr))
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

# One table for both AI types (general-purpose and bespoke measured the same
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
    besp1 = focal_matrices[["bespoke"]][i, 1], besp2 = focal_matrices[["bespoke"]][i, 2],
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
    "\\multicolumn{2}{c}{General-purpose AI} & \\multicolumn{2}{c}{Bespoke AI} \\\\",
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
    if (j > i) "" else if (j == i) "--" else fmt_num(bace_cor[i, j], 2)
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
