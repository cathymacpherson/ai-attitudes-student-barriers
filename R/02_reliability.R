# Reliability of the BACE subscales in this sample.
#
# Uses item-level data directly from the raw export: the pre-computed BACE
# scores in the scored dataset carry only the final mean, not the items alpha
# needs.

if (!exists("SETUP_DONE")) {
  .p <- normalizePath(getwd(), winslash = "/", mustWork = TRUE)
  while (!file.exists(file.path(.p, "R", "_setup.R"))) {
    if (identical(dirname(.p), .p)) stop("Run from inside the repository.")
    .p <- dirname(.p)
  }
  source(file.path(.p, "R", "_setup.R"))
}
require_data()

message("02_reliability")

raw <- utils::read.csv(DATA_FILE, stringsAsFactors = FALSE, check.names = FALSE)
raw_p <- raw[
  raw$ResponseId %in% participants$participant_id,
  , drop = FALSE
]
raw_p <- raw_p[match(participants$participant_id, raw_p$ResponseId), , drop = FALSE]

rel_rows <- list()
for (key in names(BACE_SUBSCALES)) {
  spec <- BACE_SUBSCALES[[key]]
  m <- item_matrix(raw_p, "bace_s", spec$items, reverse = FALSE, scale_max = BACE_SCALE_MAX)
  # Observed range, and the sample split into three bands of the 0--3 scale.
  # Subscale scores are item means, so they are continuous: the bands are
  # [0, 1], (1, 2) and [2, 3], and are reported as a partition (they sum to
  # 100%) rather than as two tails, which read misleadingly as complementary.
  # A barriers measure on which most of a sample scores "not at all" or "a
  # little" has little variance left to relate to anything, so this split
  # bounds how much any BACE association in this sample could show.
  score <- participants[[paste0("bace_", key)]]
  score <- score[!is.na(score)]
  rel_rows[[length(rel_rows) + 1L]] <- data.frame(
    scale = spec$label, short_label = spec$short_label, exploratory = spec$exploratory,
    n_items = length(spec$items),
    # n/Mean_SD are the pre-scored subscale means from participants$bace_<key>
    # (01_load_prepare.R -- "mean of applicable items", Clement et al., 2012),
    # not derived from m: they describe the subscale score every respondent
    # with a concern actually has, independent of alpha/mean_inter_item_r's
    # own pairwise-complete handling of item-level "Not applicable" responses
    # below.
    n = sum(!is.na(participants[[paste0("bace_", key)]])),
    Mean_SD = mean_sd(participants[[paste0("bace_", key)]], 2),
    observed_min = min(score),
    observed_max = max(score),
    pct_at_most_1 = 100 * mean(score <= 1),
    pct_between_1_2 = 100 * mean(score > 1 & score < 2),
    pct_at_least_2 = 100 * mean(score >= 2),
    alpha = cronbach_alpha(m),
    mean_inter_item_r = mean_inter_item_r(m),
    stringsAsFactors = FALSE
  )
}
bace_reliability <- do.call(rbind, rel_rows)
write_result_csv(bace_reliability, "02_bace_reliability")

# Header rows split the original, hypothesis-driven subscales (Clement et
# al., 2012) from the exploratory regroupings, so short_label doesn't need to
# repeat "BACE"/"(exploratory)" on every row.
bace_table_rows <- list()
last_exploratory <- NA
for (i in seq_len(nrow(bace_reliability))) {
  if (!identical(bace_reliability$exploratory[i], last_exploratory)) {
    group_label <- if (bace_reliability$exploratory[i]) "Exploratory BACE subscales" else "Original BACE subscales"
    bace_table_rows[[length(bace_table_rows) + 1L]] <- data.frame(
      Scale = group_label, Items = "", Mean_SD = "", Range = "",
      pct_at_most_1 = "", pct_between_1_2 = "", pct_at_least_2 = "",
      alpha = "", r = "",
      stringsAsFactors = FALSE
    )
    last_exploratory <- bace_reliability$exploratory[i]
  }
  bace_table_rows[[length(bace_table_rows) + 1L]] <- data.frame(
    Scale = paste0("\\quad ", bace_reliability$short_label[i]),
    Items = bace_reliability$n_items[i],
    Mean_SD = bace_reliability$Mean_SD[i],
    Range = sprintf("%s--%s", fmt_num(bace_reliability$observed_min[i], 2),
                    fmt_num(bace_reliability$observed_max[i], 2)),
    pct_at_most_1 = fmt_num(bace_reliability$pct_at_most_1[i], 1),
    pct_between_1_2 = fmt_num(bace_reliability$pct_between_1_2[i], 1),
    pct_at_least_2 = fmt_num(bace_reliability$pct_at_least_2[i], 1),
    alpha = fmt_num(bace_reliability$alpha[i], 2),
    r = fmt_num(bace_reliability$mean_inter_item_r[i], 2),
    stringsAsFactors = FALSE
  )
}
bace_reliability_table <- do.call(rbind, bace_table_rows)

write_apa_table(
  bace_reliability_table,
  file = file.path(TEX_DIR, "bace_subscales.tex"),
  caption = "BACE subscale descriptive statistics and internal consistency",
  label = "tab:bace-subscales",
  align = "lrrcrrrrr",
  size = "\\small",
  header = c("Scale", "Items", "$M$ ($SD$)", "Range", "\\% $\\leq$ 1",
             "\\% 1--2", "\\% $\\geq$ 2", "$\\alpha$",
             "Mean inter-item $r$"),
  note = paste0(
    "Scored 0--", BACE_SCALE_MAX, "; higher scores indicate more barriers. ",
    "Scores are item means, so the three percentage columns partition the ",
    "sample and sum to 100\\%. ",
    "$\\alpha$ = Cronbach's alpha; $r$ = mean inter-item correlation."
  )
)

message("  BACE reliability (alpha): ",
        paste(sprintf("%s = %.2f", bace_reliability$scale, bace_reliability$alpha),
              collapse = "; "))

# ---- ATAMHS reliability: attitudes and behavioural intentions ---------------
# Both are two-item subscales, so Spearman-Brown is the appropriate
# coefficient, split by AI tool type. No respondent-group split: this sample
# is self-report only.

atamhs_rel_rows <- list()
for (tool_key in names(TOOLS)) {
  prefix <- paste0("attn_", tool_key, "_s")
  for (key in MODEL_OUTCOMES) {
    spec <- SUBSCALES[[key]]
    m <- item_matrix(raw_p, prefix, spec$items, reverse = spec$reverse)
    attempted <- rowSums(!is.na(m)) > 0
    any_missing <- attempted & rowSums(is.na(m)) > 0
    atamhs_rel_rows[[length(atamhs_rel_rows) + 1L]] <- data.frame(
      subscale = spec$label, subscale_key = key, ai_type = TOOLS[[tool_key]],
      n_items = ncol(m),
      n_attempted = sum(attempted),
      n_complete = sum(stats::complete.cases(m)),
      pct_any_missing = 100 * sum(any_missing) / sum(attempted),
      coefficient = "Spearman-Brown",
      estimate = spearman_brown(m),
      inter_item_r = mean_inter_item_r(m),
      stringsAsFactors = FALSE
    )
  }
}
atamhs_reliability <- do.call(rbind, atamhs_rel_rows)
write_result_csv(atamhs_reliability, "02_atamhs_reliability")

# ---- Reliability of the bespoke-minus-general difference ---------------------
# Every tool-type x predictor interaction in this paper (Models 0, severity
# and A) is, for a two-level within-participant factor, a model of the
# bespoke-minus-general difference. So the reliability of that difference --
# not of either component subscale -- is what bounds those interaction terms.
#
# Two highly correlated measures leave little reliable variance in their
# difference: the true-score variances largely cancel while the error
# variances add. The classical expression (Lord & Novick, 1968) is
#
#   r_dd = (r_1 s_1^2 + r_2 s_2^2 - 2 r_12 s_1 s_2) /
#          (s_1^2 + s_2^2 - 2 r_12 s_1 s_2)
#
# with r_1, r_2 the component reliabilities (Spearman-Brown, above), s_1, s_2
# their SDs, and r_12 the correlation between the two tool-type ratings.
# Computed on complete pairs only, so the SDs and r_12 describe one sample.
diff_rel_rows <- list()
for (key in MODEL_OUTCOMES) {
  spec <- SUBSCALES[[key]]
  d <- long[, c("participant_id", "ai_type", key)]
  gen <- d[d$ai_type == TOOLS$gen, c("participant_id", key)]
  besp <- d[d$ai_type == TOOLS$besp, c("participant_id", key)]
  paired <- merge(gen, besp, by = "participant_id", suffixes = c("_gen", "_besp"))
  paired <- paired[stats::complete.cases(paired), , drop = FALSE]

  g <- paired[[paste0(key, "_gen")]]
  b <- paired[[paste0(key, "_besp")]]
  s_gen <- stats::sd(g)
  s_besp <- stats::sd(b)
  r_tools <- stats::cor(g, b)
  r_gen <- atamhs_reliability$estimate[
    atamhs_reliability$subscale_key == key & atamhs_reliability$ai_type == TOOLS$gen]
  r_besp <- atamhs_reliability$estimate[
    atamhs_reliability$subscale_key == key & atamhs_reliability$ai_type == TOOLS$besp]

  denominator <- s_gen^2 + s_besp^2 - 2 * r_tools * s_gen * s_besp
  diff_rel_rows[[length(diff_rel_rows) + 1L]] <- data.frame(
    subscale = spec$label, subscale_key = key,
    n = nrow(paired),
    sd_general = s_gen, sd_bespoke = s_besp, sd_difference = stats::sd(b - g),
    r_general = r_gen, r_bespoke = r_besp, r_tools = r_tools,
    reliability_difference =
      (r_gen * s_gen^2 + r_besp * s_besp^2 - 2 * r_tools * s_gen * s_besp) / denominator,
    stringsAsFactors = FALSE
  )
}
atamhs_difference_reliability <- do.call(rbind, diff_rel_rows)
write_result_csv(atamhs_difference_reliability, "02_atamhs_difference_reliability")

diff_order <- match(
  atamhs_reliability$subscale_key[atamhs_reliability$ai_type == TOOLS$gen],
  atamhs_difference_reliability$subscale_key
)

write_apa_table(
  data.frame(
    Subscale = atamhs_reliability$subscale[atamhs_reliability$ai_type == "General-purpose AI"],
    Items = atamhs_reliability$n_items[atamhs_reliability$ai_type == "General-purpose AI"],
    gen_n = atamhs_reliability$n_complete[atamhs_reliability$ai_type == "General-purpose AI"],
    gen_r = fmt_num(atamhs_reliability$estimate[atamhs_reliability$ai_type == "General-purpose AI"], 2),
    besp_n = atamhs_reliability$n_complete[atamhs_reliability$ai_type == "Bespoke AI"],
    besp_r = fmt_num(atamhs_reliability$estimate[atamhs_reliability$ai_type == "Bespoke AI"], 2),
    # Matched on subscale_key rather than relying on both tables having been
    # built in the same row order.
    r_tools = fmt_num(atamhs_difference_reliability$r_tools[diff_order], 2),
    r_dd = fmt_num(atamhs_difference_reliability$reliability_difference[diff_order], 2),
    stringsAsFactors = FALSE
  ),
  file = file.path(TEX_DIR, "atamhs_reliability.tex"),
  caption = "Internal consistency of the ATAMHS attitudes and behavioural intentions subscales",
  label = "tab:atamhs-reliability",
  align = "lrrrrrrr",
  header = paste(
    "Subscale & Items &",
    "\\multicolumn{2}{c}{General-purpose AI} & \\multicolumn{2}{c}{Bespoke AI} &",
    "\\multicolumn{2}{c}{Bespoke $-$ general} \\\\",
    "\\cmidrule(lr){3-4} \\cmidrule(lr){5-6} \\cmidrule(lr){7-8}",
    " & & $n$ & $r_{SB}$ & $n$ & $r_{SB}$ & $r_{12}$ & $r_{dd}$"
  ),
  note = paste0(
    "$r_{SB}$ = Spearman-Brown coefficient, reported for these two-item ",
    "subscales in place of Cronbach's alpha, which is unstable at two items. ",
    "$n$ is the number of respondents with both items answered. ",
    "$r_{12}$ = correlation between the two tool-type ratings; ",
    "$r_{dd}$ = reliability of their difference."
  )
)

# Zero-order correlation between the two subscales, split by tool type.
att_intent_cor <- data.frame(
  ai_type = unlist(TOOLS),
  r = vapply(names(TOOLS), function(tool_key) {
    tool_label <- TOOLS[[tool_key]]
    d <- long[long$ai_type == tool_label, c("att", "intent")]
    stats::cor(d$att, d$intent, use = "pairwise.complete.obs")
  }, numeric(1)),
  row.names = NULL, stringsAsFactors = FALSE
)
write_result_csv(att_intent_cor, "02_att_intent_correlation")

message("  ATAMHS reliability (Spearman-Brown): ", paste(
  sprintf("%s (%s) = %.2f", atamhs_reliability$subscale, atamhs_reliability$ai_type,
          atamhs_reliability$estimate),
  collapse = "; "
))
message("  ATAMHS % any missing item (of respondents attempting that subscale): ", paste(
  sprintf("%s (%s) = %.1f%%", atamhs_reliability$subscale, atamhs_reliability$ai_type,
          atamhs_reliability$pct_any_missing),
  collapse = "; "
))
message("  attitudes-intentions correlation: ", paste(
  sprintf("%s r = %.2f", att_intent_cor$ai_type, att_intent_cor$r), collapse = "; "
))
