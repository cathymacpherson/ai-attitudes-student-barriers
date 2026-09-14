# Reliability of the BACE subscales in this sample.
#
# Uses item-level data directly from the raw export: the pre-computed BACE
# scores in the scored dataset carry only the final mean, not the items alpha
# needs.

if (!exists("PAPER2_SETUP")) {
  .p <- normalizePath(getwd(), winslash = "/", mustWork = TRUE)
  while (!file.exists(file.path(.p, "R", "_setup.R"))) {
    if (identical(dirname(.p), .p)) stop("Run from inside the repository.")
    .p <- dirname(.p)
  }
  source(file.path(.p, "R", "_setup.R"))
}
paper2_require_data()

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
      Scale = group_label, Items = "", Mean_SD = "", alpha = "", r = "",
      stringsAsFactors = FALSE
    )
    last_exploratory <- bace_reliability$exploratory[i]
  }
  bace_table_rows[[length(bace_table_rows) + 1L]] <- data.frame(
    Scale = paste0("\\quad ", bace_reliability$short_label[i]),
    Items = bace_reliability$n_items[i],
    Mean_SD = bace_reliability$Mean_SD[i],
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
  align = "lrrrr",
  header = c("Scale", "Items", "$M$ ($SD$)", "$\\alpha$", "Mean inter-item $r$"),
  note = paste0(
    "Scored 0--", BACE_SCALE_MAX, "; higher scores indicate more barriers. ",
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

write_apa_table(
  data.frame(
    Subscale = atamhs_reliability$subscale[atamhs_reliability$ai_type == "General-purpose AI"],
    Items = atamhs_reliability$n_items[atamhs_reliability$ai_type == "General-purpose AI"],
    gen_n = atamhs_reliability$n_complete[atamhs_reliability$ai_type == "General-purpose AI"],
    gen_r = fmt_num(atamhs_reliability$estimate[atamhs_reliability$ai_type == "General-purpose AI"], 2),
    besp_n = atamhs_reliability$n_complete[atamhs_reliability$ai_type == "Bespoke AI"],
    besp_r = fmt_num(atamhs_reliability$estimate[atamhs_reliability$ai_type == "Bespoke AI"], 2),
    stringsAsFactors = FALSE
  ),
  file = file.path(TEX_DIR, "atamhs_reliability.tex"),
  caption = "Internal consistency of the ATAMHS attitudes and behavioural intentions subscales",
  label = "tab:atamhs-reliability",
  align = "lrrrrr",
  header = paste(
    "Subscale & Items &",
    "\\multicolumn{2}{c}{General-purpose AI} & \\multicolumn{2}{c}{Bespoke AI} \\\\",
    "\\cmidrule(lr){3-4} \\cmidrule(lr){5-6}",
    " & & $n$ & $r_{SB}$ & $n$ & $r_{SB}$"
  ),
  note = paste0(
    "$r_{SB}$ = Spearman-Brown coefficient, reported for these two-item ",
    "subscales in place of Cronbach's alpha, which is unstable at two items. ",
    "$n$ is the number of respondents with both items answered."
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
