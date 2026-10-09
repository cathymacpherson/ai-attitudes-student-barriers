# Build the analysis frames from the scored dataset.
#
# Produces two objects:
#   participants -- one row per self-report participant (covariates, BACE)
#   long         -- two rows per participant (one per AI tool type), with the
#                   eight ATAMHS subscale scores

# Runnable on its own: sets up the session if it is not already set up.
if (!exists("SETUP_DONE")) {
  .p <- normalizePath(getwd(), winslash = "/", mustWork = TRUE)
  while (!file.exists(file.path(.p, "R", "_setup.R"))) {
    if (identical(dirname(.p), .p)) stop("Run from inside the repository.")
    .p <- dirname(.p)
  }
  source(file.path(.p, "R", "_setup.R"))
}

message("01_load_prepare: reading ", basename(DATA_FILE))
raw <- utils::read.csv(DATA_FILE, stringsAsFactors = FALSE, check.names = FALSE)

# ---- Sample selection --------------------------------------------------------

is_self <- tolower(trimws(as.character(raw$participant_type))) == "self"
n_parents <- sum(!is_self)

keep <- if (DROP_PARENT_RESPONDENTS) is_self else rep(TRUE, nrow(raw))
raw_p <- raw[keep, , drop = FALSE]

message("  respondents: ", nrow(raw), " (", n_parents,
        " parent/carer respondents excluded, self-report only)")

# ---- Sample selection flow table --------------------------------------------
# Documents each filtering/blanking step, so the final n is traceable rather
# than implicit. Starts from the already-cleaned scored dataset.

flow <- list()
add_step <- function(label, n) {
  flow[[length(flow) + 1L]] <<- data.frame(step = label, n = n, stringsAsFactors = FALSE)
}
add_step("Cleaned and scored dataset", nrow(raw))
if (DROP_PARENT_RESPONDENTS) {
  add_step("Excluded parent/carer respondents", nrow(raw) - n_parents)
}

participants <- data.frame(
  participant_id = as.character(raw_p$ResponseId),
  stringsAsFactors = FALSE
)

# ---- Demographics ------------------------------------------------------------

age_text <- if ("demo_age_1_TEXT" %in% names(raw_p)) raw_p$demo_age_1_TEXT else raw_p$demo_age
participants$age <- suppressWarnings(as.numeric(
  sub("^.*?(-?[0-9]+(\\.[0-9]+)?).*$", "\\1", trimws(as.character(age_text)))
))

gender_raw <- trimws(as.character(raw_p$demo_gender))
participants$gender <- factor(
  ifelse(gender_raw == "Male", "Male",
         ifelse(gender_raw == "Female", "Female", "Other or undisclosed")),
  levels = GENDER_LEVELS
)

# participants$gender (above) is the full, un-blanked factor and stays that
# way -- it is what descriptives and reliability read, so "Other or
# undisclosed" respondents are counted there. Modelling uses a SEPARATE
# column, gender_adj, with that level set to NA: see BLANK_OTHER_GENDER in
# 00_config.R. Only ADJUSTMENT_COVARIATES (fed into every model formula)
# references gender_adj, so the exclusion is scoped to model-fitting alone.
# Not part of the sample_flow table below: no one is added to or removed from
# the sample by this step.
participants$gender_adj <- participants$gender
n_other_gender <- 0L
if (BLANK_OTHER_GENDER) {
  other_gender <- participants$gender == "Other or undisclosed"
  n_other_gender <- sum(other_gender, na.rm = TRUE)
  participants$gender_adj[other_gender] <- NA
  if (n_other_gender > 0) {
    message("  NOTE: ", n_other_gender, " respondent(s) reported other/undisclosed gender; ",
            "retained in the sample and in descriptives/reliability, but excluded (via ",
            "gender_adj) from any model that adjusts for gender -- see BLANK_OTHER_GENDER ",
            "in 00_config.R.")
  }
}
participants$gender_adj <- droplevels(participants$gender_adj)

# Cultural background: strip the "(e.g. ...)" example list Qualtrics appends
# to each option.
cultural_group <- trimws(sub("\\s*\\(e\\.g\\..*$", "",
                             trimws(as.character(raw_p$demo_cultural_group))))
cultural_group[!nzchar(cultural_group)] <- NA_character_
participants$cultural_group <- factor(
  cultural_group,
  levels = c(
    CULTURAL_GROUP_ORDER,
    setdiff(sort(unique(stats::na.omit(cultural_group))), CULTURAL_GROUP_ORDER)
  )
)

# GenAI use frequency. Respondents who said "No"/"Not sure" to ever having
# used GenAI were not shown the frequency item and are scored 0.
genai_freq <- map_scores(raw_p$gai_s_freq, GENAI_FREQUENCY_SCORES)
if ("gai_ever" %in% names(raw_p)) {
  never <- trimws(as.character(raw_p$gai_ever)) %in% c("No", "Not sure")
  genai_freq[never] <- 0
}
participants$genai_freq <- genai_freq

participants$tech_conf <- map_scores(raw_p$tech_s_conf, CONFIDENCE_SCORES)

participants$used_ai_mh <- trimws(as.character(raw_p$gai_s_mh_use)) == "Yes"
# Factor form for modelling (04_model_0.R's exploratory extension of H1);
# the logical form above is used for descriptives.
participants$ai_mh_use <- factor(
  ifelse(is.na(participants$used_ai_mh), NA_character_,
         ifelse(participants$used_ai_mh, "Yes", "No")),
  levels = c("No", "Yes")
)

participants$education <- map_scores(raw_p$demo_education, EDUCATION_SCORES)

# EDUCATION_SCORES has no "Prefer not to say" entry (it's not an ordinal
# education level), so map_scores() above returns NA for it same as for a
# genuinely blank response. Kept separately here so descriptives can still
# report it as its own category rather than silently folding it into missing.
participants$education_raw <- trimws(as.character(raw_p$demo_education))

income_raw <- trimws(as.character(raw_p$demo_income))
income_raw[!nzchar(income_raw)] <- NA_character_
participants$income <- factor(unname(INCOME_LABELS[income_raw]),
                              levels = unname(INCOME_LABELS))

participants$age_c <- grand_center(participants$age)
participants$education_c <- grand_center(participants$education)

# ---- BACE (self-report) ------------------------------------------------------
# Pre-scored in the source dataset: mean of available items, "Not
# applicable"/"Prefer not to say" already coded missing. See BACE_SUBSCALES in
# 00_config.R for the item lists (needed only for the reliability check, not
# for these pre-computed scores).

participants$bace_total <- raw_p$bace_s_total_score
participants$bace_stigma <- raw_p$bace_s_stigma_total_score
participants$bace_practical <- raw_p$bace_s_practical_total_score
participants$bace_instrumental <- raw_p$bace_s_instrumental_total_score
participants$bace_attitudinal <- raw_p$bace_s_attitudinal_total_score
participants$bace_label_avoidance <- raw_p$bace_s_label_avoidance_total_score
participants$bace_total_c <- grand_center(participants$bace_total)
participants$bace_stigma_c <- grand_center(participants$bace_stigma)
participants$bace_practical_c <- grand_center(participants$bace_practical)
participants$bace_instrumental_c <- grand_center(participants$bace_instrumental)
participants$bace_attitudinal_c <- grand_center(participants$bace_attitudinal)
participants$bace_label_avoidance_c <- grand_center(participants$bace_label_avoidance)

# "Prefer not to say" is a refusal, not a denial: coded NA rather than "No",
# so these respondents are excluded from the comparison group rather than
# counted as reporting no concern.
concern_raw <- trimws(as.character(raw_p$mhs_concern_ever))
participants$reported_concern <- factor(
  ifelse(is.na(concern_raw) | !nzchar(concern_raw) | grepl("^Prefer", concern_raw),
         NA_character_,
         ifelse(concern_raw == "Yes", "Yes", "No")),
  levels = c("No", "Yes")
)

# ---- Severity/distress (concern-reporters only) ------------------------------
# Two single-item 1-10 self-rated severity measures, shown only to respondents
# reporting a concern (Qualtrics skip logic -- NA here already means "not
# asked", with no extra gating needed, unlike sought_support/unmet_need
# below). parse_likert (R/utils.R) rather than as.numeric: Qualtrics labels
# the endpoints ("1 - Not at all", "10 - Extremely"), and plain as.numeric()
# would silently drop both to NA.

participants$mhs_distress <- parse_likert(raw_p$mhs_distress)
participants$mhs_interference <- parse_likert(raw_p$mhs_interference)
participants$mhs_distress_c <- grand_center(participants$mhs_distress)
participants$mhs_interference_c <- grand_center(participants$mhs_interference)

# ---- Treatment-seeking status (concern-reporters only) ----------------------
# mhs_support_history and mhs_seek are shown only to the respondents who
# reported ever having a concern -- NA here means "not asked", not "No", for
# everyone else. The two are not mutually exclusive (many respondents who
# sought support also report an unmet need -- see 04_model_0.R), so each is
# built as its own binary factor rather than folded into one combined
# category.

not_concern <- is.na(participants$reported_concern) | participants$reported_concern != "Yes"

support_cols <- paste0("mhs_support_history_", 1:4)  # the four "Yes, ..." checkboxes only
support_cols <- support_cols[support_cols %in% names(raw_p)]
sought_checked <- apply(raw_p[, support_cols, drop = FALSE], c(1, 2),
                        function(v) !is.na(v) && nzchar(trimws(v)))
sought_support <- apply(sought_checked, 1, any)
# As for reported_concern above: the "Prefer not to say" checkbox is a refusal,
# so it becomes NA rather than falling through to "No" because none of the four
# "Yes, ..." boxes were ticked. No respondent ticks it alongside a "Yes" box.
pnts_col <- "mhs_support_history_6"
if (pnts_col %in% names(raw_p)) {
  sought_pnts <- !is.na(raw_p[[pnts_col]]) & nzchar(trimws(raw_p[[pnts_col]]))
  sought_support[sought_pnts] <- NA
}
# Service-list override. 31 respondents answered "No" to ever having received
# professional support, then named concrete mental health services (psychologist,
# GP, university counsellor) in response to "What types of mental health services
# have you used?". The inconsistency is entirely one-directional -- no respondent
# reported receiving support without naming a service -- so the global yes/no item,
# not the checklist, is what fails. The checklist is therefore treated as
# authoritative: naming any service counts as having sought support, including for
# the four respondents who declined to answer the global item (NA above).
service_cols <- paste0("mhs_service_types_", 1:8)  # named services only; excludes
service_cols <- service_cols[service_cols %in% names(raw_p)]  # Other/Prefer/None
if (length(service_cols)) {
  used_service <- apply(raw_p[, service_cols, drop = FALSE], 1,
                        function(v) any(!is.na(v) & nzchar(trimws(v))))
  sought_support[used_service] <- TRUE
}

sought_support[not_concern] <- NA
participants$sought_support <- factor(
  ifelse(is.na(sought_support), NA_character_, ifelse(sought_support, "Yes", "No")),
  levels = c("No", "Yes")
)

seek_raw <- trimws(as.character(raw_p$mhs_seek))
unmet_need <- ifelse(seek_raw == "Yes", TRUE, ifelse(seek_raw == "No", FALSE, NA))
unmet_need[not_concern] <- NA
participants$unmet_need <- factor(
  ifelse(is.na(unmet_need), NA_character_, ifelse(unmet_need, "Yes", "No")),
  levels = c("No", "Yes")
)

message("  sought support: ", sum(participants$sought_support == "Yes", na.rm = TRUE),
        " of ", sum(!is.na(participants$sought_support)),
        " concern-reporters; unmet need: ",
        sum(participants$unmet_need == "Yes", na.rm = TRUE),
        " of ", sum(!is.na(participants$unmet_need)))
message("  used GenAI for own mental health: ",
        sum(participants$ai_mh_use == "Yes", na.rm = TRUE),
        " of ", sum(!is.na(participants$ai_mh_use)), " (full sample, not concern-gated)")

n_bace <- sum(!is.na(participants$bace_total))
message("  BACE (self): ", n_bace, " of ", nrow(participants),
        " have a score (shown only to respondents reporting a concern)")

if (RESTRICT_TO_CONCERN_REPORTERS) {
  keep_concern <- !is.na(participants$bace_total)
  add_step(
    sprintf("Restricted to respondents reporting a mental health concern (n = %d excluded)",
            sum(!keep_concern)),
    sum(keep_concern)
  )
  participants <- participants[keep_concern, , drop = FALSE]
  message("  RESTRICT_TO_CONCERN_REPORTERS: retained ", nrow(participants), " participants")
}

# ---- Long frame: one row per participant per AI tool type -------------------
# Self-report only, so every row here uses the "_s" (self) item prefix.

raw_by_id <- raw_p[match(participants$participant_id, as.character(raw_p$ResponseId)), , drop = FALSE]

blocks <- list()
for (tool_key in names(TOOLS)) {
  prefix <- paste0("attn_", tool_key, "_s")
  scores <- lapply(ANALYSIS_SCALES, function(s) {
    score_items(raw_by_id, prefix, s$items,
                reverse = REVERSE_CONCERN_SCALES && s$reverse,
                scale_max = ATTITUDE_SCALE_MAX)
  })
  names(scores) <- names(ANALYSIS_SCALES)
  blocks[[tool_key]] <- cbind(
    participants,
    data.frame(ai_type = TOOLS[[tool_key]], stringsAsFactors = FALSE),
    as.data.frame(scores, stringsAsFactors = FALSE)
  )
}

long <- do.call(rbind, blocks)
rownames(long) <- NULL
long$ai_type <- factor(long$ai_type, levels = AI_TYPE_LEVELS)
long <- long[order(long$participant_id, long$ai_type), , drop = FALSE]

write_result_csv(participants, "01_participants")
write_result_csv(long, "01_analysis_long")

sample_flow <- do.call(rbind, flow)

# Completion time: not a filtering step (no one is included/excluded by it),
# so appended after the funnel rather than added via add_step(). Median (IQR)
# rather than mean (SD): Duration (in seconds) is wall-clock time from start
# to submission, and a handful of respondents leave the survey open for hours
# before returning to finish it, which would badly distort a mean.
duration_min <- as.numeric(raw_p[["Duration (in seconds)"]]) / 60
duration_q <- stats::quantile(duration_min, c(0.25, 0.5, 0.75), na.rm = TRUE)
sample_flow <- rbind(
  sample_flow,
  data.frame(
    step = "Median completion time (IQR), minutes",
    n = sprintf("%s [%s, %s]", fmt_num(duration_q[2], 1),
                fmt_num(duration_q[1], 1), fmt_num(duration_q[3], 1)),
    stringsAsFactors = FALSE
  )
)
# Numbers are still computed and saved (00_sample_flow.csv) for reference;
# no sample_flow.tex table is written.
write_result_csv(sample_flow, "00_sample_flow")

message("  participants: ", nrow(participants))
message("  long rows: ", nrow(long))
