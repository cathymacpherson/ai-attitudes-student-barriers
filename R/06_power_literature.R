# A priori power analysis for the paper's three actual main-effect hypotheses --
# does having a mental health concern relate to attitudes/intentions toward
# AI (Model 0), does stigma-related barrier severity relate to attitudes/
# intentions (Model A's marginal effect for the BACE stigma component), and
# does PRACTICAL barrier severity relate to attitudes/intentions (Model A's
# marginal effect for the BACE practical/instrumental component). NOT
# extending this study's own fitted model or any pilot sample: NOTHING IN
# THIS SCRIPT USES THE COLLECTED DATA -- the design, variance components and
# effect sizes are all specified from external published sources.
# simr::makeLmer builds a model directly from those parameters and powerSim
# simulates from it.
#
# EVERYTHING IS IN STANDARDISED UNITS: total outcome variance is fixed at 1
# and partitioned into a
# between-participant component (the ICC) and a residual component
# (1 - ICC), so an effect of b = 0.30 is 0.30 total SDs and no conversion
# between the source studies' response scales (or ours) is required.
#
# All three hypotheses are modelled with the SAME within (ai_type) x between
# (predictor) structure Model 0 / Model A actually use, with the ai_type x
# predictor interaction and the ai_type main effect both fixed at zero -- not
# because any hypothesis makes a claim about the interaction, but so that the
# model's marginal effect of the predictor (averaged over ai_type, which is
# what both real models report) is mathematically identical to the raw
# predictor coefficient tested here. Keeping ai_type and the two-observations-
# per-participant structure in the synthetic design (rather than a plain
# single-row-per-participant regression) matters: averaging two correlated
# within-participant ratings is more precise than a single rating, so
# dropping that structure would understate power relative to what the real
# analysis does.
#
# EFFECT SIZES.
#
#   (1) Concern -> attitudes/intentions (anchors Model 0's reported_concern):
#
#   Li, Peng & Rheu (2024), Telemedicine and e-Health, 30(3), 722-730. N = 393
#   US adults with depression/anxiety symptoms (208 AI-chatbot nonusers, 185
#   users), surveyed in 2021. Their Table 2 (nonusers, N = 208) reports the
#   zero-order correlation between psychological distress (PHQ-2 + GAD-2
#   combined) and intention to adopt an AI mental health chatbot at r = .21
#   (p < .01) -- a direct, already-standardised anchor, and the nonuser
#   subgroup is the better match to this study's SONA sample (mostly not
#   existing AI-mental-health-tool users) than their user subgroup, whose
#   correlations run implausibly high (e.g. self-stigma-with-intention r =
#   .07 among nonusers vs the same pair's near-universal r > .6 for every
#   predictor among users, suggestive of common-method inflation in that
#   subgroup -- not used here for that reason).
#
#   Kosyluk, Baeder, Greene, Tran, Bolton, Loecher, DiEva & Galea (2024),
#   JMIR Formative Research, 8, e45959. N = 329 US adults recruited via
#   MTurk. Their full-sample logistic regression predicting chatbot USE
#   found DSM-5 Level 1 Cross-Cutting Symptom Measure severity a significant
#   positive predictor: B = 0.02, SE = 0.01, p = .002, with the scale's own
#   M = 30.0, SD = 22.4 reported in their Table 1 -- unlike their label-
#   avoidance coefficient (see barriers, below), this one IS convertible.
#   Per-SD logit slope = 0.02 x 22.4 = 0.448; converting a continuous
#   logistic-regression slope to a latent-variable correlation via
#   r = beta / sqrt(beta^2 + pi^2/3) (the standard result for a logit link
#   with logistic-distributed latent error, variance pi^2/3 ~ 3.29) gives
#   r ~ 0.24 -- independently convergent with Li et al.'s r = .21 above,
#   despite different samples, outcomes (use vs. intention) and methods,
#   which is why both are used as parallel anchors rather than picking one.
#   Both predictors (symptom severity here, psychological distress above)
#   are CONTINUOUS current-severity gradients, not a binary ever-had-a-
#   concern indicator like Model 0's reported_concern; each r is used as an
#   approximate stand-in for the standardised strength of that association,
#   the same way Hoffman et al.'s continuous self-stigma scale stands in for
#   BACE's stigma score below.
#
#   (2) Stigma-related barriers -> attitudes/intentions (anchors Model A's
#   marginal effect for the BACE stigma component):
#
#   Hoffman, Oppert & Owen (2024), Computers in Human Behavior: Artificial
#   Humans, 2(2), 100086. N = 109 Australian young adults (M age = 21.46,
#   61% female, 30% in psychology-related degrees/occupations, recruited via
#   a university campus) -- a much closer population match to this paper's
#   student sample than Li et al.'s or Kosyluk et al.'s US MTurk samples.
#   Their Table 1 reports help-seeking
#   self-stigma (human-delivered therapy) correlated with attitudes toward
#   AI-delivered therapy at r = .36 (p < .01) -- used as the PRIMARY target:
#   help-seeking self-stigma is conceptually the closest published analogue
#   to BACE's stigma-related barrier subscale.
#
#   Li, Peng & Rheu (2024), same paper and table as above. Two further
#   barriers-to-care-adjacent correlations with adoption intention, bracketing
#   Hoffman's anchor from below: social stigma r = .20 (p < .01) and
#   self-stigma r = .09 (not significant). Self-stigma is used as the
#   CONSERVATIVE alternative target and social stigma as an intermediate
#   point, so the power table shows the actual spread the literature gives
#   rather than a single number.
#
#   Kosyluk et al. (2024), same paper as above. Label avoidance (measured
#   via the SSOSH) was the only significant predictor of chatbot use among
#   currently-distressed participants (n = 83): B = 0.13, SE = 0.06, p = .04.
#   NOT used as a quantitative anchor, unlike their symptom-severity finding
#   above: the SSOSH's own scale mean/SD is not reported anywhere in this
#   paper, so (unlike the DSM-5 measure, whose M/SD Table 1 does report)
#   there is no way to convert this raw logit coefficient without inventing
#   an assumption about the predictor's scale. Retained as qualitative
#   corroboration only: label avoidance predicts MORE, not less, chatbot
#   engagement, the same direction as the anchors actually used.
#
#   (3) Practical barriers -> attitudes/intentions (anchors Model A's
#   marginal effect for the BACE practical/instrumental component):
#
#   NO QUANTITATIVE ANCHOR IS USED. Rackoff, Zhang & Newman (2025), Digital
#   Health, 11, 1-9 (N = 428 US college students) is the closest available
#   study -- population-matched and structurally close to this paper's own
#   concern-gated barriers items -- but it does not report what this
#   hypothesis needs: a correlation between a CONTINUOUS practical-barrier-
#   severity score and a continuous attitude/intention score. What it
#   reports instead is a categorical comparison of which REASONS
#   participants cite for not using traditional vs. chatbot-delivered
#   support (their Table 3): financial reasons (d = -1.01), not enough time
#   (d = -1.29) and stigma concerns (d = -0.56) were all cited LESS often
#   for chatbots than for traditional services, while "no need for
#   services" (d = 0.44) and "don't think it would help" (d = 0.65) were
#   cited MORE often for chatbots -- a within-person comparison of barrier-
#   TYPE prevalence across two modalities, not a between-person severity-
#   predicts-attitude relationship. Converting one of these into a
#   pseudo-r would answer a different question than the one Model A asks,
#   so no attempt is made; instead this term is held at zero throughout,
#   which turns it into a check that the simulation recovers the nominal
#   false-positive rate. Rackoff et al.'s finding is
#   retained as qualitative context only: practical/access barriers appear
#   LESS salient for AI-delivered support than for traditional care, while
#   doubts about helpfulness appear MORE salient -- relevant to interpreting
#   a null or weak result here, not a target to power towards.
#
#   Maas & Hox (2005), Methodology, 1, 86-92. Reports power across a RANGE
#   of intraclass correlations rather than one assumed
#   value, since no external estimate of the within-participant correlation
#   between a respondent's general-purpose and purpose-built ratings is available
#   in the literature (using this study's own ICC would defeat the purpose
#   of an anchor independent of the collected data).

if (!exists("SETUP_DONE")) {
  .p <- normalizePath(getwd(), winslash = "/", mustWork = TRUE)
  while (!file.exists(file.path(.p, "R", "_setup.R"))) {
    if (identical(dirname(.p), .p)) stop("Run from inside the repository.")
    .p <- dirname(.p)
  }
  source(file.path(.p, "R", "_setup.R"))
}
# Deliberately no require_data() call: this file must not touch the
# collected analysis frame at any point.

message("06_power_literature")

stopifnot(requireNamespace("simr", quietly = TRUE))
if (utils::packageVersion("lme4") < "2.0") {
  stop("06_power_literature requires lme4 >= 2.0; simr's makeLmer fails on lme4 1.x. ",
       "Run install.packages(c('Matrix','lme4','lmerTest','simr')).",
       call. = FALSE)
}

simr::simrOptions(lmerTestDdf = "Satterthwaite")

# ---- Externally specified assumptions ---------------------------------------

POWER_SEED_BASE <- 900000
POWER_NSIM <- 1000
POWER_NSIM_CURVE <- 1000
POWER_ALPHA <- ALPHA

# Reference points, not design targets: Model 0's reported_concern applies to
# the full self-report sample; Model A's BACE scores only to concern-reporters.
POWER_TARGET_N_CONCERN <- 342
POWER_TARGET_N_BARRIERS <- 246
POWER_BREAKS <- c(25, 50, 75, 100, 150, 200, 246, 342, 400, 500, 600)

POWER_CORES <- max(1L, min(6L, parallel::detectCores(logical = TRUE) - 1L))
POWER_ICCS <- c(0.3, 0.5, 0.7)

# ---- Effect-size targets, by hypothesis --------------------------------------
# include_curve = FALSE for the practical-barriers null: there is no target
# to trace a sample-size curve towards, only a false-positive rate to check
# at the reference n.

HYPOTHESES <- list(
  concern = list(
    label = "Mental health concern -> attitudes/intentions",
    target_n = POWER_TARGET_N_CONCERN,
    anchors = list(
      list(key = "concern_li", r = 0.21, include_curve = TRUE,
           label = "\\quad Psychological distress -> adoption intention",
           source = "Li et al. (2024)"),
      list(key = "concern_kosyluk", r = 0.24, include_curve = TRUE,
           label = "\\quad DSM-5 symptom severity -> chatbot use (converted)",
           source = "Kosyluk et al. (2024)")
    )
  ),
  barriers_stigma = list(
    label = "Stigma-related barriers -> attitudes/intentions",
    target_n = POWER_TARGET_N_BARRIERS,
    anchors = list(
      list(key = "barriers_conservative", r = 0.09, include_curve = TRUE,
           label = "\\quad Self-stigma -> intention (conservative, ns)",
           source = "Li et al. (2024)"),
      list(key = "barriers_moderate", r = 0.20, include_curve = TRUE,
           label = "\\quad Social stigma -> intention",
           source = "Li et al. (2024)"),
      list(key = "barriers_primary", r = 0.36, include_curve = TRUE,
           label = "\\quad Help-seeking self-stigma -> AI attitudes (primary)",
           source = "Hoffman et al. (2024)")
    )
  ),
  barriers_practical = list(
    label = "Practical barriers -> attitudes/intentions",
    target_n = POWER_TARGET_N_BARRIERS,
    anchors = list(
      list(key = "practical_null", r = 0, include_curve = FALSE,
           label = "\\quad No published anchor (false-positive check)",
           source = "No published precedent")
    )
  )
)

# ---- Synthetic design -------------------------------------------------------
# ai_type (purpose-built 0/1) is within-participant, every participant contributes
# both rows; predictor_c is a between-participant continuous score,
# quantile-spaced so it is standard normal by construction. The ai_type main
# effect itself is fixed at 0: it is not part of any hypothesis, and its
# value has no bearing on the predictor main effect's power when the
# interaction is also fixed at 0 (removing it entirely, i.e. a plain
# single-row-per-participant design, would understate power -- see header).

make_design <- function(n_participants) {
  base <- data.frame(
    participant_id = factor(seq_len(n_participants)),
    predictor_c = as.numeric(scale(stats::qnorm(
      seq_len(n_participants) / (n_participants + 1)
    )))
  )
  rbind(cbind(base, purpose_built = 0L), cbind(base, purpose_built = 1L))
}

build_model <- function(n_participants, icc, b_predictor) {
  simr::makeLmer(
    y ~ purpose_built + predictor_c + purpose_built:predictor_c + (1 | participant_id),
    fixef = c("(Intercept)" = 4, "purpose_built" = 0, "predictor_c" = b_predictor,
              "purpose_built:predictor_c" = 0),
    VarCorr = icc,
    sigma = sqrt(1 - icc),
    data = make_design(n_participants)
  )
}

# ---- Verify the constructed model carries the intended parameters ------------

check_icc <- 0.5
check_model <- build_model(POWER_TARGET_N_BARRIERS, check_icc, b_predictor = 0.36)
check_vc <- as.data.frame(lme4::VarCorr(check_model))
check_between <- check_vc$vcov[check_vc$grp == "participant_id"]
check_resid <- check_vc$vcov[check_vc$grp == "Residual"]

stopifnot(
  isTRUE(all.equal(unname(lme4::fixef(check_model)[["predictor_c"]]), 0.36)),
  isTRUE(all.equal(unname(lme4::fixef(check_model)[["purpose_built:predictor_c"]]), 0)),
  isTRUE(all.equal(check_between, check_icc)),
  isTRUE(all.equal(check_resid, 1 - check_icc))
)
message("  parameter check passed: between var = ", fmt_num(check_between, 3),
        ", residual var = ", fmt_num(check_resid, 3),
        ", implied ICC = ", fmt_num(check_between / (check_between + check_resid), 3))

# ---- Condition table --------------------------------------------------------
# Built with explicit loops into a list accumulator, rather than deeply
# nested anonymous lapply/do.call calls, so the structure stays legible.

anchor_rows <- list()
for (h in names(HYPOTHESES)) {
  for (a in HYPOTHESES[[h]]$anchors) {
    anchor_rows[[length(anchor_rows) + 1L]] <- data.frame(
      hypothesis = h, key = a$key, r = a$r, target_n = HYPOTHESES[[h]]$target_n,
      include_curve = a$include_curve, stringsAsFactors = FALSE
    )
  }
}
all_anchors <- do.call(rbind, anchor_rows)

condition_rows <- list()
for (i in seq_len(nrow(all_anchors))) {
  anchor <- all_anchors[i, ]
  for (icc in POWER_ICCS) {
    condition_rows[[length(condition_rows) + 1L]] <- data.frame(
      key = anchor$key, icc = icc, n_participants = anchor$target_n,
      b_predictor = anchor$r, nsim = POWER_NSIM, part = "target",
      stringsAsFactors = FALSE
    )
    if (anchor$include_curve) {
      for (n in POWER_BREAKS) {
        condition_rows[[length(condition_rows) + 1L]] <- data.frame(
          key = anchor$key, icc = icc, n_participants = n,
          b_predictor = anchor$r, nsim = POWER_NSIM_CURVE, part = "curve",
          stringsAsFactors = FALSE
        )
      }
    }
  }
}
conditions <- do.call(rbind, condition_rows)
conditions$seed <- POWER_SEED_BASE + seq_len(nrow(conditions))

run_condition <- function(i) {
  row <- conditions[i, ]
  model <- build_model(row$n_participants, row$icc, b_predictor = row$b_predictor)
  sim <- summary(simr::powerSim(
    model, test = simr::fixed("predictor_c", "t"), nsim = row$nsim,
    alpha = POWER_ALPHA, seed = row$seed, progress = FALSE
  ))
  data.frame(
    row, power = sim$mean, ci_low = sim$lower, ci_high = sim$upper,
    successes = sim$successes, trials = sim$trials,
    stringsAsFactors = FALSE
  )
}

message("  running ", nrow(conditions), " conditions (",
        format(sum(conditions$nsim), big.mark = ","), " model fits) on ",
        POWER_CORES, " core", if (POWER_CORES > 1L) "s" else "")

power_started <- Sys.time()
if (POWER_CORES > 1L) {
  cluster <- parallel::makeCluster(POWER_CORES)
  invisible(parallel::clusterEvalQ(cluster, {
    suppressPackageStartupMessages({
      library(lme4)
      library(lmerTest)
      library(simr)
    })
    simr::simrOptions(lmerTestDdf = "Satterthwaite")
    NULL
  }))
  parallel::clusterExport(
    cluster, varlist = c("conditions", "make_design", "build_model",
                        "POWER_ALPHA", "run_condition"),
    envir = environment()
  )
  results <- parallel::parLapplyLB(cluster, seq_len(nrow(conditions)), run_condition)
  parallel::stopCluster(cluster)
} else {
  results <- lapply(seq_len(nrow(conditions)), run_condition)
}
power_results <- do.call(rbind, results)

message("  completed in ",
        fmt_num(as.numeric(difftime(Sys.time(), power_started, units = "mins")), 1),
        " minutes")

power_at_target <- power_results[power_results$part == "target", ]
power_curves <- power_results[power_results$part == "curve", ]
write_result_csv(power_results, "06_power_literature_results")
write_result_csv(power_at_target, "06_power_literature_at_target_n")
write_result_csv(power_curves, "06_power_literature_curves")

for (icc in POWER_ICCS) {
  rows <- power_at_target[power_at_target$icc == icc, ]
  message("    ICC ", icc, ": ", paste(sprintf(
    "%s %s%%", rows$key, fmt_num(100 * rows$power, 1)
  ), collapse = "; "))
}

n_for_80 <- function(key, icc) {
  rows <- power_curves[power_curves$key == key & power_curves$icc == icc, ]
  reached <- rows$n_participants[rows$power >= 0.80]
  if (!length(reached)) NA_integer_ else as.integer(min(reached))
}
n80_range <- function(key) {
  ns <- vapply(POWER_ICCS, function(i) n_for_80(key, i), integer(1))
  if (all(is.na(ns))) return("--")
  if (length(unique(ns[!is.na(ns)])) == 1L) return(as.character(unique(ns[!is.na(ns)])))
  paste0(min(ns, na.rm = TRUE), "--", max(ns, na.rm = TRUE))
}

# ---- Assumptions table ------------------------------------------------------

write_apa_table(
  data.frame(
    Parameter = c(
      "Design", "Reference $n$ (concern hypothesis)",
      "Reference $n$ (barriers hypotheses)", "Ratings per participant",
      "Outcome metric", "Intraclass correlation",
      "Concern $\\rightarrow$ outcome", "\\quad (convergent)",
      "Stigma barriers $\\rightarrow$ outcome (conservative)",
      "\\quad (moderate)", "\\quad (primary)",
      "Practical barriers $\\rightarrow$ outcome",
      "ai\\_type main effect \\& interaction (all hypotheses)",
      "$\\alpha$ (two-tailed)", "Simulations per estimate"
    ),
    Value = c(
      "2 (tool type, within) $\\times$ continuous concern/barrier score (between)",
      as.character(POWER_TARGET_N_CONCERN), as.character(POWER_TARGET_N_BARRIERS), "2",
      "Standardised (total variance = 1)",
      paste(fmt_r(POWER_ICCS, 2), collapse = ", "),
      "$r$ = .21", "$r$ = .24", "$r$ = .09", "$r$ = .20", "$r$ = .36",
      "Not specified (held at 0; false-positive check)",
      "Fixed at 0 (not part of any hypothesis)",
      fmt_r(POWER_ALPHA, 2), format(POWER_NSIM, big.mark = ",")
    ),
    Source = c(
      "Present study", "Present study (current full self-report $n$)",
      "Present study (current BACE-eligible $n$)", "Present study",
      "---", "Maas \\& Hox (2005)",
      "Li et al. (2024), psychological distress",
      "Kosyluk et al. (2024), DSM-5 symptom severity (converted)",
      "Li et al. (2024), self-stigma", "Li et al. (2024), social stigma",
      "Hoffman et al. (2024), help-seeking self-stigma",
      "No published precedent",
      "Present study", "Convention", "---"
    ),
    stringsAsFactors = FALSE
  ),
  file = file.path(TEX_DIR, "power_literature_assumptions.tex"),
  caption = "Parameters specified for the literature-anchored a priori power analysis of the paper's main effects",
  label = "tab:power-literature-assumptions",
  align = "lll",
  size = "\\small",
  header = c("Parameter", "Value", "Source")
)

# ---- Power table -------------------------------------------------------------

power_cell <- function(key, icc) {
  row <- power_at_target[power_at_target$key == key & power_at_target$icc == icc, ]
  if (!nrow(row)) return("--")
  paste0(fmt_num(100 * row$power[1], 1), "\\%")
}

power_spec <- list(
  list(key = "concern_li", label = "Mental health concern (psychological distress)",
       target = "$r$ = .21", n_label = as.character(POWER_TARGET_N_CONCERN)),
  list(key = "concern_kosyluk", label = "\\quad Mental health concern (symptom severity, convergent)",
       target = "$r$ = .24", n_label = as.character(POWER_TARGET_N_CONCERN)),
  list(key = "barriers_conservative", label = "Stigma barriers -- self-stigma (conservative)",
       target = "$r$ = .09", n_label = as.character(POWER_TARGET_N_BARRIERS)),
  list(key = "barriers_moderate", label = "Stigma barriers -- social stigma",
       target = "$r$ = .20", n_label = as.character(POWER_TARGET_N_BARRIERS)),
  list(key = "barriers_primary", label = "Stigma barriers -- help-seeking self-stigma (primary)",
       target = "$r$ = .36", n_label = as.character(POWER_TARGET_N_BARRIERS)),
  list(key = "practical_null", label = "Practical barriers (false-positive check)",
       target = "$b$ = 0", n_label = as.character(POWER_TARGET_N_BARRIERS))
)

power_tab <- do.call(rbind, lapply(power_spec, function(spec) data.frame(
  Effect = spec$label, Target = spec$target, RefN = spec$n_label,
  p30 = power_cell(spec$key, 0.3),
  p50 = power_cell(spec$key, 0.5),
  p70 = power_cell(spec$key, 0.7),
  N80 = n80_range(spec$key),
  stringsAsFactors = FALSE
)))

write_apa_table(
  power_tab,
  file = file.path(TEX_DIR, "power_literature.tex"),
  caption = "Literature-anchored a priori power for the paper's three main-effect hypotheses",
  label = "tab:power-literature",
  align = "llrrrrr",
  size = "\\small",
  header = c(
    "Effect", "Target", "Reference $n$", "Power ICC .30", "Power ICC .50",
    "Power ICC .70", "$n$ for 80\\%"
  )
)

message("  N for 80% power: concern (Li) = ", n80_range("concern_li"),
        ", concern (Kosyluk) = ", n80_range("concern_kosyluk"),
        "; stigma barriers conservative = ", n80_range("barriers_conservative"),
        ", moderate = ", n80_range("barriers_moderate"),
        ", primary = ", n80_range("barriers_primary"),
        "; practical barriers = ", n80_range("practical_null"))
