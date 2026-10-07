# Equivalence tests for the Model A main effects.
#
# Model A returns a non-significant BACE main effect for every component and
# both outcomes. On its own that is only a failure to detect: it does not
# distinguish "there is no useful relationship here" from "this sample could
# not have found one". These tests make the distinction, by asking whether
# effects the size of the published ones can be rejected.
#
# Two one-sided tests (TOST). For a bound Delta, one test takes H0: theta <=
# -Delta and the other H0: theta >= +Delta; the equivalence p-value is the
# larger of the two. p < .05 rejects effects as large as Delta in either
# direction, and is equivalent to the 90% CI falling entirely inside
# +/- Delta.
#
# The bounds are not invented here. EQUIVALENCE_BENCHMARKS (00_config.R)
# carries the same three published stigma effects the a priori power analysis
# was anchored to, so the power table and this one answer the same question
# from opposite sides: 06_power_literature.R says the design could detect
# r = .36 with ~100% power, and this step says r = .36 is rejected.
#
# Everything is converted to the correlation metric rather than the bounds
# being converted to each model's raw scale. The ATAMHS outcomes are 1--7 and
# the BACE components 0--3 with differing SDs, so a raw bound would differ
# per row; standardising instead makes the bound a constant that can be read
# off the column header and compared directly with the published r.
#
# Main effects only: the hypotheses (H3, H4) and the published anchors are
# both about a barriers-to-outcome relationship, not about tool type, and
# there is no published interaction effect to test against.

if (!exists("SETUP_DONE")) {
  .p <- normalizePath(getwd(), winslash = "/", mustWork = TRUE)
  while (!file.exists(file.path(.p, "R", "_setup.R"))) {
    if (identical(dirname(.p), .p)) stop("Run from inside the repository.")
    .p <- dirname(.p)
  }
  source(file.path(.p, "R", "_setup.R"))
}
require_data()

message("04_model_a_equivalence")

BACE_TERM <- c(
  total = "bace_total_c", stigma = "bace_stigma_c", practical = "bace_practical_c",
  instrumental = "bace_instrumental_c", attitudinal = "bace_attitudinal_c",
  label_avoidance = "bace_label_avoidance_c"
)

main_effects <- utils::read.csv(
  file.path(OUT_DIR, "04_model_a_main_effect.csv"), stringsAsFactors = FALSE
)

# ---- Benchmarks agree with the ones the power analysis actually simulated ----
# EQUIVALENCE_BENCHMARKS is a second copy of numbers that 06_power_literature.R
# also hard-codes (see the note in 00_config.R). Compare against that step's
# own output rather than trusting the two to stay in step by hand.
power_results_file <- file.path(OUT_DIR, "06_power_literature_results.csv")
if (file.exists(power_results_file)) {
  power_results <- utils::read.csv(power_results_file, stringsAsFactors = FALSE)
  for (bench in EQUIVALENCE_BENCHMARKS) {
    simulated <- unique(power_results$b_predictor[power_results$key == bench$key])
    if (!length(simulated)) {
      warning("Equivalence benchmark '", bench$key,
              "' has no matching scenario in the power analysis output.",
              call. = FALSE)
    } else if (!isTRUE(all.equal(simulated, bench$r))) {
      warning("Equivalence benchmark '", bench$key, "' is r = ", bench$r,
              " but the power analysis simulated ", paste(simulated, collapse = "/"),
              ". EQUIVALENCE_BENCHMARKS (00_config.R) and HYPOTHESES ",
              "(R/06_power_literature.R) have drifted apart.", call. = FALSE)
    }
  }
} else {
  message("  (no power analysis output to cross-check benchmarks against)")
}

# ---- Scale of each model: total SD of the outcome, SD of the predictor -------
# Refit each Model A model to recover its variance components. The outcome SD
# is sqrt(random intercept + residual), the same total-variance definition
# descriptive_baselines.tex uses for its d, and the one the power simulation
# standardised to 1. The predictor SD is taken on that model's own estimation
# sample, so beta describes the data the coefficient came from.
scale_rows <- list()
for (outcome in MODEL_A_OUTCOMES) {
  for (bkey in names(BACE_SUBSCALES)) {
    bterm <- BACE_TERM[[bkey]]
    model_vars <- c(outcome, "ai_type", bterm, ADJUSTMENT_COVARIATES, "participant_id")
    dat <- long[stats::complete.cases(long[, model_vars]), , drop = FALSE]

    form <- stats::as.formula(paste(
      outcome, "~ ai_type *", bterm, "+", paste(ADJUSTMENT_COVARIATES, collapse = " + "),
      "+ (1 | participant_id)"
    ))
    fit <- fit_lmer(form, dat)$fit
    if (is.null(fit)) next

    # One BACE score per participant, so the predictor SD is taken over
    # participants, not over the two rows each of them contributes.
    per_participant <- dat[!duplicated(dat$participant_id), bterm]

    scale_rows[[length(scale_rows) + 1L]] <- data.frame(
      outcome_key = outcome, bace_key = bkey,
      sd_outcome_total = sqrt(random_intercept_var(fit) + residual_var(fit)),
      sd_bace = stats::sd(per_participant, na.rm = TRUE),
      stringsAsFactors = FALSE
    )
  }
}
model_scales <- do.call(rbind, scale_rows)

# ---- TOST against each benchmark --------------------------------------------
eq_rows <- list()
for (i in seq_len(nrow(main_effects))) {
  row <- main_effects[i, ]
  sc <- model_scales[
    model_scales$outcome_key == row$outcome_key & model_scales$bace_key == row$bace_key, ]
  if (!nrow(sc)) next

  df <- row$df
  # Recover the SE the published interval was built from, rather than
  # assuming a normal quantile.
  se <- (row$ci95_high - row$ci95_low) / (2 * stats::qt(0.975, df))
  # b (outcome points per BACE point) -> beta (SD per SD).
  to_beta <- sc$sd_bace / sc$sd_outcome_total

  for (bench in EQUIVALENCE_BENCHMARKS) {
    bound_b <- bench$r * sc$sd_outcome_total / sc$sd_bace
    p_lower <- stats::pt((row$estimate + bound_b) / se, df, lower.tail = FALSE)
    p_upper <- stats::pt((row$estimate - bound_b) / se, df, lower.tail = TRUE)

    eq_rows[[length(eq_rows) + 1L]] <- data.frame(
      outcome = row$outcome, outcome_key = row$outcome_key,
      bace_scale = row$bace_scale, bace_key = row$bace_key,
      exploratory = row$exploratory,
      benchmark_key = bench$key, benchmark_r = bench$r,
      benchmark_label = bench$label, benchmark_source = bench$source,
      estimate = row$estimate, se = se, df = df,
      sd_outcome_total = sc$sd_outcome_total, sd_bace = sc$sd_bace,
      bound_raw = bound_b,
      beta = row$estimate * to_beta,
      beta_ci90_low = (row$estimate - stats::qt(0.95, df) * se) * to_beta,
      beta_ci90_high = (row$estimate + stats::qt(0.95, df) * se) * to_beta,
      p_tost = max(p_lower, p_upper),
      stringsAsFactors = FALSE
    )
  }
}
equivalence <- do.call(rbind, eq_rows)

# Same multiplicity structure as the main effects themselves (04_model_a.R):
# within outcome, separately within the core and exploratory families, across
# the three components. Each benchmark is its own family -- the three bounds
# are three different questions, not three tests of one. Adjustment makes an
# equivalence claim harder, not easier, so this is the conservative direction.
equivalence$p_tost_fdr <- NA_real_
for (grp in unique(with(equivalence,
                        paste(outcome_key, exploratory, benchmark_key, sep = "|")))) {
  idx <- which(with(equivalence,
                    paste(outcome_key, exploratory, benchmark_key, sep = "|")) == grp)
  equivalence$p_tost_fdr[idx] <- stats::p.adjust(equivalence$p_tost[idx],
                                                 method = P_ADJUST_METHOD)
}
equivalence$rejected <- equivalence$p_tost_fdr < 0.05

write_result_csv(equivalence, "04_model_a_equivalence")

# ---- Table -------------------------------------------------------------------
# One row per outcome x component, one p column per benchmark, grouped by the
# core/exploratory split used throughout.
bench_keys <- vapply(EQUIVALENCE_BENCHMARKS, function(b) b$key, character(1))
bench_rs <- vapply(EQUIVALENCE_BENCHMARKS, function(b) b$r, numeric(1))

base <- equivalence[equivalence$benchmark_key == bench_keys[1], ]
base <- base[order(base$exploratory,
                   match(base$outcome_key, MODEL_A_OUTCOMES),
                   match(base$bace_key, names(BACE_SUBSCALES))), ]

eq_table_rows <- list()
last_exploratory <- NA
for (i in seq_len(nrow(base))) {
  if (!identical(base$exploratory[i], last_exploratory)) {
    group_label <- if (base$exploratory[i]) "Exploratory BACE components" else "Core BACE components"
    eq_table_rows[[length(eq_table_rows) + 1L]] <- data.frame(
      Outcome = group_label, Component = "", beta = "", ci = "",
      p1 = "", p2 = "", p3 = "", stringsAsFactors = FALSE
    )
    last_exploratory <- base$exploratory[i]
  }
  ps <- vapply(bench_keys, function(bk) {
    hit <- equivalence$benchmark_key == bk &
      equivalence$outcome_key == base$outcome_key[i] &
      equivalence$bace_key == base$bace_key[i]
    fmt_p(equivalence$p_tost_fdr[hit])
  }, character(1))

  eq_table_rows[[length(eq_table_rows) + 1L]] <- data.frame(
    Outcome = base$outcome[i],
    Component = paste0("\\quad ", BACE_SUBSCALES[[base$bace_key[i]]]$short_label),
    beta = fmt_num(base$beta[i], 2),
    ci = fmt_ci(base$beta_ci90_low[i], base$beta_ci90_high[i], 2),
    p1 = ps[[1]], p2 = ps[[2]], p3 = ps[[3]],
    stringsAsFactors = FALSE
  )
}
equivalence_table <- do.call(rbind, eq_table_rows)

write_apa_table(
  equivalence_table,
  file = file.path(TEX_DIR, "model_a_equivalence.tex"),
  caption = paste0(
    "Equivalence tests of the BACE main effects against the published ",
    "stigma-related effect sizes the power analysis was anchored to"
  ),
  label = "tab:model-a-equivalence",
  align = "llrcrrr",
  header = paste(
    "Outcome & Component & $\\beta$ & 90\\% CI &",
    sprintf("\\multicolumn{%d}{c}{Equivalence $p$ against benchmark} \\\\", length(bench_rs)),
    sprintf("\\cmidrule(lr){5-%d}", 4 + length(bench_rs)),
    paste(c("", "", "", "", sprintf("$r$ = %s", sub("^0", "", sprintf("%.2f", bench_rs)))),
          collapse = " & ")
  ),
  note = paste0(
    "$\\beta$ = main effect in SD units, averaged over tool type. ",
    "$p < .05$ rejects a true effect as large as that benchmark. ",
    "Benchmark sources: ",
    paste(vapply(EQUIVALENCE_BENCHMARKS, function(b)
      sprintf("$r$ = %s, %s", sub("^0", "", sprintf("%.2f", b$r)), b$source),
      character(1)), collapse = "; "), "."
  )
)

message("  tested ", nrow(base), " main effects against ", length(bench_rs), " benchmarks")
for (bench in EQUIVALENCE_BENCHMARKS) {
  hit <- equivalence$benchmark_key == bench$key
  message("    r = ", bench$r, " (", bench$source, "): rejected in ",
          sum(equivalence$rejected[hit]), " of ", sum(hit), " models")
}
