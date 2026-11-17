# Three figures:
#
# Figure 1 shows a model's headline result as a dot-and-whisker plot
# (estimate + 95% CI) -- the natural form since each quantity already is an
# estimate with an interval. Significance is carried by shape alone (filled
# vs. open point), both plain black, so it survives greyscale print.
#
# Figures 2 and 3: does the purpose-built-vs-general gap close as barriers
# increase, for the core (H3/H4) and exploratory BACE components
# respectively? Colour there marks AI type identity, not significance.
#
# No figure for the overall tool-type effect (descriptive_baselines.tex): with
# only two outcomes and no further breakdown, the table already says
# everything a two-point dot-and-whisker plot would. No figure for Model
# severity (H2) either: every effect there is null, so a plot would show
# nothing a table doesn't already say.

if (!exists("SETUP_DONE")) {
  .p <- normalizePath(getwd(), winslash = "/", mustWork = TRUE)
  while (!file.exists(file.path(.p, "R", "_setup.R"))) {
    if (identical(dirname(.p), .p)) stop("Run from inside the repository.")
    .p <- dirname(.p)
  }
  source(file.path(.p, "R", "_setup.R"))
}
require_data()

# Each model's results are needed, not just the scored data. Sourced only if
# this is a fresh session.
if (!exists("model_0_main_effects", envir = globalenv())) {
  source(file.path(R_DIR, "04_model_0.R"), local = globalenv())
}

suppressPackageStartupMessages(library(ggplot2))
emmeans::emm_options(lmer.df = "satterthwaite", lmerTest.limit = 5000, pbkrtest.limit = 5000)

message("05_figures")

# ---- Shared style -------------------------------------------------------
# Figure 1 is plain black -- significance is carried by shape (filled vs.
# open point) alone, not by colour. Figures 2 and 3's navy/orange mark
# AI-type identity rather than significance (see file header).

COLOUR_SIG <- "#000000"
COLOUR_NS <- "#000000"
COLOUR_GENERAL <- "#0D366B"
COLOUR_PURPOSE_BUILT <- "#EB6834"

# "Times", not "Times New Roman": the renderer used to build the figures
# does not recognise the latter as an installed family name.
fig_theme <- ggplot2::theme_minimal(base_size = 12, base_family = "Times") +
  ggplot2::theme(
    legend.position = "bottom",
    panel.grid = ggplot2::element_blank(),
    strip.text = ggplot2::element_text(family = "Times", face = "bold"),
    axis.line = ggplot2::element_line(colour = "black", linewidth = 0.4),
    axis.ticks = ggplot2::element_line(colour = "black", linewidth = 0.4)
  )

# Saves both a vector copy (Overleaf/print) and a PNG (viewing without a PDF
# reader), and registers both with the stale-output tracker so a figure that
# stops being generated is removed rather than left behind.
save_figure <- function(plot, name, width, height) {
  for (ext in c("pdf", "png")) {
    path <- file.path(FIG_DIR, paste0(name, ".", ext))
    ggplot2::ggsave(path, plot, width = width, height = height, units = "in", dpi = 300)
    record_output(path)
  }
  message("  wrote ", name, ".pdf / .png")
  invisible(NULL)
}

# Figures use the unabbreviated outcome names: a facet strip has no column
# header or caption row to supply context the way a table does, so "Attitudes"
# alone would not say attitudes towards what. Tables keep the short labels.
fig_label <- function(s) if (!is.null(s$figure_label)) s$figure_label else s$label

outcome_labels <- vapply(ANALYSIS_SCALES[MODEL_OUTCOMES], fig_label, character(1))
# Result CSVs carry the short table label, so map short -> long before
# factoring; using the long labels as levels alone would match nothing.
outcome_label_map <- stats::setNames(
  outcome_labels,
  vapply(ANALYSIS_SCALES[MODEL_OUTCOMES], function(s) s$label, character(1))
)
to_fig_label <- function(x) {
  mapped <- unname(outcome_label_map[as.character(x)])
  ifelse(is.na(mapped), as.character(x), mapped)
}

# ---- Figure 1: H1 main effects (concern / treatment-seeking history) -------
# The predictor's marginal main effect (Yes vs. No), averaged equally over
# both AI types -- model_0.tex's "Marginal main effect" block -- across the
# three predictors, faceted by outcome.

fig1_dat <- model_0_main_effects
fig1_dat$predictor <- factor(fig1_dat$predictor, levels = rev(unname(vapply(
  CONCERN_PREDICTORS, function(p) p$label, character(1)
))))
fig1_dat$outcome <- factor(to_fig_label(fig1_dat$outcome), levels = outcome_labels)
fig1_dat$sig <- factor(
  ifelse(!is.na(fig1_dat$p_fdr) & fig1_dat$p_fdr < ALPHA, "p < .05", "n.s."),
  levels = c("p < .05", "n.s.")
)

fig1 <- ggplot2::ggplot(
  fig1_dat,
  ggplot2::aes(x = estimate, y = predictor, colour = sig, shape = sig)
) +
  ggplot2::geom_vline(xintercept = 0, linetype = "dashed", colour = "grey60") +
  ggplot2::geom_errorbar(
    ggplot2::aes(xmin = ci95_low, xmax = ci95_high),
    width = 0.15, linewidth = 0.6
  ) +
  ggplot2::geom_point(size = 3, fill = "white", stroke = 1) +
  ggplot2::scale_colour_manual(values = c("p < .05" = COLOUR_SIG, "n.s." = COLOUR_NS)) +
  ggplot2::scale_shape_manual(values = c("p < .05" = 16, "n.s." = 21)) +
  ggplot2::facet_wrap(~outcome) +
  ggplot2::labs(
    x = expression(paste("Coefficient (", italic(b), "): Yes - No")),
    y = NULL, colour = NULL, shape = NULL
  ) +
  fig_theme

save_figure(fig1, "model_0_predictors", width = 9, height = 3.5)

# ---- Figures 2-3: does the purpose-built-vs-general gap close as barriers increase? --
# Refits the interaction model per outcome x BACE component (04_model_a.R
# keeps coefficient tables, not the fitted objects) and predicts across the
# observed BACE range, rather than just the three simple-slopes points, so
# the convergence is visible as a smooth trend rather than three dots. Core
# and exploratory components get their own figure, same split as Model A's
# own tables (model_a.tex vs. model_a_exploratory.tex): Figure 2 is the
# confirmatory (H3/H4) story; Figure 3 is where the actual significant
# effect lives (attitudinal/treatment-belief), with instrumental/practical
# and label avoidance alongside it for comparison.

bace_interaction_predictions <- function(bace_keys) {
  pred_rows <- list()
  for (outcome in MODEL_OUTCOMES) {
    outcome_label <- fig_label(ANALYSIS_SCALES[[outcome]])
    for (key in bace_keys) {
      bterm <- paste0("bace_", key, "_c")
      component_label <- BACE_SUBSCALES[[key]]$short_label
      model_vars <- c(outcome, "ai_type", bterm, ADJUSTMENT_COVARIATES, "participant_id")
      dat <- long[stats::complete.cases(long[, model_vars]), , drop = FALSE]

      form <- stats::as.formula(paste(
        outcome, "~ ai_type *", bterm, "+", paste(ADJUSTMENT_COVARIATES, collapse = " + "),
        "+ (1 | participant_id)"
      ))
      fit <- lmerTest::lmer(form, data = dat, REML = TRUE)

      bace_range <- seq(min(dat[[bterm]]), max(dat[[bterm]]), length.out = 40)
      at_list <- stats::setNames(list(bace_range), bterm)
      emm <- suppressMessages(
        emmeans::emmeans(fit, stats::as.formula(paste("~ai_type |", bterm)), at = at_list)
      )
      pred <- as.data.frame(emm)
      pred$outcome <- outcome_label
      pred$component <- component_label
      # Shift back onto the raw 0-3 BACE scale for the axis, since the _c
      # term is only meaningful centred inside the model.
      pred$bace_score <- pred[[bterm]] + mean(long[[paste0("bace_", key)]], na.rm = TRUE)
      pred_rows[[length(pred_rows) + 1L]] <- pred
    }
  }

  predictions <- do.call(rbind, pred_rows)
  predictions$outcome <- factor(to_fig_label(predictions$outcome), levels = outcome_labels)
  predictions$component <- factor(
    predictions$component,
    levels = vapply(BACE_SUBSCALES[bace_keys], function(s) s$short_label, character(1))
  )
  predictions$ai_type <- factor(predictions$ai_type, levels = AI_TYPE_LEVELS)
  predictions
}

bace_interaction_plot <- function(predictions) {
  ggplot2::ggplot(
    predictions,
    ggplot2::aes(x = bace_score, y = emmean, colour = ai_type, fill = ai_type)
  ) +
    ggplot2::geom_ribbon(ggplot2::aes(ymin = lower.CL, ymax = upper.CL), alpha = 0.15, colour = NA) +
    ggplot2::geom_line(linewidth = 0.8) +
    ggplot2::scale_colour_manual(values = c("General-purpose AI" = COLOUR_GENERAL, "Purpose-built AI" = COLOUR_PURPOSE_BUILT)) +
    ggplot2::scale_fill_manual(values = c("General-purpose AI" = COLOUR_GENERAL, "Purpose-built AI" = COLOUR_PURPOSE_BUILT)) +
    ggplot2::facet_grid(outcome ~ component) +
    ggplot2::labs(
      x = "BACE component score (0-3)", y = "Predicted score (1-7)",
      colour = NULL, fill = NULL
    ) +
    fig_theme
}

core_predictions <- bace_interaction_predictions(c("total", "stigma", "practical"))
fig2 <- bace_interaction_plot(core_predictions)
save_figure(fig2, "model_a_bace_interaction", width = 10, height = 6)

exploratory_predictions <- bace_interaction_predictions(
  c("instrumental", "attitudinal", "label_avoidance")
)
fig3 <- bace_interaction_plot(exploratory_predictions)
save_figure(fig3, "model_a_bace_interaction_exploratory", width = 10, height = 6)

message("  wrote 3 figures (pdf + png) to ", sub(
  paste0("^", normalizePath(ROOT, winslash = "/"), "/"), "",
  normalizePath(FIG_DIR, winslash = "/", mustWork = FALSE)
))
