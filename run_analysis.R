# Barriers to care (BACE) and attitudes/intentions toward general-purpose
# versus purpose-built mental health AI, among university students (self-report).
#
# Reads a scored dataset from data/ai_attitudes_student_barriers.csv and writes tidy
# result CSVs plus Overleaf-ready LaTeX table fragments to outputs/results/.
#
# Run the whole pipeline from the repository root:
#   Rscript run_analysis.R
#
# Individual steps can also be run on their own, from any directory inside the
# repository, because each one sets up the session if it has not been set up
# already:
#   source("R/04_model_a.R")
#
# Requires lme4 >= 2.0, lmerTest, emmeans, simr, clubSandwich, ggplot2.

options(warn = 1)

script_dir <- local({
  args <- commandArgs(trailingOnly = FALSE)
  file_arg <- grep("^--file=", args, value = TRUE)
  if (length(file_arg)) {
    dirname(normalizePath(sub("^--file=", "", file_arg[1]), winslash = "/"))
  } else {
    normalizePath(".", winslash = "/")
  }
})

source(file.path(script_dir, "R", "_setup.R"))

message("Analysis pipeline")
message("  root:    ", ROOT)
message("  outputs: ", OUT_DIR)
message("  sample:  self-report only",
        if (RESTRICT_TO_CONCERN_REPORTERS) " (restricted to concern-reporters)" else " (full sample)")

STEPS <- c("01_load_prepare", "02_reliability", "03_descriptives",
           "04_model_0", "04_model_severity", "04_model_a",
           "04_model_a_equivalence", "06_power_literature",
           "07_diagnostics", "05_figures")

# 06_power_literature simulates tens of thousands of model refits, run in
# parallel, and takes ~15 minutes. Set RUN_POWER=0 in the environment to
# skip it while iterating.
skip_power <- identical(Sys.getenv("RUN_POWER"), "0")
if (skip_power) {
  STEPS <- setdiff(STEPS, "06_power_literature")
  message("  (skipping 06_power_literature; RUN_POWER=0)")
}

for (step in STEPS) {
  source(file.path(script_dir, "R", paste0(step, ".R")))
  message("")
}

if (skip_power) {
  for (path in list.files(TEX_DIR, pattern = "^power_", full.names = TRUE)) {
    record_output(path)
  }
  for (path in list.files(OUT_DIR, pattern = "^06_.*\\.csv$", full.names = TRUE)) {
    record_output(path)
  }
}
remove_stale_outputs()
message("")

source(file.path(script_dir, "R", "08_preview.R"))
message("")

manifest <- list(
  generated_at = format(Sys.time(), "%Y-%m-%dT%H:%M:%S%z"),
  r_version = paste(R.version$major, R.version$minor, sep = "."),
  steps = STEPS,
  sample = list(
    restrict_to_concern_reporters = RESTRICT_TO_CONCERN_REPORTERS,
    n_participants = nrow(participants),
    n_with_bace = sum(!is.na(participants$bace_total))
  ),
  csv_files = sort(basename(list.files(OUT_DIR, pattern = "\\.csv$"))),
  tex_files = sort(basename(list.files(TEX_DIR, pattern = "\\.tex$"))),
  fig_files = sort(basename(list.files(FIG_DIR, pattern = "\\.(pdf|png)$")))
)

writeLines(
  c("{",
    sprintf('  "generated_at": "%s",', manifest$generated_at),
    sprintf('  "r_version": "%s",', manifest$r_version),
    sprintf('  "steps": [%s],', paste0('"', STEPS, '"', collapse = ", ")),
    '  "sample": {',
    sprintf('    "restrict_to_concern_reporters": %s,', tolower(as.character(RESTRICT_TO_CONCERN_REPORTERS))),
    sprintf('    "n_participants": %d,', manifest$sample$n_participants),
    sprintf('    "n_with_bace": %d', manifest$sample$n_with_bace),
    '  },',
    sprintf('  "csv_files": [%s],', paste0('"', manifest$csv_files, '"', collapse = ", ")),
    sprintf('  "tex_files": [%s],', paste0('"', manifest$tex_files, '"', collapse = ", ")),
    sprintf('  "fig_files": [%s]', paste0('"', manifest$fig_files, '"', collapse = ", ")),
    "}"),
  file.path(OUT_DIR, "manifest.json")
)

message("Done. ", length(manifest$tex_files), " LaTeX fragments in ", TEX_DIR)
