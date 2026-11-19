# Help-seeking barriers and attitudes toward generative AI for mental health

Mixed-effects analyses of the relationship between help-seeking barriers
(BACE) and attitudes/behavioural intentions toward general-purpose versus
purpose-built generative AI tools for mental health, among Australian university
students.

This repository contains the analysis code only. It expects a de-identified,
scored dataset supplied separately (see [Data](#data) below) and produces
tidy result CSVs and Overleaf-ready LaTeX table fragments.

## Run

```bash
Rscript run_analysis.R
```

The power analysis (`06_power_literature.R`) is a literature-anchored a
priori simulation (it uses no collected data) and takes several minutes. To
skip it while iterating on the models:

```bash
RUN_POWER=0 Rscript run_analysis.R
```

### Running one step at a time

Each step script sets up the session itself if it has not been set up
already, so any of them can be run on its own from anywhere inside the
repository:

```r
source("R/04_model_a.R")
```

Steps that model the data call `require_data()`, which sources
`01_load_prepare.R` only if the analysis frames are not already in the
session.

## Data

Place a de-identified, scored CSV at `data/ai_attitudes_student_barriers.csv`,
with its codebook at `data/codebook.csv`. Expected columns are documented by
the item-scoring logic in `R/01_load_prepare.R` and the questionnaire
structure in `R/00_config.R`.

The dataset contains only the variables needed to reproduce the results.
Variables used solely to describe the sample (household income, cultural
background, completion time, and the mental health characteristics not used
in any model) are not included, so the sample- and mental-health-
characteristics tables are not produced here.

## Requirements

```r
install.packages(c("lme4", "lmerTest", "emmeans", "simr", "ggplot2", "clubSandwich"))
```

`lme4 >= 2.0` is required: `simr::makeLmer` calls `lme4::getReCovs`, which is
absent in lme4 1.x.

## Pipeline steps

| Script | Produces |
|---|---|
| `01_load_prepare.R` | Analysis frames (`participants`, `long`) |
| `02_reliability.R` | Internal consistency of the BACE and ATAMHS subscales |
| `03_descriptives.R` | ATAMHS descriptives, BACE x ATAMHS correlations |
| `04_model_0.R` | Mental health concern / treatment-seeking history predictors |
| `04_model_severity.R` | Continuous symptom-severity predictors |
| `04_model_a.R` | BACE (barriers to care) predictors |
| `05_figures.R` | Figures |
| `06_power_literature.R` | Literature-anchored a priori power simulation |
| `07_diagnostics.R` | Residual diagnostics and cluster-robust standard errors |
| `08_preview.R` | Wraps every table fragment into one document for checking |

## Outputs

Written to `outputs/results/`: tidy CSVs at the top level, LaTeX table
fragments in `tables/`, figures in `figures/`, and `preview_all_tables.tex`
for a one-shot compile check of every table.

## Optional: HTML table preview

```bash
python3 render_tables.py
```

Renders `outputs/results/tables/*.tex` as a single HTML page
(`outputs/results/tables_preview.html`) for viewing without a LaTeX
toolchain.
