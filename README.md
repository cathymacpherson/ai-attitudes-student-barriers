# Help-seeking barriers and attitudes toward generative AI for mental health

This repository provides the code to run mixed-effects analyses of the relationship between help-seeking barriers (BACE) and attitudes and behavioural intentions toward general-purpose versus purpose-built generative AI tools for mental health, among Australian university students. It is designed to support the publication: *"Help-Seeking Barriers and Attitudes Toward Generative AI for Mental Health Among Australian University Students"*.

This repository contains the analysis code only. The de-identified dataset is published separately (see [Data](#data) below).

## Run the analyses in full

```bash
Rscript run_analysis.R
```

The power analysis (`06_power_literature.R`) is a literature-anchored a priori
simulation (it uses no collected data) and takes several minutes. To skip it
while iterating on the models:

```bash
RUN_POWER=0 Rscript run_analysis.R
```

### Running one step at a time

Each step script sets up the session itself if it has not been set up already, so any of them can be run on its own from anywhere inside the repository:

```r
source("R/04_model_a.R")
```

Steps that model the data call `require_data()`, which sources
`01_load_prepare.R` only if the analysis frames are not already in the
session.

## Data

Place the de-identified data at `data/ai_attitudes_student_barriers.csv`, with
its codebook at `data/codebook.csv`. These can be downloaded from Mendeley data, DOI: 10.17632/ndbw7tx33r.1

Expected columns are documented by the item-scoring logic in `R/01_load_prepare.R` and the questionnaire structure in `R/00_config.R`.

The dataset contains only the variables needed to reproduce the results.
Variables used solely to describe the sample (household income, cultural
background, generative AI use frequency, completion time, and the mental health
characteristics not used in any model) are not included, so the sample- and
mental-health-characteristics tables presented in the publication are not
produced here. Treatment-seeking history is provided as a single derived
indicator (`mhs_sought_support`, described in the codebook) rather than the
individual support-history and service-type items it was derived from. This
decision was made to preserve data anonymity.

For the same reason, the dataset has been minimally modified: age was
bottom-coded at 17 years and top-coded at 30 years, and the smallest education
categories were merged with adjacent ones (Year 10 into Year 12; postgraduate
into bachelor or honours). Age and education are covariates in every model, so
results from models that adjust for them (the descriptive baselines, Models 0,
severity and A, and the diagnostics) differ slightly from those in the
publication, typically in the last reported digit. All reported effects
reproduce in direction and statistical significance. Tables from analyses that
do not adjust for these covariates (reliability, ATAMHS descriptives, BACE
correlations and simple slopes) and the power analysis reproduce exactly.

## Requirements

| Package | Minimum | Why |
|---|---|---|
| lme4 | 2.0 | `simr::makeLmer` calls `lme4::getReCovs`, absent in lme4 1.x |
| lmerTest | — | Satterthwaite degrees of freedom |
| emmeans | — | Estimated means and contrasts |
| simr | 1.0.10 | Power simulation |
| ggplot2 | — | Figures (`05_figures.R`) |
| clubSandwich | — | Cluster-robust standard errors (`07_diagnostics.R`) |

```r
install.packages(c("lme4", "lmerTest", "emmeans", "simr", "ggplot2", "clubSandwich"))
```

## Pipeline steps

| Script | Produces |
|---|---|
| `01_load_prepare.R` | Analysis frames (`participants`, `long`) |
| `02_reliability.R` | Internal consistency of the BACE and ATAMHS subscales |
| `03_descriptives.R` | ATAMHS descriptives, midpoint comparisons, BACE x ATAMHS correlations |
| `04_model_0.R` | Mental health concern / treatment-seeking history predictors |
| `04_model_severity.R` | Continuous symptom-severity predictors |
| `04_model_a.R` | BACE (barriers to care) predictors |
| `04_model_a_equivalence.R` | Equivalence tests for the BACE predictors |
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
