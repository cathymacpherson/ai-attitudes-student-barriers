# Configuration ---------------------------------------------------------------
#
# Barriers to care (BACE) and how they relate to attitudes and behavioural
# intentions toward general-purpose versus bespoke mental health AI, among
# university students (self-report).

# ---- Project paths ----------------------------------------------------------

find_project_root <- function(start = getwd()) {
  marker <- file.path("R", "_setup.R")
  path <- normalizePath(start, winslash = "/", mustWork = TRUE)
  repeat {
    if (file.exists(file.path(path, marker))) return(path)
    parent <- dirname(path)
    if (identical(parent, path)) {
      stop("Could not locate the project root. Run this script from inside ",
           "the repository.", call. = FALSE)
    }
    path <- parent
  }
}

ROOT <- find_project_root()
DATA_FILE <- file.path(ROOT, "data", "cleaned_scored_data.csv")
OUT_DIR <- file.path(ROOT, "outputs", "results")
TEX_DIR <- file.path(OUT_DIR, "tables")
FIG_DIR <- file.path(OUT_DIR, "figures")

# ---- Sample definition -------------------------------------------------------

# Self-report only: two parent/carer respondents report on a child, a
# different population and questionnaire target, and are too few (n = 2) to
# analyse on their own.
DROP_PARENT_RESPONDENTS <- TRUE

# BACE (Barriers to Access to Care Evaluation) is shown only to respondents
# who reported ever having a mental health concern -- Qualtrics skip logic,
# not missing data. The full self-report sample is retained here; a model
# that includes a BACE score restricts itself automatically to the
# concern-reporting subset via complete-case selection.
RESTRICT_TO_CONCERN_REPORTERS <- FALSE

# ---- Measures: ATAMHS -------------------------------------------------------
#
# Only attitudes and intentions are used as outcomes here (see 04_model_a.R);
# the other six subscales are scored for the descriptive correlation table in
# 03_descriptives.R. No SCALE_OVERRIDES: privacy, oversight and environmental
# concern are not modelled here, so the as-specified two-item privacy scale is
# fine for a descriptive table.

ATTITUDE_SCALE_MAX <- 7

SUBSCALES <- list(
  pu        = list(items = 1:4,   label = "Perceived usefulness",             reverse = FALSE),
  peou      = list(items = 5:6,   label = "Perceived ease of use",            reverse = FALSE),
  att       = list(items = 7:8,   label = "Attitudes towards AI",             reverse = FALSE),
  intent    = list(items = 9:10,  label = "Intentions to use AI",             reverse = FALSE),
  trust     = list(items = 11:12, label = "Trust in AI",                      reverse = FALSE),
  privacy   = list(items = 13:14, label = "Privacy concerns",                 reverse = TRUE),
  oversight = list(items = 15:16, label = "Human oversight preferences",      reverse = TRUE),
  environ   = list(items = 17:18, label = "Environmental concerns",           reverse = TRUE)
)
REVERSE_CONCERN_SCALES <- FALSE
ANALYSIS_SCALES <- SUBSCALES

MODEL_OUTCOMES <- c("att", "intent")

# Model A tests attitudes and intentions against each BACE component -- the
# same two outcomes Model 0, the figures, power simulation and diagnostics
# use throughout.
MODEL_A_OUTCOMES <- MODEL_OUTCOMES

TOOLS <- list(gen = "General-purpose AI", besp = "Bespoke AI")
AI_TYPE_LEVELS <- c("General-purpose AI", "Bespoke AI")

# ---- Measure: direct bespoke-versus-general comparison item -----------------
#
# Survey section (vii), asked once at the very end, after both ATAMHS blocks:
# "Compared with general-purpose AI tools (such as ChatGPT), how comfortable
# would you feel using AI tools specifically designed for mental health care?"
# Rated 1 (much less comfortable) to 5 (much more comfortable), with 3 ("about
# the same") the no-preference midpoint.
#
# This is the one place a respondent compares the two tool types in a single
# judgement. Everywhere else in the paper the comparison is inferred from two
# separately rated blocks, so this item tests the same question with a
# different question format rather than adding a new construct.
COMPARISON_SCALE_MIDPOINT <- 3
COMPARISON_LABELS <- c(
  "Much less comfortable", "Slightly less comfortable", "About the same",
  "Slightly more comfortable", "Much more comfortable"
)

# ---- Measures: BACE (Barriers to Access to Care Evaluation) -----------------
#
# Self-report version. Mean of available items (not a sum), per Clement et
# al. (2012); no reverse-scored items. Scores are read pre-computed from
# cleaned_scored_data.csv in 01_load_prepare.R; the item lists below are
# needed only for the reliability check in 02_reliability.R.

# ---- Equivalence (TOST) benchmarks ------------------------------------------
#
# Smallest effects of interest for the equivalence tests in
# R/04_model_a_equivalence.R, as correlations. These are deliberately the same
# published stigma-to-AI-attitude effects the a priori power analysis is
# anchored to, so that "powered to detect it" and "able to reject it" refer to
# one set of numbers rather than two.
#
# R/06_power_literature.R still carries its own copy of these inside
# HYPOTHESES. It is not refactored to read this constant because any edit to
# that file reruns a ~15-minute Monte Carlo simulation; instead the
# equivalence step cross-checks the two against the power analysis's own
# output CSV and warns if they have drifted apart.
EQUIVALENCE_BENCHMARKS <- list(
  list(key = "barriers_primary", r = 0.36,
       label = "Help-seeking self-stigma (primary)",
       source = "Hoffman et al. (2024)"),
  list(key = "barriers_moderate", r = 0.20,
       label = "Social stigma",
       source = "Li et al. (2024)"),
  list(key = "barriers_conservative", r = 0.09,
       label = "Self-stigma (conservative)",
       source = "Li et al. (2024)")
)

BACE_SCALE_MAX <- 3
# exploratory = FALSE for total/stigma/practical: the published BACE
# stigma/non-stigma split (Clement et al., 2012).
# exploratory = TRUE for instrumental/attitudinal/label_avoidance: face-valid
# regroupings of the non-stigma and stigma items, not validated/published
# subscales. Model A prints these as two separate tables (core vs.
# exploratory) so a reader can tell which results are hypothesis-driven and
# which are a post-hoc look.
# short_label drops the "BACE"/"(exploratory)" boilerplate from `label`, for
# use inside a table that already separates core/exploratory with its own
# group-header rows; `label` is unabbreviated for use everywhere else.
BACE_SUBSCALES <- list(
  total     = list(items = 1:30,
                    label = "BACE total", short_label = "Total", exploratory = FALSE),
  stigma    = list(items = c(3, 5, 8, 9, 12, 14, 17, 19, 21, 24, 26, 28),
                    label = "BACE stigma-related", short_label = "Stigma-related",
                    exploratory = FALSE),
  practical = list(items = c(1, 2, 4, 6, 7, 10, 11, 13, 15, 16, 18, 20, 22, 23, 25, 27, 29, 30),
                    label = "BACE non-stigma/practical", short_label = "Non-stigma/practical",
                    exploratory = FALSE),
  # Exploratory further split of the 18 non-stigma items above, by item
  # content: instrumental (cost, transport, availability, time/childcare --
  # logistics) versus attitudinal (treatment beliefs and preferences, e.g.
  # wanting to solve it alone, thinking care wouldn't help, disliking talking
  # about feelings). Item 4 (fear of involuntary hospitalisation) is grouped
  # as attitudinal rather than its own coercion-specific category; item 16
  # (too unwell to ask for help) is grouped as instrumental.
  instrumental = list(items = c(1, 6, 11, 15, 16, 27, 29, 30),
                       label = "BACE instrumental/practical (exploratory)",
                       short_label = "Instrumental/practical", exploratory = TRUE),
  attitudinal  = list(items = c(2, 4, 7, 10, 13, 18, 20, 22, 23, 25),
                       label = "BACE attitudinal/treatment-belief (exploratory)",
                       short_label = "Attitudinal/treatment-belief", exploratory = TRUE),
  # A further exploratory subset of the 12 stigma items above (not a
  # partition-half like instrumental/attitudinal -- there is no complementary
  # "everything else in stigma" component): specifically the items about
  # being identified as a treatment-seeker (label avoidance), as distinct
  # from stigma about the illness itself (e.g. "seen as weak/crazy", items
  # 3/12, not included).
  label_avoidance = list(items = c(17, 19, 21),
                          label = "BACE label avoidance (exploratory)",
                          short_label = "Label avoidance", exploratory = TRUE)
)

# ---- Covariates --------------------------------------------------------------

EDUCATION_SCORES <- c(
  "Primary school" = 1,
  "Year 10 or equivalent" = 2,
  "Year 12 or equivalent" = 3,
  "Vocational training / certificate / diploma" = 4,
  "Bachelor or Honours degree" = 5,
  "Postgraduate degree (e.g., Masters, PhD)" = 6
)
GENDER_LEVELS <- c("Male", "Female", "Other or undisclosed")

# Respondents reporting "Other or undisclosed" gender are too few to
# estimate a coefficient for. gender_adj (built in 01_load_prepare.R) copies
# gender with this level set to NA; descriptives and reliability keep the
# full gender variable while ADJUSTMENT_COVARIATES -- and so every model --
# uses gender_adj instead.
BLANK_OTHER_GENDER <- TRUE
ADJUSTMENT_COVARIATES <- c("age_c", "gender_adj", "education_c")

GENAI_FREQUENCY_SCORES <- c(
  "I have only tried it once or twice" = 1,
  "Less than once per week" = 2,
  "About once per week" = 3,
  "Several times per week" = 4,
  "About once per day" = 5,
  "Several times per day" = 6
)
CONFIDENCE_SCORES <- c(
  "Not at all confident" = 1,
  "Slightly confident" = 2,
  "Moderately confident" = 3,
  "Very confident" = 4,
  "Extremely confident" = 5
)
CULTURAL_GROUP_ORDER <- c(
  "Oceanian",
  "North-West European",
  "Southern and Eastern European",
  "North African and Middle Eastern",
  "South-East Asian",
  "North-East Asian",
  "Southern and Central Asian",
  "People of the Americas",
  "Sub-Saharan African"
)

# Household income. The raw item states a weekly and an annual range
# together; only the annual figure is kept for the table.
INCOME_LABELS <- c(
  "$0 - $599 per week ($0 - $31,199 per year)" = "$0 - $31,199",
  "$600 - $999 per week ($31,200 - $51,999 per year)" = "$31,200 - $51,999",
  "$1,000 - $1,599 per week ($52,000 - $83,199 per year)" = "$52,000 - $83,199",
  "$1,600 - $2,399 per week ($83,200 - $124,799 per year)" = "$83,200 - $124,799",
  "$2,400 - $3,199 per week ($124,800 - $166,399 per year)" = "$124,800 - $166,399",
  "$3,200 - $3,999 per week ($166,400 - $207,999 per year)" = "$166,400 - $207,999",
  "$4,000 - $5,199 per week ($208,000 - $268,399 per year)" = "$208,000 - $268,399",
  "$5,200 - $6,399 per week ($268,400 - $332,799 per year)" = "$268,400 - $332,799",
  "$6,400 - $7,999 per week ($332,800 - $415,999 per year)" = "$332,800 - $415,999",
  "$8,000+ per week ($416,000+ per year)" = "$416,000+",
  "Prefer not to say" = "Prefer not to say"
)

CATEGORY_LAST <- c("Other (please specify)", "Other", "Prefer not to say")

# ---- Inference ---------------------------------------------------------------
#
# Benjamini-Hochberg within each outcome, across the three BACE components
# (total/stigma/practical) tested against it.

P_ADJUST_METHOD <- "BH"
ALPHA <- 0.05
