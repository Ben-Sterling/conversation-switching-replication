# ============================================================
# 010b_extract_cumulative_def1_prior_feedback_tests.R
#
# Applies transparent multiple-testing adjustments to the raw marginal
# feedback contrasts and continuous time-slope comparisons produced by 010a.
#
# This script now processes two distinct model families:
#   1. Author-relative feedback models, where reception is compared with the
#      author's earlier reception in the same prior subreddit.
#   2. Raw-score and prior-subreddit benchmark models, where reception is
#      classified by score = 1, raw-score mean ± 1 SD, or bottom/middle/top
#      1,000 position within the observed prior-subreddit score distribution.
# ============================================================

required_packages <- c("tidyverse", "readr", "scales")
missing_required <- required_packages[
  !vapply(required_packages, requireNamespace, logical(1), quietly = TRUE)
]
if (length(missing_required) > 0) {
  stop(
    "Install missing required packages with R/setup_packages.R: ",
    paste(missing_required, collapse = ", ")
  )
}
invisible(lapply(required_packages, library, character.only = TRUE))

find_repo_root <- function() {
  current <- normalizePath(getwd(), winslash = "/", mustWork = TRUE)
  for (i in seq_len(6)) {
    if (file.exists(file.path(current, "R", "lib", "config.R"))) return(current)
    parent <- dirname(current)
    if (identical(parent, current)) break
    current <- parent
  }
  stop("Run this script from the repository root.")
}

REPO_ROOT <- find_repo_root()
source(file.path(REPO_ROOT, "R", "lib", "config.R"))
source(file.path(REPO_ROOT, "R", "lib", "paths.R"))
CFG <- cs_load_config(require_live_values = FALSE)
PATHS <- cs_paths(CFG)

OUT_DIR <- file.path(
  PATHS$run_root,
  "switching_models_legacy_def1_vs_cumulative_def1",
  "prior_feedback"
)
TABLE_DIR <- file.path(OUT_DIR, "tests")
dir.create(TABLE_DIR, recursive = TRUE, showWarnings = FALSE)

read_csv_if_exists <- function(path) {
  if (!file.exists(path)) return(tibble())
  readr::read_csv(path, show_col_types = FALSE)
}

format_p <- function(x) {
  dplyr::case_when(
    is.na(x) ~ NA_character_,
    x < .001 ~ "< .001",
    TRUE ~ scales::number(x, accuracy = .001)
  )
}

get_ci_low <- function(data) {
  candidates <- c("ci_low", "lower.CL", "asymp.LCL", "conf.low")
  column <- candidates[candidates %in% names(data)][1]
  if (length(column) == 0 || is.na(column)) {
    return(rep(NA_real_, nrow(data)))
  }
  as.numeric(data[[column]])
}

get_ci_high <- function(data) {
  candidates <- c("ci_high", "upper.CL", "asymp.UCL", "conf.high")
  column <- candidates[candidates %in% names(data)][1]
  if (length(column) == 0 || is.na(column)) {
    return(rep(NA_real_, nrow(data)))
  }
  as.numeric(data[[column]])
}

# ============================================================
# 1. Read raw 010a contrast outputs
# ============================================================

relative_raw <- read_csv_if_exists(
  file.path(OUT_DIR, "cumulative_def1_prior_feedback_relative_bin_contrasts_raw.csv")
)
continuous_time_raw <- read_csv_if_exists(
  file.path(OUT_DIR, "cumulative_def1_prior_feedback_continuous_time_tests_raw.csv")
)
benchmark_raw <- read_csv_if_exists(
  file.path(
    OUT_DIR,
    "cumulative_def1_prior_feedback_benchmark_bin_contrasts_raw.csv"
  )
)

# ============================================================
# 2. Author-relative categorical feedback contrasts
# ============================================================

if (nrow(relative_raw) > 0) {
  relative_raw$ci_low <- get_ci_low(relative_raw)
  relative_raw$ci_high <- get_ci_high(relative_raw)

  relative_tests <- relative_raw |>
    group_by(
      baseline_sample,
      outcome_id,
      parameterization_id
    ) |>
    mutate(
      p.value_holm = p.adjust(p.value, method = "holm"),
      p.value_holm_label = format_p(p.value_holm),
      adjustment_family =
        "Holm across two author-relative feedback contrasts × three lag bins"
    ) |>
    ungroup() |>
    mutate(
      estimate_odds_ratio = if_else(family == "binomial", exp(estimate), NA_real_),
      conf.low_odds_ratio = if_else(family == "binomial", exp(ci_low), NA_real_),
      conf.high_odds_ratio = if_else(family == "binomial", exp(ci_high), NA_real_)
    )

  readr::write_csv(
    relative_tests,
    file.path(
      TABLE_DIR,
      "cumulative_def1_prior_feedback_relative_bin_contrasts_holm.csv"
    )
  )
}

# ============================================================
# 3. Author-relative continuous-slope time comparisons
# ============================================================

if (nrow(continuous_time_raw) > 0) {
  continuous_time_tests <- continuous_time_raw |>
    group_by(
      baseline_sample,
      outcome_id,
      parameterization_id
    ) |>
    mutate(
      p.value_holm = p.adjust(p.value, method = "holm"),
      p.value_holm_label = format_p(p.value_holm),
      adjustment_family =
        "Holm across three pairwise lag-bin slope comparisons"
    ) |>
    ungroup() |>
    mutate(
      estimate_odds_ratio_ratio = if_else(
        family == "binomial",
        exp(estimate),
        NA_real_
      )
    )

  readr::write_csv(
    continuous_time_tests,
    file.path(
      TABLE_DIR,
      "cumulative_def1_prior_feedback_continuous_time_tests_holm.csv"
    )
  )
}

# ============================================================
# 4. Raw-score and prior-subreddit benchmark contrasts
#
# Each benchmark family has two planned contrasts in each of three lag bins.
# Holm correction is therefore applied separately across six tests within:
#   feedback family × outcome × parameterization.
# The no-prior-quality and prior-quality sensitivity models remain separate
# multiplicity families because they answer separate specifications.
# ============================================================

if (nrow(benchmark_raw) > 0) {
  benchmark_raw$ci_low <- get_ci_low(benchmark_raw)
  benchmark_raw$ci_high <- get_ci_high(benchmark_raw)

  benchmark_tests <- benchmark_raw |>
    group_by(
      feedback_family,
      outcome_id,
      parameterization_id
    ) |>
    mutate(
      p.value_holm = p.adjust(p.value, method = "holm"),
      p.value_holm_label = format_p(p.value_holm),
      adjustment_family =
        "Holm across two benchmark-category contrasts × three lag bins"
    ) |>
    ungroup() |>
    mutate(
      estimate_odds_ratio = if_else(family == "binomial", exp(estimate), NA_real_),
      conf.low_odds_ratio = if_else(family == "binomial", exp(ci_low), NA_real_),
      conf.high_odds_ratio = if_else(family == "binomial", exp(ci_high), NA_real_)
    )

  readr::write_csv(
    benchmark_tests,
    file.path(
      TABLE_DIR,
      "cumulative_def1_prior_feedback_benchmark_bin_contrasts_holm.csv"
    )
  )
}

# ============================================================
# 5. Documentation
# ============================================================

readme <- c(
  "# Cumulative Definition 1 prior-feedback tests",
  "",
  "All analyses are restricted to multi-conversation rows because single-conversation anchors have no designated prior-feedback exposure.",
  "",
  "## Author-relative feedback contrasts",
  "",
  "The author-relative exposure compares the designated prior comment's reception with the same author's earlier reception in the same prior subreddit.",
  "",
  "For the any-history sample, bins use a raw cube-root-score deviation of at most -0.25, between -0.25 and 0.25, and at least 0.25.",
  "",
  "For the reliable-history sample, bins use a standardized author-by-subreddit deviation of at most -0.5 SD, between -0.5 and 0.5 SD, and at least 0.5 SD.",
  "",
  "Each contrast compares worse-than-usual or better-than-usual reception with typical reception within a lag bin. Holm adjustments cover the two contrasts across the three lag bins within each outcome, baseline-support sample, and model parameterization.",
  "",
  "## Author-relative continuous time tests",
  "",
  "These compare the continuous author-relative prior-feedback slope across the three lag bins. Holm adjustments cover the three pairwise lag-bin slope comparisons within each outcome, baseline-support sample, and model parameterization.",
  "",
  "## Raw-score and prior-subreddit benchmark contrasts",
  "",
  "These benchmark models use three separate prior-reception definitions. First, raw prior score is classified as below 1, equal to 1, or above 1; score equal to 1 is the reference category.",
  "",
  "Second, the designated prior is classified as at least one raw-score standard deviation below its prior subreddit's observed mean, within one standard deviation of that mean, or at least one standard deviation above it; the within-one-SD category is the reference.",
  "",
  "Third, the designated prior is classified as among the lowest 1,000, middle, or highest 1,000 observed scored comments in its prior subreddit; the middle category is the reference. Extreme-rank categories are defined only in prior subreddits with at least 2,000 scored comments, preventing overlap between the lowest and highest groups.",
  "",
  "For each benchmark family, Holm adjustments cover the two planned category contrasts across the three lag bins within each feedback family, outcome, and model parameterization."
)

writeLines(
  readme,
  file.path(TABLE_DIR, "README_cumulative_def1_prior_feedback_tests.md")
)

