# ============================================================
# 010b_extract_cumulative_def1_prior_feedback_tests.R
#
# Applies transparent multiple-testing adjustments to the raw marginal
# feedback contrasts and continuous time-slope comparisons produced by 010a.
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

relative_raw <- read_csv_if_exists(
  file.path(OUT_DIR, "cumulative_def1_prior_feedback_relative_bin_contrasts_raw.csv")
)
continuous_time_raw <- read_csv_if_exists(
  file.path(OUT_DIR, "cumulative_def1_prior_feedback_continuous_time_tests_raw.csv")
)

get_ci_low <- function(data) {
  column <- c("lower.CL", "asymp.LCL", "conf.low")[c("lower.CL", "asymp.LCL", "conf.low") %in% names(data)][1]
  if (length(column) == 0 || is.na(column)) return(rep(NA_real_, nrow(data)))
  as.numeric(data[[column]])
}

get_ci_high <- function(data) {
  column <- c("upper.CL", "asymp.UCL", "conf.high")[c("upper.CL", "asymp.UCL", "conf.high") %in% names(data)][1]
  if (length(column) == 0 || is.na(column)) return(rep(NA_real_, nrow(data)))
  as.numeric(data[[column]])
}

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
      adjustment_family = "Holm across two feedback-bin contrasts × three lag bins"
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
      adjustment_family = "Holm across three pairwise lag-bin slope comparisons"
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

readme <- c(
  "# Cumulative Definition 1 prior-feedback tests",
  "",
  "The feedback exposure is the designated prior comment's reception relative to the same author's earlier reception in the same prior subreddit.",
  "",
  "The analysis is restricted to multi-conversation rows because single-conversation anchors have no designated prior feedback exposure.",
  "",
  "## Relative-bin contrasts",
  "",
  "For the any-history sample, bins use a raw cube-root-score deviation of at most -0.25, between -0.25 and 0.25, and at least 0.25.",
  "",
  "For the reliable-history sample, bins use a standardized author-by-subreddit deviation of at most -0.5 SD, between -0.5 and 0.5 SD, and at least 0.5 SD.",
  "",
  "Each contrast compares worse-than-usual or better-than-usual reception with typical reception within a lag bin. Holm adjustments cover the two contrasts across the three lag bins for an outcome, baseline-support sample, and model parameterization.",
  "",
  "## Continuous time tests",
  "",
  "These compare the continuous prior-feedback slope across the three lag bins. Holm adjustments cover the three pairwise lag-bin comparisons for an outcome and baseline-support sample."
)
writeLines(
  readme,
  file.path(TABLE_DIR, "README_cumulative_def1_prior_feedback_tests.md")
)
