# ============================================================
# 007c_extract_cumulative_def1_focal_vs_elsewhere_one_hour_category_tests.R
#
# Purpose
# Post-process saved cumulative Definition 1, state-only one-hour
# focal-versus-elsewhere destination models. For each prior-lag bin,
# quantify whether the three multi-conversation switching states differ
# in their relative odds of focal-thread return versus elsewhere
# re-engagement among anchors with a first observed next comment within
# one hour.
#
# This script does not refit models. It reads the RDS models written by:
#   007b_cumulative_def1_focal_vs_elsewhere_one_hour_state_only.R
#
# Outputs
# 1. Tukey-adjusted pairwise tests across the three category-specific
#    multi-minus-single relative-destination effects.
# 2. A two-degree-of-freedom omnibus test that the three category-specific
#    effects are equal.
# ============================================================

# ============================================================
# 0. Packages
# ============================================================

required_packages <- c("tidyverse", "emmeans", "readr", "scales")
missing_required <- required_packages[
  !vapply(required_packages, requireNamespace, logical(1), quietly = TRUE)
]
if (length(missing_required) > 0) {
  install.packages(missing_required, repos = "https://cloud.r-project.org")
}
invisible(lapply(required_packages, library, character.only = TRUE))


# ============================================================
# 1. Configuration
# ============================================================

# Shared public/private configuration contract.
# This postprocessor reads local saved model outputs and does not query BigQuery.
source("R/lib/config.R")
source("R/lib/paths.R")

CFG <- cs_load_config(require_live_values = FALSE)
PATHS <- cs_paths(CFG, create = TRUE)

RUN_ID <- cs_require_string(CFG, "run.run_id")

ANALYSIS_DEFINITION <- "cumulative_def1_lookback"
COMPARISON_IMPLEMENTATION <- "cumulative_lookback"
MULTI_DEFINITION <- "def1_cumulative_exclusive_singleton"
PARAMETERIZATION <- "conversation_state_only"
MODEL_FAMILY <- "cumulative_def1_focal_vs_elsewhere_one_hour_state_only"
OUTCOME_ID <- "focal_vs_elsewhere_first_next_comment_one_hour"
OUTCOME_LABEL <- "First next comment returns to focal thread versus elsewhere within one hour"
FAMILY <- "binomial"

WINDOW_LABELS <- c("0-5m", "5-10m", "10-15m")

# The order is inherited from the factor construction in the 007b one-hour
# model module and is required for the named contrast vectors below.
EXPECTED_STATE_LEVELS <- c(
  "single_conversation",
  "multi_after_same_target_thread",
  "multi_after_different_political",
  "multi_after_nonpolitical"
)

STATE_EFFECT_CONTRASTS <- list(
  same_target_thread_multi_minus_single = c(-1, 1, 0, 0),
  different_political_multi_minus_single = c(-1, 0, 1, 0),
  nonpolitical_multi_minus_single = c(-1, 0, 0, 1)
)

# Two linearly independent contrasts jointly test:
# effect_same_target = effect_different_political = effect_nonpolitical.
OMNIBUS_CATEGORY_CONTRASTS <- list(
  same_target_minus_different_political = c(0, 1, -1, 0),
  same_target_minus_nonpolitical = c(0, 1, 0, -1)
)


# ============================================================
# 2. Paths and helpers
# ============================================================

message_ts <- function(...) {
  message(format(Sys.time(), "%Y-%m-%d %H:%M:%S"), " | ", ...)
}

make_safe_model_id <- function(...) {
  paste(..., sep = "__") |>
    stringr::str_replace_all("[^A-Za-z0-9_\\-]+", "_")
}

first_existing <- function(df, candidates) {
  found <- candidates[candidates %in% names(df)]
  if (length(found) == 0) return(NA_character_)
  found[[1]]
}

extract_numeric <- function(df, candidates) {
  column <- first_existing(df, candidates)
  if (is.na(column)) return(rep(NA_real_, nrow(df)))
  suppressWarnings(as.numeric(df[[column]]))
}

format_p <- function(p) {
  dplyr::case_when(
    is.na(p) ~ NA_character_,
    p < .001 ~ "< .001",
    TRUE ~ scales::number(p, accuracy = .001)
  )
}

# Read and write artifacts under the repository's ignored output root.
OUT_DIR <- file.path(
  PATHS$run_root,
  "switching_models_legacy_def1_vs_cumulative_def1"
)
MODEL_DIR <- file.path(OUT_DIR, "models", "focal_vs_elsewhere_one_hour")
TABLE_DIR <- file.path(
  OUT_DIR,
  "focal_vs_elsewhere_one_hour_category_difference_tests"
)
dir.create(TABLE_DIR, recursive = TRUE, showWarnings = FALSE)


# ============================================================
# 3. Extract category tests from each saved model
# ============================================================

pairwise_results <- list()
omnibus_results <- list()

for (window_value in WINDOW_LABELS) {
  model_id <- make_safe_model_id(
    MODEL_FAMILY,
    window_value,
    OUTCOME_ID
  )
  model_path <- file.path(MODEL_DIR, paste0(model_id, ".rds"))

  if (!file.exists(model_path)) {
    message_ts("Missing saved model, skipping: ", model_path)
    next
  }

  message_ts("Reading saved one-hour destination model: ", model_id)
  model <- readRDS(model_path)

  emm <- tryCatch(
    emmeans::emmeans(model, ~ conversation_state, weights = "proportional"),
    error = function(e) {
      message_ts("FAILED emmeans: ", model_id, " | ", conditionMessage(e))
      NULL
    }
  )
  if (is.null(emm)) next

  observed_levels <- as.character(as.data.frame(emm)$conversation_state)
  if (!identical(observed_levels, EXPECTED_STATE_LEVELS)) {
    stop(
      "Unexpected conversation_state order for ", model_id,
      ". Expected: ", paste(EXPECTED_STATE_LEVELS, collapse = ", "),
      "; observed: ", paste(observed_levels, collapse = ", ")
    )
  }

  state_effects <- emmeans::contrast(
    emm,
    method = STATE_EFFECT_CONTRASTS
  )

  pairwise_raw <- tryCatch(
    summary(
      pairs(state_effects),
      infer = c(TRUE, TRUE),
      adjust = "tukey"
    ) |>
      as.data.frame() |>
      as_tibble(),
    error = function(e) {
      message_ts("FAILED Tukey pairwise tests: ", model_id, " | ", conditionMessage(e))
      tibble()
    }
  )

  if (nrow(pairwise_raw) > 0) {
    pairwise_results[[model_id]] <- pairwise_raw |>
      transmute(
        model_id = model_id,
        analysis_definition = ANALYSIS_DEFINITION,
        comparison_implementation = COMPARISON_IMPLEMENTATION,
        multi_definition = MULTI_DEFINITION,
        model_family = MODEL_FAMILY,
        parameterization_id = PARAMETERIZATION,
        window_label = window_value,
        outcome_id = OUTCOME_ID,
        outcome_label = OUTCOME_LABEL,
        family = FAMILY,
        contrast = as.character(contrast),
        estimate = extract_numeric(pairwise_raw, c("estimate")),
        std.error = extract_numeric(pairwise_raw, c("SE", "std.error")),
        df = extract_numeric(pairwise_raw, c("df")),
        statistic = extract_numeric(pairwise_raw, c("t.ratio", "z.ratio")),
        conf.low = extract_numeric(pairwise_raw, c("lower.CL", "asymp.LCL", "conf.low")),
        conf.high = extract_numeric(pairwise_raw, c("upper.CL", "asymp.UCL", "conf.high")),
        p.value_tukey = extract_numeric(pairwise_raw, c("p.value")),
        p.value_tukey_label = format_p(p.value_tukey),
        odds_ratio_ratio = exp(estimate),
        odds_ratio_ratio_conf.low = exp(conf.low),
        odds_ratio_ratio_conf.high = exp(conf.high),
        p_adjustment = "Tukey, three pairwise category comparisons within prior-lag bin",
        interpretation = paste(
          "Ratio of category-specific multi-versus-single odds ratios for",
          "focal-thread versus elsewhere first next-comment destination.",
          "Values above 1 indicate a larger multi-versus-single relative focal-return odds ratio",
          "for the first named category."
        )
      )
  }

  omnibus_emm <- emmeans::contrast(
    emm,
    method = OMNIBUS_CATEGORY_CONTRASTS
  )

  omnibus_raw <- tryCatch(
    emmeans::test(omnibus_emm, joint = TRUE) |>
      as.data.frame() |>
      as_tibble(),
    error = function(e) {
      message_ts("FAILED omnibus category test: ", model_id, " | ", conditionMessage(e))
      tibble()
    }
  )

  if (nrow(omnibus_raw) > 0) {
    omnibus_results[[model_id]] <- omnibus_raw |>
      transmute(
        model_id = model_id,
        analysis_definition = ANALYSIS_DEFINITION,
        comparison_implementation = COMPARISON_IMPLEMENTATION,
        multi_definition = MULTI_DEFINITION,
        model_family = MODEL_FAMILY,
        parameterization_id = PARAMETERIZATION,
        window_label = window_value,
        outcome_id = OUTCOME_ID,
        outcome_label = OUTCOME_LABEL,
        family = FAMILY,
        null_hypothesis = paste(
          "same-target = different-political = nonpolitical",
          "multi-minus-single relative focal-return effects"
        ),
        n_category_effects_tested = 3L,
        numerator_df = extract_numeric(omnibus_raw, c("df1", "num.df")),
        denominator_df = extract_numeric(omnibus_raw, c("df2", "den.df", "df")),
        F_ratio = extract_numeric(omnibus_raw, c("F.ratio")),
        chi_square = extract_numeric(omnibus_raw, c("Chisq", "chisq")),
        p.value = extract_numeric(omnibus_raw, c("p.value")),
        p.value_label = format_p(p.value),
        test_description = paste(
          "Joint two-df test that the three category-specific multi-minus-single",
          "relative focal-return effects are equal."
        )
      )
  }

  rm(model, emm, state_effects, omnibus_emm)
  gc()
}

pairwise_df <- bind_rows(pairwise_results) |>
  arrange(window_label, contrast)
omnibus_df <- bind_rows(omnibus_results) |>
  arrange(window_label)

if (nrow(pairwise_df) == 0 || nrow(omnibus_df) == 0) {
  stop(
    "No one-hour focal-versus-elsewhere category-test results were produced. ",
    "Confirm that the three 007b state-only model RDS files exist."
  )
}

pairwise_path <- file.path(
  TABLE_DIR,
  "cumulative_def1_focal_vs_elsewhere_one_hour_state_only_pairwise_category_tests_tukey.csv"
)
omnibus_path <- file.path(
  TABLE_DIR,
  "cumulative_def1_focal_vs_elsewhere_one_hour_state_only_omnibus_category_heterogeneity_tests.csv"
)
readr::write_csv(pairwise_df, pairwise_path)
readr::write_csv(omnibus_df, omnibus_path)

readme_lines <- c(
  "# Cumulative Def. 1 focal-versus-elsewhere one-hour category tests",
  "",
  "The underlying outcome is conditional on at least one observed valid author comment within one hour after the anchor.",
  "Within that active-within-one-hour population, 1 means the first next comment returns to the anchor post/thread and 0 means it goes to a different post/thread.",
  "",
  "For each prior-lag bin, the state-only model estimates three multi-minus-single effects: same target/different thread, different political subreddit, and nonpolitical subreddit.",
  "",
  "## Pairwise table",
  "Each row tests whether two category-specific multi-minus-single log-odds effects differ.",
  "`odds_ratio_ratio` is the ratio of the two category-specific multi-versus-single odds ratios for focal-thread return versus elsewhere re-engagement.",
  "P values are Tukey-adjusted across the three category comparisons within each lag bin.",
  "",
  "## Omnibus table",
  "Each row is a two-degree-of-freedom joint test that all three category-specific switching effects are equal in a lag bin.",
  "A small p value indicates that at least one prior-conversation category differs in its relative focal-return effect."
)
readme_path <- file.path(
  TABLE_DIR,
  "README_cumulative_def1_focal_vs_elsewhere_one_hour_category_tests.md"
)
writeLines(readme_lines, readme_path)

message_ts("Wrote: ", pairwise_path)
message_ts("Wrote: ", omnibus_path)
message_ts("Wrote: ", readme_path)
