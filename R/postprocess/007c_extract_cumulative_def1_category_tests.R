# ============================================================
# 007c_extract_cumulative_def1_state_only_category_tests_WITH_AUXILIARY_DVS.R
#
# Purpose:
# Post-process every enabled cumulative Definition 1, state-only mixed model.
#
# The primary connective-language outcome at P > 0.50 is intentionally read
# from the narrow auxiliary-DV module, rather than the legacy core module, so
# the P > 0.50 and P > 0.70 models are fully comparable: same joins, filters,
# formula, model code, and output family.
#
# It writes:
#   1. Category-specific multi-minus-single effects.
#   2. Tukey-adjusted pairwise tests of the three category effects.
#   3. A two-df omnibus category-heterogeneity test.
#   4. A descriptive P > 0.50 versus P > 0.70 threshold-sensitivity table.
#
# The threshold table deliberately does NOT provide a p value or confidence
# interval for the threshold-to-threshold difference. The two thresholded DVs
# are nested and estimated on overlapping observations, so a valid inferential
# test requires a joint resampling or stacked-model procedure.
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

WINDOW_LABELS <- c("0-5m", "5-10m", "10-15m")

RUN_CORE_OUTCOMES <- TRUE
RUN_SBERT_OUTCOMES <- TRUE
RUN_OPENAI_TOXICITY <- TRUE
RUN_AUXILIARY_DVS <- TRUE

# The core P > 0.50 connective model remains available in switching_contrasts,
# but is intentionally not duplicated here. The auxiliary P > 0.50 model is
# the exact baseline for the P > 0.70 sensitivity comparison.

OUTCOME_REGISTRY <- tibble::tribble(
  ~outcome_id, ~model_source, ~model_family, ~family, ~outcome_label, ~sample_note,
  "comment_karma_cube_root", "core", "legacy_formula_replication", "gaussian",
  "Current comment karma (cube-root score)",
  "All outcome-observed cumulative Def. 1 anchors.",

  "commented_again", "core", "legacy_formula_replication", "binomial",
  "Commented again in focal thread",
  "All outcome-observed cumulative Def. 1 anchors.",

  "comment_length_log_z", "core", "legacy_formula_replication", "gaussian",
  "Current comment length (log z-score)",
  "All outcome-observed cumulative Def. 1 anchors.",

  "post_topic_relevance_cosine_similarity", "sbert",
  "cumulative_def1_sentencebert_state_only", "gaussian",
  "Post-topic relevance (SentenceBERT cosine similarity)",
  "All anchors with a scored post-topic relevance measure.",

  "direct_parent_responsiveness_cosine_similarity", "sbert",
  "cumulative_def1_sentencebert_state_only", "gaussian",
  "Direct-parent responsiveness (SentenceBERT cosine similarity)",
  "Nested anchor comments with a recovered and scored direct parent only.",

  "openai_toxicity_binary", "toxicity",
  "cumulative_def1_openai_toxicity_state_only", "binomial",
  "Current comment toxicity (OpenAI annotation)",
  "Anchors with a completed OpenAI toxicity annotation only.",

  "connective_language_threshold_050", "auxiliary",
  "cumulative_def1_auxiliary_dv_state_only", "binomial",
  "Current connective language (classifier probability > 0.50)",
  "Anchors with a scored connective-language probability; re-fit in the auxiliary-DV module.",

  "connective_language_threshold_070", "auxiliary",
  "cumulative_def1_auxiliary_dv_state_only", "binomial",
  "Current connective language (classifier probability > 0.70)",
  "Anchors with a scored connective-language probability; same model module as P > 0.50.",

  "url_presence", "auxiliary",
  "cumulative_def1_auxiliary_dv_state_only", "binomial",
  "URL present in raw current-comment body",
  "Anchors with raw text that can be classified for URL presence."
)

OUTCOME_REGISTRY <- OUTCOME_REGISTRY |>
  filter(
    (model_source != "core" | RUN_CORE_OUTCOMES),
    (model_source != "sbert" | RUN_SBERT_OUTCOMES),
    (model_source != "toxicity" | RUN_OPENAI_TOXICITY),
    (model_source != "auxiliary" | RUN_AUXILIARY_DVS)
  )

if (nrow(OUTCOME_REGISTRY) == 0) {
  stop("No outcome modules are enabled.")
}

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
  candidates[candidates %in% names(df)][1]
}

extract_numeric <- function(df, candidates) {
  col <- first_existing(df, candidates)
  if (length(col) == 0 || is.na(col)) return(rep(NA_real_, nrow(df)))
  suppressWarnings(as.numeric(df[[col]]))
}

format_p <- function(p) {
  dplyr::case_when(
    is.na(p) ~ NA_character_,
    p < .001 ~ "< .001",
    TRUE ~ scales::number(p, accuracy = .001)
  )
}

pretty_outcome <- function(x) {
  lookup <- OUTCOME_REGISTRY |>
    select(outcome_id, outcome_label) |>
    deframe()
  unname(lookup[x])
}

# Read and write artifacts under the repository's ignored output root.
OUT_DIR <- file.path(
  PATHS$run_root,
  "switching_models_legacy_def1_vs_cumulative_def1"
)
MODEL_DIR <- file.path(OUT_DIR, "models")
AUXILIARY_MODEL_DIR <- file.path(MODEL_DIR, "auxiliary_dvs")
TABLE_DIR <- file.path(OUT_DIR, "category_difference_tests")
dir.create(TABLE_DIR, recursive = TRUE, showWarnings = FALSE)

model_id_for <- function(model_source, window_label, outcome_id) {
  switch(
    model_source,
    core = make_safe_model_id(
      "switching",
      "legacy_formula_replication",
      ANALYSIS_DEFINITION,
      window_label,
      PARAMETERIZATION,
      outcome_id
    ),
    sbert = make_safe_model_id(
      "cumulative_def1_sentencebert_state_only",
      window_label,
      outcome_id
    ),
    toxicity = make_safe_model_id(
      "cumulative_def1_openai_toxicity_state_only",
      window_label,
      outcome_id
    ),
    auxiliary = make_safe_model_id(
      "cumulative_def1_auxiliary_dv_state_only",
      window_label,
      outcome_id
    ),
    stop("Unknown model_source: ", model_source)
  )
}

model_path_for <- function(model_source, window_label, outcome_id) {
  model_dir <- if (identical(model_source, "auxiliary")) {
    AUXILIARY_MODEL_DIR
  } else {
    MODEL_DIR
  }
  file.path(model_dir, paste0(model_id_for(model_source, window_label, outcome_id), ".rds"))
}

STATE_LEVELS <- c(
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

OMNIBUS_CATEGORY_CONTRASTS <- list(
  same_target_minus_different_political = c(0, 1, -1, 0),
  same_target_minus_nonpolitical = c(0, 1, 0, -1)
)

# ============================================================
# 3. Extract state effects and category tests from saved models
# ============================================================

extract_model_results <- function(registry_row, window_value) {
  outcome_id <- registry_row$outcome_id[[1]]
  model_source <- registry_row$model_source[[1]]
  model_family <- registry_row$model_family[[1]]
  family <- registry_row$family[[1]]
  outcome_label <- registry_row$outcome_label[[1]]
  sample_note <- registry_row$sample_note[[1]]

  model_id <- model_id_for(model_source, window_value, outcome_id)
  model_path <- model_path_for(model_source, window_value, outcome_id)

  if (!file.exists(model_path)) {
    message_ts("Missing saved model, skipping: ", model_path)
    return(list(state_effects = tibble(), pairwise = tibble(), omnibus = tibble()))
  }

  message_ts("Reading saved model: ", model_id)
  model <- readRDS(model_path)

  emm <- tryCatch(
    emmeans::emmeans(model, ~ conversation_state, weights = "proportional"),
    error = function(e) {
      message_ts("FAILED emmeans: ", model_id, " | ", conditionMessage(e))
      NULL
    }
  )
  if (is.null(emm)) {
    return(list(state_effects = tibble(), pairwise = tibble(), omnibus = tibble()))
  }

  observed_levels <- as.character(as.data.frame(emm)$conversation_state)
  if (!identical(observed_levels, STATE_LEVELS)) {
    stop(
      "Unexpected conversation_state order for ", model_id,
      ". Expected: ", paste(STATE_LEVELS, collapse = ", "),
      "; observed: ", paste(observed_levels, collapse = ", ")
    )
  }

  state_effects_emm <- emmeans::contrast(
    emm,
    method = STATE_EFFECT_CONTRASTS
  )

  state_raw <- tryCatch(
    summary(state_effects_emm, infer = c(TRUE, TRUE)) |>
      as.data.frame() |>
      as_tibble(),
    error = function(e) {
      message_ts("FAILED state-effect extraction: ", model_id, " | ", conditionMessage(e))
      tibble()
    }
  )

  state_out <- if (nrow(state_raw) == 0) {
    tibble()
  } else {
    state_raw |>
      transmute(
        model_id = model_id,
        model_source = model_source,
        analysis_definition = ANALYSIS_DEFINITION,
        comparison_implementation = COMPARISON_IMPLEMENTATION,
        multi_definition = MULTI_DEFINITION,
        model_family = model_family,
        parameterization_id = PARAMETERIZATION,
        window_label = window_value,
        outcome_id = outcome_id,
        outcome_label = outcome_label,
        sample_note = sample_note,
        family = family,
        contrast = as.character(contrast),
        estimate = extract_numeric(state_raw, c("estimate")),
        std.error = extract_numeric(state_raw, c("SE", "std.error")),
        df = extract_numeric(state_raw, c("df")),
        statistic = extract_numeric(state_raw, c("t.ratio", "z.ratio")),
        conf.low = extract_numeric(state_raw, c("lower.CL", "asymp.LCL", "conf.low")),
        conf.high = extract_numeric(state_raw, c("upper.CL", "asymp.UCL", "conf.high")),
        p.value = extract_numeric(state_raw, c("p.value")),
        odds_ratio = if_else(family == "binomial", exp(estimate), NA_real_),
        odds_ratio_conf.low = if_else(family == "binomial", exp(conf.low), NA_real_),
        odds_ratio_conf.high = if_else(family == "binomial", exp(conf.high), NA_real_),
        interpretation = if_else(
          family == "binomial",
          "Adjusted multi-conversation versus single-conversation log odds ratio; odds_ratio is the exponentiated effect.",
          "Adjusted multi-conversation minus single-conversation difference."
        )
      )
  }

  # `pairs()` is the S3 generic that dispatches to the emmeans method.
  pairwise_raw <- tryCatch(
    pairs(state_effects_emm) |>
      summary(infer = c(TRUE, TRUE), adjust = "tukey") |>
      as.data.frame() |>
      as_tibble(),
    error = function(e) {
      message_ts("FAILED Tukey category tests: ", model_id, " | ", conditionMessage(e))
      tibble()
    }
  )

  pairwise_out <- if (nrow(pairwise_raw) == 0) {
    tibble()
  } else {
    pairwise_raw |>
      transmute(
        model_id = model_id,
        model_source = model_source,
        analysis_definition = ANALYSIS_DEFINITION,
        comparison_implementation = COMPARISON_IMPLEMENTATION,
        multi_definition = MULTI_DEFINITION,
        model_family = model_family,
        parameterization_id = PARAMETERIZATION,
        window_label = window_value,
        outcome_id = outcome_id,
        outcome_label = outcome_label,
        sample_note = sample_note,
        family = family,
        contrast = as.character(contrast),
        estimate = extract_numeric(pairwise_raw, c("estimate")),
        std.error = extract_numeric(pairwise_raw, c("SE", "std.error")),
        df = extract_numeric(pairwise_raw, c("df")),
        statistic = extract_numeric(pairwise_raw, c("t.ratio", "z.ratio")),
        conf.low = extract_numeric(pairwise_raw, c("lower.CL", "asymp.LCL", "conf.low")),
        conf.high = extract_numeric(pairwise_raw, c("upper.CL", "asymp.UCL", "conf.high")),
        p.value_tukey = extract_numeric(pairwise_raw, c("p.value")),
        p.value_tukey_label = format_p(p.value_tukey),
        odds_ratio_ratio = if_else(family == "binomial", exp(estimate), NA_real_),
        odds_ratio_ratio_conf.low = if_else(family == "binomial", exp(conf.low), NA_real_),
        odds_ratio_ratio_conf.high = if_else(family == "binomial", exp(conf.high), NA_real_),
        p_adjustment = "Tukey, three pairwise category comparisons within outcome × lag bin",
        interpretation = if_else(
          family == "binomial",
          "Ratio of category-specific multi-versus-single odds ratios. Values above 1 indicate a larger multi-versus-single odds ratio for the first named category.",
          "Difference between category-specific multi-minus-single effects. Positive values indicate a larger effect for the first named category."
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
      message_ts("FAILED omnibus test: ", model_id, " | ", conditionMessage(e))
      tibble()
    }
  )

  omnibus_out <- if (nrow(omnibus_raw) == 0) {
    tibble()
  } else {
    omnibus_raw |>
      transmute(
        model_id = model_id,
        model_source = model_source,
        analysis_definition = ANALYSIS_DEFINITION,
        comparison_implementation = COMPARISON_IMPLEMENTATION,
        multi_definition = MULTI_DEFINITION,
        model_family = model_family,
        parameterization_id = PARAMETERIZATION,
        window_label = window_value,
        outcome_id = outcome_id,
        outcome_label = outcome_label,
        sample_note = sample_note,
        family = family,
        null_hypothesis = "same-target = different-political = nonpolitical multi-minus-single effects",
        n_category_effects_tested = 3L,
        numerator_df = extract_numeric(omnibus_raw, c("df1", "num.df")),
        denominator_df = extract_numeric(omnibus_raw, c("df2", "den.df", "df")),
        F_ratio = extract_numeric(omnibus_raw, c("F.ratio")),
        chi_square = extract_numeric(omnibus_raw, c("Chisq", "chisq")),
        p.value = extract_numeric(omnibus_raw, c("p.value")),
        p.value_label = format_p(p.value),
        test_description = "Joint two-df test that all three category-specific multi-minus-single effects are equal."
      )
  }

  rm(model, emm, state_effects_emm, omnibus_emm)
  gc()

  list(
    state_effects = state_out,
    pairwise = pairwise_out,
    omnibus = omnibus_out
  )
}

# ============================================================
# 4. Run all enabled outcome × time-bin extractions
# ============================================================

result_list <- list()
index <- 0L
for (i in seq_len(nrow(OUTCOME_REGISTRY))) {
  registry_row <- OUTCOME_REGISTRY[i, ]
  for (window_value in WINDOW_LABELS) {
    index <- index + 1L
    result_list[[index]] <- extract_model_results(registry_row, window_value)
  }
}

state_effects_df <- bind_rows(purrr::map(result_list, "state_effects")) |>
  arrange(outcome_id, window_label, contrast)
pairwise_df <- bind_rows(purrr::map(result_list, "pairwise")) |>
  arrange(outcome_id, window_label, contrast)
omnibus_df <- bind_rows(purrr::map(result_list, "omnibus")) |>
  arrange(outcome_id, window_label)

if (nrow(state_effects_df) == 0L) {
  stop("No state-effect rows were produced. Inspect the model-level messages above.")
}
if (nrow(pairwise_df) == 0L) {
  stop("No Tukey pairwise-test rows were produced. Inspect the model-level messages above.")
}
if (nrow(omnibus_df) == 0L) {
  stop("No omnibus-test rows were produced. Inspect the model-level messages above.")
}

# ============================================================
# 5. Threshold-sensitivity comparison: descriptive only
# ============================================================

threshold_effects_long <- state_effects_df |>
  filter(
    outcome_id %in% c(
      "connective_language_threshold_050",
      "connective_language_threshold_070"
    )
  ) |>
  mutate(
    threshold_id = recode(
      outcome_id,
      connective_language_threshold_050 = "050",
      connective_language_threshold_070 = "070"
    )
  ) |>
  select(
    window_label,
    contrast,
    threshold_id,
    estimate,
    std.error,
    conf.low,
    conf.high,
    p.value,
    odds_ratio,
    odds_ratio_conf.low,
    odds_ratio_conf.high
  )

threshold_comparison_df <- tibble()
expected_threshold_rows <- length(WINDOW_LABELS) * length(STATE_EFFECT_CONTRASTS)

if (nrow(threshold_effects_long) > 0 &&
    all(c("050", "070") %in% unique(threshold_effects_long$threshold_id))) {
  threshold_comparison_df <- threshold_effects_long |>
    pivot_wider(
      names_from = threshold_id,
      values_from = c(
        estimate,
        std.error,
        conf.low,
        conf.high,
        p.value,
        odds_ratio,
        odds_ratio_conf.low,
        odds_ratio_conf.high
      ),
      names_glue = "{.value}_threshold_{threshold_id}"
    ) |>
    mutate(
      log_odds_ratio_change_070_minus_050 =
        estimate_threshold_070 - estimate_threshold_050,
      odds_ratio_ratio_070_over_050 =
        odds_ratio_threshold_070 / odds_ratio_threshold_050,
      comparison_type = "descriptive comparison of separately fitted, correlated threshold models",
      inference_note = paste(
        "No confidence interval or p value is supplied for the threshold-to-threshold",
        "difference because P > 0.50 and P > 0.70 are nested outcomes estimated",
        "on overlapping anchor comments."
      )
    ) |>
    arrange(window_label, contrast)

  if (nrow(threshold_comparison_df) != expected_threshold_rows) {
    warning(
      "Threshold-sensitivity comparison is incomplete: expected ",
      expected_threshold_rows, " rows but found ", nrow(threshold_comparison_df), "."
    )
  }
} else {
  message_ts(
    "Threshold-sensitivity comparison skipped: both P > 0.50 and P > 0.70 auxiliary ",
    "state effects are not available."
  )
}

# ============================================================
# 6. Write outputs
# ============================================================

state_path <- file.path(
  TABLE_DIR,
  "cumulative_def1_state_only_all_enabled_outcomes_state_effects.csv"
)
pairwise_path <- file.path(
  TABLE_DIR,
  "cumulative_def1_state_only_all_enabled_outcomes_pairwise_category_tests_tukey.csv"
)
omnibus_path <- file.path(
  TABLE_DIR,
  "cumulative_def1_state_only_all_enabled_outcomes_omnibus_category_heterogeneity_tests.csv"
)
threshold_path <- file.path(
  TABLE_DIR,
  "cumulative_def1_connective_threshold_050_vs_070_state_effect_descriptive_comparison.csv"
)

readr::write_csv(state_effects_df, state_path)
readr::write_csv(pairwise_df, pairwise_path)
readr::write_csv(omnibus_df, omnibus_path)
if (nrow(threshold_comparison_df) > 0) {
  readr::write_csv(threshold_comparison_df, threshold_path)
}

readme_lines <- c(
  "# Cumulative Def. 1 state-only category-difference tests",
  "",
  "This script reads saved state-only mixed models and reports each category's multi-minus-single effect, direct Tukey-adjusted pairwise category tests, and a two-df omnibus category-heterogeneity test.",
  "",
  "## Connective threshold convention",
  "The P > 0.50 connective outcome is read from the auxiliary-DV module rather than duplicated from the legacy core model. This ensures that P > 0.50 and P > 0.70 share the same feature join, availability filter, formula, and state-only model implementation.",
  "",
  "## Threshold-sensitivity table",
  "The threshold comparison table reports the descriptive change in each category's separately fitted multi-versus-single effect when the classifier cutoff changes from P > 0.50 to P > 0.70.",
  "",
  "`odds_ratio_ratio_070_over_050` is OR(P > 0.70) / OR(P > 0.50). A value of 1 means the estimated multi-versus-single odds ratio is unchanged by the cutoff. Values above 1 indicate a larger estimated odds ratio at P > 0.70; values below 1 indicate a smaller estimated odds ratio at P > 0.70.",
  "",
  "No CI or p value is reported for the threshold-to-threshold difference. The two thresholded outcomes are nested and fitted on overlapping observations; a valid inferential comparison would require a joint bootstrap or an explicitly stacked model.",
  "",
  "For all binary outcomes, ordinary state-effect odds ratios compare multi-conversation with single-conversation anchors. Pairwise category estimates are ratios of those category-specific odds ratios."
)
readme_path <- file.path(TABLE_DIR, "README_cumulative_def1_state_only_all_enabled_outcomes.md")
writeLines(readme_lines, readme_path)

message_ts("Wrote: ", state_path)
message_ts("Wrote: ", pairwise_path)
message_ts("Wrote: ", omnibus_path)
if (nrow(threshold_comparison_df) > 0) {
  message_ts("Wrote: ", threshold_path)
}
message_ts("Wrote: ", readme_path)
