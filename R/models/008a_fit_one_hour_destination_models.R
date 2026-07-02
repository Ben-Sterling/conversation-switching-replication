# ============================================================
# 007b_cumulative_def1_focal_vs_elsewhere_one_hour_state_only.R
#
# Purpose
#   Cumulative Def. 1, state-only model of one-hour focal-thread retention
#   relative to elsewhere re-engagement.
#
# Estimand
#   Among anchors followed by any observed valid Reddit comment within one
#   hour, estimate whether the first subsequent comment returns to the focal
#   Reddit thread (1) rather than goes to another thread/post (0), comparing
#   each multi-conversation state with the single-conversation baseline.
#
# This is a conditional destination/retention model. It is NOT a total-effect
# model of whether switching changes the unconditional probability of a focal
# thread return; conditioning on any next-hour activity is deliberate because
# the outcome is the relative allocation of next activity.
# ============================================================

required_packages <- c(
  "tidyverse", "bigrquery", "arrow", "glue", "scales",
  "lme4", "broom.mixed", "emmeans"
)
missing_required <- required_packages[
  !vapply(required_packages, requireNamespace, logical(1), quietly = TRUE)
]
if (length(missing_required) > 0) {
  install.packages(missing_required, repos = "https://cloud.r-project.org")
}
invisible(lapply(required_packages, library, character.only = TRUE))

# Shared public/private configuration contract.
# Run this script from the repository root.
source("R/lib/config.R")
source("R/lib/paths.R")

CFG <- cs_load_config(require_live_values = TRUE)
PATHS <- cs_paths(CFG, create = TRUE)

PROJECT_ID <- cs_require_string(CFG, "gcp.project_id")
DATASET_ID <- cs_require_string(CFG, "gcp.output_dataset")
RUN_ID <- cs_require_string(CFG, "run.run_id")

ANALYSIS_DEFINITION <- "cumulative_def1_lookback"
COMPARISON_IMPLEMENTATION <- "cumulative_lookback"
MULTI_DEFINITION <- "def1_cumulative_exclusive_singleton"
PARAMETERIZATION <- "conversation_state_only"
OUTCOME_ID <- "focal_vs_elsewhere_first_next_comment_one_hour"
MODEL_FAMILY <- "cumulative_def1_focal_vs_elsewhere_one_hour_state_only"

WINDOW_LABELS <- c("0-5m", "5-10m", "10-15m")
STATE_LEVELS <- c(
  "single_conversation",
  "multi_after_same_target_thread",
  "multi_after_different_political",
  "multi_after_nonpolitical"
)
COMMENT_LEVELS <- c("child_comment", "top_level_comment")

MIN_MODEL_ROWS <- 500L
RESUME_FROM_SAVED_MODELS <- TRUE
DOWNLOAD_CUMULATIVE_FEATURES <- FALSE
DOWNLOAD_ONE_HOUR_OUTCOMES <- TRUE
HAS_GLMMTMB <- requireNamespace("glmmTMB", quietly = TRUE)
USE_GLMMTMB_FOR_BINOMIAL <- HAS_GLMMTMB

FEATURE_TABLE <- glue::glue(
  "{PROJECT_ID}.{DATASET_ID}.expanded_switching_model_features_v2_legacy_def1_vs_cumulative_{RUN_ID}"
)
ONE_HOUR_OUTCOME_TABLE <- glue::glue(
  "{PROJECT_ID}.{DATASET_ID}.expanded_cumulative_def1_focal_vs_elsewhere_one_hour_outcome_{RUN_ID}"
)

message_ts <- function(...) {
  message(format(Sys.time(), "%Y-%m-%d %H:%M:%S"), " | ", ...)
}

make_safe_model_id <- function(...) {
  paste(..., sep = "__") |>
    stringr::str_replace_all("[^A-Za-z0-9_\\-]+", "_")
}

write_csv_safe <- function(df, filename, dir) {
  if (is.null(df) || nrow(df) == 0) {
    message_ts("Skipping empty CSV: ", filename)
    return(invisible(NULL))
  }
  path <- file.path(dir, filename)
  readr::write_csv(df, path)
  message_ts("Wrote ", path)
  invisible(path)
}

signed_log1p <- function(x) {
  x <- suppressWarnings(as.numeric(x))
  sign(x) * log1p(abs(x))
}

z_score <- function(x) {
  x <- suppressWarnings(as.numeric(x))
  s <- stats::sd(x, na.rm = TRUE)
  m <- mean(x, na.rm = TRUE)
  if (is.na(s) || s == 0) return(rep(0, length(x)))
  (x - m) / s
}

clean_comment_level <- function(x) {
  dplyr::case_when(
    x %in% c("top_level_comment", "top_level", "top") ~ "top_level_comment",
    x %in% c("nested_comment", "child_comment", "reply", "nested") ~ "child_comment",
    TRUE ~ as.character(x)
  )
}

get_ci_low <- function(df) {
  candidates <- c("asymp.LCL", "lower.CL", "conf.low")
  found <- candidates[candidates %in% names(df)]
  if (length(found) == 0) return(rep(NA_real_, nrow(df)))
  suppressWarnings(as.numeric(df[[found[1]]]))
}

get_ci_high <- function(df) {
  candidates <- c("asymp.UCL", "upper.CL", "conf.high")
  found <- candidates[candidates %in% names(df)]
  if (length(found) == 0) return(rep(NA_real_, nrow(df)))
  suppressWarnings(as.numeric(df[[found[1]]]))
}

safe_num <- function(x) suppressWarnings(as.numeric(x))

# Persist local artifacts under the repository's ignored output root.
OUT_DIR <- file.path(
  PATHS$run_root,
  "switching_models_legacy_def1_vs_cumulative_def1"
)
MODEL_DIR <- file.path(OUT_DIR, "models", "focal_vs_elsewhere_one_hour")
AUDIT_DIR <- file.path(OUT_DIR, "design_audit")
dir.create(MODEL_DIR, recursive = TRUE, showWarnings = FALSE)
dir.create(AUDIT_DIR, recursive = TRUE, showWarnings = FALSE)

FULL_FEATURE_CACHE <- file.path(
  OUT_DIR,
  "expanded_switching_model_features_v2_legacy_def1_vs_cumulative.parquet"
)
CUMULATIVE_FEATURE_CACHE <- file.path(
  OUT_DIR,
  "cumulative_def1_features_for_focal_vs_elsewhere_one_hour.parquet"
)
ONE_HOUR_OUTCOME_CACHE <- file.path(
  OUT_DIR,
  "cumulative_def1_focal_vs_elsewhere_one_hour_outcome.parquet"
)

load_or_fit_model <- function(model_id, fit_fun) {
  path <- file.path(MODEL_DIR, paste0(model_id, ".rds"))
  if (RESUME_FROM_SAVED_MODELS && file.exists(path)) {
    model <- tryCatch(readRDS(path), error = function(e) NULL)
    if (!is.null(model)) {
      message_ts("Loading saved model: ", model_id)
      return(model)
    }
  }
  model <- fit_fun()
  if (!is.null(model)) saveRDS(model, path)
  model
}

fit_binomial_mixed_safe <- function(formula, data, model_id) {
  message_ts(
    "Fitting conditional focal-vs-elsewhere model: ", model_id,
    " | rows=", scales::comma(nrow(data)),
    " | authors=", scales::comma(n_distinct(data$author)),
    " | pair IDs=", scales::comma(n_distinct(data$sampled_pair_id_global))
  )
  tryCatch(
    {
      if (USE_GLMMTMB_FOR_BINOMIAL && requireNamespace("glmmTMB", quietly = TRUE)) {
        glmmTMB::glmmTMB(formula, data = data, family = binomial())
      } else {
        lme4::glmer(
          formula,
          data = data,
          family = binomial(),
          control = lme4::glmerControl(
            optimizer = "bobyqa",
            optCtrl = list(maxfun = 200000),
            check.rankX = "message+drop.cols"
          )
        )
      }
    },
    error = function(e) {
      message_ts("FAILED model: ", model_id, " | ", conditionMessage(e))
      NULL
    }
  )
}

extract_state_emmeans <- function(model, model_id) {
  emm <- tryCatch(
    emmeans::emmeans(model, ~ conversation_state, weights = "proportional"),
    error = function(e) {
      message_ts("FAILED emmeans: ", model_id, " | ", conditionMessage(e))
      NULL
    }
  )
  if (is.null(emm)) return(tibble())
  summary(emm, infer = c(TRUE, TRUE)) |>
    as_tibble() |>
    mutate(model_id = model_id, .before = 1)
}

extract_state_contrasts <- function(model, model_id) {
  emm <- tryCatch(
    emmeans::emmeans(model, ~ conversation_state, weights = "proportional"),
    error = function(e) NULL
  )
  if (is.null(emm)) return(tibble())

  observed_levels <- as.character(as.data.frame(emm)$conversation_state)
  if (!identical(observed_levels, STATE_LEVELS)) {
    stop(
      "Unexpected state order in ", model_id, ". Expected: ",
      paste(STATE_LEVELS, collapse = ", "), "; observed: ",
      paste(observed_levels, collapse = ", ")
    )
  }

  state_effects <- emmeans::contrast(
    emm,
    method = list(
      same_target_thread_multi_minus_single = c(-1, 1, 0, 0),
      different_political_multi_minus_single = c(-1, 0, 1, 0),
      nonpolitical_multi_minus_single = c(-1, 0, 0, 1)
    )
  )

  within <- summary(state_effects, infer = c(TRUE, TRUE)) |>
    as_tibble() |>
    mutate(contrast_type = "state_multi_minus_single")

  between <- pairs(state_effects) |>
    summary(infer = c(TRUE, TRUE)) |>
    as_tibble() |>
    mutate(contrast_type = "between_state_difference_in_relative_focal_odds")

  out <- bind_rows(within, between)
  out$conf.low <- get_ci_low(out)
  out$conf.high <- get_ci_high(out)

  out |>
    mutate(
      model_id = model_id,
      outcome_id = OUTCOME_ID,
      family = "binomial",
      estimate_odds_ratio = exp(estimate),
      conf.low_odds_ratio = exp(conf.low),
      conf.high_odds_ratio = exp(conf.high),
      .before = 1
    )
}

# ============================================================
# 1. Read cumulative Def. 1 feature rows
# ============================================================

download_cumulative_features <- function() {
  query <- glue::glue(
    "SELECT * FROM `{FEATURE_TABLE}` ",
    "WHERE comparison_implementation = '{COMPARISON_IMPLEMENTATION}' ",
    "AND multi_definition = '{MULTI_DEFINITION}'"
  )
  message_ts("Downloading cumulative Def. 1 feature rows.")
  bigrquery::bq_project_query(PROJECT_ID, query) |>
    bigrquery::bq_table_download(bigint = "integer64", page_size = 3000, api = "json") |>
    as_tibble()
}

if (!DOWNLOAD_CUMULATIVE_FEATURES && file.exists(CUMULATIVE_FEATURE_CACHE)) {
  feature_df <- arrow::read_parquet(CUMULATIVE_FEATURE_CACHE) |> as_tibble()
  message_ts("Read cached cumulative feature rows.")
} else if (!DOWNLOAD_CUMULATIVE_FEATURES && file.exists(FULL_FEATURE_CACHE)) {
  feature_df <- arrow::read_parquet(FULL_FEATURE_CACHE) |>
    as_tibble() |>
    filter(
      comparison_implementation == COMPARISON_IMPLEMENTATION,
      multi_definition == MULTI_DEFINITION
    )
  arrow::write_parquet(feature_df, CUMULATIVE_FEATURE_CACHE)
  message_ts("Extracted cumulative feature rows from existing 007b cache.")
} else {
  feature_df <- download_cumulative_features()
  arrow::write_parquet(feature_df, CUMULATIVE_FEATURE_CACHE)
}

# ============================================================
# 2. Read the one-hour destination outcome table
# ============================================================

download_one_hour_outcomes <- function() {
  query <- glue::glue(
    "SELECT * FROM `{ONE_HOUR_OUTCOME_TABLE}` ",
    "WHERE comparison_implementation = '{COMPARISON_IMPLEMENTATION}' ",
    "AND multi_definition = '{MULTI_DEFINITION}'"
  )
  message_ts("Downloading one-hour focal-vs-elsewhere outcome table.")
  bigrquery::bq_project_query(PROJECT_ID, query) |>
    bigrquery::bq_table_download(bigint = "integer64", page_size = 3000, api = "json") |>
    as_tibble()
}

if (DOWNLOAD_ONE_HOUR_OUTCOMES || !file.exists(ONE_HOUR_OUTCOME_CACHE)) {
  outcome_df <- download_one_hour_outcomes()
  arrow::write_parquet(outcome_df, ONE_HOUR_OUTCOME_CACHE)
} else {
  outcome_df <- arrow::read_parquet(ONE_HOUR_OUTCOME_CACHE) |> as_tibble()
  message_ts("Read cached one-hour outcome table.")
}

if (nrow(feature_df) == 0 || nrow(outcome_df) == 0) {
  stop("Feature or one-hour outcome input is empty.")
}

join_key <- c(
  "comparison_implementation", "multi_definition",
  "sampled_pair_id", "anchor_comment_fullname"
)

outcome_df <- outcome_df |>
  mutate(
    across(all_of(join_key), as.character),
    focal_vs_elsewhere_first_next_comment_binary =
      suppressWarnings(as.numeric(focal_vs_elsewhere_first_next_comment_binary)),
    commented_anywhere_within_one_hour = as.logical(commented_anywhere_within_one_hour),
    first_next_comment_destination = as.character(first_next_comment_destination),
    next_comment_delay_seconds = suppressWarnings(as.numeric(next_comment_delay_seconds))
  )

if (anyDuplicated(outcome_df[join_key]) > 0) {
  stop("One-hour outcome table has duplicate pair-anchor keys.")
}

# ============================================================
# 3. Transform covariates and join outcome
# ============================================================

model_df <- feature_df |>
  mutate(
    across(all_of(join_key), as.character),
    window_label = factor(as.character(window_label), levels = WINDOW_LABELS),
    prior_context_type = as.character(prior_context_type),
    conversation_type = as.character(conversation_type),
    conversation_state = case_when(
      conversation_type == "single_conversation" ~ "single_conversation",
      conversation_type == "multi_conversation" &
        prior_context_type == "same_target_subreddit_different_thread" ~
        "multi_after_same_target_thread",
      conversation_type == "multi_conversation" &
        prior_context_type == "different_political_subreddit" ~
        "multi_after_different_political",
      conversation_type == "multi_conversation" &
        prior_context_type == "nonpolitical_subreddit" ~
        "multi_after_nonpolitical",
      TRUE ~ NA_character_
    ),
    conversation_state = factor(conversation_state, levels = STATE_LEVELS),
    sampled_pair_id_global = paste(
      comparison_implementation, multi_definition, sampled_pair_id, sep = "__"
    ),
    author = as.character(author),
    comment_level = factor(clean_comment_level(anchor_comment_level), levels = COMMENT_LEVELS),
    post_score_signed_log = signed_log1p(post_score),
    post_num_comments_log = log1p(pmax(suppressWarnings(as.numeric(post_num_comments)), 0))
  ) |>
  group_by(window_label) |>
  mutate(
    post_score_log_z = z_score(post_score_signed_log),
    post_num_comments_log_z = z_score(post_num_comments_log)
  ) |>
  ungroup() |>
  left_join(
    outcome_df |>
      select(
        all_of(join_key),
        commented_anywhere_within_one_hour,
        first_next_comment_destination,
        focal_vs_elsewhere_first_next_comment_binary,
        next_comment_delay_seconds
      ),
    by = join_key
  )

n_missing_outcome_join <- sum(is.na(model_df$first_next_comment_destination))
if (n_missing_outcome_join > 0) {
  stop(
    n_missing_outcome_join,
    " cumulative feature rows did not join to the one-hour outcome table."
  )
}

# ============================================================
# 4. Readiness audit and model fitting
# ============================================================

readiness_audit <- model_df |>
  mutate(
    outcome_available = focal_vs_elsewhere_first_next_comment_binary %in% c(0, 1)
  ) |>
  group_by(window_label, prior_context_type, conversation_type, conversation_state) |>
  summarise(
    n_selected_anchor_rows = n(),
    n_anywhere_within_one_hour = sum(commented_anywhere_within_one_hour, na.rm = TRUE),
    n_no_comment_within_one_hour = sum(!commented_anywhere_within_one_hour, na.rm = TRUE),
    n_first_next_focal = sum(focal_vs_elsewhere_first_next_comment_binary == 1, na.rm = TRUE),
    n_first_next_elsewhere = sum(focal_vs_elsewhere_first_next_comment_binary == 0, na.rm = TRUE),
    share_first_next_focal_among_active = mean(
      if_else(outcome_available, focal_vs_elsewhere_first_next_comment_binary, NA_real_),
      na.rm = TRUE
    ),
    n_distinct_pairs = n_distinct(sampled_pair_id_global),
    n_distinct_authors = n_distinct(author),
    .groups = "drop"
  )
write_csv_safe(
  readiness_audit,
  "cumulative_def1_focal_vs_elsewhere_one_hour_state_only_readiness_audit.csv",
  AUDIT_DIR
)

model_tidy <- list()
model_glance <- list()
model_contrasts <- list()
model_emmeans <- list()
formula_audit <- list()

for (window_value in WINDOW_LABELS) {
  d_model <- model_df |>
    filter(
      window_label == window_value,
      focal_vs_elsewhere_first_next_comment_binary %in% c(0, 1),
      !is.na(conversation_state),
      !is.na(comment_level),
      !is.na(post_score_log_z),
      !is.na(post_num_comments_log_z),
      !is.na(author),
      !is.na(sampled_pair_id_global)
    ) |>
    droplevels()

  model_id <- make_safe_model_id(
    MODEL_FAMILY, window_value, OUTCOME_ID
  )

  present_states <- unique(as.character(d_model$conversation_state))
  missing_states <- setdiff(STATE_LEVELS, present_states)
  if (nrow(d_model) < MIN_MODEL_ROWS || length(missing_states) > 0) {
    message_ts(
      "Skipping ", window_value,
      ": rows=", nrow(d_model),
      "; missing states=", paste(missing_states, collapse = ", ")
    )
    next
  }

  formula <- focal_vs_elsewhere_first_next_comment_binary ~
    conversation_state + comment_level + post_score_log_z +
    post_num_comments_log_z + (1 | author) + (1 | sampled_pair_id_global)

  model <- load_or_fit_model(
    model_id,
    function() fit_binomial_mixed_safe(formula, d_model, model_id)
  )
  if (is.null(model)) next

  n_complete_active_pairs <- d_model |>
    group_by(sampled_pair_id_global) |>
    summarise(n_rows = n(), .groups = "drop") |>
    summarise(n_complete_active_pairs = sum(n_rows == 2)) |>
    pull(n_complete_active_pairs)

  tidy_df <- broom.mixed::tidy(model, effects = "fixed", conf.int = FALSE) |>
    transmute(
      model_id,
      model_family = MODEL_FAMILY,
      outcome_id = OUTCOME_ID,
      family = "binomial",
      term,
      estimate = safe_num(estimate),
      std.error = safe_num(std.error),
      statistic = safe_num(statistic),
      p.value = safe_num(p.value),
      conf.low = estimate - qnorm(0.975) * std.error,
      conf.high = estimate + qnorm(0.975) * std.error,
      estimate_odds_ratio = exp(estimate),
      conf.low_odds_ratio = exp(conf.low),
      conf.high_odds_ratio = exp(conf.high),
      analysis_definition = ANALYSIS_DEFINITION,
      comparison_implementation = COMPARISON_IMPLEMENTATION,
      multi_definition = MULTI_DEFINITION,
      parameterization_id = PARAMETERIZATION,
      window_label = window_value,
      n_model_rows = nrow(d_model),
      n_model_pairs = n_distinct(d_model$sampled_pair_id_global),
      n_complete_active_pairs = n_complete_active_pairs,
      n_focal_first_next = sum(d_model$focal_vs_elsewhere_first_next_comment_binary == 1),
      n_elsewhere_first_next = sum(d_model$focal_vs_elsewhere_first_next_comment_binary == 0)
    )
  model_tidy[[model_id]] <- tidy_df

  model_glance[[model_id]] <- tibble(
    model_id,
    model_family = MODEL_FAMILY,
    outcome_id = OUTCOME_ID,
    family = "binomial",
    analysis_definition = ANALYSIS_DEFINITION,
    comparison_implementation = COMPARISON_IMPLEMENTATION,
    multi_definition = MULTI_DEFINITION,
    parameterization_id = PARAMETERIZATION,
    window_label = window_value,
    nobs = tryCatch(stats::nobs(model), error = function(e) NA_integer_),
    AIC = tryCatch(stats::AIC(model), error = function(e) NA_real_),
    BIC = tryCatch(stats::BIC(model), error = function(e) NA_real_),
    logLik = tryCatch(as.numeric(stats::logLik(model)), error = function(e) NA_real_),
    n_model_rows = nrow(d_model),
    n_model_pairs = n_distinct(d_model$sampled_pair_id_global),
    n_complete_active_pairs = n_complete_active_pairs,
    n_focal_first_next = sum(d_model$focal_vs_elsewhere_first_next_comment_binary == 1),
    n_elsewhere_first_next = sum(d_model$focal_vs_elsewhere_first_next_comment_binary == 0)
  )

  model_contrasts[[model_id]] <- extract_state_contrasts(model, model_id) |>
    mutate(
      model_family = MODEL_FAMILY,
      analysis_definition = ANALYSIS_DEFINITION,
      comparison_implementation = COMPARISON_IMPLEMENTATION,
      multi_definition = MULTI_DEFINITION,
      parameterization_id = PARAMETERIZATION,
      window_label = window_value,
      n_model_rows = nrow(d_model),
      n_model_pairs = n_distinct(d_model$sampled_pair_id_global),
      n_complete_active_pairs = n_complete_active_pairs,
      n_focal_first_next = sum(d_model$focal_vs_elsewhere_first_next_comment_binary == 1),
      n_elsewhere_first_next = sum(d_model$focal_vs_elsewhere_first_next_comment_binary == 0)
    )

  model_emmeans[[model_id]] <- extract_state_emmeans(model, model_id) |>
    mutate(
      model_family = MODEL_FAMILY,
      outcome_id = OUTCOME_ID,
      family = "binomial",
      analysis_definition = ANALYSIS_DEFINITION,
      comparison_implementation = COMPARISON_IMPLEMENTATION,
      multi_definition = MULTI_DEFINITION,
      parameterization_id = PARAMETERIZATION,
      window_label = window_value,
      n_model_rows = nrow(d_model),
      n_model_pairs = n_distinct(d_model$sampled_pair_id_global),
      n_complete_active_pairs = n_complete_active_pairs
    )

  formula_audit[[model_id]] <- tibble(
    model_id,
    model_family = MODEL_FAMILY,
    outcome_id = OUTCOME_ID,
    outcome_definition = paste(
      "Among anchors with any observed next comment within 60 minutes,",
      "1 = first next comment is in the focal anchor post/thread;",
      "0 = first next comment is in any different post/thread."
    ),
    conditioning_rule = "Conditioned on at least one observed valid author comment within one hour after the anchor.",
    family = "binomial",
    analysis_definition = ANALYSIS_DEFINITION,
    comparison_implementation = COMPARISON_IMPLEMENTATION,
    multi_definition = MULTI_DEFINITION,
    parameterization_id = PARAMETERIZATION,
    window_label = window_value,
    formula = paste(deparse(formula), collapse = " "),
    n_model_rows = nrow(d_model),
    n_model_pairs = n_distinct(d_model$sampled_pair_id_global),
    n_complete_active_pairs = n_complete_active_pairs
  )

  rm(model, d_model)
  gc()
}

model_tidy_df <- bind_rows(model_tidy)
model_glance_df <- bind_rows(model_glance)
model_contrasts_df <- bind_rows(model_contrasts)
model_emmeans_df <- bind_rows(model_emmeans)
formula_audit_df <- bind_rows(formula_audit)

if (nrow(model_tidy_df) == 0) {
  stop("No focal-vs-elsewhere one-hour models were successfully fitted.")
}

write_csv_safe(
  model_tidy_df,
  "cumulative_def1_focal_vs_elsewhere_one_hour_state_only_models_tidy.csv",
  OUT_DIR
)
write_csv_safe(
  model_glance_df,
  "cumulative_def1_focal_vs_elsewhere_one_hour_state_only_models_glance.csv",
  OUT_DIR
)
write_csv_safe(
  model_contrasts_df,
  "cumulative_def1_focal_vs_elsewhere_one_hour_state_only_contrasts.csv",
  OUT_DIR
)
write_csv_safe(
  model_contrasts_df |> filter(contrast_type == "state_multi_minus_single"),
  "cumulative_def1_focal_vs_elsewhere_one_hour_state_only_multi_minus_single_contrasts.csv",
  OUT_DIR
)
write_csv_safe(
  model_emmeans_df,
  "cumulative_def1_focal_vs_elsewhere_one_hour_state_only_emmeans.csv",
  OUT_DIR
)
write_csv_safe(
  formula_audit_df,
  "cumulative_def1_focal_vs_elsewhere_one_hour_state_only_formula_audit.csv",
  AUDIT_DIR
)

output_index <- tibble(
  file = c(
    "cumulative_def1_focal_vs_elsewhere_one_hour_state_only_models_tidy.csv",
    "cumulative_def1_focal_vs_elsewhere_one_hour_state_only_models_glance.csv",
    "cumulative_def1_focal_vs_elsewhere_one_hour_state_only_contrasts.csv",
    "cumulative_def1_focal_vs_elsewhere_one_hour_state_only_multi_minus_single_contrasts.csv",
    "cumulative_def1_focal_vs_elsewhere_one_hour_state_only_emmeans.csv",
    "design_audit/cumulative_def1_focal_vs_elsewhere_one_hour_state_only_readiness_audit.csv",
    "design_audit/cumulative_def1_focal_vs_elsewhere_one_hour_state_only_formula_audit.csv"
  ),
  purpose = c(
    "Fixed effects and odds ratios for the conditional first-next-comment destination model.",
    "Fit diagnostics and model-level sample sizes.",
    "State contrasts on the log relative-odds scale, with odds-ratio multipliers.",
    "The three multi-minus-single state effects only.",
    "Model-based state marginal means on the logit scale.",
    "Observed one-hour activity and focal-versus-elsewhere destination support by state.",
    "Exact outcome definition, conditioning rule, and formula."
  )
)
write_csv_safe(
  output_index,
  "cumulative_def1_focal_vs_elsewhere_one_hour_state_only_output_index.csv",
  OUT_DIR
)

message_ts("Done. Outputs written to: ", OUT_DIR)
