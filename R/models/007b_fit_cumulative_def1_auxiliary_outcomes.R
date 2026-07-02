# ============================================================
# 007b_cumulative_def1_state_only_auxiliary_dvs.R
#
# Narrow cumulative-Def.-1 state-only follow-up to 007b.
#
# Fits, separately within 0–5m, 5–10m, and 10–15m:
#   1. Connective language, stored classifier probability > 0.50
#      (re-fit here as the exact comparison baseline);
#   2. Connective language, stored classifier probability > 0.70;
#   3. URL presence in the raw anchor-comment body.
#
# It does NOT rerun legacy models, matched-pair FE models, prior-feedback
# models, SentenceBERT, or OpenAI toxicity models.
#
# Prerequisite:
#   Run 006b_materialize_v2_cumulative_def1_connective_thresholds_and_url_colab
#   to create:
#     expanded_cumulative_def1_anchor_auxiliary_dvs_<RUN_ID>
#
# The primary formula mirrors the established 007b cumulative state-only
# binary-outcome architecture:
#
#   DV ~ conversation_state + comment_level + comment_length_log_z +
#        post_score_log_z + post_num_comments_log_z +
#        (1 | author) + (1 | sampled_pair_id_global)
#
# URL presence is based on the raw body, not the connective classifier's
# preprocessing, which deliberately removes URLs.
# ============================================================

# ============================================================
# 0. Packages
# ============================================================

required_packages <- c(
  "tidyverse",
  "bigrquery",
  "arrow",
  "glue",
  "scales",
  "lme4",
  "broom",
  "broom.mixed",
  "emmeans"
)

missing_required <- required_packages[
  !vapply(required_packages, requireNamespace, logical(1), quietly = TRUE)
]
if (length(missing_required) > 0) {
  install.packages(missing_required, repos = "https://cloud.r-project.org")
}
invisible(lapply(required_packages, library, character.only = TRUE))

HAS_GLMMTMB <- requireNamespace("glmmTMB", quietly = TRUE)
if (HAS_GLMMTMB) library(glmmTMB)

# ============================================================
# 1. Configuration
# ============================================================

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

WINDOW_LABEL_LEVELS <- c("0-5m", "5-10m", "10-15m")
CONVERSATION_STATE_LEVELS <- c(
  "single_conversation",
  "multi_after_same_target_thread",
  "multi_after_different_political",
  "multi_after_nonpolitical"
)
COMMENT_LEVEL_LEVELS <- c("child_comment", "top_level_comment")

MIN_MIXED_MODEL_ROWS <- 500L
RESUME_FROM_SAVED_MODELS <- TRUE
DOWNLOAD_CUMULATIVE_FEATURES <- FALSE
DOWNLOAD_AUXILIARY_DVS <- TRUE
USE_GLMMTMB_FOR_BINOMIAL <- HAS_GLMMTMB

FEATURE_TABLE <- glue::glue(
  "{PROJECT_ID}.{DATASET_ID}.expanded_switching_model_features_v2_legacy_def1_vs_cumulative_{RUN_ID}"
)
AUXILIARY_DV_TABLE <- glue::glue(
  "{PROJECT_ID}.{DATASET_ID}.expanded_cumulative_def1_anchor_auxiliary_dvs_{RUN_ID}"
)

# Persist local artifacts under the repository's ignored output root.
OUT_DIR <- file.path(
  PATHS$run_root,
  "switching_models_legacy_def1_vs_cumulative_def1"
)
MODEL_DIR <- file.path(OUT_DIR, "models", "auxiliary_dvs")
AUDIT_DIR <- file.path(OUT_DIR, "design_audit")
dir.create(OUT_DIR, recursive = TRUE, showWarnings = FALSE)
dir.create(MODEL_DIR, recursive = TRUE, showWarnings = FALSE)
dir.create(AUDIT_DIR, recursive = TRUE, showWarnings = FALSE)

# Reuse the core-model cache when available. Otherwise this narrow module
# downloads cumulative Definition 1 features only.
FULL_FEATURE_CACHE <- file.path(
  OUT_DIR,
  "expanded_switching_model_features_v2_legacy_def1_vs_cumulative.parquet"
)
CUMULATIVE_FEATURE_CACHE <- file.path(
  OUT_DIR,
  "cumulative_def1_features_for_auxiliary_dvs.parquet"
)
AUXILIARY_DV_CACHE <- file.path(
  OUT_DIR,
  "cumulative_def1_anchor_auxiliary_dvs.parquet"
)

# ============================================================
# 2. Helpers
# ============================================================

message_ts <- function(...) {
  message(format(Sys.time(), "%Y-%m-%d %H:%M:%S"), " | ", ...)
}

write_csv_safe <- function(df, filename, dir = OUT_DIR) {
  if (is.null(df) || nrow(df) == 0) {
    message_ts("Skipping empty CSV: ", filename)
    return(invisible(NULL))
  }
  path <- file.path(dir, filename)
  readr::write_csv(df, path)
  message_ts("Wrote ", path)
  invisible(path)
}

signed_cube_root <- function(x) {
  x <- as.numeric(x)
  sign(x) * abs(x)^(1 / 3)
}

signed_log1p <- function(x) {
  x <- as.numeric(x)
  sign(x) * log1p(abs(x))
}

z_score <- function(x) {
  x <- as.numeric(x)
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

make_safe_model_id <- function(...) {
  paste(..., sep = "__") |>
    stringr::str_replace_all("[^A-Za-z0-9_\\-]+", "_")
}

safe_num <- function(x) suppressWarnings(as.numeric(x))

col_or_na <- function(df, column) {
  if (column %in% names(df)) df[[column]] else rep(NA_real_, nrow(df))
}

get_ci_low <- function(df) {
  candidates <- c("asymp.LCL", "lower.CL", "conf.low")
  found <- candidates[candidates %in% names(df)]
  if (length(found) == 0) return(rep(NA_real_, nrow(df)))
  df[[found[1]]]
}

get_ci_high <- function(df) {
  candidates <- c("asymp.UCL", "upper.CL", "conf.high")
  found <- candidates[candidates %in% names(df)]
  if (length(found) == 0) return(rep(NA_real_, nrow(df)))
  df[[found[1]]]
}

filter_nonmissing <- function(data, columns) {
  out <- data
  for (column in columns) out <- out |> filter(!is.na(.data[[column]]))
  out
}

save_model <- function(model, model_id) {
  if (is.null(model)) return(invisible(NULL))
  saveRDS(model, file.path(MODEL_DIR, paste0(model_id, ".rds")))
  invisible(NULL)
}

load_or_fit_model <- function(model_id, fit_fun) {
  path <- file.path(MODEL_DIR, paste0(model_id, ".rds"))
  if (isTRUE(RESUME_FROM_SAVED_MODELS) && file.exists(path)) {
    model <- tryCatch(readRDS(path), error = function(e) NULL)
    if (!is.null(model)) {
      message_ts("Loading saved model: ", model_id)
      return(model)
    }
  }
  model <- fit_fun()
  save_model(model, model_id)
  model
}

fit_binomial_mixed_safe <- function(formula, data, model_id) {
  message_ts(
    "Fitting cumulative Def. 1 auxiliary-DV binomial model: ", model_id,
    " | rows=", scales::comma(nrow(data)),
    " | authors=", scales::comma(n_distinct(data$author)),
    " | pairs=", scales::comma(n_distinct(data$sampled_pair_id_global))
  )

  tryCatch(
    {
      if (USE_GLMMTMB_FOR_BINOMIAL) {
        glmmTMB::glmmTMB(
          formula = formula,
          data = data,
          family = binomial()
        )
      } else {
        lme4::glmer(
          formula = formula,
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
      message_ts("FAILED auxiliary-DV model: ", model_id, " | ", conditionMessage(e))
      NULL
    }
  )
}

format_mixed_tidy <- function(model, model_id) {
  if (is.null(model)) return(tibble())
  out <- tryCatch(
    broom.mixed::tidy(model, effects = "fixed", conf.int = FALSE),
    error = function(e) tibble()
  )
  if (nrow(out) == 0) return(tibble())

  out |>
    transmute(
      model_id = model_id,
      estimator = "mixed_random_intercept",
      family = "binomial",
      term = term,
      estimate = safe_num(col_or_na(out, "estimate")),
      std.error = safe_num(col_or_na(out, "std.error")),
      statistic = safe_num(col_or_na(out, "statistic")),
      p.value = safe_num(col_or_na(out, "p.value"))
    ) |>
    mutate(
      conf.low = estimate - stats::qnorm(0.975) * std.error,
      conf.high = estimate + stats::qnorm(0.975) * std.error,
      estimate_odds_ratio = exp(estimate),
      conf.low_odds_ratio = exp(conf.low),
      conf.high_odds_ratio = exp(conf.high)
    )
}

glance_model <- function(model, model_id) {
  if (is.null(model)) return(tibble())
  singular <- tryCatch(
    if (inherits(model, "merMod")) lme4::isSingular(model) else NA,
    error = function(e) NA
  )
  tibble(
    model_id = model_id,
    estimator = "mixed_random_intercept",
    family = "binomial",
    nobs = tryCatch(stats::nobs(model), error = function(e) NA_integer_),
    AIC = tryCatch(stats::AIC(model), error = function(e) NA_real_),
    BIC = tryCatch(stats::BIC(model), error = function(e) NA_real_),
    logLik = tryCatch(as.numeric(stats::logLik(model)), error = function(e) NA_real_),
    singular = singular
  )
}

extract_state_effects <- function(model, model_id, outcome_id) {
  if (is.null(model)) return(tibble())

  emm <- tryCatch(
    emmeans::emmeans(model, ~conversation_state, weights = "proportional"),
    error = function(e) {
      message_ts("FAILED state emmeans: ", model_id, " | ", conditionMessage(e))
      NULL
    }
  )
  if (is.null(emm)) return(tibble())

  state_effects <- emmeans::contrast(
    emm,
    method = list(
      same_target_thread_multi_minus_single = c(-1, 1, 0, 0),
      different_political_multi_minus_single = c(-1, 0, 1, 0),
      nonpolitical_multi_minus_single = c(-1, 0, 0, 1)
    )
  )

  within <- tryCatch(
    summary(state_effects, infer = c(TRUE, TRUE)) |>
      as_tibble() |>
      mutate(contrast_type = "state_multi_minus_single"),
    error = function(e) tibble()
  )

  # `pairs()` is an S3 generic that dispatches to the emmeans method.
  between <- tryCatch(
    pairs(state_effects) |>
      summary(infer = c(TRUE, TRUE)) |>
      as_tibble() |>
      mutate(contrast_type = "between_state_difference_in_switching_effect"),
    error = function(e) tibble()
  )

  out <- bind_rows(within, between)
  if (nrow(out) == 0) return(out)

  out$conf.low <- get_ci_low(out)
  out$conf.high <- get_ci_high(out)

  out |>
    mutate(
      model_id = model_id,
      outcome_id = outcome_id,
      family = "binomial",
      estimate_odds_ratio = exp(estimate),
      conf.low_odds_ratio = exp(conf.low),
      conf.high_odds_ratio = exp(conf.high),
      .before = 1
    )
}

extract_state_emmeans <- function(model, model_id, outcome_id) {
  if (is.null(model)) return(tibble())
  emm <- tryCatch(
    emmeans::emmeans(model, ~conversation_state, weights = "proportional"),
    error = function(e) NULL
  )
  if (is.null(emm)) return(tibble())

  summary(emm, infer = c(TRUE, TRUE)) |>
    as_tibble() |>
    mutate(
      model_id = model_id,
      outcome_id = outcome_id,
      family = "binomial",
      .before = 1
    )
}

count_complete_outcome_pairs <- function(data) {
  if (nrow(data) == 0) return(0L)
  data |>
    group_by(sampled_pair_id_global) |>
    summarise(
      n_rows = n(),
      n_single = sum(multi_indicator == 0L),
      n_multi = sum(multi_indicator == 1L),
      .groups = "drop"
    ) |>
    summarise(
      n_complete_pairs = sum(n_rows == 2 & n_single == 1 & n_multi == 1)
    ) |>
    pull(n_complete_pairs)
}

# ============================================================
# 3. Read cumulative Def. 1 feature rows
# ============================================================

download_cumulative_features_safely <- function() {
  query <- glue::glue(
    "SELECT *\n",
    "FROM `{FEATURE_TABLE}`\n",
    "WHERE comparison_implementation = '{COMPARISON_IMPLEMENTATION}'\n",
    "  AND multi_definition = '{MULTI_DEFINITION}'"
  )
  message_ts("Downloading cumulative Def. 1 feature rows: ", FEATURE_TABLE)
  bigrquery::bq_project_query(PROJECT_ID, query) |>
    bigrquery::bq_table_download(
      bigint = "integer64",
      page_size = 3000,
      api = "json"
    ) |>
    as_tibble()
}

if (!DOWNLOAD_CUMULATIVE_FEATURES && file.exists(CUMULATIVE_FEATURE_CACHE)) {
  message_ts("Reading cached cumulative feature rows: ", CUMULATIVE_FEATURE_CACHE)
  feature_df <- arrow::read_parquet(CUMULATIVE_FEATURE_CACHE) |> as_tibble()
} else if (!DOWNLOAD_CUMULATIVE_FEATURES && file.exists(FULL_FEATURE_CACHE)) {
  message_ts("Reading existing 007b feature cache: ", FULL_FEATURE_CACHE)
  feature_df <- arrow::read_parquet(FULL_FEATURE_CACHE) |>
    as_tibble() |>
    filter(
      comparison_implementation == COMPARISON_IMPLEMENTATION,
      multi_definition == MULTI_DEFINITION
    )
  arrow::write_parquet(feature_df, CUMULATIVE_FEATURE_CACHE)
} else {
  feature_df <- download_cumulative_features_safely()
  arrow::write_parquet(feature_df, CUMULATIVE_FEATURE_CACHE)
}

if (nrow(feature_df) == 0) {
  stop("Cumulative Def. 1 feature download returned zero rows.")
}

required_feature_columns <- c(
  "comparison_implementation", "multi_definition", "sampled_pair_id",
  "anchor_comment_fullname", "window_label", "window_end_minutes",
  "prior_context_type", "conversation_type", "author", "target_subreddit",
  "anchor_comment_level", "anchor_score", "anchor_length", "post_score",
  "post_num_comments"
)
missing_feature_columns <- setdiff(required_feature_columns, names(feature_df))
if (length(missing_feature_columns) > 0) {
  stop(
    "Cumulative feature table is missing required columns: ",
    paste(missing_feature_columns, collapse = ", ")
  )
}

message_ts(
  "Cumulative feature rows: ", scales::comma(nrow(feature_df)),
  " | pairs=", scales::comma(n_distinct(feature_df$sampled_pair_id))
)

# ============================================================
# 4. Read materialized auxiliary outcomes
# ============================================================

download_auxiliary_dvs_safely <- function() {
  query <- glue::glue(
    "SELECT\n",
    "  sampled_pair_id,\n",
    "  comparison_implementation,\n",
    "  multi_definition,\n",
    "  anchor_comment_fullname,\n",
    "  connective_language_prob,\n",
    "  connective_language_prob_gt_050,\n",
    "  connective_language_prob_gt_070,\n",
    "  connective_score_status,\n",
    "  url_presence_binary,\n",
    "  url_presence_status,\n",
    "  raw_comment_body_n_characters,\n",
    "  connective_threshold_rule,\n",
    "  url_regex_version,\n",
    "  connective_model_label,\n",
    "  connective_preprocess_version\n",
    "FROM `{AUXILIARY_DV_TABLE}`\n",
    "WHERE comparison_implementation = '{COMPARISON_IMPLEMENTATION}'\n",
    "  AND multi_definition = '{MULTI_DEFINITION}'"
  )
  message_ts("Downloading auxiliary-DV table: ", AUXILIARY_DV_TABLE)
  bigrquery::bq_project_query(PROJECT_ID, query) |>
    bigrquery::bq_table_download(
      bigint = "integer64",
      page_size = 3000,
      api = "json"
    ) |>
    as_tibble()
}

if (DOWNLOAD_AUXILIARY_DVS || !file.exists(AUXILIARY_DV_CACHE)) {
  auxiliary_df <- download_auxiliary_dvs_safely()
  arrow::write_parquet(auxiliary_df, AUXILIARY_DV_CACHE)
} else {
  message_ts("Reading cached auxiliary-DV rows: ", AUXILIARY_DV_CACHE)
  auxiliary_df <- arrow::read_parquet(AUXILIARY_DV_CACHE) |> as_tibble()
}

if (nrow(auxiliary_df) == 0) {
  stop(
    "Auxiliary-DV table is empty. Run the threshold-and-URL materialization ",
    "Colab notebook before this R module."
  )
}

auxiliary_df <- auxiliary_df |>
  mutate(
    comparison_implementation = as.character(comparison_implementation),
    multi_definition = as.character(multi_definition),
    sampled_pair_id = as.character(sampled_pair_id),
    anchor_comment_fullname = as.character(anchor_comment_fullname),
    connective_language_prob = suppressWarnings(as.numeric(connective_language_prob)),
    connective_language_prob_gt_050 =
      suppressWarnings(as.numeric(connective_language_prob_gt_050)),
    connective_language_prob_gt_070 =
      suppressWarnings(as.numeric(connective_language_prob_gt_070)),
    connective_score_status = as.character(connective_score_status),
    url_presence_binary = suppressWarnings(as.numeric(url_presence_binary)),
    url_presence_status = as.character(url_presence_status),
    raw_comment_body_n_characters =
      suppressWarnings(as.numeric(raw_comment_body_n_characters))
  )

duplicate_auxiliary_keys <- auxiliary_df |>
  count(
    comparison_implementation,
    multi_definition,
    sampled_pair_id,
    anchor_comment_fullname,
    name = "n_rows"
  ) |>
  filter(n_rows > 1)

if (nrow(duplicate_auxiliary_keys) > 0) {
  stop(
    "Auxiliary-DV table has duplicate implementation × definition × pair × anchor keys."
  )
}

# ============================================================
# 5. Transform feature variables and join the DVs
# ============================================================

model_df <- feature_df |>
  mutate(
    comparison_implementation = as.character(comparison_implementation),
    multi_definition = as.character(multi_definition),
    sampled_pair_id = as.character(sampled_pair_id),
    anchor_comment_fullname = as.character(anchor_comment_fullname),
    window_label = factor(as.character(window_label), levels = WINDOW_LABEL_LEVELS),
    window_minutes = as.integer(window_end_minutes),
    prior_context_type = as.character(prior_context_type),
    conversation_type = as.character(conversation_type),
    multi_indicator = as.integer(conversation_type == "multi_conversation"),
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
    conversation_state = factor(
      conversation_state,
      levels = CONVERSATION_STATE_LEVELS
    ),
    sampled_pair_id_global = paste(
      comparison_implementation,
      multi_definition,
      sampled_pair_id,
      sep = "__"
    ),
    author = as.character(author),
    target_subreddit = as.character(target_subreddit),
    comment_level = factor(
      clean_comment_level(anchor_comment_level),
      levels = COMMENT_LEVEL_LEVELS
    ),
    anchor_score = suppressWarnings(as.numeric(anchor_score)),
    anchor_length = suppressWarnings(as.numeric(anchor_length)),
    post_score = suppressWarnings(as.numeric(post_score)),
    post_num_comments = suppressWarnings(as.numeric(post_num_comments)),
    comment_length_log = log1p(pmax(anchor_length, 0)),
    post_score_signed_log = signed_log1p(post_score),
    post_num_comments_log = log1p(pmax(post_num_comments, 0))
  ) |>
  group_by(window_label) |>
  mutate(
    comment_length_log_z = z_score(comment_length_log),
    post_score_log_z = z_score(post_score_signed_log),
    post_num_comments_log_z = z_score(post_num_comments_log)
  ) |>
  ungroup() |>
  left_join(
    auxiliary_df |>
      select(
        comparison_implementation,
        multi_definition,
        sampled_pair_id,
        anchor_comment_fullname,
        connective_language_prob,
        connective_language_prob_gt_050,
        connective_language_prob_gt_070,
        connective_score_status,
        url_presence_binary,
        url_presence_status,
        raw_comment_body_n_characters,
        connective_threshold_rule,
        url_regex_version,
        connective_model_label,
        connective_preprocess_version
      ),
    by = c(
      "comparison_implementation",
      "multi_definition",
      "sampled_pair_id",
      "anchor_comment_fullname"
    )
  )

missing_auxiliary_join <- model_df |>
  summarise(
    n_rows = n(),
    n_missing_connective_status = sum(is.na(connective_score_status)),
    n_missing_url_status = sum(is.na(url_presence_status))
  )

if (missing_auxiliary_join$n_missing_connective_status > 0 ||
    missing_auxiliary_join$n_missing_url_status > 0) {
  stop(
    "Some cumulative Def. 1 feature rows did not join to the auxiliary-DV table. ",
    "This is a key-integrity problem; inspect sampled_pair_id and anchor_comment_fullname."
  )
}

# ============================================================
# 6. Outcome readiness and model specifications
# ============================================================

AUXILIARY_OUTCOME_SPECS <- tribble(
  ~outcome_id, ~outcome_var, ~status_column, ~required_status, ~outcome_label,
  "connective_language_threshold_050",
  "connective_language_prob_gt_050",
  "connective_score_status",
  "scored",
  "Connective language (classifier probability > 0.50)",

  "connective_language_threshold_070",
  "connective_language_prob_gt_070",
  "connective_score_status",
  "scored",
  "Connective language (classifier probability > 0.70)",

  "url_presence",
  "url_presence_binary",
  "url_presence_status",
  "scored",
  "URL present in raw comment body"
)

readiness_audit <- purrr::map_dfr(
  seq_len(nrow(AUXILIARY_OUTCOME_SPECS)),
  function(i) {
    spec <- AUXILIARY_OUTCOME_SPECS[i, ]
    outcome_var <- spec$outcome_var[[1]]
    status_column <- spec$status_column[[1]]
    required_status <- spec$required_status[[1]]

    model_df |>
      mutate(
        outcome_id = spec$outcome_id[[1]],
        outcome_available =
          .data[[status_column]] == required_status &
          .data[[outcome_var]] %in% c(0, 1)
      ) |>
      group_by(
        outcome_id,
        window_label,
        prior_context_type,
        conversation_type,
        conversation_state
      ) |>
      summarise(
        n_selected_anchor_rows = n(),
        n_outcome_available = sum(outcome_available, na.rm = TRUE),
        n_outcome_missing = sum(!outcome_available | is.na(outcome_available)),
        n_outcome_positive = sum(
          .data[[outcome_var]] == 1 & outcome_available,
          na.rm = TRUE
        ),
        n_outcome_negative = sum(
          .data[[outcome_var]] == 0 & outcome_available,
          na.rm = TRUE
        ),
        share_positive_among_available = mean(
          if_else(outcome_available, .data[[outcome_var]], NA_real_),
          na.rm = TRUE
        ),
        n_distinct_pairs = n_distinct(sampled_pair_id_global),
        n_distinct_authors = n_distinct(author),
        .groups = "drop"
      )
  }
)

write_csv_safe(
  readiness_audit,
  "cumulative_def1_auxiliary_dv_state_only_readiness_audit.csv",
  AUDIT_DIR
)

make_auxiliary_state_only_formula <- function(outcome_var) {
  as.formula(
    paste(
      outcome_var,
      "~ conversation_state + comment_level + comment_length_log_z +",
      "post_score_log_z + post_num_comments_log_z +",
      "(1 | author) + (1 | sampled_pair_id_global)"
    )
  )
}

prepare_auxiliary_state_only_data <- function(data, outcome_spec) {
  outcome_var <- outcome_spec$outcome_var[[1]]
  status_column <- outcome_spec$status_column[[1]]
  required_status <- outcome_spec$required_status[[1]]

  required_cols <- c(
    outcome_var,
    status_column,
    "conversation_state",
    "comment_level",
    "comment_length_log_z",
    "post_score_log_z",
    "post_num_comments_log_z",
    "author",
    "sampled_pair_id_global"
  )

  data |>
    filter(
      .data[[status_column]] == required_status,
      .data[[outcome_var]] %in% c(0, 1)
    ) |>
    filter_nonmissing(required_cols) |>
    droplevels()
}

# ============================================================
# 7. Fit narrow state-only models
# ============================================================

auxiliary_tidy <- list()
auxiliary_glance <- list()
auxiliary_contrasts <- list()
auxiliary_emmeans <- list()
auxiliary_formula_audit <- list()

for (window_value in WINDOW_LABEL_LEVELS) {
  d_window <- model_df |>
    filter(window_label == window_value) |>
    droplevels()

  if (nrow(d_window) == 0) {
    message_ts("No cumulative Def. 1 rows for ", window_value)
    next
  }

  for (i in seq_len(nrow(AUXILIARY_OUTCOME_SPECS))) {
    spec <- AUXILIARY_OUTCOME_SPECS[i, ]
    outcome_id <- spec$outcome_id[[1]]
    outcome_var <- spec$outcome_var[[1]]

    model_id <- make_safe_model_id(
      "cumulative_def1_auxiliary_dv_state_only",
      window_value,
      outcome_id
    )

    d_model <- prepare_auxiliary_state_only_data(d_window, spec)
    present_states <- unique(as.character(d_model$conversation_state))
    missing_states <- setdiff(CONVERSATION_STATE_LEVELS, present_states)

    if (nrow(d_model) < MIN_MIXED_MODEL_ROWS || length(missing_states) > 0) {
      message_ts(
        "Skipping auxiliary-DV model: ", model_id,
        " | rows=", scales::comma(nrow(d_model)),
        " | missing states=", paste(missing_states, collapse = ", ")
      )
      next
    }

    f <- make_auxiliary_state_only_formula(outcome_var)
    n_complete_pairs <- count_complete_outcome_pairs(d_model)

    auxiliary_formula_audit[[model_id]] <- tibble(
      model_id = model_id,
      model_family = "cumulative_def1_auxiliary_dv_state_only",
      analysis_definition = ANALYSIS_DEFINITION,
      comparison_implementation = COMPARISON_IMPLEMENTATION,
      multi_definition = MULTI_DEFINITION,
      window_label = window_value,
      window_minutes = as.integer(unique(d_model$window_minutes)[1]),
      parameterization_id = "conversation_state_only",
      outcome_id = outcome_id,
      outcome_var = outcome_var,
      outcome_label = spec$outcome_label[[1]],
      family = "binomial",
      status_column = spec$status_column[[1]],
      required_status = spec$required_status[[1]],
      include_comment_level = TRUE,
      include_focal_comment_length_control = TRUE,
      include_post_controls = TRUE,
      random_effects = "(1 | author) + (1 | sampled_pair_id_global)",
      estimator = "mixed_random_intercept",
      connective_threshold_rule = if_else(
        stringr::str_detect(outcome_id, "^connective"),
        unique(na.omit(d_model$connective_threshold_rule))[1],
        NA_character_
      ),
      url_regex_version = if_else(
        outcome_id == "url_presence",
        unique(na.omit(d_model$url_regex_version))[1],
        NA_character_
      ),
      formula = paste(deparse(f), collapse = " ")
    )

    model <- load_or_fit_model(
      model_id,
      function() fit_binomial_mixed_safe(f, d_model, model_id)
    )

    common_metadata <- list(
      model_family = "cumulative_def1_auxiliary_dv_state_only",
      analysis_definition = ANALYSIS_DEFINITION,
      comparison_implementation = COMPARISON_IMPLEMENTATION,
      multi_definition = MULTI_DEFINITION,
      window_label = window_value,
      window_minutes = as.integer(unique(d_model$window_minutes)[1]),
      parameterization_id = "conversation_state_only",
      outcome_id = outcome_id,
      outcome_var = outcome_var,
      outcome_label = spec$outcome_label[[1]],
      n_model_rows = nrow(d_model),
      n_model_pairs = n_distinct(d_model$sampled_pair_id_global),
      n_complete_outcome_pairs = n_complete_pairs,
      n_model_authors = n_distinct(d_model$author),
      n_model_targets = n_distinct(d_model$target_subreddit)
    )

    auxiliary_tidy[[model_id]] <- format_mixed_tidy(model, model_id) |>
      mutate(!!!common_metadata, .after = "model_id")

    auxiliary_glance[[model_id]] <- glance_model(model, model_id) |>
      mutate(!!!common_metadata, .after = "model_id")

    auxiliary_contrasts[[model_id]] <- extract_state_effects(
      model, model_id, outcome_id
    ) |>
      mutate(!!!common_metadata, .after = "model_id")

    auxiliary_emmeans[[model_id]] <- extract_state_emmeans(
      model, model_id, outcome_id
    ) |>
      mutate(!!!common_metadata, .after = "model_id")

    rm(model, d_model)
    gc()
  }
}

auxiliary_tidy_df <- bind_rows(auxiliary_tidy)
auxiliary_glance_df <- bind_rows(auxiliary_glance)
auxiliary_contrasts_df <- bind_rows(auxiliary_contrasts)
auxiliary_emmeans_df <- bind_rows(auxiliary_emmeans)
auxiliary_formula_audit_df <- bind_rows(auxiliary_formula_audit)

write_csv_safe(
  auxiliary_tidy_df,
  "cumulative_def1_auxiliary_dv_state_only_models_tidy.csv"
)
write_csv_safe(
  auxiliary_glance_df,
  "cumulative_def1_auxiliary_dv_state_only_models_glance.csv"
)
write_csv_safe(
  auxiliary_contrasts_df,
  "cumulative_def1_auxiliary_dv_state_only_contrasts.csv"
)
write_csv_safe(
  auxiliary_emmeans_df,
  "cumulative_def1_auxiliary_dv_state_only_emmeans.csv"
)
write_csv_safe(
  auxiliary_formula_audit_df,
  "cumulative_def1_auxiliary_dv_state_only_formula_audit.csv",
  AUDIT_DIR
)
write_csv_safe(
  auxiliary_contrasts_df |>
    filter(contrast_type == "state_multi_minus_single") |>
    arrange(outcome_id, window_minutes, contrast),
  "cumulative_def1_auxiliary_dv_state_only_multi_minus_single_contrasts.csv"
)

# ============================================================
# 8. Threshold-0.50 versus threshold-0.70 comparison table
# ============================================================
#
# This is a side-by-side sensitivity table. It deliberately does not treat the
# difference between separate correlated logit coefficients as an independently
# tested effect. A formal threshold-interaction model would be a separate
# analysis.

threshold_comparison <- auxiliary_contrasts_df |>
  filter(
    contrast_type == "state_multi_minus_single",
    outcome_id %in% c(
      "connective_language_threshold_050",
      "connective_language_threshold_070"
    )
  ) |>
  select(
    outcome_id,
    window_label,
    window_minutes,
    contrast,
    estimate,
    std.error,
    p.value,
    conf.low,
    conf.high,
    estimate_odds_ratio,
    conf.low_odds_ratio,
    conf.high_odds_ratio,
    n_model_rows,
    n_model_pairs,
    n_complete_outcome_pairs
  ) |>
  mutate(
    threshold = recode(
      outcome_id,
      connective_language_threshold_050 = "0.50",
      connective_language_threshold_070 = "0.70"
    )
  ) |>
  select(-outcome_id) |>
  pivot_wider(
    names_from = threshold,
    values_from = c(
      estimate,
      std.error,
      p.value,
      conf.low,
      conf.high,
      estimate_odds_ratio,
      conf.low_odds_ratio,
      conf.high_odds_ratio,
      n_model_rows,
      n_model_pairs,
      n_complete_outcome_pairs
    ),
    names_glue = "{.value}_threshold_{threshold}"
  ) |>
  arrange(window_minutes, contrast)

write_csv_safe(
  threshold_comparison,
  "cumulative_def1_connective_threshold_050_vs_070_state_only_comparison.csv"
)

output_index <- tibble(
  file = c(
    "cumulative_def1_auxiliary_dv_state_only_models_tidy.csv",
    "cumulative_def1_auxiliary_dv_state_only_models_glance.csv",
    "cumulative_def1_auxiliary_dv_state_only_contrasts.csv",
    "cumulative_def1_auxiliary_dv_state_only_emmeans.csv",
    "cumulative_def1_auxiliary_dv_state_only_multi_minus_single_contrasts.csv",
    "cumulative_def1_connective_threshold_050_vs_070_state_only_comparison.csv",
    "design_audit/cumulative_def1_auxiliary_dv_state_only_readiness_audit.csv",
    "design_audit/cumulative_def1_auxiliary_dv_state_only_formula_audit.csv"
  ),
  path = file.path(OUT_DIR, file)
)
write_csv_safe(
  output_index,
  "cumulative_def1_auxiliary_dv_state_only_output_index.csv"
)

message_ts("Done. Outputs written to: ", OUT_DIR)
message_ts("Threshold sensitivity comparison: ", file.path(
  OUT_DIR,
  "cumulative_def1_connective_threshold_050_vs_070_state_only_comparison.csv"
))
