# ============================================================
# 007b_expanded_switching_models_legacy_def1_vs_cumulative_def1.R
#
# Purpose:
#   Apply the established expanded conversation-switching model suite to two
#   explicitly separate Def 1 implementations:
#
#   1. legacy_def1_bin_local
#      - exactly one analytic prior in the declared disjoint bin.
#   2. cumulative_def1_lookback
#      - exactly one analytic prior in the full cumulative lookback, located
#        in the declared bin, with no more-recent prior activity.
#
# Input:
#   expanded_switching_model_features_v2_legacy_def1_vs_cumulative_<RUN_ID>
#
# Models:
#   A. Mixed-model replication of the legacy state-formula architecture.
#   B. Mixed-model extension with a target-subreddit random intercept.
#   C. Matched-pair fixed-effect / conditional-logit models by bin and context.
#   D. Pooled matched-pair models within each Def 1 implementation.
#   E. Optional formal matched-pair comparison of implementation effects within
#      each bin × prior-context cell.
#   F. Categorical prior-feedback models among multi-conversation anchors.
#   G. Cumulative Def 1 state-only SentenceBERT relevance models:
#      post-topic relevance and direct-parent responsiveness.
#   H. Cumulative Def 1 state-only OpenAI toxicity models.
#
# The two design streams are never combined into a matched pair. Each pair ID
# is namespaced by comparison implementation and definition before modeling.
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
  "emmeans",
  "survival",
  "fixest"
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

FEATURE_TABLE <- glue::glue(
  "{PROJECT_ID}.{DATASET_ID}.expanded_switching_model_features_v2_legacy_def1_vs_cumulative_{RUN_ID}"
)

MODEL_STREAMS <- tribble(
  ~analysis_definition, ~comparison_implementation, ~multi_definition,
  "legacy_def1_bin_local", "legacy_bin_local", "def1_exclusive_singleton",
  "cumulative_def1_lookback", "cumulative_lookback", "def1_cumulative_exclusive_singleton"
)

ANALYSIS_DEFINITION_LEVELS <- MODEL_STREAMS$analysis_definition
WINDOW_LABEL_LEVELS <- c("0-5m", "5-10m", "10-15m")
WINDOW_FACTOR_LEVELS <- c("bin_0_5m", "bin_5_10m", "bin_10_15m")
PRIOR_CONTEXT_TYPE_LEVELS <- c(
  "same_target_subreddit_different_thread",
  "different_political_subreddit",
  "nonpolitical_subreddit"
)
CONVERSATION_TYPE_LEVELS <- c("single_conversation", "multi_conversation")
CONVERSATION_STATE_LEVELS <- c(
  "single_conversation",
  "multi_after_same_target_thread",
  "multi_after_different_political",
  "multi_after_nonpolitical"
)
COMMENT_LEVEL_LEVELS <- c("child_comment", "top_level_comment")
PRIOR_SCORE_BIN_LEVELS <- c("default_1", "below_default", "above_default")

ANALYSIS_SAMPLE_TYPE <- "target_balanced_v2_cumulative_def1"
MIN_MIXED_MODEL_ROWS <- 500L
MIN_PAIR_FE_MODEL_ROWS <- 500L
MIN_PAIR_FE_PAIRS <- 200L
MIN_PRIOR_FEEDBACK_ROWS <- 1000L

# Set FALSE after a successful parquet download has been saved locally.
DOWNLOAD_FEATURES <- FALSE
# Reuse saved RDS fits when restarting an interrupted run.
RESUME_FROM_SAVED_MODELS <- TRUE

RUN_MIXED_REPLICATION_MODELS <- TRUE
RUN_MIXED_TARGET_ADJUSTED_MODELS <- TRUE
RUN_MATCHED_PAIR_FE_MODELS <- TRUE
RUN_POOLED_MATCHED_PAIR_FE_MODELS <- TRUE
RUN_IMPLEMENTATION_DIFFERENCE_MODELS <- TRUE
RUN_PRIOR_FEEDBACK_BIN_MODELS <- TRUE

# Optional enriched-outcome modules. Both are intentionally restricted to
# cumulative-lookback Definition 1 and the state-only mixed-model family.
# If a local cache is absent, the script downloads the score table from BigQuery.
RUN_CUMULATIVE_DEF1_SBERT_STATE_MODELS <- TRUE
DOWNLOAD_SBERT_SCORES <- FALSE

SBERT_SCORE_TABLE <- glue::glue(
  "{PROJECT_ID}.{DATASET_ID}.expanded_sentencebert_relevance_two_dv_scores_cumulative_def1_{RUN_ID}"
)
SBERT_ANALYSIS_DEFINITION <- "cumulative_def1_lookback"
SBERT_COMPARISON_IMPLEMENTATION <- "cumulative_lookback"
SBERT_MULTI_DEFINITION <- "def1_cumulative_exclusive_singleton"

RUN_CUMULATIVE_DEF1_TOXICITY_STATE_MODELS <- TRUE
DOWNLOAD_TOXICITY_SCORES <- FALSE

TOXICITY_SCORE_TABLE <- glue::glue(
  "{PROJECT_ID}.{DATASET_ID}.expanded_openai_toxicity_scored_anchor_roles_cumulative_def1_{RUN_ID}"
)
TOXICITY_ANALYSIS_DEFINITION <- "cumulative_def1_lookback"
TOXICITY_COMPARISON_IMPLEMENTATION <- "cumulative_lookback"
TOXICITY_MULTI_DEFINITION <- "def1_cumulative_exclusive_singleton"

USE_GLMMTMB_FOR_BINOMIAL <- HAS_GLMMTMB
INCLUDE_POST_CONTROLS_DEFAULT <- TRUE
REQUIRE_POST_CONTROLS_WHEN_INCLUDED <- TRUE

# Persist local artifacts under the repository's ignored output root.
OUT_DIR <- file.path(
  PATHS$run_root,
  "switching_models_legacy_def1_vs_cumulative_def1"
)
MODEL_DIR <- file.path(OUT_DIR, "models")
AUDIT_DIR <- file.path(OUT_DIR, "design_audit")
dir.create(OUT_DIR, recursive = TRUE, showWarnings = FALSE)
dir.create(MODEL_DIR, recursive = TRUE, showWarnings = FALSE)
dir.create(AUDIT_DIR, recursive = TRUE, showWarnings = FALSE)

LOCAL_FEATURE_PATH <- file.path(
  OUT_DIR,
  "expanded_switching_model_features_v2_legacy_def1_vs_cumulative.parquet"
)


LOCAL_SBERT_SCORE_PATH <- file.path(
  OUT_DIR,
  "sentencebert_relevance_two_dv_scores_cumulative_def1.parquet"
)
LOCAL_TOXICITY_SCORE_PATH <- file.path(
  OUT_DIR,
  "openai_toxicity_scored_anchor_roles_cumulative_def1.parquet"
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

stream_info <- function(stream_name) {
  out <- MODEL_STREAMS |>
    filter(.data$analysis_definition == .env$stream_name)
  
  if (nrow(out) != 1) {
    stop("Unknown analysis_definition: ", stream_name)
  }
  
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

filter_nonmissing <- function(data, columns) {
  out <- data
  for (column in columns) out <- out |> filter(!is.na(.data[[column]]))
  out
}

keep_complete_pairs <- function(data) {
  data |>
    group_by(sampled_pair_id_global) |>
    filter(
      n() == 2,
      n_distinct(multi_indicator) == 2,
      sum(multi_indicator == 0L) == 1,
      sum(multi_indicator == 1L) == 1
    ) |>
    ungroup()
}

fit_mixed_safe <- function(formula, data, family, model_id) {
  message_ts(
    "Fitting mixed ", family, " model: ", model_id,
    " | rows=", scales::comma(nrow(data)),
    " | authors=", scales::comma(n_distinct(data$author)),
    " | pairs=", scales::comma(n_distinct(data$sampled_pair_id_global))
  )
  tryCatch(
    {
      if (family == "gaussian") {
        lme4::lmer(
          formula = formula,
          data = data,
          REML = FALSE,
          control = lme4::lmerControl(
            optimizer = "bobyqa",
            optCtrl = list(maxfun = 200000),
            check.rankX = "message+drop.cols"
          )
        )
      } else if (family == "binomial" && USE_GLMMTMB_FOR_BINOMIAL) {
        glmmTMB::glmmTMB(formula = formula, data = data, family = binomial())
      } else if (family == "binomial") {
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
      } else {
        stop("Unknown family: ", family)
      }
    },
    error = function(e) {
      message_ts("FAILED mixed model: ", model_id, " | ", conditionMessage(e))
      NULL
    }
  )
}

fit_pair_gaussian_safe <- function(formula, data, model_id) {
  message_ts(
    "Fitting matched-pair Gaussian FE model: ", model_id,
    " | rows=", scales::comma(nrow(data)),
    " | pairs=", scales::comma(n_distinct(data$sampled_pair_id_global))
  )
  tryCatch(
    fixest::feols(
      fml = formula,
      data = data,
      cluster = ~author,
      notes = FALSE,
      warn = FALSE
    ),
    error = function(e) {
      message_ts("FAILED matched-pair Gaussian model: ", model_id, " | ", conditionMessage(e))
      NULL
    }
  )
}

fit_pair_binomial_safe <- function(formula, data, model_id) {
  message_ts(
    "Fitting matched-pair conditional-logit model: ", model_id,
    " | rows=", scales::comma(nrow(data)),
    " | pairs=", scales::comma(n_distinct(data$sampled_pair_id_global))
  )
  tryCatch(
    survival::clogit(
      formula = formula,
      data = data,
      method = "efron"
    ),
    error = function(e) {
      message_ts("FAILED matched-pair conditional-logit model: ", model_id, " | ", conditionMessage(e))
      NULL
    }
  )
}

format_mixed_tidy <- function(model, model_id, family) {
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
      family = family,
      term = term,
      estimate = safe_num(col_or_na(out, "estimate")),
      std.error = safe_num(col_or_na(out, "std.error")),
      statistic = safe_num(col_or_na(out, "statistic")),
      p.value = safe_num(col_or_na(out, "p.value"))
    ) |>
    mutate(
      conf.low = estimate - stats::qnorm(0.975) * std.error,
      conf.high = estimate + stats::qnorm(0.975) * std.error,
      estimate_odds_ratio = if_else(family == "binomial", exp(estimate), NA_real_),
      conf.low_odds_ratio = if_else(family == "binomial", exp(conf.low), NA_real_),
      conf.high_odds_ratio = if_else(family == "binomial", exp(conf.high), NA_real_)
    )
}

format_fixest_tidy <- function(model, model_id, family) {
  if (is.null(model)) return(tibble())
  ct <- tryCatch(fixest::coeftable(model), error = function(e) NULL)
  if (is.null(ct) || nrow(ct) == 0) return(tibble())
  out <- as.data.frame(ct) |>
    tibble::rownames_to_column("term") |>
    as_tibble()
  stat_cols <- setdiff(names(out), "term")
  if (length(stat_cols) < 4) return(tibble())
  out |>
    transmute(
      model_id = model_id,
      estimator = "matched_pair_fixed_effect",
      family = family,
      term = term,
      estimate = safe_num(.data[[stat_cols[1]]]),
      std.error = safe_num(.data[[stat_cols[2]]]),
      statistic = safe_num(.data[[stat_cols[3]]]),
      p.value = safe_num(.data[[stat_cols[4]]])
    ) |>
    mutate(
      conf.low = estimate - stats::qnorm(0.975) * std.error,
      conf.high = estimate + stats::qnorm(0.975) * std.error,
      estimate_odds_ratio = if_else(family == "binomial", exp(estimate), NA_real_),
      conf.low_odds_ratio = if_else(family == "binomial", exp(conf.low), NA_real_),
      conf.high_odds_ratio = if_else(family == "binomial", exp(conf.high), NA_real_)
    )
}

format_clogit_tidy <- function(model, model_id) {
  if (is.null(model)) return(tibble())
  out <- tryCatch(broom::tidy(model, conf.int = FALSE), error = function(e) tibble())
  if (nrow(out) == 0) return(tibble())
  out |>
    transmute(
      model_id = model_id,
      estimator = "matched_pair_conditional_logit",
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

glance_model <- function(model, model_id, family, estimator) {
  if (is.null(model)) return(tibble())
  singular <- tryCatch(
    if (inherits(model, "merMod")) lme4::isSingular(model) else NA,
    error = function(e) NA
  )
  tibble(
    model_id = model_id,
    estimator = estimator,
    family = family,
    nobs = tryCatch(stats::nobs(model), error = function(e) NA_integer_),
    AIC = tryCatch(stats::AIC(model), error = function(e) NA_real_),
    BIC = tryCatch(stats::BIC(model), error = function(e) NA_real_),
    logLik = tryCatch(as.numeric(stats::logLik(model)), error = function(e) NA_real_),
    singular = singular
  )
}


# ============================================================
# 3. Download/read the feature table
# ============================================================

download_features_safely <- function() {
  pieces <- list()
  for (i in seq_len(nrow(MODEL_STREAMS))) {
    stream <- MODEL_STREAMS[i, ]
    for (window_value in WINDOW_LABEL_LEVELS) {
      query <- glue::glue(
        "SELECT *\n",
        "FROM `{FEATURE_TABLE}`\n",
        "WHERE comparison_implementation = '{stream$comparison_implementation}'\n",
        "  AND multi_definition = '{stream$multi_definition}'\n",
        "  AND window_label = '{window_value}'"
      )
      message_ts(
        "Downloading feature chunk: design=", stream$analysis_definition,
        ", window=", window_value
      )
      chunk <- bigrquery::bq_project_query(PROJECT_ID, query) |>
        bigrquery::bq_table_download(
          bigint = "integer64",
          page_size = 3000,
          api = "json"
        ) |>
        as_tibble()
      pieces[[paste(stream$analysis_definition, window_value, sep = "__")]] <- chunk
    }
  }
  bind_rows(pieces)
}

if (DOWNLOAD_FEATURES || !file.exists(LOCAL_FEATURE_PATH)) {
  message_ts("Downloading feature table: ", FEATURE_TABLE)
  feature_df <- download_features_safely()
  arrow::write_parquet(feature_df, LOCAL_FEATURE_PATH)
} else {
  message_ts("Reading local parquet: ", LOCAL_FEATURE_PATH)
  feature_df <- arrow::read_parquet(LOCAL_FEATURE_PATH) |> as_tibble()
}

if (nrow(feature_df) == 0) stop("Feature table download returned zero rows.")

message_ts("Feature rows: ", scales::comma(nrow(feature_df)))
message_ts("Authors: ", scales::comma(n_distinct(feature_df$author)))
message_ts("Raw pair identifiers: ", scales::comma(n_distinct(feature_df$sampled_pair_id)))

# ============================================================
# 3b. Read SentenceBERT two-DV scores for cumulative Def 1
# ============================================================
#
# This is intentionally a separate table from the 007a feature table. It was
# built after sampling because post title/selftext and direct-parent text are
# outcome-specific context fields. Scores are joined only to the designated
# cumulative-lookback Def 1 stream.
sbert_scores_df <- tibble()

download_sbert_scores_safely <- function() {
  query <- glue::glue(
    "SELECT\n",
    "  sampled_pair_id,\n",
    "  comparison_implementation,\n",
    "  multi_definition,\n",
    "  anchor_comment_fullname,\n",
    "  post_relevance_score_status,\n",
    "  direct_parent_responsiveness_score_status,\n",
    "  relevance_to_post_cosine_similarity,\n",
    "  responsiveness_to_direct_parent_cosine_similarity,\n",
    "  post_clean_word_len,\n",
    "  direct_parent_clean_word_len\n",
    "FROM `{SBERT_SCORE_TABLE}`\n",
    "WHERE comparison_implementation = '{SBERT_COMPARISON_IMPLEMENTATION}'\n",
    "  AND multi_definition = '{SBERT_MULTI_DEFINITION}'"
  )

  message_ts("Downloading SentenceBERT score table: ", SBERT_SCORE_TABLE)
  bigrquery::bq_project_query(PROJECT_ID, query) |>
    bigrquery::bq_table_download(
      bigint = "integer64",
      page_size = 3000,
      api = "json"
    ) |>
    as_tibble()
}

if (RUN_CUMULATIVE_DEF1_SBERT_STATE_MODELS) {
  if (DOWNLOAD_SBERT_SCORES || !file.exists(LOCAL_SBERT_SCORE_PATH)) {
    sbert_scores_df <- download_sbert_scores_safely()
    arrow::write_parquet(sbert_scores_df, LOCAL_SBERT_SCORE_PATH)
  } else {
    message_ts("Reading local SentenceBERT score parquet: ", LOCAL_SBERT_SCORE_PATH)
    sbert_scores_df <- arrow::read_parquet(LOCAL_SBERT_SCORE_PATH) |>
      as_tibble()
  }

  if (nrow(sbert_scores_df) == 0) {
    stop(
      "SentenceBERT score table is empty. Confirm that the two-DV SentenceBERT ",
      "Colab wrote expanded_sentencebert_relevance_two_dv_scores_cumulative_def1."
    )
  }

  sbert_scores_df <- sbert_scores_df |>
    mutate(
      comparison_implementation = factor(
        as.character(comparison_implementation),
        levels = MODEL_STREAMS$comparison_implementation
      ),
      multi_definition = factor(
        as.character(multi_definition),
        levels = MODEL_STREAMS$multi_definition
      ),
      sampled_pair_id = as.character(sampled_pair_id),
      anchor_comment_fullname = as.character(anchor_comment_fullname),
      post_relevance_score_status = as.character(post_relevance_score_status),
      direct_parent_responsiveness_score_status =
        as.character(direct_parent_responsiveness_score_status),
      relevance_to_post_cosine_similarity =
        suppressWarnings(as.numeric(relevance_to_post_cosine_similarity)),
      responsiveness_to_direct_parent_cosine_similarity =
        suppressWarnings(as.numeric(responsiveness_to_direct_parent_cosine_similarity)),
      post_clean_word_len = suppressWarnings(as.numeric(post_clean_word_len)),
      direct_parent_clean_word_len =
        suppressWarnings(as.numeric(direct_parent_clean_word_len))
    )

  sbert_duplicate_keys <- sbert_scores_df |>
    count(
      comparison_implementation,
      multi_definition,
      sampled_pair_id,
      anchor_comment_fullname,
      name = "n_rows"
    ) |>
    filter(n_rows > 1)

  if (nrow(sbert_duplicate_keys) > 0) {
    stop(
      "SentenceBERT score table has duplicate cumulative Def 1 anchor keys. ",
      "Expected one score row per implementation × definition × sampled pair × anchor."
    )
  }

  message_ts(
    "SentenceBERT score rows: ", scales::comma(nrow(sbert_scores_df)),
    " | post-topic scores: ",
    scales::comma(sum(!is.na(sbert_scores_df$relevance_to_post_cosine_similarity))),
    " | direct-parent scores: ",
    scales::comma(sum(
      !is.na(sbert_scores_df$responsiveness_to_direct_parent_cosine_similarity)
    ))
  )
}


# ============================================================
# 3c. Read OpenAI toxicity scores for cumulative Def 1 anchors
# ============================================================
#
# The anchor-role score map retains one row per selected anchor role and the
# sampled-pair key needed for the outcome join. Annotation status is retained
# rather than coercing unavailable text to non-toxic.
toxicity_scores_df <- tibble()

download_toxicity_scores_safely <- function() {
  query <- glue::glue(
    "SELECT\n",
    "  sampled_pair_id,\n",
    "  comparison_implementation,\n",
    "  multi_definition,\n",
    "  comment_fullname AS anchor_comment_fullname,\n",
    "  toxicity_label,\n",
    "  toxicity_binary,\n",
    "  toxicity_annotation_status,\n",
    "  has_usable_toxicity_text,\n",
    "  toxicity_model_label,\n",
    "  toxicity_prompt_version,\n",
    "  toxicity_response_schema_version\n",
    "FROM `{TOXICITY_SCORE_TABLE}`\n",
    "WHERE comparison_implementation = '{TOXICITY_COMPARISON_IMPLEMENTATION}'\n",
    "  AND multi_definition = '{TOXICITY_MULTI_DEFINITION}'\n",
    "  AND comment_role = 'anchor'"
  )

  message_ts("Downloading OpenAI toxicity score table: ", TOXICITY_SCORE_TABLE)
  bigrquery::bq_project_query(PROJECT_ID, query) |>
    bigrquery::bq_table_download(
      bigint = "integer64",
      page_size = 3000,
      api = "json"
    ) |>
    as_tibble()
}

if (RUN_CUMULATIVE_DEF1_TOXICITY_STATE_MODELS) {
  if (DOWNLOAD_TOXICITY_SCORES || !file.exists(LOCAL_TOXICITY_SCORE_PATH)) {
    toxicity_scores_df <- download_toxicity_scores_safely()
    arrow::write_parquet(toxicity_scores_df, LOCAL_TOXICITY_SCORE_PATH)
  } else {
    message_ts("Reading local OpenAI toxicity score parquet: ", LOCAL_TOXICITY_SCORE_PATH)
    toxicity_scores_df <- arrow::read_parquet(LOCAL_TOXICITY_SCORE_PATH) |>
      as_tibble()
  }

  if (nrow(toxicity_scores_df) == 0) {
    stop(
      "OpenAI toxicity score table is empty. Confirm that the Batch parser and ",
      "upload completed for expanded_openai_toxicity_scored_anchor_roles_cumulative_def1."
    )
  }

  toxicity_scores_df <- toxicity_scores_df |>
    mutate(
      comparison_implementation = factor(
        as.character(comparison_implementation),
        levels = MODEL_STREAMS$comparison_implementation
      ),
      multi_definition = factor(
        as.character(multi_definition),
        levels = MODEL_STREAMS$multi_definition
      ),
      sampled_pair_id = as.character(sampled_pair_id),
      anchor_comment_fullname = as.character(anchor_comment_fullname),
      toxicity_label = as.character(toxicity_label),
      toxicity_binary = suppressWarnings(as.numeric(toxicity_binary)),
      toxicity_annotation_status = as.character(toxicity_annotation_status),
      has_usable_toxicity_text = as.logical(has_usable_toxicity_text),
      toxicity_model_label = as.character(toxicity_model_label),
      toxicity_prompt_version = as.character(toxicity_prompt_version),
      toxicity_response_schema_version =
        as.character(toxicity_response_schema_version)
    )

  toxicity_duplicate_keys <- toxicity_scores_df |>
    count(
      comparison_implementation,
      multi_definition,
      sampled_pair_id,
      anchor_comment_fullname,
      name = "n_rows"
    ) |>
    filter(n_rows > 1)

  if (nrow(toxicity_duplicate_keys) > 0) {
    stop(
      "OpenAI toxicity score table has duplicate cumulative Def 1 anchor keys. ",
      "Expected one score row per implementation × definition × sampled pair × anchor."
    )
  }

  invalid_toxicity_values <- toxicity_scores_df |>
    filter(
      toxicity_annotation_status == "completed",
      !is.na(toxicity_binary),
      !toxicity_binary %in% c(0, 1)
    )
  if (nrow(invalid_toxicity_values) > 0) {
    stop("Completed OpenAI toxicity annotations contain values other than 0 or 1.")
  }

  message_ts(
    "OpenAI toxicity score rows: ", scales::comma(nrow(toxicity_scores_df)),
    " | completed: ",
    scales::comma(sum(toxicity_scores_df$toxicity_annotation_status == "completed", na.rm = TRUE)),
    " | toxic: ",
    scales::comma(sum(toxicity_scores_df$toxicity_binary == 1, na.rm = TRUE))
  )
}




# ============================================================
# 4. Transform variables and audit design structure
# ============================================================

model_df <- feature_df |>
  inner_join(
    MODEL_STREAMS,
    by = c("comparison_implementation", "multi_definition")
  ) |>
  mutate(
    analysis_definition = factor(
      analysis_definition,
      levels = ANALYSIS_DEFINITION_LEVELS
    ),
    comparison_implementation = factor(
      as.character(comparison_implementation),
      levels = MODEL_STREAMS$comparison_implementation
    ),
    multi_definition = factor(
      as.character(multi_definition),
      levels = MODEL_STREAMS$multi_definition
    ),
    window_label = factor(as.character(window_label), levels = WINDOW_LABEL_LEVELS),
    window_minutes = as.integer(window_end_minutes),
    window_factor = factor(
      as.character(window_label),
      levels = WINDOW_LABEL_LEVELS,
      labels = WINDOW_FACTOR_LEVELS
    ),
    prior_context_type = factor(
      as.character(prior_context_type),
      levels = PRIOR_CONTEXT_TYPE_LEVELS
    ),
    matched_prior_context_type = factor(
      as.character(prior_context_type),
      levels = PRIOR_CONTEXT_TYPE_LEVELS
    ),
    conversation_type = factor(
      as.character(conversation_type),
      levels = CONVERSATION_TYPE_LEVELS
    ),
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
      as.character(comparison_implementation),
      as.character(multi_definition),
      as.character(sampled_pair_id),
      sep = "__"
    ),
    author = as.character(author),
    target_subreddit = as.character(target_subreddit),
    prior_subreddit = as.character(prior_subreddit),
    comment_level = factor(
      clean_comment_level(anchor_comment_level),
      levels = COMMENT_LEVEL_LEVELS
    ),
    prior_comment_level = factor(
      clean_comment_level(prior_comment_level),
      levels = COMMENT_LEVEL_LEVELS
    ),
    anchor_score = as.numeric(anchor_score),
    anchor_length = as.numeric(anchor_length),
    post_score = as.numeric(post_score),
    post_num_comments = as.numeric(post_num_comments),
    prior_comment_score = as.numeric(prior_comment_score),
    prior_comment_length = as.numeric(prior_comment_length),
    comment_score_cube_root = signed_cube_root(anchor_score),
    comment_length_log = log1p(pmax(anchor_length, 0)),
    post_score_signed_log = signed_log1p(post_score),
    post_num_comments_log = log1p(pmax(post_num_comments, 0)),
    prior_comment_score_cube_root = signed_cube_root(prior_comment_score),
    prior_comment_length_log = log1p(pmax(prior_comment_length, 0)),
    connective_language = as.integer(anchor_connective_language),
    connective_language_prob = as.numeric(anchor_connective_language_prob),
    commented_again_binary = as.integer(as.logical(commented_again_in_conversation)),
    prior_is_same_level_as_entry = as.logical(prior_is_same_level_as_entry),
    prior_score_bin = case_when(
      is.na(prior_comment_score) ~ NA_character_,
      prior_comment_score < 1 ~ "below_default",
      prior_comment_score == 1 ~ "default_1",
      prior_comment_score > 1 ~ "above_default"
    ),
    prior_score_bin = factor(prior_score_bin, levels = PRIOR_SCORE_BIN_LEVELS)
  ) |>
  group_by(analysis_definition, window_label) |>
  mutate(
    comment_length_log_z = z_score(comment_length_log),
    post_score_log_z = z_score(post_score_signed_log),
    post_num_comments_log_z = z_score(post_num_comments_log),
    prior_comment_length_log_z = z_score(prior_comment_length_log)
  ) |>
  ungroup()

if (RUN_CUMULATIVE_DEF1_SBERT_STATE_MODELS) {
  sbert_join_df <- sbert_scores_df |>
    select(
      comparison_implementation,
      multi_definition,
      sampled_pair_id,
      anchor_comment_fullname,
      post_relevance_score_status,
      direct_parent_responsiveness_score_status,
      relevance_to_post_cosine_similarity,
      responsiveness_to_direct_parent_cosine_similarity,
      post_clean_word_len,
      direct_parent_clean_word_len
    )

  model_df <- model_df |>
    left_join(
      sbert_join_df,
      by = c(
        "comparison_implementation",
        "multi_definition",
        "sampled_pair_id",
        "anchor_comment_fullname"
      )
    ) |>
    mutate(
      post_context_length_log = log1p(pmax(post_clean_word_len, 0)),
      direct_parent_context_length_log =
        log1p(pmax(direct_parent_clean_word_len, 0))
    ) |>
    group_by(analysis_definition, window_label) |>
    mutate(
      post_context_length_log_z = if (all(is.na(post_context_length_log))) {
        NA_real_
      } else {
        z_score(post_context_length_log)
      },
      direct_parent_context_length_log_z =
        if (all(is.na(direct_parent_context_length_log))) {
          NA_real_
        } else {
          z_score(direct_parent_context_length_log)
        }
    ) |>
    ungroup()

  sbert_join_coverage <- model_df |>
    filter(analysis_definition == SBERT_ANALYSIS_DEFINITION) |>
    summarise(
      n_cumulative_anchor_rows = n(),
      n_rows_with_any_sbert_join =
        sum(!is.na(post_relevance_score_status) |
              !is.na(direct_parent_responsiveness_score_status)),
      n_missing_sbert_join =
        sum(is.na(post_relevance_score_status) &
              is.na(direct_parent_responsiveness_score_status)),
      n_post_topic_scored =
        sum(post_relevance_score_status == "scored", na.rm = TRUE),
      n_direct_parent_scored =
        sum(direct_parent_responsiveness_score_status == "scored", na.rm = TRUE)
    )

  if (sbert_join_coverage$n_missing_sbert_join > 0) {
    stop(
      "Some cumulative Def 1 feature rows did not join to SentenceBERT scores. ",
      "Inspect the score table keys before modeling."
    )
  }
}

if (RUN_CUMULATIVE_DEF1_TOXICITY_STATE_MODELS) {
  toxicity_join_df <- toxicity_scores_df |>
    select(
      comparison_implementation,
      multi_definition,
      sampled_pair_id,
      anchor_comment_fullname,
      toxicity_label,
      toxicity_binary,
      toxicity_annotation_status,
      has_usable_toxicity_text,
      toxicity_model_label,
      toxicity_prompt_version,
      toxicity_response_schema_version
    )

  model_df <- model_df |>
    left_join(
      toxicity_join_df,
      by = c(
        "comparison_implementation",
        "multi_definition",
        "sampled_pair_id",
        "anchor_comment_fullname"
      )
    )

  toxicity_join_coverage <- model_df |>
    filter(analysis_definition == TOXICITY_ANALYSIS_DEFINITION) |>
    summarise(
      n_cumulative_anchor_rows = n(),
      n_rows_with_toxicity_join = sum(!is.na(toxicity_annotation_status)),
      n_missing_toxicity_join = sum(is.na(toxicity_annotation_status)),
      n_completed_annotations =
        sum(toxicity_annotation_status == "completed", na.rm = TRUE),
      n_placeholder_or_empty = sum(
        toxicity_annotation_status == "not_scored_placeholder_or_empty",
        na.rm = TRUE
      ),
      n_missing_or_failed =
        sum(toxicity_annotation_status == "missing_or_failed", na.rm = TRUE),
      n_toxic = sum(toxicity_binary == 1, na.rm = TRUE),
      share_toxic_among_completed = mean(
        if_else(toxicity_annotation_status == "completed", toxicity_binary, NA_real_),
        na.rm = TRUE
      )
    )

  # A missing join is a key-integrity problem, unlike an intentionally unscored
  # placeholder or a documented Batch failure. The latter remain missing DVs.
  if (toxicity_join_coverage$n_missing_toxicity_join > 0) {
    stop(
      "Some cumulative Def 1 feature rows did not join to the OpenAI toxicity ",
      "anchor-role table. Inspect sampled_pair_id and anchor_comment_fullname keys."
    )
  }
}

if (n_distinct(model_df$analysis_definition) != 2) {
  stop("Expected exactly two analysis-definition streams in the model table.")
}

model_readiness_audit <- model_df |>
  group_by(
    analysis_definition,
    comparison_implementation,
    multi_definition,
    window_label,
    prior_context_type,
    conversation_type
  ) |>
  summarise(
    n_rows = n(),
    n_pairs = n_distinct(sampled_pair_id_global),
    n_authors = n_distinct(author),
    n_targets = n_distinct(target_subreddit),
    missing_current_karma = sum(is.na(comment_score_cube_root)),
    missing_connective = sum(is.na(connective_language)),
    missing_commented_again = sum(is.na(commented_again_binary)),
    missing_comment_length_z = sum(is.na(comment_length_log_z)),
    missing_comment_level = sum(is.na(comment_level)),
    missing_post_score_z = sum(is.na(post_score_log_z)),
    missing_post_n_z = sum(is.na(post_num_comments_log_z)),
    missing_prior_score_bin = sum(is.na(prior_score_bin)),
    .groups = "drop"
  )
write_csv_safe(model_readiness_audit, "model_readiness_audit.csv", AUDIT_DIR)

# SentenceBERT outcome coverage is reported separately because direct-parent
# responsiveness is structurally undefined for top-level comments.
if (RUN_CUMULATIVE_DEF1_SBERT_STATE_MODELS) {
  sbert_state_only_readiness_audit <- bind_rows(
    model_df |>
      filter(analysis_definition == SBERT_ANALYSIS_DEFINITION) |>
      mutate(
        outcome_id = "post_topic_relevance_cosine_similarity",
        outcome_available = post_relevance_score_status == "scored"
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
        n_distinct_pairs = n_distinct(sampled_pair_id_global),
        n_distinct_authors = n_distinct(author),
        .groups = "drop"
      ),

    model_df |>
      filter(analysis_definition == SBERT_ANALYSIS_DEFINITION) |>
      mutate(
        outcome_id = "direct_parent_responsiveness_cosine_similarity",
        outcome_available =
          comment_level == "child_comment" &
          direct_parent_responsiveness_score_status == "scored"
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
        n_distinct_pairs = n_distinct(sampled_pair_id_global),
        n_distinct_authors = n_distinct(author),
        .groups = "drop"
      )
  )

  write_csv_safe(
    sbert_state_only_readiness_audit,
    "cumulative_def1_sentencebert_state_only_readiness_audit.csv",
    AUDIT_DIR
  )
}


# OpenAI toxicity coverage is audited separately. Unscored placeholders and
# failed Batch requests remain missing outcomes and are never coded as 0.
if (RUN_CUMULATIVE_DEF1_TOXICITY_STATE_MODELS) {
  toxicity_state_only_readiness_audit <- model_df |>
    filter(analysis_definition == TOXICITY_ANALYSIS_DEFINITION) |>
    mutate(
      outcome_id = "openai_toxicity_binary",
      outcome_available = toxicity_annotation_status == "completed" &
        toxicity_binary %in% c(0, 1)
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
      n_toxic = sum(toxicity_binary == 1 & outcome_available, na.rm = TRUE),
      n_not_toxic = sum(toxicity_binary == 0 & outcome_available, na.rm = TRUE),
      share_toxic_among_available = mean(
        if_else(outcome_available, toxicity_binary, NA_real_),
        na.rm = TRUE
      ),
      n_distinct_pairs = n_distinct(sampled_pair_id_global),
      n_distinct_authors = n_distinct(author),
      .groups = "drop"
    )

  write_csv_safe(
    toxicity_state_only_readiness_audit,
    "cumulative_def1_openai_toxicity_state_only_readiness_audit.csv",
    AUDIT_DIR
  )
}

pair_structure_audit <- model_df |>
  group_by(sampled_pair_id_global) |>
  summarise(
    n_rows = n(),
    n_single = sum(conversation_type == "single_conversation"),
    n_multi = sum(conversation_type == "multi_conversation"),
    n_authors = n_distinct(author),
    n_targets = n_distinct(target_subreddit),
    n_contexts = n_distinct(prior_context_type),
    n_windows = n_distinct(window_label),
    n_definitions = n_distinct(analysis_definition),
    .groups = "drop"
  ) |>
  summarise(
    n_pairs = n(),
    n_invalid_pair_structure = sum(n_rows != 2 | n_single != 1 | n_multi != 1),
    n_pairs_with_nonconstant_author = sum(n_authors != 1),
    n_pairs_with_nonconstant_target = sum(n_targets != 1),
    n_pairs_with_nonconstant_context = sum(n_contexts != 1),
    n_pairs_with_nonconstant_window = sum(n_windows != 1),
    n_pairs_with_nonconstant_definition = sum(n_definitions != 1)
  )
write_csv_safe(pair_structure_audit, "pair_structure_audit.csv", AUDIT_DIR)

prior_feedback_readiness_summary <- model_df |>
  filter(conversation_type == "multi_conversation") |>
  group_by(analysis_definition, window_label, prior_context_type, prior_score_bin) |>
  summarise(
    n_multi_rows = n(),
    n_authors = n_distinct(author),
    n_targets = n_distinct(target_subreddit),
    n_same_level_prior = sum(prior_is_same_level_as_entry, na.rm = TRUE),
    share_same_level_prior = mean(prior_is_same_level_as_entry, na.rm = TRUE),
    mean_current_score_cube_root = mean(comment_score_cube_root, na.rm = TRUE),
    mean_current_connective_prob = mean(connective_language_prob, na.rm = TRUE),
    share_current_connective = mean(connective_language, na.rm = TRUE),
    share_current_commented_again = mean(commented_again_binary, na.rm = TRUE),
    mean_current_comment_length_log_z = mean(comment_length_log_z, na.rm = TRUE),
    .groups = "drop"
  )
write_csv_safe(
  prior_feedback_readiness_summary,
  "prior_feedback_model_readiness_summary.csv",
  AUDIT_DIR
)


# ============================================================
# 5. Outcomes, parameterizations, and formulas
# ============================================================

OUTCOME_SPECS <- tribble(
  ~outcome_id, ~outcome_var, ~family, ~include_comment_length_control, ~include_post_controls,
  "comment_karma_cube_root", "comment_score_cube_root", "gaussian", TRUE, INCLUDE_POST_CONTROLS_DEFAULT,
  "connective_language", "connective_language", "binomial", TRUE, INCLUDE_POST_CONTROLS_DEFAULT,
  "commented_again", "commented_again_binary", "binomial", FALSE, INCLUDE_POST_CONTROLS_DEFAULT,
  "comment_length_log_z", "comment_length_log_z", "gaussian", FALSE, INCLUDE_POST_CONTROLS_DEFAULT
)

MODEL_PARAMETERIZATIONS <- tribble(
  ~parameterization_id, ~main_terms, ~contrast_family,
  "conversation_state_only", "conversation_state", "conversation_state",
  "conversation_state_plus_matched_prior_context", "matched_prior_context_type + conversation_state", "conversation_state",
  "interaction_prior_context_x_conversation_type", "prior_context_type * conversation_type", "interaction"
)

PRIOR_FEEDBACK_PARAMETERIZATIONS <- tribble(
  ~parameterization_id, ~main_terms,
  "feedback_bin_only", "prior_score_bin",
  "feedback_bin_x_time_bin", "prior_score_bin * window_factor",
  "feedback_bin_x_time_bin_plus_context", "prior_score_bin * window_factor + prior_context_type",
  "feedback_bin_x_time_bin_x_context", "prior_score_bin * window_factor * prior_context_type"
)

write_csv_safe(OUTCOME_SPECS, "outcome_specs.csv", AUDIT_DIR)
write_csv_safe(MODEL_PARAMETERIZATIONS, "switching_model_parameterizations.csv", AUDIT_DIR)
write_csv_safe(PRIOR_FEEDBACK_PARAMETERIZATIONS, "prior_feedback_parameterizations.csv", AUDIT_DIR)

make_mixed_switching_formula <- function(outcome_var, main_terms,
                                         include_comment_length_control = TRUE,
                                         include_post_controls = TRUE,
                                         target_adjusted = FALSE) {
  controls <- c(main_terms, "comment_level")
  if (include_comment_length_control) controls <- c(controls, "comment_length_log_z")
  if (include_post_controls) controls <- c(controls, "post_score_log_z", "post_num_comments_log_z")
  random_terms <- c("(1 | author)", "(1 | sampled_pair_id_global)")
  if (target_adjusted) random_terms <- c(random_terms, "(1 | target_subreddit)")
  as.formula(paste(outcome_var, "~", paste(c(controls, random_terms), collapse = " + ")))
}

make_pair_fe_formula <- function(outcome_var,
                                 include_comment_length_control = TRUE,
                                 include_post_controls = TRUE,
                                 pooled = FALSE) {
  controls <- c("comment_level")
  if (include_comment_length_control) controls <- c(controls, "comment_length_log_z")
  if (include_post_controls) controls <- c(controls, "post_score_log_z", "post_num_comments_log_z")
  treatment_term <- if (pooled) {
    "multi_indicator * window_factor * prior_context_type"
  } else {
    "multi_indicator"
  }
  as.formula(paste(
    outcome_var,
    "~",
    paste(c(treatment_term, controls), collapse = " + "),
    "| sampled_pair_id_global"
  ))
}

make_clogit_formula <- function(outcome_var,
                                include_comment_length_control = TRUE,
                                include_post_controls = TRUE,
                                pooled = FALSE) {
  controls <- c("comment_level")
  if (include_comment_length_control) controls <- c(controls, "comment_length_log_z")
  if (include_post_controls) controls <- c(controls, "post_score_log_z", "post_num_comments_log_z")
  treatment_term <- if (pooled) {
    "multi_indicator * window_factor * prior_context_type"
  } else {
    "multi_indicator"
  }
  as.formula(paste(
    outcome_var,
    "~",
    paste(c(treatment_term, controls), collapse = " + "),
    "+ strata(sampled_pair_id_global) + cluster(author)"
  ))
}

make_implementation_difference_fe_formula <- function(outcome_var,
                                                       include_comment_length_control = TRUE,
                                                       include_post_controls = TRUE) {
  controls <- c("comment_level")
  if (include_comment_length_control) controls <- c(controls, "comment_length_log_z")
  if (include_post_controls) controls <- c(controls, "post_score_log_z", "post_num_comments_log_z")
  as.formula(paste(
    outcome_var,
    "~",
    paste(c("multi_indicator", "multi_indicator:analysis_definition", controls), collapse = " + "),
    "| sampled_pair_id_global"
  ))
}

make_implementation_difference_clogit_formula <- function(outcome_var,
                                                           include_comment_length_control = TRUE,
                                                           include_post_controls = TRUE) {
  controls <- c("comment_level")
  if (include_comment_length_control) controls <- c(controls, "comment_length_log_z")
  if (include_post_controls) controls <- c(controls, "post_score_log_z", "post_num_comments_log_z")
  as.formula(paste(
    outcome_var,
    "~",
    paste(c("multi_indicator", "multi_indicator:analysis_definition", controls), collapse = " + "),
    "+ strata(sampled_pair_id_global) + cluster(author)"
  ))
}

make_prior_feedback_formula <- function(outcome_var, main_terms,
                                        include_comment_length_control = TRUE,
                                        include_post_controls = TRUE,
                                        target_adjusted = FALSE) {
  controls <- c(main_terms, "comment_level")
  if (include_comment_length_control) controls <- c(controls, "comment_length_log_z")
  if (include_post_controls) controls <- c(controls, "post_score_log_z", "post_num_comments_log_z")
  random_terms <- c("(1 | author)")
  if (target_adjusted) random_terms <- c(random_terms, "(1 | target_subreddit)")
  as.formula(paste(outcome_var, "~", paste(c(controls, random_terms), collapse = " + ")))
}

prepare_mixed_data <- function(data, outcome_var, family,
                               include_comment_length_control,
                               include_post_controls,
                               target_adjusted = FALSE) {
  required_cols <- c(
    outcome_var,
    "conversation_state",
    "matched_prior_context_type",
    "prior_context_type",
    "conversation_type",
    "comment_level",
    "author",
    "sampled_pair_id_global"
  )
  if (target_adjusted) required_cols <- c(required_cols, "target_subreddit")
  if (include_comment_length_control) required_cols <- c(required_cols, "comment_length_log_z")
  if (include_post_controls && REQUIRE_POST_CONTROLS_WHEN_INCLUDED) {
    required_cols <- c(required_cols, "post_score_log_z", "post_num_comments_log_z")
  }
  d <- filter_nonmissing(data, required_cols)
  if (family == "binomial") d <- d |> filter(.data[[outcome_var]] %in% c(0, 1))
  droplevels(d)
}

prepare_pair_data <- function(data, outcome_var, family,
                              include_comment_length_control,
                              include_post_controls,
                              pooled = FALSE) {
  required_cols <- c(
    outcome_var,
    "multi_indicator",
    "sampled_pair_id_global",
    "author",
    "comment_level"
  )
  if (pooled) required_cols <- c(required_cols, "window_factor", "prior_context_type")
  if (include_comment_length_control) required_cols <- c(required_cols, "comment_length_log_z")
  if (include_post_controls && REQUIRE_POST_CONTROLS_WHEN_INCLUDED) {
    required_cols <- c(required_cols, "post_score_log_z", "post_num_comments_log_z")
  }
  d <- filter_nonmissing(data, required_cols) |> keep_complete_pairs()
  if (family == "binomial") {
    d <- d |> filter(.data[[outcome_var]] %in% c(0, 1)) |> keep_complete_pairs()
  }
  droplevels(d)
}

prepare_prior_feedback_data <- function(data, outcome_var, family,
                                        include_comment_length_control,
                                        include_post_controls,
                                        target_adjusted = FALSE,
                                        same_level_only = FALSE) {
  required_cols <- c(
    outcome_var,
    "prior_score_bin",
    "prior_context_type",
    "window_factor",
    "comment_level",
    "author",
    "sampled_pair_id_global"
  )
  if (target_adjusted) required_cols <- c(required_cols, "target_subreddit")
  if (include_comment_length_control) required_cols <- c(required_cols, "comment_length_log_z")
  if (include_post_controls && REQUIRE_POST_CONTROLS_WHEN_INCLUDED) {
    required_cols <- c(required_cols, "post_score_log_z", "post_num_comments_log_z")
  }
  d <- data |>
    filter(conversation_type == "multi_conversation") |>
    filter_nonmissing(required_cols)
  if (same_level_only) d <- d |> filter(prior_is_same_level_as_entry)
  if (family == "binomial") d <- d |> filter(.data[[outcome_var]] %in% c(0, 1))
  droplevels(d)
}


# ============================================================
# 6. Mixed-model state contrasts and emmeans helpers
# ============================================================

extract_conversation_state_contrasts <- function(model, model_id, outcome_id, family) {
  if (is.null(model)) return(tibble())
  emm <- tryCatch(
    emmeans::emmeans(model, ~conversation_state, weights = "proportional"),
    error = function(e) {
      message_ts("FAILED state emmeans: ", model_id, " | ", conditionMessage(e))
      NULL
    }
  )
  if (is.null(emm)) return(tibble())
  within <- tryCatch(
    emmeans::contrast(
      emm,
      method = list(
        same_target_thread_multi_minus_single = c(-1, 1, 0, 0),
        different_political_multi_minus_single = c(-1, 0, 1, 0),
        nonpolitical_multi_minus_single = c(-1, 0, 0, 1)
      )
    ) |>
      summary(infer = c(TRUE, TRUE)) |>
      as_tibble(),
    error = function(e) tibble()
  )
  between <- tryCatch({
    state_contrasts <- emmeans::contrast(
      emm,
      method = list(
        same_target_thread_multi_minus_single = c(-1, 1, 0, 0),
        different_political_multi_minus_single = c(-1, 0, 1, 0),
        nonpolitical_multi_minus_single = c(-1, 0, 0, 1)
      )
    )
    emmeans::pairs(state_contrasts) |>
      summary(infer = c(TRUE, TRUE)) |>
      as_tibble()
  }, error = function(e) tibble())
  out <- bind_rows(
    within |> mutate(contrast_type = "state_multi_minus_single"),
    between |> mutate(contrast_type = "between_state_difference_in_switching_effect")
  )
  if (nrow(out) == 0) return(out)
  out$conf.low <- get_ci_low(out)
  out$conf.high <- get_ci_high(out)
  out |>
    mutate(
      model_id = model_id,
      outcome_id = outcome_id,
      family = family,
      estimate_odds_ratio = if_else(family == "binomial", exp(estimate), NA_real_),
      conf.low_odds_ratio = if_else(family == "binomial", exp(conf.low), NA_real_),
      conf.high_odds_ratio = if_else(family == "binomial", exp(conf.high), NA_real_),
      .before = 1
    )
}

extract_interaction_switching_contrasts <- function(model, model_id, outcome_id, family) {
  if (is.null(model)) return(tibble())
  emm <- tryCatch(
    emmeans::emmeans(
      model,
      ~conversation_type | prior_context_type,
      weights = "proportional"
    ),
    error = function(e) {
      message_ts("FAILED interaction emmeans: ", model_id, " | ", conditionMessage(e))
      NULL
    }
  )
  if (is.null(emm)) return(tibble())
  within <- tryCatch(
    emmeans::contrast(
      emm,
      method = list(multi_minus_single = c(-1, 1)),
      by = "prior_context_type"
    ) |>
      summary(infer = c(TRUE, TRUE)) |>
      as_tibble(),
    error = function(e) tibble()
  )
  between <- tryCatch({
    within_emm <- emmeans::contrast(
      emm,
      method = list(multi_minus_single = c(-1, 1)),
      by = "prior_context_type"
    )
    emmeans::pairs(within_emm, by = "contrast") |>
      summary(infer = c(TRUE, TRUE)) |>
      as_tibble()
  }, error = function(e) tibble())
  out <- bind_rows(
    within |> mutate(contrast_type = "within_context_multi_minus_single"),
    between |> mutate(contrast_type = "between_context_difference_in_switching_effect")
  )
  if (nrow(out) == 0) return(out)
  out$conf.low <- get_ci_low(out)
  out$conf.high <- get_ci_high(out)
  out |>
    mutate(
      model_id = model_id,
      outcome_id = outcome_id,
      family = family,
      estimate_odds_ratio = if_else(family == "binomial", exp(estimate), NA_real_),
      conf.low_odds_ratio = if_else(family == "binomial", exp(conf.low), NA_real_),
      conf.high_odds_ratio = if_else(family == "binomial", exp(conf.high), NA_real_),
      .before = 1
    )
}

extract_switching_emmeans <- function(model, model_id, outcome_id, family, contrast_family) {
  if (is.null(model)) return(tibble())
  emm <- tryCatch(
    if (contrast_family == "conversation_state") {
      emmeans::emmeans(model, ~conversation_state, weights = "proportional")
    } else {
      emmeans::emmeans(
        model,
        ~conversation_type | prior_context_type,
        weights = "proportional"
      )
    },
    error = function(e) NULL
  )
  if (is.null(emm)) return(tibble())
  summary(emm, infer = c(TRUE, TRUE)) |>
    as_tibble() |>
    mutate(model_id = model_id, outcome_id = outcome_id, family = family, .before = 1)
}


# ============================================================
# 7. Mixed-model family: applied independently to each design
# ============================================================

mixed_tidy <- list()
mixed_glance <- list()
mixed_contrasts <- list()
mixed_emmeans <- list()
mixed_formula_audit <- list()

run_mixed_family <- function(model_family, target_adjusted) {
  if (target_adjusted && !RUN_MIXED_TARGET_ADJUSTED_MODELS) return(invisible(NULL))
  if (!target_adjusted && !RUN_MIXED_REPLICATION_MODELS) return(invisible(NULL))

  for (definition_value in ANALYSIS_DEFINITION_LEVELS) {
    metadata <- stream_info(definition_value)
    for (window_value in WINDOW_LABEL_LEVELS) {
      d_cell_base <- model_df |>
        filter(
          analysis_definition == definition_value,
          window_label == window_value
        ) |>
        droplevels()
      if (nrow(d_cell_base) == 0) next

      for (p_i in seq_len(nrow(MODEL_PARAMETERIZATIONS))) {
        parameterization_id <- MODEL_PARAMETERIZATIONS$parameterization_id[p_i]
        main_terms <- MODEL_PARAMETERIZATIONS$main_terms[p_i]
        contrast_family <- MODEL_PARAMETERIZATIONS$contrast_family[p_i]

        for (i in seq_len(nrow(OUTCOME_SPECS))) {
          spec <- OUTCOME_SPECS[i, ]
          outcome_id <- spec$outcome_id
          outcome_var <- spec$outcome_var
          family <- spec$family
          include_length <- spec$include_comment_length_control
          include_post <- spec$include_post_controls
          model_id <- make_safe_model_id(
            "switching", model_family, definition_value, window_value,
            parameterization_id, outcome_id
          )
          f <- make_mixed_switching_formula(
            outcome_var, main_terms, include_length, include_post, target_adjusted
          )
          d_model <- prepare_mixed_data(
            d_cell_base, outcome_var, family, include_length, include_post, target_adjusted
          )
          if (nrow(d_model) < MIN_MIXED_MODEL_ROWS) {
            message_ts("Skipping small mixed model: ", model_id)
            next
          }

          mixed_formula_audit[[model_id]] <<- tibble(
            model_id = model_id,
            model_family = model_family,
            analysis_sample_type = ANALYSIS_SAMPLE_TYPE,
            analysis_definition = definition_value,
            comparison_implementation = metadata$comparison_implementation,
            multi_definition = metadata$multi_definition,
            window_label = window_value,
            window_minutes = as.integer(unique(d_model$window_minutes)[1]),
            parameterization_id = parameterization_id,
            outcome_id = outcome_id,
            outcome_var = outcome_var,
            family = family,
            include_comment_length_control = include_length,
            include_post_controls = include_post,
            target_adjusted = target_adjusted,
            estimator = "mixed_random_intercept",
            formula = paste(deparse(f), collapse = " ")
          )

          model <- load_or_fit_model(
            model_id,
            function() fit_mixed_safe(f, d_model, family, model_id)
          )

          mixed_tidy[[model_id]] <<- format_mixed_tidy(model, model_id, family) |>
            mutate(
              model_family = model_family,
              analysis_sample_type = ANALYSIS_SAMPLE_TYPE,
              analysis_definition = definition_value,
              comparison_implementation = metadata$comparison_implementation,
              multi_definition = metadata$multi_definition,
              window_label = window_value,
              window_minutes = as.integer(unique(d_model$window_minutes)[1]),
              parameterization_id = parameterization_id,
              outcome_id = outcome_id,
              outcome_var = outcome_var,
              n_model_rows = nrow(d_model),
              n_model_pairs = n_distinct(d_model$sampled_pair_id_global),
              n_model_authors = n_distinct(d_model$author),
              n_model_targets = n_distinct(d_model$target_subreddit),
              .after = "model_id"
            )

          mixed_glance[[model_id]] <<- glance_model(
            model, model_id, family, "mixed_random_intercept"
          ) |>
            mutate(
              model_family = model_family,
              analysis_sample_type = ANALYSIS_SAMPLE_TYPE,
              analysis_definition = definition_value,
              comparison_implementation = metadata$comparison_implementation,
              multi_definition = metadata$multi_definition,
              window_label = window_value,
              window_minutes = as.integer(unique(d_model$window_minutes)[1]),
              parameterization_id = parameterization_id,
              outcome_id = outcome_id,
              outcome_var = outcome_var,
              n_model_rows = nrow(d_model),
              n_model_pairs = n_distinct(d_model$sampled_pair_id_global),
              n_model_authors = n_distinct(d_model$author),
              n_model_targets = n_distinct(d_model$target_subreddit),
              .after = "model_id"
            )

          contrast_df <- if (contrast_family == "conversation_state") {
            extract_conversation_state_contrasts(model, model_id, outcome_id, family)
          } else {
            extract_interaction_switching_contrasts(model, model_id, outcome_id, family)
          }
          mixed_contrasts[[model_id]] <<- contrast_df |>
            mutate(
              model_family = model_family,
              analysis_sample_type = ANALYSIS_SAMPLE_TYPE,
              analysis_definition = definition_value,
              comparison_implementation = metadata$comparison_implementation,
              multi_definition = metadata$multi_definition,
              window_label = window_value,
              window_minutes = as.integer(unique(d_model$window_minutes)[1]),
              parameterization_id = parameterization_id,
              n_model_rows = nrow(d_model),
              n_model_pairs = n_distinct(d_model$sampled_pair_id_global),
              .after = "model_id"
            )

          mixed_emmeans[[model_id]] <<- extract_switching_emmeans(
            model, model_id, outcome_id, family, contrast_family
          ) |>
            mutate(
              model_family = model_family,
              analysis_sample_type = ANALYSIS_SAMPLE_TYPE,
              analysis_definition = definition_value,
              comparison_implementation = metadata$comparison_implementation,
              multi_definition = metadata$multi_definition,
              window_label = window_value,
              window_minutes = as.integer(unique(d_model$window_minutes)[1]),
              parameterization_id = parameterization_id,
              n_model_rows = nrow(d_model),
              n_model_pairs = n_distinct(d_model$sampled_pair_id_global),
              .after = "model_id"
            )
          rm(model, d_model)
          gc()
        }
      }
    }
  }
}

run_mixed_family("legacy_formula_replication", target_adjusted = FALSE)
run_mixed_family("legacy_formula_target_adjusted", target_adjusted = TRUE)

mixed_tidy_df <- bind_rows(mixed_tidy)
mixed_glance_df <- bind_rows(mixed_glance)
mixed_contrasts_df <- bind_rows(mixed_contrasts)
mixed_emmeans_df <- bind_rows(mixed_emmeans)
mixed_formula_audit_df <- bind_rows(mixed_formula_audit)

write_csv_safe(mixed_tidy_df, "switching_models_tidy.csv")
write_csv_safe(mixed_glance_df, "switching_models_glance.csv")
write_csv_safe(mixed_contrasts_df, "switching_contrasts.csv")
write_csv_safe(mixed_emmeans_df, "switching_emmeans.csv")
write_csv_safe(mixed_formula_audit_df, "switching_formula_audit.csv", AUDIT_DIR)

write_csv_safe(
  mixed_contrasts_df |>
    filter(
      model_family == "legacy_formula_replication",
      parameterization_id == "conversation_state_plus_matched_prior_context",
      contrast_type == "state_multi_minus_single"
    ) |>
    arrange(outcome_id, analysis_definition, window_minutes, contrast),
  "PRIMARY_mixed_state_plus_matched_context_contrasts_by_design.csv"
)


# ============================================================
# 8. Matched-pair fixed-effect models by design × bin × context
# ============================================================

pair_tidy <- list()
pair_glance <- list()
pair_formula_audit <- list()

if (RUN_MATCHED_PAIR_FE_MODELS) {
  for (definition_value in ANALYSIS_DEFINITION_LEVELS) {
    metadata <- stream_info(definition_value)
    for (window_value in WINDOW_LABEL_LEVELS) {
      for (context_value in PRIOR_CONTEXT_TYPE_LEVELS) {
        d_cell_base <- model_df |>
          filter(
            analysis_definition == definition_value,
            window_label == window_value,
            prior_context_type == context_value
          ) |>
          droplevels()
        if (nrow(d_cell_base) == 0) next

        for (i in seq_len(nrow(OUTCOME_SPECS))) {
          spec <- OUTCOME_SPECS[i, ]
          outcome_id <- spec$outcome_id
          outcome_var <- spec$outcome_var
          family <- spec$family
          include_length <- spec$include_comment_length_control
          include_post <- spec$include_post_controls
          model_id <- make_safe_model_id(
            "matched_pair_switching", definition_value, window_value,
            context_value, outcome_id
          )
          d_model <- prepare_pair_data(
            d_cell_base, outcome_var, family, include_length, include_post, pooled = FALSE
          )
          n_pairs <- n_distinct(d_model$sampled_pair_id_global)
          n_discordant_pairs <- if (family == "binomial") {
            d_model |>
              group_by(sampled_pair_id_global) |>
              summarise(is_discordant = n_distinct(.data[[outcome_var]]) == 2, .groups = "drop") |>
              summarise(n = sum(is_discordant)) |>
              pull(n)
          } else {
            NA_integer_
          }
          if (nrow(d_model) < MIN_PAIR_FE_MODEL_ROWS || n_pairs < MIN_PAIR_FE_PAIRS) {
            message_ts("Skipping small matched-pair model: ", model_id)
            next
          }
          f <- if (family == "gaussian") {
            make_pair_fe_formula(outcome_var, include_length, include_post, pooled = FALSE)
          } else {
            make_clogit_formula(outcome_var, include_length, include_post, pooled = FALSE)
          }
          pair_formula_audit[[model_id]] <- tibble(
            model_id = model_id,
            model_family = "matched_pair_fixed_effect",
            analysis_sample_type = ANALYSIS_SAMPLE_TYPE,
            analysis_definition = definition_value,
            comparison_implementation = metadata$comparison_implementation,
            multi_definition = metadata$multi_definition,
            window_label = window_value,
            window_minutes = as.integer(unique(d_model$window_minutes)[1]),
            prior_context_type = context_value,
            outcome_id = outcome_id,
            outcome_var = outcome_var,
            family = family,
            include_comment_length_control = include_length,
            include_post_controls = include_post,
            fixed_effect_or_stratum = "sampled_pair_id_global",
            se_cluster = "author",
            formula = paste(deparse(f), collapse = " ")
          )
          model <- load_or_fit_model(
            model_id,
            function() if (family == "gaussian") {
              fit_pair_gaussian_safe(f, d_model, model_id)
            } else {
              fit_pair_binomial_safe(f, d_model, model_id)
            }
          )
          tidy_df <- if (family == "gaussian") {
            format_fixest_tidy(model, model_id, family)
          } else {
            format_clogit_tidy(model, model_id)
          }
          pair_tidy[[model_id]] <- tidy_df |>
            mutate(
              model_family = "matched_pair_fixed_effect",
              analysis_sample_type = ANALYSIS_SAMPLE_TYPE,
              analysis_definition = definition_value,
              comparison_implementation = metadata$comparison_implementation,
              multi_definition = metadata$multi_definition,
              window_label = window_value,
              window_minutes = as.integer(unique(d_model$window_minutes)[1]),
              prior_context_type = context_value,
              outcome_id = outcome_id,
              outcome_var = outcome_var,
              n_model_rows = nrow(d_model),
              n_model_pairs = n_pairs,
              n_discordant_pairs = n_discordant_pairs,
              n_model_authors = n_distinct(d_model$author),
              n_model_targets = n_distinct(d_model$target_subreddit),
              .after = "model_id"
            )
          pair_glance[[model_id]] <- glance_model(
            model,
            model_id,
            family,
            ifelse(family == "gaussian", "matched_pair_fixed_effect", "matched_pair_conditional_logit")
          ) |>
            mutate(
              model_family = "matched_pair_fixed_effect",
              analysis_sample_type = ANALYSIS_SAMPLE_TYPE,
              analysis_definition = definition_value,
              comparison_implementation = metadata$comparison_implementation,
              multi_definition = metadata$multi_definition,
              window_label = window_value,
              window_minutes = as.integer(unique(d_model$window_minutes)[1]),
              prior_context_type = context_value,
              outcome_id = outcome_id,
              outcome_var = outcome_var,
              n_model_rows = nrow(d_model),
              n_model_pairs = n_pairs,
              n_discordant_pairs = n_discordant_pairs,
              n_model_authors = n_distinct(d_model$author),
              n_model_targets = n_distinct(d_model$target_subreddit),
              .after = "model_id"
            )
          rm(model, d_model)
          gc()
        }
      }
    }
  }
}

pair_tidy_df <- bind_rows(pair_tidy)
pair_glance_df <- bind_rows(pair_glance)
pair_formula_audit_df <- bind_rows(pair_formula_audit)
write_csv_safe(pair_tidy_df, "matched_pair_switching_models_tidy.csv")
write_csv_safe(pair_glance_df, "matched_pair_switching_models_glance.csv")
write_csv_safe(pair_formula_audit_df, "matched_pair_switching_formula_audit.csv", AUDIT_DIR)

pair_effects_by_design <- pair_tidy_df |>
  filter(term == "multi_indicator") |>
  mutate(
    contrast = "multi_conversation_minus_single_conversation",
    effect_scale = if_else(family == "binomial", "odds_ratio", "model_scale"),
    contrast_estimate = if_else(family == "binomial", estimate_odds_ratio, estimate),
    contrast_conf_low = if_else(family == "binomial", conf.low_odds_ratio, conf.low),
    contrast_conf_high = if_else(family == "binomial", conf.high_odds_ratio, conf.high)
  )
write_csv_safe(
  pair_effects_by_design,
  "matched_pair_switching_multi_minus_single_effects_by_design.csv"
)


# ============================================================
# 9. Pooled matched-pair models within each design
# ============================================================

pooled_pair_tidy <- list()
pooled_pair_glance <- list()
pooled_pair_formula_audit <- list()

if (RUN_POOLED_MATCHED_PAIR_FE_MODELS) {
  for (definition_value in ANALYSIS_DEFINITION_LEVELS) {
    metadata <- stream_info(definition_value)
    d_definition_base <- model_df |>
      filter(analysis_definition == definition_value) |>
      droplevels()
    if (nrow(d_definition_base) == 0) next

    for (i in seq_len(nrow(OUTCOME_SPECS))) {
      spec <- OUTCOME_SPECS[i, ]
      outcome_id <- spec$outcome_id
      outcome_var <- spec$outcome_var
      family <- spec$family
      include_length <- spec$include_comment_length_control
      include_post <- spec$include_post_controls
      model_id <- make_safe_model_id(
        "pooled_matched_pair_switching", definition_value, outcome_id
      )
      d_model <- prepare_pair_data(
        d_definition_base, outcome_var, family, include_length, include_post, pooled = TRUE
      )
      n_pairs <- n_distinct(d_model$sampled_pair_id_global)
      n_discordant_pairs <- if (family == "binomial") {
        d_model |>
          group_by(sampled_pair_id_global) |>
          summarise(is_discordant = n_distinct(.data[[outcome_var]]) == 2, .groups = "drop") |>
          summarise(n = sum(is_discordant)) |>
          pull(n)
      } else NA_integer_
      if (nrow(d_model) < MIN_PAIR_FE_MODEL_ROWS || n_pairs < MIN_PAIR_FE_PAIRS) next
      f <- if (family == "gaussian") {
        make_pair_fe_formula(outcome_var, include_length, include_post, pooled = TRUE)
      } else {
        make_clogit_formula(outcome_var, include_length, include_post, pooled = TRUE)
      }
      pooled_pair_formula_audit[[model_id]] <- tibble(
        model_id = model_id,
        model_family = "pooled_matched_pair_fixed_effect",
        analysis_sample_type = ANALYSIS_SAMPLE_TYPE,
        analysis_definition = definition_value,
        comparison_implementation = metadata$comparison_implementation,
        multi_definition = metadata$multi_definition,
        outcome_id = outcome_id,
        outcome_var = outcome_var,
        family = family,
        include_comment_length_control = include_length,
        include_post_controls = include_post,
        fixed_effect_or_stratum = "sampled_pair_id_global",
        se_cluster = "author",
        formula = paste(deparse(f), collapse = " ")
      )
      model <- load_or_fit_model(
        model_id,
        function() if (family == "gaussian") {
          fit_pair_gaussian_safe(f, d_model, model_id)
        } else {
          fit_pair_binomial_safe(f, d_model, model_id)
        }
      )
      tidy_df <- if (family == "gaussian") {
        format_fixest_tidy(model, model_id, family)
      } else {
        format_clogit_tidy(model, model_id)
      }
      pooled_pair_tidy[[model_id]] <- tidy_df |>
        mutate(
          model_family = "pooled_matched_pair_fixed_effect",
          analysis_sample_type = ANALYSIS_SAMPLE_TYPE,
          analysis_definition = definition_value,
          comparison_implementation = metadata$comparison_implementation,
          multi_definition = metadata$multi_definition,
          outcome_id = outcome_id,
          outcome_var = outcome_var,
          n_model_rows = nrow(d_model),
          n_model_pairs = n_pairs,
          n_discordant_pairs = n_discordant_pairs,
          n_model_authors = n_distinct(d_model$author),
          n_model_targets = n_distinct(d_model$target_subreddit),
          .after = "model_id"
        )
      pooled_pair_glance[[model_id]] <- glance_model(
        model,
        model_id,
        family,
        ifelse(family == "gaussian", "matched_pair_fixed_effect", "matched_pair_conditional_logit")
      ) |>
        mutate(
          model_family = "pooled_matched_pair_fixed_effect",
          analysis_sample_type = ANALYSIS_SAMPLE_TYPE,
          analysis_definition = definition_value,
          comparison_implementation = metadata$comparison_implementation,
          multi_definition = metadata$multi_definition,
          outcome_id = outcome_id,
          outcome_var = outcome_var,
          n_model_rows = nrow(d_model),
          n_model_pairs = n_pairs,
          n_discordant_pairs = n_discordant_pairs,
          n_model_authors = n_distinct(d_model$author),
          n_model_targets = n_distinct(d_model$target_subreddit),
          .after = "model_id"
        )
      rm(model, d_model)
      gc()
    }
  }
}

pooled_pair_tidy_df <- bind_rows(pooled_pair_tidy)
pooled_pair_glance_df <- bind_rows(pooled_pair_glance)
pooled_pair_formula_audit_df <- bind_rows(pooled_pair_formula_audit)
write_csv_safe(pooled_pair_tidy_df, "pooled_matched_pair_switching_models_tidy.csv")
write_csv_safe(pooled_pair_glance_df, "pooled_matched_pair_switching_models_glance.csv")
write_csv_safe(
  pooled_pair_formula_audit_df,
  "pooled_matched_pair_switching_formula_audit.csv",
  AUDIT_DIR
)


# ============================================================
# 10. Formal legacy-vs-cumulative difference in matched switching effects
#
# The coefficient on multi_indicator:analysis_definitioncumulative_def1_lookback
# is the cumulative-minus-legacy difference in the within-pair multi-minus-single
# effect for the exact bin × context cell. This is supplementary; the separate
# design-specific matched-pair estimates remain the primary results.
# ============================================================

implementation_difference_tidy <- list()
implementation_difference_glance <- list()
implementation_difference_formula_audit <- list()

if (RUN_IMPLEMENTATION_DIFFERENCE_MODELS) {
  for (window_value in WINDOW_LABEL_LEVELS) {
    for (context_value in PRIOR_CONTEXT_TYPE_LEVELS) {
      d_cell_base <- model_df |>
        filter(window_label == window_value, prior_context_type == context_value) |>
        droplevels()
      if (n_distinct(d_cell_base$analysis_definition) != 2) next

      for (i in seq_len(nrow(OUTCOME_SPECS))) {
        spec <- OUTCOME_SPECS[i, ]
        outcome_id <- spec$outcome_id
        outcome_var <- spec$outcome_var
        family <- spec$family
        include_length <- spec$include_comment_length_control
        include_post <- spec$include_post_controls
        model_id <- make_safe_model_id(
          "implementation_difference", window_value, context_value, outcome_id
        )
        d_model <- prepare_pair_data(
          d_cell_base, outcome_var, family, include_length, include_post, pooled = FALSE
        )
        n_pairs <- n_distinct(d_model$sampled_pair_id_global)
        if (nrow(d_model) < MIN_PAIR_FE_MODEL_ROWS || n_pairs < MIN_PAIR_FE_PAIRS) next
        f <- if (family == "gaussian") {
          make_implementation_difference_fe_formula(outcome_var, include_length, include_post)
        } else {
          make_implementation_difference_clogit_formula(outcome_var, include_length, include_post)
        }
        implementation_difference_formula_audit[[model_id]] <- tibble(
          model_id = model_id,
          model_family = "implementation_difference_matched_pair_fixed_effect",
          analysis_sample_type = ANALYSIS_SAMPLE_TYPE,
          window_label = window_value,
          window_minutes = as.integer(unique(d_model$window_minutes)[1]),
          prior_context_type = context_value,
          outcome_id = outcome_id,
          outcome_var = outcome_var,
          family = family,
          include_comment_length_control = include_length,
          include_post_controls = include_post,
          treatment_reference = "legacy_def1_bin_local",
          contrast_term = "multi_indicator:analysis_definitioncumulative_def1_lookback",
          fixed_effect_or_stratum = "sampled_pair_id_global",
          se_cluster = "author",
          formula = paste(deparse(f), collapse = " ")
        )
        model <- load_or_fit_model(
          model_id,
          function() if (family == "gaussian") {
            fit_pair_gaussian_safe(f, d_model, model_id)
          } else {
            fit_pair_binomial_safe(f, d_model, model_id)
          }
        )
        tidy_df <- if (family == "gaussian") {
          format_fixest_tidy(model, model_id, family)
        } else {
          format_clogit_tidy(model, model_id)
        }
        implementation_difference_tidy[[model_id]] <- tidy_df |>
          mutate(
            model_family = "implementation_difference_matched_pair_fixed_effect",
            analysis_sample_type = ANALYSIS_SAMPLE_TYPE,
            window_label = window_value,
            window_minutes = as.integer(unique(d_model$window_minutes)[1]),
            prior_context_type = context_value,
            outcome_id = outcome_id,
            outcome_var = outcome_var,
            n_model_rows = nrow(d_model),
            n_model_pairs = n_pairs,
            n_model_authors = n_distinct(d_model$author),
            n_model_targets = n_distinct(d_model$target_subreddit),
            .after = "model_id"
          )
        implementation_difference_glance[[model_id]] <- glance_model(
          model,
          model_id,
          family,
          ifelse(family == "gaussian", "matched_pair_fixed_effect", "matched_pair_conditional_logit")
        ) |>
          mutate(
            model_family = "implementation_difference_matched_pair_fixed_effect",
            analysis_sample_type = ANALYSIS_SAMPLE_TYPE,
            window_label = window_value,
            window_minutes = as.integer(unique(d_model$window_minutes)[1]),
            prior_context_type = context_value,
            outcome_id = outcome_id,
            outcome_var = outcome_var,
            n_model_rows = nrow(d_model),
            n_model_pairs = n_pairs,
            n_model_authors = n_distinct(d_model$author),
            n_model_targets = n_distinct(d_model$target_subreddit),
            .after = "model_id"
          )
        rm(model, d_model)
        gc()
      }
    }
  }
}

implementation_difference_tidy_df <- bind_rows(implementation_difference_tidy)
implementation_difference_glance_df <- bind_rows(implementation_difference_glance)
implementation_difference_formula_audit_df <- bind_rows(implementation_difference_formula_audit)
write_csv_safe(
  implementation_difference_tidy_df,
  "implementation_difference_matched_pair_models_tidy.csv"
)
write_csv_safe(
  implementation_difference_glance_df,
  "implementation_difference_matched_pair_models_glance.csv"
)
write_csv_safe(
  implementation_difference_formula_audit_df,
  "implementation_difference_matched_pair_formula_audit.csv",
  AUDIT_DIR
)

write_csv_safe(
  implementation_difference_tidy_df |>
    filter(
      str_detect(term, "^multi_indicator:analysis_definition"),
      str_detect(term, "cumulative_def1_lookback")
    ) |>
    mutate(
      contrast = "cumulative_multi_minus_single_effect_MINUS_legacy_multi_minus_single_effect",
      effect_scale = if_else(family == "binomial", "odds_ratio_ratio", "model_scale"),
      contrast_estimate = if_else(family == "binomial", estimate_odds_ratio, estimate),
      contrast_conf_low = if_else(family == "binomial", conf.low_odds_ratio, conf.low),
      contrast_conf_high = if_else(family == "binomial", conf.high_odds_ratio, conf.high)
    ),
  "implementation_difference_in_switching_effects.csv"
)


# ============================================================
# 11. Categorical prior-feedback models within each design
# ============================================================

prior_tidy <- list()
prior_glance <- list()
prior_formula_audit <- list()

run_prior_feedback_family <- function(model_family, target_adjusted) {
  for (same_level_only in c(FALSE, TRUE)) {
    prior_feedback_sample <- ifelse(
      same_level_only,
      "same_level_prior_only",
      "all_prior_levels"
    )
    for (definition_value in ANALYSIS_DEFINITION_LEVELS) {
      metadata <- stream_info(definition_value)
      d_definition_base <- model_df |>
        filter(analysis_definition == definition_value) |>
        droplevels()
      if (nrow(d_definition_base) == 0) next

      for (p_i in seq_len(nrow(PRIOR_FEEDBACK_PARAMETERIZATIONS))) {
        parameterization_id <- PRIOR_FEEDBACK_PARAMETERIZATIONS$parameterization_id[p_i]
        main_terms <- PRIOR_FEEDBACK_PARAMETERIZATIONS$main_terms[p_i]
        for (i in seq_len(nrow(OUTCOME_SPECS))) {
          spec <- OUTCOME_SPECS[i, ]
          outcome_id <- recode(
            spec$outcome_id,
            comment_karma_cube_root = "current_comment_karma_cube_root",
            connective_language = "current_connective_language",
            commented_again = "current_commented_again",
            comment_length_log_z = "current_comment_length_log_z"
          )
          outcome_var <- spec$outcome_var
          family <- spec$family
          include_length <- spec$include_comment_length_control
          include_post <- spec$include_post_controls
          model_id <- make_safe_model_id(
            "prior_feedback_predicts_current_quality",
            model_family,
            prior_feedback_sample,
            definition_value,
            parameterization_id,
            outcome_id
          )
          f <- make_prior_feedback_formula(
            outcome_var, main_terms, include_length, include_post, target_adjusted
          )
          d_model <- prepare_prior_feedback_data(
            d_definition_base,
            outcome_var,
            family,
            include_length,
            include_post,
            target_adjusted,
            same_level_only
          )
          if (nrow(d_model) < MIN_PRIOR_FEEDBACK_ROWS) {
            message_ts("Skipping small prior-feedback model: ", model_id)
            next
          }
          prior_formula_audit[[model_id]] <<- tibble(
            model_id = model_id,
            model_family = model_family,
            analysis_sample_type = ANALYSIS_SAMPLE_TYPE,
            prior_feedback_sample = prior_feedback_sample,
            analysis_definition = definition_value,
            comparison_implementation = metadata$comparison_implementation,
            multi_definition = metadata$multi_definition,
            parameterization_id = parameterization_id,
            outcome_id = outcome_id,
            outcome_var = outcome_var,
            family = family,
            include_comment_length_control = include_length,
            include_post_controls = include_post,
            target_adjusted = target_adjusted,
            estimator = "mixed_random_intercept",
            pair_random_effect_included = FALSE,
            predictor_reference = "prior score = 1",
            formula = paste(deparse(f), collapse = " ")
          )
          model <- load_or_fit_model(
            model_id,
            function() fit_mixed_safe(f, d_model, family, model_id)
          )
          if (!is.null(model)) {
            prior_tidy[[model_id]] <<- format_mixed_tidy(model, model_id, family) |>
              mutate(
                model_family = model_family,
                analysis_sample_type = ANALYSIS_SAMPLE_TYPE,
                prior_feedback_sample = prior_feedback_sample,
                analysis_definition = definition_value,
                comparison_implementation = metadata$comparison_implementation,
                multi_definition = metadata$multi_definition,
                parameterization_id = parameterization_id,
                outcome_id = outcome_id,
                outcome_var = outcome_var,
                n_model_rows = nrow(d_model),
                n_model_pairs = n_distinct(d_model$sampled_pair_id_global),
                n_model_authors = n_distinct(d_model$author),
                n_model_targets = n_distinct(d_model$target_subreddit),
                .after = "model_id"
              )
            prior_glance[[model_id]] <<- glance_model(
              model, model_id, family, "mixed_random_intercept"
            ) |>
              mutate(
                model_family = model_family,
                analysis_sample_type = ANALYSIS_SAMPLE_TYPE,
                prior_feedback_sample = prior_feedback_sample,
                analysis_definition = definition_value,
                comparison_implementation = metadata$comparison_implementation,
                multi_definition = metadata$multi_definition,
                parameterization_id = parameterization_id,
                outcome_id = outcome_id,
                outcome_var = outcome_var,
                n_model_rows = nrow(d_model),
                n_model_pairs = n_distinct(d_model$sampled_pair_id_global),
                n_model_authors = n_distinct(d_model$author),
                n_model_targets = n_distinct(d_model$target_subreddit),
                .after = "model_id"
              )
          }
          rm(model, d_model)
          gc()
        }
      }
    }
  }
}

if (RUN_PRIOR_FEEDBACK_BIN_MODELS) {
  run_prior_feedback_family("legacy_formula_replication", target_adjusted = FALSE)
  run_prior_feedback_family("legacy_formula_target_adjusted", target_adjusted = TRUE)
}

prior_tidy_df <- bind_rows(prior_tidy)
prior_glance_df <- bind_rows(prior_glance)
prior_formula_audit_df <- bind_rows(prior_formula_audit)

prior_model_comparison <- prior_glance_df |>
  group_by(
    model_family,
    prior_feedback_sample,
    analysis_definition,
    outcome_id
  ) |>
  mutate(
    delta_AIC = AIC - min(AIC, na.rm = TRUE),
    delta_BIC = BIC - min(BIC, na.rm = TRUE),
    akaike_weight = exp(-0.5 * delta_AIC) / sum(exp(-0.5 * delta_AIC), na.rm = TRUE),
    bic_weight = exp(-0.5 * delta_BIC) / sum(exp(-0.5 * delta_BIC), na.rm = TRUE)
  ) |>
  ungroup()

prior_model_winners <- prior_model_comparison |>
  group_by(
    model_family,
    prior_feedback_sample,
    analysis_definition,
    outcome_id
  ) |>
  filter(!is.na(delta_AIC), delta_AIC == min(delta_AIC, na.rm = TRUE)) |>
  slice(1) |>
  ungroup()

write_csv_safe(prior_tidy_df, "prior_feedback_predicts_current_quality_tidy.csv")
write_csv_safe(prior_glance_df, "prior_feedback_predicts_current_quality_glance.csv")
write_csv_safe(prior_model_comparison, "prior_feedback_model_comparison_aic_bic.csv")
write_csv_safe(prior_model_winners, "prior_feedback_model_winners_aic_bic.csv")
write_csv_safe(prior_formula_audit_df, "prior_feedback_formula_audit.csv", AUDIT_DIR)


# ============================================================
# 11b. Cumulative Def 1 SentenceBERT state-only mixed models
# ============================================================
#
# These two outcomes are intentionally modeled only in the cumulative Def 1
# stream and only with the established state-only mixed-model architecture.
#
# 1. Post-topic relevance:
#    cosine(anchor comment, post title + selftext), using all scorable anchors.
#
# 2. Direct-parent responsiveness:
#    cosine(anchor comment, direct parent), restricted to nested comments with
#    a recovered and scorable direct-parent text. Top-level anchors are outside
#    the estimand and are never recoded to zero.
#
# Both models include focal-comment length, focal-post engagement controls, and
# the relevant reference-text length because cosine similarity can vary with
# the amount of text available in the comparison reference.
# ============================================================

SBERT_STATE_OUTCOME_SPECS <- tribble(
  ~outcome_id, ~outcome_var, ~score_status_column, ~require_child_comment,
  ~include_comment_level, ~reference_length_var, ~reference_length_control,
  "post_topic_relevance_cosine_similarity",
  "relevance_to_post_cosine_similarity",
  "post_relevance_score_status",
  FALSE,
  TRUE,
  "post_context_length_log_z",
  "post topic-context length (log z-score)",

  "direct_parent_responsiveness_cosine_similarity",
  "responsiveness_to_direct_parent_cosine_similarity",
  "direct_parent_responsiveness_score_status",
  TRUE,
  FALSE,
  "direct_parent_context_length_log_z",
  "direct-parent length (log z-score)"
)

make_sbert_state_only_formula <- function(outcome_var,
                                          include_comment_level,
                                          reference_length_var) {
  controls <- c("conversation_state")

  if (include_comment_level) {
    controls <- c(controls, "comment_level")
  }

  controls <- c(
    controls,
    "comment_length_log_z",
    reference_length_var,
    "post_score_log_z",
    "post_num_comments_log_z"
  )

  random_terms <- c("(1 | author)", "(1 | sampled_pair_id_global)")

  as.formula(
    paste(
      outcome_var,
      "~",
      paste(c(controls, random_terms), collapse = " + ")
    )
  )
}

prepare_sbert_state_only_data <- function(data, outcome_spec) {
  outcome_var <- outcome_spec$outcome_var[[1]]
  score_status_column <- outcome_spec$score_status_column[[1]]
  reference_length_var <- outcome_spec$reference_length_var[[1]]

  required_cols <- c(
    outcome_var,
    score_status_column,
    "conversation_state",
    "comment_length_log_z",
    reference_length_var,
    "post_score_log_z",
    "post_num_comments_log_z",
    "author",
    "sampled_pair_id_global"
  )

  if (isTRUE(outcome_spec$include_comment_level[[1]])) {
    required_cols <- c(required_cols, "comment_level")
  }

  d <- data |>
    filter(
      analysis_definition == SBERT_ANALYSIS_DEFINITION,
      .data[[score_status_column]] == "scored"
    )

  if (isTRUE(outcome_spec$require_child_comment[[1]])) {
    d <- d |> filter(comment_level == "child_comment")
  }

  d <- filter_nonmissing(d, required_cols) |>
    droplevels()

  d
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
      n_complete_pairs = sum(
        n_rows == 2 & n_single == 1 & n_multi == 1
      )
    ) |>
    pull(n_complete_pairs)
}

sbert_state_tidy <- list()
sbert_state_glance <- list()
sbert_state_contrasts <- list()
sbert_state_emmeans <- list()
sbert_state_formula_audit <- list()

if (RUN_CUMULATIVE_DEF1_SBERT_STATE_MODELS) {
  for (window_value in WINDOW_LABEL_LEVELS) {
    d_window <- model_df |>
      filter(
        analysis_definition == SBERT_ANALYSIS_DEFINITION,
        window_label == window_value
      ) |>
      droplevels()

    if (nrow(d_window) == 0) next

    for (i in seq_len(nrow(SBERT_STATE_OUTCOME_SPECS))) {
      spec <- SBERT_STATE_OUTCOME_SPECS[i, ]
      outcome_id <- spec$outcome_id[[1]]
      outcome_var <- spec$outcome_var[[1]]
      reference_length_var <- spec$reference_length_var[[1]]
      include_comment_level <- spec$include_comment_level[[1]]

      model_id <- make_safe_model_id(
        "cumulative_def1_sentencebert_state_only",
        window_value,
        outcome_id
      )

      d_model <- prepare_sbert_state_only_data(d_window, spec)

      present_states <- unique(as.character(d_model$conversation_state))
      missing_states <- setdiff(CONVERSATION_STATE_LEVELS, present_states)

      if (nrow(d_model) < MIN_MIXED_MODEL_ROWS ||
          length(missing_states) > 0) {
        message_ts(
          "Skipping SentenceBERT state-only model: ", model_id,
          " | rows=", scales::comma(nrow(d_model)),
          " | missing states=", paste(missing_states, collapse = ", ")
        )
        next
      }

      f <- make_sbert_state_only_formula(
        outcome_var = outcome_var,
        include_comment_level = include_comment_level,
        reference_length_var = reference_length_var
      )

      n_complete_pairs <- count_complete_outcome_pairs(d_model)

      sbert_state_formula_audit[[model_id]] <- tibble(
        model_id = model_id,
        model_family = "cumulative_def1_sentencebert_state_only",
        analysis_sample_type = ANALYSIS_SAMPLE_TYPE,
        analysis_definition = SBERT_ANALYSIS_DEFINITION,
        comparison_implementation = SBERT_COMPARISON_IMPLEMENTATION,
        multi_definition = SBERT_MULTI_DEFINITION,
        window_label = window_value,
        window_minutes = as.integer(unique(d_model$window_minutes)[1]),
        parameterization_id = "conversation_state_only",
        outcome_id = outcome_id,
        outcome_var = outcome_var,
        family = "gaussian",
        restricted_to_nested_anchor_comments =
          isTRUE(spec$require_child_comment[[1]]),
        include_comment_level = include_comment_level,
        include_focal_comment_length_control = TRUE,
        include_reference_text_length_control = TRUE,
        reference_text_length_control = spec$reference_length_control[[1]],
        include_post_controls = TRUE,
        estimator = "mixed_random_intercept",
        formula = paste(deparse(f), collapse = " ")
      )

      model <- load_or_fit_model(
        model_id,
        function() fit_mixed_safe(
          formula = f,
          data = d_model,
          family = "gaussian",
          model_id = model_id
        )
      )

      sbert_state_tidy[[model_id]] <- format_mixed_tidy(
        model,
        model_id,
        family = "gaussian"
      ) |>
        mutate(
          model_family = "cumulative_def1_sentencebert_state_only",
          analysis_sample_type = ANALYSIS_SAMPLE_TYPE,
          analysis_definition = SBERT_ANALYSIS_DEFINITION,
          comparison_implementation = SBERT_COMPARISON_IMPLEMENTATION,
          multi_definition = SBERT_MULTI_DEFINITION,
          window_label = window_value,
          window_minutes = as.integer(unique(d_model$window_minutes)[1]),
          parameterization_id = "conversation_state_only",
          outcome_id = outcome_id,
          outcome_var = outcome_var,
          n_model_rows = nrow(d_model),
          n_model_pairs = n_distinct(d_model$sampled_pair_id_global),
          n_complete_outcome_pairs = n_complete_pairs,
          n_model_authors = n_distinct(d_model$author),
          n_model_targets = n_distinct(d_model$target_subreddit),
          .after = "model_id"
        )

      sbert_state_glance[[model_id]] <- glance_model(
        model,
        model_id,
        family = "gaussian",
        estimator = "mixed_random_intercept"
      ) |>
        mutate(
          model_family = "cumulative_def1_sentencebert_state_only",
          analysis_sample_type = ANALYSIS_SAMPLE_TYPE,
          analysis_definition = SBERT_ANALYSIS_DEFINITION,
          comparison_implementation = SBERT_COMPARISON_IMPLEMENTATION,
          multi_definition = SBERT_MULTI_DEFINITION,
          window_label = window_value,
          window_minutes = as.integer(unique(d_model$window_minutes)[1]),
          parameterization_id = "conversation_state_only",
          outcome_id = outcome_id,
          outcome_var = outcome_var,
          n_model_rows = nrow(d_model),
          n_model_pairs = n_distinct(d_model$sampled_pair_id_global),
          n_complete_outcome_pairs = n_complete_pairs,
          n_model_authors = n_distinct(d_model$author),
          n_model_targets = n_distinct(d_model$target_subreddit),
          .after = "model_id"
        )

      sbert_state_contrasts[[model_id]] <- extract_conversation_state_contrasts(
        model,
        model_id,
        outcome_id,
        family = "gaussian"
      ) |>
        mutate(
          model_family = "cumulative_def1_sentencebert_state_only",
          analysis_sample_type = ANALYSIS_SAMPLE_TYPE,
          analysis_definition = SBERT_ANALYSIS_DEFINITION,
          comparison_implementation = SBERT_COMPARISON_IMPLEMENTATION,
          multi_definition = SBERT_MULTI_DEFINITION,
          window_label = window_value,
          window_minutes = as.integer(unique(d_model$window_minutes)[1]),
          parameterization_id = "conversation_state_only",
          n_model_rows = nrow(d_model),
          n_model_pairs = n_distinct(d_model$sampled_pair_id_global),
          n_complete_outcome_pairs = n_complete_pairs,
          .after = "model_id"
        )

      sbert_state_emmeans[[model_id]] <- extract_switching_emmeans(
        model,
        model_id,
        outcome_id,
        family = "gaussian",
        contrast_family = "conversation_state"
      ) |>
        mutate(
          model_family = "cumulative_def1_sentencebert_state_only",
          analysis_sample_type = ANALYSIS_SAMPLE_TYPE,
          analysis_definition = SBERT_ANALYSIS_DEFINITION,
          comparison_implementation = SBERT_COMPARISON_IMPLEMENTATION,
          multi_definition = SBERT_MULTI_DEFINITION,
          window_label = window_value,
          window_minutes = as.integer(unique(d_model$window_minutes)[1]),
          parameterization_id = "conversation_state_only",
          n_model_rows = nrow(d_model),
          n_model_pairs = n_distinct(d_model$sampled_pair_id_global),
          n_complete_outcome_pairs = n_complete_pairs,
          .after = "model_id"
        )

      rm(model, d_model)
      gc()
    }
  }
}

sbert_state_tidy_df <- bind_rows(sbert_state_tidy)
sbert_state_glance_df <- bind_rows(sbert_state_glance)
sbert_state_contrasts_df <- bind_rows(sbert_state_contrasts)
sbert_state_emmeans_df <- bind_rows(sbert_state_emmeans)
sbert_state_formula_audit_df <- bind_rows(sbert_state_formula_audit)

write_csv_safe(
  sbert_state_tidy_df,
  "cumulative_def1_sentencebert_state_only_models_tidy.csv"
)
write_csv_safe(
  sbert_state_glance_df,
  "cumulative_def1_sentencebert_state_only_models_glance.csv"
)
write_csv_safe(
  sbert_state_contrasts_df,
  "cumulative_def1_sentencebert_state_only_contrasts.csv"
)
write_csv_safe(
  sbert_state_emmeans_df,
  "cumulative_def1_sentencebert_state_only_emmeans.csv"
)
write_csv_safe(
  sbert_state_formula_audit_df,
  "cumulative_def1_sentencebert_state_only_formula_audit.csv",
  AUDIT_DIR
)

write_csv_safe(
  sbert_state_contrasts_df |>
    filter(contrast_type == "state_multi_minus_single") |>
    arrange(outcome_id, window_minutes, contrast),
  "cumulative_def1_sentencebert_state_only_multi_minus_single_contrasts.csv"
)


# ============================================================
# 11c. Cumulative Def 1 OpenAI toxicity state-only mixed models
# ============================================================
#
# Toxicity is a binary current-comment outcome from the completed OpenAI Batch
# annotation. The model mirrors the established state-only architecture for
# other binary outcomes: conversation state, comment-level and length controls,
# focal-post engagement controls, and random intercepts for author and the
# sampled pair. Unscored placeholders and failed annotations are omitted rather
# than interpreted as non-toxic.
# ============================================================

TOXICITY_STATE_OUTCOME_ID <- "openai_toxicity_binary"
TOXICITY_STATE_OUTCOME_VAR <- "toxicity_binary"
TOXICITY_STATE_SCORE_STATUS <- "completed"

make_toxicity_state_only_formula <- function() {
  as.formula(
    paste(
      TOXICITY_STATE_OUTCOME_VAR,
      "~ conversation_state + comment_level + comment_length_log_z +",
      "post_score_log_z + post_num_comments_log_z +",
      "(1 | author) + (1 | sampled_pair_id_global)"
    )
  )
}

prepare_toxicity_state_only_data <- function(data) {
  required_cols <- c(
    TOXICITY_STATE_OUTCOME_VAR,
    "toxicity_annotation_status",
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
      analysis_definition == TOXICITY_ANALYSIS_DEFINITION,
      toxicity_annotation_status == TOXICITY_STATE_SCORE_STATUS,
      .data[[TOXICITY_STATE_OUTCOME_VAR]] %in% c(0, 1)
    ) |>
    filter_nonmissing(required_cols) |>
    droplevels()
}

toxicity_state_tidy <- list()
toxicity_state_glance <- list()
toxicity_state_contrasts <- list()
toxicity_state_emmeans <- list()
toxicity_state_formula_audit <- list()

if (RUN_CUMULATIVE_DEF1_TOXICITY_STATE_MODELS) {
  for (window_value in WINDOW_LABEL_LEVELS) {
    d_window <- model_df |>
      filter(
        analysis_definition == TOXICITY_ANALYSIS_DEFINITION,
        window_label == window_value
      ) |>
      droplevels()

    if (nrow(d_window) == 0) next

    model_id <- make_safe_model_id(
      "cumulative_def1_openai_toxicity_state_only",
      window_value,
      TOXICITY_STATE_OUTCOME_ID
    )

    d_model <- prepare_toxicity_state_only_data(d_window)

    present_states <- unique(as.character(d_model$conversation_state))
    missing_states <- setdiff(CONVERSATION_STATE_LEVELS, present_states)
    state_outcome_counts <- d_model |>
      group_by(conversation_state) |>
      summarise(
        n_rows = n(),
        n_toxic = sum(toxicity_binary == 1),
        n_not_toxic = sum(toxicity_binary == 0),
        .groups = "drop"
      )

    if (nrow(d_model) < MIN_MIXED_MODEL_ROWS || length(missing_states) > 0) {
      message_ts(
        "Skipping OpenAI toxicity state-only model: ", model_id,
        " | rows=", scales::comma(nrow(d_model)),
        " | missing states=", paste(missing_states, collapse = ", ")
      )
      next
    }

    if (any(state_outcome_counts$n_toxic == 0L) ||
        any(state_outcome_counts$n_not_toxic == 0L)) {
      message_ts(
        "WARNING: one or more conversation states have no toxic or no non-toxic ",
        "annotations in ", model_id,
        ". Fitting may be unstable; inspect the readiness audit."
      )
    }

    f <- make_toxicity_state_only_formula()
    n_complete_pairs <- count_complete_outcome_pairs(d_model)

    toxicity_state_formula_audit[[model_id]] <- tibble(
      model_id = model_id,
      model_family = "cumulative_def1_openai_toxicity_state_only",
      analysis_sample_type = ANALYSIS_SAMPLE_TYPE,
      analysis_definition = TOXICITY_ANALYSIS_DEFINITION,
      comparison_implementation = TOXICITY_COMPARISON_IMPLEMENTATION,
      multi_definition = TOXICITY_MULTI_DEFINITION,
      window_label = window_value,
      window_minutes = as.integer(unique(d_model$window_minutes)[1]),
      parameterization_id = "conversation_state_only",
      outcome_id = TOXICITY_STATE_OUTCOME_ID,
      outcome_var = TOXICITY_STATE_OUTCOME_VAR,
      family = "binomial",
      toxicity_model_label = unique(na.omit(d_model$toxicity_model_label))[1],
      toxicity_prompt_version = unique(na.omit(d_model$toxicity_prompt_version))[1],
      toxicity_response_schema_version =
        unique(na.omit(d_model$toxicity_response_schema_version))[1],
      include_comment_level = TRUE,
      include_focal_comment_length_control = TRUE,
      include_post_controls = TRUE,
      estimator = ifelse(
        USE_GLMMTMB_FOR_BINOMIAL,
        "glmmTMB_binomial_random_intercept",
        "glmer_binomial_random_intercept"
      ),
      formula = paste(deparse(f), collapse = " ")
    )

    model <- load_or_fit_model(
      model_id,
      function() fit_mixed_safe(
        formula = f,
        data = d_model,
        family = "binomial",
        model_id = model_id
      )
    )

    toxicity_state_tidy[[model_id]] <- format_mixed_tidy(
      model,
      model_id,
      family = "binomial"
    ) |>
      mutate(
        model_family = "cumulative_def1_openai_toxicity_state_only",
        analysis_sample_type = ANALYSIS_SAMPLE_TYPE,
        analysis_definition = TOXICITY_ANALYSIS_DEFINITION,
        comparison_implementation = TOXICITY_COMPARISON_IMPLEMENTATION,
        multi_definition = TOXICITY_MULTI_DEFINITION,
        window_label = window_value,
        window_minutes = as.integer(unique(d_model$window_minutes)[1]),
        parameterization_id = "conversation_state_only",
        outcome_id = TOXICITY_STATE_OUTCOME_ID,
        outcome_var = TOXICITY_STATE_OUTCOME_VAR,
        n_model_rows = nrow(d_model),
        n_model_pairs = n_distinct(d_model$sampled_pair_id_global),
        n_complete_outcome_pairs = n_complete_pairs,
        n_model_authors = n_distinct(d_model$author),
        n_model_targets = n_distinct(d_model$target_subreddit),
        n_toxic = sum(d_model$toxicity_binary == 1),
        n_not_toxic = sum(d_model$toxicity_binary == 0),
        .after = "model_id"
      )

    toxicity_state_glance[[model_id]] <- glance_model(
      model,
      model_id,
      family = "binomial",
      estimator = ifelse(
        USE_GLMMTMB_FOR_BINOMIAL,
        "glmmTMB_binomial_random_intercept",
        "glmer_binomial_random_intercept"
      )
    ) |>
      mutate(
        model_family = "cumulative_def1_openai_toxicity_state_only",
        analysis_sample_type = ANALYSIS_SAMPLE_TYPE,
        analysis_definition = TOXICITY_ANALYSIS_DEFINITION,
        comparison_implementation = TOXICITY_COMPARISON_IMPLEMENTATION,
        multi_definition = TOXICITY_MULTI_DEFINITION,
        window_label = window_value,
        window_minutes = as.integer(unique(d_model$window_minutes)[1]),
        parameterization_id = "conversation_state_only",
        outcome_id = TOXICITY_STATE_OUTCOME_ID,
        outcome_var = TOXICITY_STATE_OUTCOME_VAR,
        n_model_rows = nrow(d_model),
        n_model_pairs = n_distinct(d_model$sampled_pair_id_global),
        n_complete_outcome_pairs = n_complete_pairs,
        n_model_authors = n_distinct(d_model$author),
        n_model_targets = n_distinct(d_model$target_subreddit),
        n_toxic = sum(d_model$toxicity_binary == 1),
        n_not_toxic = sum(d_model$toxicity_binary == 0),
        .after = "model_id"
      )

    toxicity_state_contrasts[[model_id]] <- extract_conversation_state_contrasts(
      model,
      model_id,
      TOXICITY_STATE_OUTCOME_ID,
      family = "binomial"
    ) |>
      mutate(
        model_family = "cumulative_def1_openai_toxicity_state_only",
        analysis_sample_type = ANALYSIS_SAMPLE_TYPE,
        analysis_definition = TOXICITY_ANALYSIS_DEFINITION,
        comparison_implementation = TOXICITY_COMPARISON_IMPLEMENTATION,
        multi_definition = TOXICITY_MULTI_DEFINITION,
        window_label = window_value,
        window_minutes = as.integer(unique(d_model$window_minutes)[1]),
        parameterization_id = "conversation_state_only",
        n_model_rows = nrow(d_model),
        n_model_pairs = n_distinct(d_model$sampled_pair_id_global),
        n_complete_outcome_pairs = n_complete_pairs,
        n_toxic = sum(d_model$toxicity_binary == 1),
        n_not_toxic = sum(d_model$toxicity_binary == 0),
        .after = "model_id"
      )

    toxicity_state_emmeans[[model_id]] <- extract_switching_emmeans(
      model,
      model_id,
      TOXICITY_STATE_OUTCOME_ID,
      family = "binomial",
      contrast_family = "conversation_state"
    ) |>
      mutate(
        model_family = "cumulative_def1_openai_toxicity_state_only",
        analysis_sample_type = ANALYSIS_SAMPLE_TYPE,
        analysis_definition = TOXICITY_ANALYSIS_DEFINITION,
        comparison_implementation = TOXICITY_COMPARISON_IMPLEMENTATION,
        multi_definition = TOXICITY_MULTI_DEFINITION,
        window_label = window_value,
        window_minutes = as.integer(unique(d_model$window_minutes)[1]),
        parameterization_id = "conversation_state_only",
        n_model_rows = nrow(d_model),
        n_model_pairs = n_distinct(d_model$sampled_pair_id_global),
        n_complete_outcome_pairs = n_complete_pairs,
        n_toxic = sum(d_model$toxicity_binary == 1),
        n_not_toxic = sum(d_model$toxicity_binary == 0),
        .after = "model_id"
      )

    rm(model, d_model)
    gc()
  }
}

toxicity_state_tidy_df <- bind_rows(toxicity_state_tidy)
toxicity_state_glance_df <- bind_rows(toxicity_state_glance)
toxicity_state_contrasts_df <- bind_rows(toxicity_state_contrasts)
toxicity_state_emmeans_df <- bind_rows(toxicity_state_emmeans)
toxicity_state_formula_audit_df <- bind_rows(toxicity_state_formula_audit)

write_csv_safe(
  toxicity_state_tidy_df,
  "cumulative_def1_openai_toxicity_state_only_models_tidy.csv"
)
write_csv_safe(
  toxicity_state_glance_df,
  "cumulative_def1_openai_toxicity_state_only_models_glance.csv"
)
write_csv_safe(
  toxicity_state_contrasts_df,
  "cumulative_def1_openai_toxicity_state_only_contrasts.csv"
)
write_csv_safe(
  toxicity_state_emmeans_df,
  "cumulative_def1_openai_toxicity_state_only_emmeans.csv"
)
write_csv_safe(
  toxicity_state_formula_audit_df,
  "cumulative_def1_openai_toxicity_state_only_formula_audit.csv",
  AUDIT_DIR
)

write_csv_safe(
  toxicity_state_contrasts_df |>
    filter(contrast_type == "state_multi_minus_single") |>
    arrange(outcome_id, window_minutes, contrast),
  "cumulative_def1_openai_toxicity_state_only_multi_minus_single_contrasts.csv"
)


# ============================================================
# 12. Output index
# ============================================================

output_index <- tibble(
  file = c(
    "expanded_switching_model_features_v2_legacy_def1_vs_cumulative.parquet",
    "model_readiness_audit.csv",
    "pair_structure_audit.csv",
    "prior_feedback_model_readiness_summary.csv",
    "switching_models_tidy.csv",
    "switching_models_glance.csv",
    "switching_contrasts.csv",
    "switching_emmeans.csv",
    "PRIMARY_mixed_state_plus_matched_context_contrasts_by_design.csv",
    "matched_pair_switching_models_tidy.csv",
    "matched_pair_switching_models_glance.csv",
    "matched_pair_switching_multi_minus_single_effects_by_design.csv",
    "pooled_matched_pair_switching_models_tidy.csv",
    "pooled_matched_pair_switching_models_glance.csv",
    "implementation_difference_matched_pair_models_tidy.csv",
    "implementation_difference_matched_pair_models_glance.csv",
    "implementation_difference_in_switching_effects.csv",
    "prior_feedback_predicts_current_quality_tidy.csv",
    "prior_feedback_predicts_current_quality_glance.csv",
    "prior_feedback_model_comparison_aic_bic.csv",
    "prior_feedback_model_winners_aic_bic.csv",
    "sentencebert_relevance_two_dv_scores_cumulative_def1.parquet",
    "cumulative_def1_sentencebert_state_only_models_tidy.csv",
    "cumulative_def1_sentencebert_state_only_models_glance.csv",
    "cumulative_def1_sentencebert_state_only_contrasts.csv",
    "cumulative_def1_sentencebert_state_only_emmeans.csv",
    "cumulative_def1_sentencebert_state_only_multi_minus_single_contrasts.csv",
    "design_audit/cumulative_def1_sentencebert_state_only_readiness_audit.csv",
    "design_audit/cumulative_def1_sentencebert_state_only_formula_audit.csv",
    "openai_toxicity_scored_anchor_roles_cumulative_def1.parquet",
    "cumulative_def1_openai_toxicity_state_only_models_tidy.csv",
    "cumulative_def1_openai_toxicity_state_only_models_glance.csv",
    "cumulative_def1_openai_toxicity_state_only_contrasts.csv",
    "cumulative_def1_openai_toxicity_state_only_emmeans.csv",
    "cumulative_def1_openai_toxicity_state_only_multi_minus_single_contrasts.csv",
    "design_audit/cumulative_def1_openai_toxicity_state_only_readiness_audit.csv",
    "design_audit/cumulative_def1_openai_toxicity_state_only_formula_audit.csv",
    "design_audit/switching_formula_audit.csv",
    "design_audit/matched_pair_switching_formula_audit.csv",
    "design_audit/pooled_matched_pair_switching_formula_audit.csv",
    "design_audit/implementation_difference_matched_pair_formula_audit.csv",
    "design_audit/prior_feedback_formula_audit.csv"
  ),
  path = file.path(OUT_DIR, file)
)
write_csv_safe(output_index, "output_index.csv")

message_ts("Done. Outputs written to: ", OUT_DIR)
message_ts("Primary mixed contrasts: ", file.path(
  OUT_DIR,
  "PRIMARY_mixed_state_plus_matched_context_contrasts_by_design.csv"
))
message_ts("Pair-FE main effects: ", file.path(
  OUT_DIR,
  "matched_pair_switching_multi_minus_single_effects_by_design.csv"
))
message_ts("Formal implementation contrast: ", file.path(
  OUT_DIR,
  "implementation_difference_in_switching_effects.csv"
))
message_ts("Cumulative Def 1 SentenceBERT state-only contrasts: ", file.path(
  OUT_DIR,
  "cumulative_def1_sentencebert_state_only_multi_minus_single_contrasts.csv"
))
message_ts("Cumulative Def 1 OpenAI toxicity state-only contrasts: ", file.path(
  OUT_DIR,
  "cumulative_def1_openai_toxicity_state_only_multi_minus_single_contrasts.csv"
))
