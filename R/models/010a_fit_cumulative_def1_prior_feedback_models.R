# ============================================================
# 010a_fit_cumulative_def1_prior_feedback_models.R
#
# Cumulative-lookback Definition 1 author-by-prior-subreddit
# feedback models.
#
# The analytic population is multi-conversation rows only. The
# designated prior comment's reception is compared with the author's
# earlier reception in that same prior subreddit.
#
# Important:
# Each sampled pair contributes only one retained multi-conversation
# row here. A pair random intercept is therefore not identifiable and
# is deliberately omitted. Models retain an author random intercept.
# ============================================================

required_packages <- c(
  "tidyverse",
  "bigrquery",
  "broom.mixed",
  "emmeans",
  "glue",
  "lme4",
  "scales"
)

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

HAS_GLMMTMB <- requireNamespace("glmmTMB", quietly = TRUE)
USE_GLMMTMB_FOR_BINOMIAL <- HAS_GLMMTMB

find_repo_root <- function() {
  candidates <- c(
    normalizePath(getwd(), winslash = "/", mustWork = TRUE),
    dirname(normalizePath(sub("^--file=", "", grep(
      "^--file=", commandArgs(trailingOnly = FALSE), value = TRUE
    )[1]), winslash = "/", mustWork = FALSE))
  )

  for (candidate in candidates) {
    current <- candidate
    for (i in seq_len(6)) {
      if (file.exists(file.path(current, "R", "lib", "config.R"))) {
        return(current)
      }
      parent <- dirname(current)
      if (identical(parent, current)) break
      current <- parent
    }
  }

  stop("Run this script from the repository root or preserve R/lib/config.R.")
}

REPO_ROOT <- find_repo_root()
source(file.path(REPO_ROOT, "R", "lib", "config.R"))
source(file.path(REPO_ROOT, "R", "lib", "paths.R"))

CFG <- cs_load_config(require_live_values = TRUE)
PATHS <- cs_paths(CFG)

PROJECT_ID <- CFG$gcp$project_id
DATASET_ID <- CFG$gcp$output_dataset
RUN_ID <- CFG$run$run_id

COMPARISON_IMPLEMENTATION <- "cumulative_lookback"
MULTI_DEFINITION <- "def1_cumulative_exclusive_singleton"
PRIMARY_SAMPLE <- Sys.getenv(
  "CS_PRIOR_FEEDBACK_ANALYSIS_SAMPLE",
  unset = "target_balanced"
)

MIN_MODEL_ROWS <- 500L
RUN_PRIOR_QUALITY_SENSITIVITY <- TRUE


# Additional prior-feedback benchmarks. These are separate from the
# author-by-prior-subreddit relative-feedback estimand above.
#
# 1. Raw reception: prior score < 1, = 1, or > 1.
# 2. Subreddit-relative reception: at least one raw-score SD below/above the
#    observed mean score in the designated prior subreddit.
# 3. Subreddit-score extremes: among the lowest 1,000, middle, or highest
#    1,000 observed scored comments in the designated prior subreddit.
RUN_RAW_PRIOR_SCORE_CATEGORY_MODELS <- TRUE
RUN_SUBREDDIT_SD_PRIOR_SCORE_CATEGORY_MODELS <- TRUE
RUN_SUBREDDIT_EXTREME_1000_PRIOR_SCORE_CATEGORY_MODELS <- TRUE

FEATURE_TABLE <- glue::glue(
  "{PROJECT_ID}.{DATASET_ID}.expanded_cumulative_def1_author_subreddit_prior_feedback_features_{RUN_ID}"
)
AUXILIARY_DV_TABLE <- glue::glue(
  "{PROJECT_ID}.{DATASET_ID}.expanded_cumulative_def1_anchor_auxiliary_dvs_{RUN_ID}"
)
SENTENCEBERT_TABLE <- Sys.getenv(
  "CS_SENTENCEBERT_SCORE_TABLE",
  unset = glue::glue(
    "{PROJECT_ID}.{DATASET_ID}.expanded_sentencebert_relevance_two_dv_scores_cumulative_def1_{RUN_ID}"
  )
)
TOXICITY_TABLE <- Sys.getenv(
  "CS_TOXICITY_SCORE_TABLE",
  unset = glue::glue(
    "{PROJECT_ID}.{DATASET_ID}.expanded_openai_toxicity_scored_anchor_roles_cumulative_def1_{RUN_ID}"
  )
)
ONE_HOUR_OUTCOME_TABLE <- Sys.getenv(
  "CS_ONE_HOUR_OUTCOME_TABLE",
  unset = glue::glue(
    "{PROJECT_ID}.{DATASET_ID}.expanded_cumulative_def1_focal_vs_elsewhere_one_hour_outcome_{RUN_ID}"
  )
)

SUBREDDIT_SCORE_REFERENCE_TABLE <- Sys.getenv(
  "CS_PRIOR_FEEDBACK_SUBREDDIT_SCORE_REFERENCE_TABLE",
  unset = glue::glue(
    "{PROJECT_ID}.{DATASET_ID}.expanded_cumulative_def1_prior_subreddit_score_reference_{RUN_ID}"
  )
)

OUT_DIR <- file.path(
  PATHS$run_root,
  "switching_models_legacy_def1_vs_cumulative_def1",
  "prior_feedback"
)
MODEL_DIR <- file.path(OUT_DIR, "models")
AUDIT_DIR <- file.path(OUT_DIR, "design_audit")
dir.create(MODEL_DIR, recursive = TRUE, showWarnings = FALSE)
dir.create(AUDIT_DIR, recursive = TRUE, showWarnings = FALSE)

WINDOW_LEVELS <- c("0-5m", "5-10m", "10-15m")
WINDOW_FACTOR_LEVELS <- c("bin_0_5m", "bin_5_10m", "bin_10_15m")
STATE_LEVELS <- c(
  "multi_after_same_target_thread",
  "multi_after_different_political",
  "multi_after_nonpolitical"
)
RELATIVE_BIN_LEVELS <- c(
  "typical_for_author",
  "worse_than_usual",
  "better_than_usual"
)
BASELINE_SAMPLE_LEVELS <- c(
  "any_author_subreddit_history",
  "reliable_author_subreddit_history"
)

RAW_PRIOR_SCORE_BIN_LEVELS <- c(
  "score_equal_1",
  "score_below_1",
  "score_above_1"
)
SUBREDDIT_SD_SCORE_BIN_LEVELS <- c(
  "within_one_sd_of_subreddit_mean",
  "one_sd_below_subreddit_mean",
  "one_sd_above_subreddit_mean"
)
SUBREDDIT_EXTREME_1000_BIN_LEVELS <- c(
  "middle_score",
  "lowest_1000_in_subreddit",
  "highest_1000_in_subreddit"
)

message_ts <- function(...) {
  message(format(Sys.time(), "%Y-%m-%d %H:%M:%S"), " | ", ...)
}

safe_id <- function(...) {
  paste(..., sep = "__") |>
    stringr::str_replace_all("[^A-Za-z0-9_\\-]+", "_")
}

signed_cube_root <- function(x) {
  sign(x) * abs(x)^(1 / 3)
}

signed_log1p <- function(x) {
  sign(x) * log1p(abs(x))
}

z_score <- function(x) {
  x <- suppressWarnings(as.numeric(x))
  s <- stats::sd(x, na.rm = TRUE)
  if (is.na(s) || s == 0) return(rep(NA_real_, length(x)))
  (x - mean(x, na.rm = TRUE)) / s
}

clean_comment_level <- function(x) {
  dplyr::case_when(
    x %in% c("top_level_comment", "top_level") ~ "top_level_comment",
    x %in% c("child_comment", "nested_comment", "reply", "nested") ~ "child_comment",
    TRUE ~ as.character(x)
  )
}

first_existing <- function(data, candidates) {
  found <- candidates[candidates %in% names(data)]
  if (length(found) == 0) return(NA_character_)
  found[1]
}

as_numeric_column <- function(data, candidates) {
  column <- first_existing(data, candidates)
  if (is.na(column)) return(rep(NA_real_, nrow(data)))
  suppressWarnings(as.numeric(data[[column]]))
}

as_character_column <- function(data, candidates) {
  column <- first_existing(data, candidates)
  if (is.na(column)) return(rep(NA_character_, nrow(data)))
  as.character(data[[column]])
}

as_logical_column <- function(data, candidates) {
  column <- first_existing(data, candidates)
  if (is.na(column)) return(rep(NA, nrow(data)))
  as.logical(data[[column]])
}

write_csv_if_nonempty <- function(data, filename, directory = OUT_DIR) {
  if (is.null(data) || nrow(data) == 0) {
    message_ts("Skipping empty output: ", filename)
    return(invisible(NULL))
  }
  path <- file.path(directory, filename)
  readr::write_csv(data, path)
  message_ts("Wrote: ", path)
  invisible(path)
}

safe_download <- function(label, table_id, where_sql = "", required = FALSE) {
  query <- paste0("SELECT * FROM `", table_id, "` ", where_sql)

  out <- tryCatch(
    {
      message_ts("Downloading ", label, ": ", table_id)
      bigrquery::bq_project_query(PROJECT_ID, query) |>
        bigrquery::bq_table_download(
          bigint = "integer64",
          page_size = 3000,
          api = "json"
        ) |>
        as_tibble()
    },
    error = function(e) {
      if (required) stop(
        "Required BigQuery source failed: ", label, " | ",
        conditionMessage(e)
      )
      message_ts("Optional source unavailable: ", label, " | ", conditionMessage(e))
      tibble()
    }
  )

  list(
    data = out,
    audit = tibble(
      source = label,
      table_id = table_id,
      available = nrow(out) > 0,
      n_rows = nrow(out),
      message = if (nrow(out) > 0) "downloaded" else "missing_or_empty"
    )
  )
}

standardize_keys <- function(data, label) {
  if (nrow(data) == 0) return(data)

  if (!"anchor_comment_fullname" %in% names(data)) {
    candidate <- first_existing(data, c("comment_fullname", "anchor_fullname"))
    if (is.na(candidate)) {
      stop(label, " lacks an anchor-comment key.")
    }
    names(data)[names(data) == candidate] <- "anchor_comment_fullname"
  }

  required_keys <- c(
    "comparison_implementation",
    "multi_definition",
    "sampled_pair_id",
    "anchor_comment_fullname"
  )

  missing <- setdiff(required_keys, names(data))
  if (length(missing) > 0) {
    stop(label, " lacks required join key(s): ", paste(missing, collapse = ", "))
  }

  data |>
    mutate(
      comparison_implementation = as.character(comparison_implementation),
      multi_definition = as.character(multi_definition),
      sampled_pair_id = as.character(sampled_pair_id),
      anchor_comment_fullname = as.character(anchor_comment_fullname)
    )
}

assert_unique_keys <- function(data, label) {
  if (nrow(data) == 0) return(invisible(NULL))

  duplicates <- data |>
    count(
      comparison_implementation,
      multi_definition,
      sampled_pair_id,
      anchor_comment_fullname,
      name = "n_rows"
    ) |>
    filter(n_rows > 1)

  if (nrow(duplicates) > 0) {
    stop(
      label,
      " has duplicate implementation × definition × pair × anchor keys."
    )
  }
  invisible(NULL)
}

fit_model_safe <- function(formula, data, family, model_id) {
  message_ts(
    "Fitting ", family, " model: ", model_id,
    " | rows=", scales::comma(nrow(data))
  )

  if (family == "gaussian") {
    return(tryCatch(
      lme4::lmer(
        formula,
        data = data,
        REML = FALSE,
        control = lme4::lmerControl(
          optimizer = "bobyqa",
          optCtrl = list(maxfun = 200000)
        )
      ),
      error = function(e) {
        message_ts("FAILED Gaussian model: ", model_id, " | ", conditionMessage(e))
        NULL
      }
    ))
  }

  if (USE_GLMMTMB_FOR_BINOMIAL) {
    return(tryCatch(
      glmmTMB::glmmTMB(formula, data = data, family = binomial()),
      error = function(e) {
        message_ts("FAILED glmmTMB model: ", model_id, " | ", conditionMessage(e))
        NULL
      }
    ))
  }

  tryCatch(
    lme4::glmer(
      formula,
      data = data,
      family = binomial(),
      control = lme4::glmerControl(
        optimizer = "bobyqa",
        optCtrl = list(maxfun = 200000)
      )
    ),
    error = function(e) {
      message_ts("FAILED glmer model: ", model_id, " | ", conditionMessage(e))
      NULL
    }
  )
}

tidy_model_safe <- function(model, model_id, family) {
  if (is.null(model)) return(tibble())

  out <- tryCatch(
    broom.mixed::tidy(model, effects = "fixed", conf.int = TRUE),
    error = function(e) {
      message_ts("FAILED tidy: ", model_id, " | ", conditionMessage(e))
      tibble()
    }
  )

  if (nrow(out) == 0) return(out)

  out |>
    mutate(
      model_id = model_id,
      family = family,
      estimate_odds_ratio = if_else(family == "binomial", exp(estimate), NA_real_),
      conf.low_odds_ratio = if_else(family == "binomial", exp(conf.low), NA_real_),
      conf.high_odds_ratio = if_else(family == "binomial", exp(conf.high), NA_real_),
      .before = 1
    )
}

glance_model_safe <- function(model, model_id, family) {
  if (is.null(model)) return(tibble())

  out <- tryCatch(
    broom.mixed::glance(model),
    error = function(e) tibble()
  )

  out |>
    mutate(
      model_id = model_id,
      family = family,
      nobs = tryCatch(stats::nobs(model), error = function(e) NA_integer_),
      singular = tryCatch(
        inherits(model, "merMod") && lme4::isSingular(model),
        error = function(e) NA
      ),
      .before = 1
    )
}

extract_relative_bin_contrasts <- function(
  model,
  model_id,
  baseline_sample,
  outcome_id,
  outcome_label,
  family,
  n_model_rows,
  n_authors
) {
  emm <- tryCatch(
    emmeans::emmeans(
      model,
      ~ feedback_bin | window_factor,
      weights = "proportional"
    ),
    error = function(e) NULL
  )
  if (is.null(emm)) return(tibble())

  contrasts <- tryCatch(
    emmeans::contrast(
      emm,
      method = list(
        worse_minus_typical = c(-1, 1, 0),
        better_minus_typical = c(-1, 0, 1)
      ),
      by = "window_factor",
      adjust = "none"
    ) |>
      summary(infer = c(TRUE, TRUE)) |>
      as_tibble(),
    error = function(e) tibble()
  )

  if (nrow(contrasts) == 0) return(contrasts)

  contrasts |>
    mutate(
      model_id = model_id,
      baseline_sample = baseline_sample,
      outcome_id = outcome_id,
      outcome_label = outcome_label,
      family = family,
      n_model_rows = n_model_rows,
      n_authors = n_authors,
      .before = 1
    )
}



extract_benchmark_bin_contrasts <- function(
  model,
  model_id,
  feedback_family,
  outcome_id,
  outcome_label,
  family,
  n_model_rows,
  n_authors,
  n_prior_subreddits,
  lower_contrast_label,
  upper_contrast_label
) {
  emm <- tryCatch(
    emmeans::emmeans(
      model,
      ~ feedback_bin | window_factor,
      weights = "proportional"
    ),
    error = function(e) NULL
  )
  if (is.null(emm)) return(tibble())

  contrasts <- tryCatch(
    emmeans::contrast(
      emm,
      method = stats::setNames(
        list(c(-1, 1, 0), c(-1, 0, 1)),
        c(lower_contrast_label, upper_contrast_label)
      ),
      by = "window_factor",
      adjust = "none"
    ) |>
      summary(infer = c(TRUE, TRUE)) |>
      as_tibble(),
    error = function(e) tibble()
  )

  if (nrow(contrasts) == 0) return(contrasts)

  contrasts |>
    mutate(
      model_id = model_id,
      feedback_family = feedback_family,
      outcome_id = outcome_id,
      outcome_label = outcome_label,
      family = family,
      n_model_rows = n_model_rows,
      n_authors = n_authors,
      n_prior_subreddits = n_prior_subreddits,
      .before = 1
    )
}

extract_continuous_trends <- function(
  model,
  model_id,
  baseline_sample,
  outcome_id,
  outcome_label,
  family,
  n_model_rows,
  n_authors
) {
  trends <- tryCatch(
    emmeans::emtrends(
      model,
      ~ window_factor,
      var = "feedback_value",
      weights = "proportional"
    ),
    error = function(e) NULL
  )
  if (is.null(trends)) return(list(trends = tibble(), time_tests = tibble()))

  trend_df <- tryCatch(
    summary(trends, infer = c(TRUE, TRUE)) |>
      as_tibble(),
    error = function(e) tibble()
  )

  trend_column <- grep("\\.trend$", names(trend_df), value = TRUE)[1]
  if (length(trend_column) == 0 || is.na(trend_column)) {
    trend_df <- tibble()
  } else {
    trend_df <- trend_df |>
      mutate(
        estimate = .data[[trend_column]],
        model_id = model_id,
        baseline_sample = baseline_sample,
        outcome_id = outcome_id,
        outcome_label = outcome_label,
        family = family,
        n_model_rows = n_model_rows,
        n_authors = n_authors,
        .before = 1
      )
  }

  time_tests <- tryCatch(
    pairs(trends, adjust = "none") |>
      summary(infer = c(TRUE, TRUE)) |>
      as_tibble() |>
      mutate(
        model_id = model_id,
        baseline_sample = baseline_sample,
        outcome_id = outcome_id,
        outcome_label = outcome_label,
        family = family,
        n_model_rows = n_model_rows,
        n_authors = n_authors,
        .before = 1
      ),
    error = function(e) tibble()
  )

  list(trends = trend_df, time_tests = time_tests)
}

source_results <- list(
  feedback = safe_download(
    "prior-feedback features",
    FEATURE_TABLE,
    glue::glue(
      "WHERE comparison_implementation = '{COMPARISON_IMPLEMENTATION}' ",
      "AND multi_definition = '{MULTI_DEFINITION}'"
    ),
    required = TRUE
  ),
  auxiliary = safe_download(
    "auxiliary outcomes",
    AUXILIARY_DV_TABLE,
    glue::glue(
      "WHERE comparison_implementation = '{COMPARISON_IMPLEMENTATION}' ",
      "AND multi_definition = '{MULTI_DEFINITION}'"
    )
  ),
  sentencebert = safe_download(
    "SentenceBERT outcomes",
    SENTENCEBERT_TABLE,
    glue::glue(
      "WHERE comparison_implementation = '{COMPARISON_IMPLEMENTATION}' ",
      "AND multi_definition = '{MULTI_DEFINITION}'"
    )
  ),
  toxicity = safe_download(
    "OpenAI toxicity outcomes",
    TOXICITY_TABLE,
    glue::glue(
      "WHERE comparison_implementation = '{COMPARISON_IMPLEMENTATION}' ",
      "AND multi_definition = '{MULTI_DEFINITION}' ",
      "AND comment_role = 'anchor'"
    )
  ),
  one_hour = safe_download(
    "one-hour destination outcomes",
    ONE_HOUR_OUTCOME_TABLE,
    glue::glue(
      "WHERE comparison_implementation = '{COMPARISON_IMPLEMENTATION}' ",
      "AND multi_definition = '{MULTI_DEFINITION}'"
    )
  )
)

if (RUN_SUBREDDIT_EXTREME_1000_PRIOR_SCORE_CATEGORY_MODELS) {
  source_results$subreddit_score_reference <- safe_download(
    "prior-subreddit score-reference features",
    SUBREDDIT_SCORE_REFERENCE_TABLE,
    glue::glue(
      "WHERE comparison_implementation = '{COMPARISON_IMPLEMENTATION}' ",
      "AND multi_definition = '{MULTI_DEFINITION}'"
    ),
    required = TRUE
  )
}


source_audit <- bind_rows(purrr::map(source_results, "audit"))
write_csv_if_nonempty(
  source_audit,
  "prior_feedback_source_availability.csv",
  AUDIT_DIR
)

feedback_df <- source_results$feedback$data |>
  standardize_keys("prior-feedback feature table")
assert_unique_keys(feedback_df, "prior-feedback feature table")

for (source_name in setdiff(names(source_results), "feedback")) {
  source_df <- source_results[[source_name]]$data
  if (nrow(source_df) == 0) next

  source_df <- source_df |>
    standardize_keys(paste0(source_name, " table"))
  assert_unique_keys(source_df, paste0(source_name, " table"))

  feedback_df <- feedback_df |>
    left_join(
      source_df,
      by = c(
        "comparison_implementation",
        "multi_definition",
        "sampled_pair_id",
        "anchor_comment_fullname"
      ),
      suffix = c("", paste0("_", source_name))
    )
}


if (RUN_SUBREDDIT_EXTREME_1000_PRIOR_SCORE_CATEGORY_MODELS) {
  if (!"prior_score_subreddit_reference_found" %in% names(feedback_df)) {
    stop(
      "The prior-subreddit score-reference table did not provide ",
      "prior_score_subreddit_reference_found."
    )
  }

  n_missing_subreddit_score_reference <- sum(
    !as.logical(feedback_df$prior_score_subreddit_reference_found),
    na.rm = TRUE
  )

  if (n_missing_subreddit_score_reference > 0) {
    stop(
      "Some prior-feedback rows did not join to a scored prior-subreddit ",
      "reference row: ", n_missing_subreddit_score_reference
    )
  }
}

model_df <- feedback_df |>
  mutate(
    analysis_sample_type = as.character(analysis_sample_type),
    window_label = factor(as.character(window_label), levels = WINDOW_LEVELS),
    window_factor = factor(
      as.character(window_label),
      levels = WINDOW_LEVELS,
      labels = WINDOW_FACTOR_LEVELS
    ),
    prior_context_type = as.character(prior_context_type),
    conversation_type = as.character(conversation_type),
    conversation_state = case_when(
      prior_context_type == "same_target_subreddit_different_thread" ~
        "multi_after_same_target_thread",
      prior_context_type == "different_political_subreddit" ~
        "multi_after_different_political",
      prior_context_type == "nonpolitical_subreddit" ~
        "multi_after_nonpolitical",
      TRUE ~ NA_character_
    ),
    conversation_state = factor(conversation_state, levels = STATE_LEVELS),
    author = as.character(author),
    target_subreddit = as.character(target_subreddit),
    comment_level = factor(
      clean_comment_level(anchor_comment_level),
      levels = c("child_comment", "top_level_comment")
    ),
    anchor_score = suppressWarnings(as.numeric(anchor_score)),
    anchor_length = suppressWarnings(as.numeric(anchor_length)),
    post_score = suppressWarnings(as.numeric(post_score)),
    post_num_comments = suppressWarnings(as.numeric(post_num_comments))
  )

model_df$prior_comment_length <- as_numeric_column(
  model_df,
  c("prior_comment_length", "prior_length")
)

model_df$prior_comment_score <- as_numeric_column(
  model_df,
  c("prior_comment_score")
)
model_df$prior_score_subreddit_z <- as_numeric_column(
  model_df,
  c("prior_score_subreddit_z")
)
model_df$prior_score_subreddit_extreme_1000_bin <- as_character_column(
  model_df,
  c("prior_score_subreddit_extreme_1000_bin")
)
model_df$has_prior_score_subreddit_extreme_1000_reference <- as_logical_column(
  model_df,
  c("has_prior_score_subreddit_extreme_1000_reference")
)
model_df$prior_score_subreddit_reference_found <- as_logical_column(
  model_df,
  c("prior_score_subreddit_reference_found")
)
model_df$prior_subreddit <- as.character(model_df$prior_subreddit)

model_df$prior_connective_language_prob <- as_numeric_column(
  model_df,
  c("prior_connective_language_prob")
)
model_df <- model_df |>
  mutate(
    anchor_score_cube_root = signed_cube_root(anchor_score),
    comment_length_log = log1p(pmax(anchor_length, 0)),
    prior_comment_length_log = log1p(pmax(prior_comment_length, 0)),
    post_score_signed_log = signed_log1p(post_score),
    post_num_comments_log = log1p(pmax(post_num_comments, 0))
  )

# Add annotation-derived outcome fields after fixed transformations.
model_df$core_connective_language <- as_numeric_column(
  model_df,
  c("anchor_connective_language")
)
model_df$commented_again_binary <- as_numeric_column(
  model_df,
  c("commented_again_in_conversation")
)
model_df$aux_connective_threshold_050 <- as_numeric_column(
  model_df,
  c("connective_language_prob_gt_050")
)
model_df$aux_connective_threshold_070 <- as_numeric_column(
  model_df,
  c("connective_language_prob_gt_070")
)
model_df$url_presence_binary <- as_numeric_column(
  model_df,
  c("url_presence_binary")
)
model_df$post_relevance_similarity <- as_numeric_column(
  model_df,
  c(
    "relevance_to_post_cosine_similarity",
    "relevance_post_cosine_similarity",
    "relevance_combined_cosine_similarity"
  )
)
model_df$direct_parent_responsiveness_similarity <- as_numeric_column(
  model_df,
  c(
    "responsiveness_to_direct_parent_cosine_similarity",
    "relevance_direct_parent_cosine_similarity"
  )
)
model_df$toxicity_binary <- as_numeric_column(
  model_df,
  c("toxicity_binary")
)
model_df$one_hour_focal_vs_elsewhere_binary <- as_numeric_column(
  model_df,
  c("focal_vs_elsewhere_first_next_comment_binary")
)

model_df$aux_connective_status <- as_character_column(
  model_df,
  c("connective_score_status")
)
model_df$url_presence_status <- as_character_column(
  model_df,
  c("url_presence_status")
)
model_df$post_relevance_status <- as_character_column(
  model_df,
  c(
    "relevance_to_post_score_status",
    "post_relevance_score_status",
    "score_status"
  )
)
model_df$direct_parent_responsiveness_status <- as_character_column(
  model_df,
  c(
    "direct_parent_responsiveness_score_status",
    "responsiveness_to_direct_parent_score_status"
  )
)
model_df$toxicity_annotation_status <- as_character_column(
  model_df,
  c("toxicity_annotation_status")
)
model_df$commented_anywhere_within_one_hour <- as_logical_column(
  model_df,
  c("commented_anywhere_within_one_hour")
)

model_df <- model_df |>
  group_by(window_label) |>
  mutate(
    comment_length_log_z = z_score(comment_length_log),
    prior_comment_length_log_z = z_score(prior_comment_length_log),
    post_score_log_z = z_score(post_score_signed_log),
    post_num_comments_log_z = z_score(post_num_comments_log),
    author_subreddit_mean_prior_score_cube_root_z =
      z_score(author_subreddit_mean_prior_score_cube_root),
    prior_score_cube_root_author_subreddit_deviation_z =
      z_score(prior_score_cube_root_author_subreddit_deviation)
  ) |>
  ungroup()

model_df <- model_df |>
  filter(
    analysis_sample_type == PRIMARY_SAMPLE,
    conversation_type == "multi_conversation",
    !is.na(conversation_state)
  ) |>
  mutate(
    prior_score_author_subreddit_mean_relative_bin = factor(
      as.character(prior_score_author_subreddit_mean_relative_bin),
      levels = RELATIVE_BIN_LEVELS
    ),
    prior_score_author_subreddit_z_relative_bin = factor(
      as.character(prior_score_author_subreddit_z_relative_bin),
      levels = RELATIVE_BIN_LEVELS
    ),
    prior_score_raw_default_bin = factor(
      case_when(
        is.na(prior_comment_score) ~ NA_character_,
        prior_comment_score < 1 ~ "score_below_1",
        prior_comment_score == 1 ~ "score_equal_1",
        prior_comment_score > 1 ~ "score_above_1"
      ),
      levels = RAW_PRIOR_SCORE_BIN_LEVELS
    ),
    prior_score_subreddit_sd_bin = factor(
      case_when(
        is.na(prior_score_subreddit_z) ~ NA_character_,
        prior_score_subreddit_z <= -1 ~ "one_sd_below_subreddit_mean",
        prior_score_subreddit_z >= 1 ~ "one_sd_above_subreddit_mean",
        TRUE ~ "within_one_sd_of_subreddit_mean"
      ),
      levels = SUBREDDIT_SD_SCORE_BIN_LEVELS
    ),
    prior_score_subreddit_extreme_1000_bin = factor(
      as.character(prior_score_subreddit_extreme_1000_bin),
      levels = SUBREDDIT_EXTREME_1000_BIN_LEVELS
    )
  )

if (nrow(model_df) == 0) {
  available_samples <- sort(unique(as.character(feedback_df$analysis_sample_type)))
  stop(
    "No rows matched CS_PRIOR_FEEDBACK_ANALYSIS_SAMPLE='", PRIMARY_SAMPLE,
    "'. Available analysis_sample_type values: ",
    paste(available_samples, collapse = ", "),
    "."
  )
}

feedback_samples <- list(
  any_author_subreddit_history = model_df |>
    filter(
      has_any_author_subreddit_baseline,
      !is.na(prior_score_cube_root_author_subreddit_deviation_z),
      !is.na(author_subreddit_mean_prior_score_cube_root_z)
    ),
  reliable_author_subreddit_history = model_df |>
    filter(
      has_reliable_author_subreddit_baseline,
      !is.na(prior_score_author_subreddit_z),
      !is.na(author_subreddit_mean_prior_score_cube_root_z)
    )
)

outcome_specs <- tribble(
  ~outcome_id, ~outcome_var, ~family, ~outcome_label, ~status_var, ~status_value, ~condition, ~include_length_control,
  "comment_karma_cube_root", "anchor_score_cube_root", "gaussian", "Current comment karma (cube-root score)", "", "", "none", TRUE,
  "comment_length_log_z", "comment_length_log_z", "gaussian", "Current comment length (log z-score)", "", "", "none", FALSE,
  "commented_again", "commented_again_binary", "binomial", "Commented again in focal thread", "", "", "none", FALSE,
  "connective_language_feature", "core_connective_language", "binomial", "Connective language (feature-table classifier)", "", "", "none", TRUE,
  "connective_language_threshold_050", "aux_connective_threshold_050", "binomial", "Connective language probability > 0.50", "aux_connective_status", "scored", "none", TRUE,
  "connective_language_threshold_070", "aux_connective_threshold_070", "binomial", "Connective language probability > 0.70", "aux_connective_status", "scored", "none", TRUE,
  "url_presence", "url_presence_binary", "binomial", "URL presence", "url_presence_status", "scored", "none", TRUE,
  "post_topic_relevance", "post_relevance_similarity", "gaussian", "Post-topic relevance (cosine similarity)", "post_relevance_status", "scored", "none", TRUE,
  "direct_parent_responsiveness", "direct_parent_responsiveness_similarity", "gaussian", "Direct-parent responsiveness (cosine similarity)", "direct_parent_responsiveness_status", "scored", "nested_only", TRUE,
  "openai_toxicity", "toxicity_binary", "binomial", "OpenAI toxicity label", "toxicity_annotation_status", "completed", "none", TRUE,
  "one_hour_focal_vs_elsewhere", "one_hour_focal_vs_elsewhere_binary", "binomial", "First next comment returns to focal thread versus elsewhere within one hour", "", "", "active_one_hour", FALSE
)

make_formula <- function(
  outcome_var,
  feedback_term,
  include_length_control,
  include_comment_level,
  include_prior_quality,
  available_prior_quality_controls
) {
  terms <- c(
    feedback_term,
    "author_subreddit_mean_prior_score_cube_root_z",
    "conversation_state"
  )

  if (include_comment_level) {
    terms <- c(terms, "comment_level")
  }

  if (include_length_control) {
    terms <- c(terms, "comment_length_log_z")
  }

  terms <- c(
    terms,
    "post_score_log_z",
    "post_num_comments_log_z"
  )

  if (include_prior_quality) {
    terms <- c(terms, available_prior_quality_controls)
  }

  stats::as.formula(
    paste(
      outcome_var,
      "~",
      paste(c(terms, "(1 | author)"), collapse = " + ")
    )
  )
}



make_subreddit_benchmark_formula <- function(
  outcome_var,
  include_length_control,
  include_comment_level,
  include_prior_quality,
  available_prior_quality_controls
) {
  terms <- c(
    "feedback_bin * window_factor",
    "conversation_state"
  )

  if (include_comment_level) {
    terms <- c(terms, "comment_level")
  }

  if (include_length_control) {
    terms <- c(terms, "comment_length_log_z")
  }

  terms <- c(
    terms,
    "post_score_log_z",
    "post_num_comments_log_z"
  )

  if (include_prior_quality) {
    terms <- c(terms, available_prior_quality_controls)
  }

  stats::as.formula(
    paste(
      outcome_var,
      "~",
      paste(
        c(terms, "(1 | author)", "(1 | prior_subreddit)"),
        collapse = " + "
      )
    )
  )
}

model_tidy <- list()
model_glance <- list()
relative_contrasts <- list()
continuous_trends <- list()
continuous_time_tests <- list()
formula_audit <- list()
readiness_rows <- list()
model_counter <- 0L

for (baseline_sample in names(feedback_samples)) {
  base_data <- feedback_samples[[baseline_sample]]

  if (baseline_sample == "any_author_subreddit_history") {
    base_data$feedback_value <- base_data$prior_score_cube_root_author_subreddit_deviation_z
    base_data$feedback_bin <- base_data$prior_score_author_subreddit_mean_relative_bin
  } else {
    base_data$feedback_value <- base_data$prior_score_author_subreddit_z
    base_data$feedback_bin <- base_data$prior_score_author_subreddit_z_relative_bin
  }

  base_data$baseline_sample <- factor(
    baseline_sample,
    levels = BASELINE_SAMPLE_LEVELS
  )

  for (i in seq_len(nrow(outcome_specs))) {
    spec <- outcome_specs[i, ]
    outcome_var <- spec$outcome_var[[1]]
    outcome_id <- spec$outcome_id[[1]]
    family <- spec$family[[1]]
    outcome_label <- spec$outcome_label[[1]]

    d_outcome <- base_data

    if (spec$condition[[1]] == "nested_only") {
      d_outcome <- d_outcome |>
        filter(comment_level == "child_comment")
    }

    if (spec$condition[[1]] == "active_one_hour") {
      d_outcome <- d_outcome |>
        filter(commented_anywhere_within_one_hour %in% TRUE)
    }

    if (nzchar(spec$status_var[[1]])) {
      status_column <- spec$status_var[[1]]
      status_value <- spec$status_value[[1]]
      d_outcome <- d_outcome |>
        filter(.data[[status_column]] == status_value)
    }

    d_outcome <- d_outcome |>
      filter(!is.na(.data[[outcome_var]]))

    if (family == "binomial") {
      d_outcome <- d_outcome |>
        filter(.data[[outcome_var]] %in% c(0, 1))
    }

    readiness_rows[[length(readiness_rows) + 1L]] <- tibble(
      baseline_sample = baseline_sample,
      outcome_id = outcome_id,
      outcome_label = outcome_label,
      family = family,
      n_rows_after_outcome_filter = nrow(d_outcome),
      n_authors_after_outcome_filter = n_distinct(d_outcome$author),
      n_outcome_one = if (family == "binomial") sum(d_outcome[[outcome_var]] == 1, na.rm = TRUE) else NA_integer_,
      n_outcome_zero = if (family == "binomial") sum(d_outcome[[outcome_var]] == 0, na.rm = TRUE) else NA_integer_
    )

    if (nrow(d_outcome) < MIN_MODEL_ROWS) {
      message_ts("Skipping sparse outcome: ", baseline_sample, " | ", outcome_id)
      next
    }

    model_specs <- tribble(
      ~parameterization_id, ~model_type, ~include_prior_quality,
      "continuous_deviation_x_time", "continuous", FALSE,
      "relative_feedback_bin_x_time", "relative", FALSE,
      "relative_feedback_bin_x_time_plus_prior_quality", "relative", TRUE
    )

    if (!RUN_PRIOR_QUALITY_SENSITIVITY) {
      model_specs <- model_specs |>
        filter(!include_prior_quality)
    }

    for (j in seq_len(nrow(model_specs))) {
      model_spec <- model_specs[j, ]
      d_model <- d_outcome

      if (model_spec$model_type[[1]] == "relative") {
        d_model <- d_model |>
          filter(!is.na(feedback_bin))
      } else {
        d_model <- d_model |>
          filter(!is.na(feedback_value))
      }

      prior_quality_controls <- c(
        "prior_comment_length_log_z",
        "prior_connective_language_prob",
        "prior_lag_minutes"
      )
      prior_quality_controls <- prior_quality_controls[
        prior_quality_controls %in% names(d_model) &
          vapply(
            prior_quality_controls,
            function(column) any(!is.na(d_model[[column]])),
            logical(1)
          )
      ]

      required_columns <- c(
        outcome_var,
        "feedback_value",
        "author_subreddit_mean_prior_score_cube_root_z",
        "window_factor",
        "conversation_state",
        "post_score_log_z",
        "post_num_comments_log_z",
        "author"
      )

      include_comment_level <- spec$condition[[1]] != "nested_only"
      if (include_comment_level) {
        required_columns <- c(required_columns, "comment_level")
      }

      if (spec$include_length_control[[1]]) {
        required_columns <- c(required_columns, "comment_length_log_z")
      }

      if (model_spec$include_prior_quality[[1]]) {
        required_columns <- c(required_columns, prior_quality_controls)
      }

      d_model <- d_model[stats::complete.cases(d_model[, required_columns, drop = FALSE]), , drop = FALSE]
      d_model <- droplevels(d_model)

      if (family == "binomial" && length(unique(d_model[[outcome_var]])) < 2) {
        message_ts("Skipping no-variation binary outcome: ", outcome_id)
        next
      }

      if (nrow(d_model) < MIN_MODEL_ROWS) {
        message_ts("Skipping sparse model: ", baseline_sample, " | ", outcome_id)
        next
      }

      feedback_term <- if (model_spec$model_type[[1]] == "relative") {
        "feedback_bin * window_factor"
      } else {
        "feedback_value * window_factor"
      }

      formula <- make_formula(
        outcome_var = outcome_var,
        feedback_term = feedback_term,
        include_length_control = spec$include_length_control[[1]],
        include_comment_level = include_comment_level,
        include_prior_quality = model_spec$include_prior_quality[[1]],
        available_prior_quality_controls = prior_quality_controls
      )

      model_id <- safe_id(
        "cumulative_def1_prior_feedback",
        baseline_sample,
        outcome_id,
        model_spec$parameterization_id[[1]]
      )

      model <- fit_model_safe(formula, d_model, family, model_id)
      if (is.null(model)) next

      saveRDS(model, file.path(MODEL_DIR, paste0(model_id, ".rds")))

      model_counter <- model_counter + 1L
      model_tidy[[model_counter]] <- tidy_model_safe(model, model_id, family) |>
        mutate(
          baseline_sample = baseline_sample,
          outcome_id = outcome_id,
          outcome_label = outcome_label,
          parameterization_id = model_spec$parameterization_id[[1]],
          n_model_rows = nrow(d_model),
          n_model_authors = n_distinct(d_model$author),
          .after = "model_id"
        )

      model_glance[[model_counter]] <- glance_model_safe(model, model_id, family) |>
        mutate(
          baseline_sample = baseline_sample,
          outcome_id = outcome_id,
          outcome_label = outcome_label,
          parameterization_id = model_spec$parameterization_id[[1]],
          n_model_rows = nrow(d_model),
          n_model_authors = n_distinct(d_model$author),
          .after = "model_id"
        )

      formula_audit[[model_counter]] <- tibble(
        model_id = model_id,
        baseline_sample = baseline_sample,
        outcome_id = outcome_id,
        outcome_label = outcome_label,
        family = family,
        parameterization_id = model_spec$parameterization_id[[1]],
        formula = paste(deparse(formula), collapse = " "),
        n_model_rows = nrow(d_model),
        n_model_authors = n_distinct(d_model$author),
        random_effects = "(1 | author) only; pair random effect omitted because multi-only feedback rows have one row per sampled pair.",
        outcome_condition = spec$condition[[1]],
        source_status_requirement = spec$status_value[[1]],
        prior_quality_controls = paste(prior_quality_controls, collapse = " + ")
      )

      if (model_spec$model_type[[1]] == "relative") {
        relative_contrasts[[model_counter]] <- extract_relative_bin_contrasts(
          model = model,
          model_id = model_id,
          baseline_sample = baseline_sample,
          outcome_id = outcome_id,
          outcome_label = outcome_label,
          family = family,
          n_model_rows = nrow(d_model),
          n_authors = n_distinct(d_model$author)
        ) |>
          mutate(
            parameterization_id = model_spec$parameterization_id[[1]],
            .after = "model_id"
          )
      } else {
        trend_output <- extract_continuous_trends(
          model = model,
          model_id = model_id,
          baseline_sample = baseline_sample,
          outcome_id = outcome_id,
          outcome_label = outcome_label,
          family = family,
          n_model_rows = nrow(d_model),
          n_authors = n_distinct(d_model$author)
        )

        continuous_trends[[model_counter]] <- trend_output$trends |>
          mutate(
            parameterization_id = model_spec$parameterization_id[[1]],
            .after = "model_id"
          )

        continuous_time_tests[[model_counter]] <- trend_output$time_tests |>
          mutate(
            parameterization_id = model_spec$parameterization_id[[1]],
            .after = "model_id"
          )
      }

      rm(model, d_model)
      gc()
    }
  }
}



# ============================================================
# Additional prior-feedback benchmark models
#
# These are deliberately separate from the author-by-prior-subreddit
# relative-feedback models above. They classify the designated prior comment
# by (1) its raw Reddit score, (2) its raw-score position relative to the
# observed score distribution in its prior subreddit, or (3) its deterministic
# position among the 1,000 lowest/highest observed scored comments in that
# prior subreddit.
#
# Unlike author-relative models, these specifications do not condition on the
# author having earlier in-subreddit history. They include random intercepts
# for both author and prior subreddit.
# ============================================================

benchmark_tidy <- list()
benchmark_glance <- list()
benchmark_contrasts <- list()
benchmark_formula_audit <- list()
benchmark_readiness <- list()
benchmark_counter <- 0L

benchmark_specs <- tribble(
  ~feedback_family, ~run_model, ~bin_column, ~reference_level,
  ~lower_level, ~upper_level, ~lower_contrast_label, ~upper_contrast_label,
  "raw_prior_score_default",
  RUN_RAW_PRIOR_SCORE_CATEGORY_MODELS,
  "prior_score_raw_default_bin",
  "score_equal_1",
  "score_below_1",
  "score_above_1",
  "below_1_minus_score_equal_1",
  "above_1_minus_score_equal_1",

  "prior_score_relative_to_subreddit_mean_sd",
  RUN_SUBREDDIT_SD_PRIOR_SCORE_CATEGORY_MODELS,
  "prior_score_subreddit_sd_bin",
  "within_one_sd_of_subreddit_mean",
  "one_sd_below_subreddit_mean",
  "one_sd_above_subreddit_mean",
  "one_sd_below_subreddit_mean_minus_within_one_sd",
  "one_sd_above_subreddit_mean_minus_within_one_sd",

  "prior_score_subreddit_extreme_1000",
  RUN_SUBREDDIT_EXTREME_1000_PRIOR_SCORE_CATEGORY_MODELS,
  "prior_score_subreddit_extreme_1000_bin",
  "middle_score",
  "lowest_1000_in_subreddit",
  "highest_1000_in_subreddit",
  "lowest_1000_minus_middle_score",
  "highest_1000_minus_middle_score"
)

benchmark_model_specs <- tribble(
  ~parameterization_id, ~include_prior_quality,
  "benchmark_bin_x_time", FALSE,
  "benchmark_bin_x_time_plus_prior_quality", TRUE
)

for (b_i in seq_len(nrow(benchmark_specs))) {
  benchmark_spec <- benchmark_specs[b_i, ]

  if (!isTRUE(benchmark_spec$run_model[[1]])) next

  bin_column <- benchmark_spec$bin_column[[1]]

  if (!bin_column %in% names(model_df)) {
    stop(
      "Benchmark predictor is unavailable in model_df: ", bin_column,
      "."
    )
  }

  base_benchmark_data <- model_df |>
    filter(
      !is.na(.data[[bin_column]]),
      !is.na(prior_subreddit),
      nzchar(prior_subreddit)
    ) |>
    mutate(
      feedback_bin = factor(
        as.character(.data[[bin_column]]),
        levels = c(
          benchmark_spec$reference_level[[1]],
          benchmark_spec$lower_level[[1]],
          benchmark_spec$upper_level[[1]]
        )
      )
    ) |>
    filter(!is.na(feedback_bin))

  for (i in seq_len(nrow(outcome_specs))) {
    spec <- outcome_specs[i, ]
    outcome_var <- spec$outcome_var[[1]]
    outcome_id <- spec$outcome_id[[1]]
    family <- spec$family[[1]]
    outcome_label <- spec$outcome_label[[1]]

    d_outcome <- base_benchmark_data

    if (spec$condition[[1]] == "nested_only") {
      d_outcome <- d_outcome |>
        filter(comment_level == "child_comment")
    }

    if (spec$condition[[1]] == "active_one_hour") {
      d_outcome <- d_outcome |>
        filter(commented_anywhere_within_one_hour %in% TRUE)
    }

    if (nzchar(spec$status_var[[1]])) {
      status_column <- spec$status_var[[1]]
      status_value <- spec$status_value[[1]]
      d_outcome <- d_outcome |>
        filter(.data[[status_column]] == status_value)
    }

    d_outcome <- d_outcome |>
      filter(!is.na(.data[[outcome_var]]))

    if (family == "binomial") {
      d_outcome <- d_outcome |>
        filter(.data[[outcome_var]] %in% c(0, 1))
    }

    benchmark_readiness[[length(benchmark_readiness) + 1L]] <- tibble(
      feedback_family = benchmark_spec$feedback_family[[1]],
      outcome_id = outcome_id,
      outcome_label = outcome_label,
      family = family,
      n_rows_after_outcome_filter = nrow(d_outcome),
      n_authors_after_outcome_filter = n_distinct(d_outcome$author),
      n_prior_subreddits_after_outcome_filter =
        n_distinct(d_outcome$prior_subreddit),
      n_reference = sum(
        d_outcome$feedback_bin == benchmark_spec$reference_level[[1]],
        na.rm = TRUE
      ),
      n_lower = sum(
        d_outcome$feedback_bin == benchmark_spec$lower_level[[1]],
        na.rm = TRUE
      ),
      n_upper = sum(
        d_outcome$feedback_bin == benchmark_spec$upper_level[[1]],
        na.rm = TRUE
      ),
      n_outcome_one = if (family == "binomial") {
        sum(d_outcome[[outcome_var]] == 1, na.rm = TRUE)
      } else {
        NA_integer_
      },
      n_outcome_zero = if (family == "binomial") {
        sum(d_outcome[[outcome_var]] == 0, na.rm = TRUE)
      } else {
        NA_integer_
      }
    )

    if (nrow(d_outcome) < MIN_MODEL_ROWS) {
      message_ts(
        "Skipping sparse benchmark outcome: ",
        benchmark_spec$feedback_family[[1]],
        " | ",
        outcome_id
      )
      next
    }

    for (j in seq_len(nrow(benchmark_model_specs))) {
      model_spec <- benchmark_model_specs[j, ]
      d_model <- d_outcome

      prior_quality_controls <- c(
        "prior_comment_length_log_z",
        "prior_connective_language_prob",
        "prior_lag_minutes"
      )
      prior_quality_controls <- prior_quality_controls[
        prior_quality_controls %in% names(d_model) &
          vapply(
            prior_quality_controls,
            function(column) any(!is.na(d_model[[column]])),
            logical(1)
          )
      ]

      required_columns <- c(
        outcome_var,
        "feedback_bin",
        "window_factor",
        "conversation_state",
        "prior_subreddit",
        "post_score_log_z",
        "post_num_comments_log_z",
        "author"
      )

      include_comment_level <- spec$condition[[1]] != "nested_only"
      if (include_comment_level) {
        required_columns <- c(required_columns, "comment_level")
      }

      if (spec$include_length_control[[1]]) {
        required_columns <- c(required_columns, "comment_length_log_z")
      }

      if (model_spec$include_prior_quality[[1]]) {
        required_columns <- c(required_columns, prior_quality_controls)
      }

      d_model <- d_model[
        stats::complete.cases(d_model[, required_columns, drop = FALSE]),
        ,
        drop = FALSE
      ]
      d_model <- droplevels(d_model)

      required_feedback_levels <- c(
        benchmark_spec$reference_level[[1]],
        benchmark_spec$lower_level[[1]],
        benchmark_spec$upper_level[[1]]
      )
      observed_feedback_levels <- unique(as.character(d_model$feedback_bin))

      if (!all(required_feedback_levels %in% observed_feedback_levels)) {
        message_ts(
          "Skipping benchmark model with missing feedback category: ",
          benchmark_spec$feedback_family[[1]],
          " | ",
          outcome_id
        )
        next
      }

      if (family == "binomial" && length(unique(d_model[[outcome_var]])) < 2) {
        message_ts(
          "Skipping no-variation benchmark binary outcome: ",
          benchmark_spec$feedback_family[[1]],
          " | ",
          outcome_id
        )
        next
      }

      if (nrow(d_model) < MIN_MODEL_ROWS) {
        message_ts(
          "Skipping sparse benchmark model: ",
          benchmark_spec$feedback_family[[1]],
          " | ",
          outcome_id
        )
        next
      }

      formula <- make_subreddit_benchmark_formula(
        outcome_var = outcome_var,
        include_length_control = spec$include_length_control[[1]],
        include_comment_level = include_comment_level,
        include_prior_quality = model_spec$include_prior_quality[[1]],
        available_prior_quality_controls = prior_quality_controls
      )

      model_id <- safe_id(
        "cumulative_def1_prior_feedback_benchmark",
        benchmark_spec$feedback_family[[1]],
        outcome_id,
        model_spec$parameterization_id[[1]]
      )

      model <- fit_model_safe(formula, d_model, family, model_id)
      if (is.null(model)) next

      saveRDS(model, file.path(MODEL_DIR, paste0(model_id, ".rds")))

      benchmark_counter <- benchmark_counter + 1L

      benchmark_tidy[[benchmark_counter]] <- tidy_model_safe(
        model, model_id, family
      ) |>
        mutate(
          feedback_family = benchmark_spec$feedback_family[[1]],
          outcome_id = outcome_id,
          outcome_label = outcome_label,
          parameterization_id = model_spec$parameterization_id[[1]],
          feedback_reference_level = benchmark_spec$reference_level[[1]],
          feedback_lower_level = benchmark_spec$lower_level[[1]],
          feedback_upper_level = benchmark_spec$upper_level[[1]],
          n_model_rows = nrow(d_model),
          n_model_authors = n_distinct(d_model$author),
          n_model_prior_subreddits = n_distinct(d_model$prior_subreddit),
          .after = "model_id"
        )

      benchmark_glance[[benchmark_counter]] <- glance_model_safe(
        model, model_id, family
      ) |>
        mutate(
          feedback_family = benchmark_spec$feedback_family[[1]],
          outcome_id = outcome_id,
          outcome_label = outcome_label,
          parameterization_id = model_spec$parameterization_id[[1]],
          feedback_reference_level = benchmark_spec$reference_level[[1]],
          feedback_lower_level = benchmark_spec$lower_level[[1]],
          feedback_upper_level = benchmark_spec$upper_level[[1]],
          n_model_rows = nrow(d_model),
          n_model_authors = n_distinct(d_model$author),
          n_model_prior_subreddits = n_distinct(d_model$prior_subreddit),
          .after = "model_id"
        )

      benchmark_formula_audit[[benchmark_counter]] <- tibble(
        model_id = model_id,
        feedback_family = benchmark_spec$feedback_family[[1]],
        outcome_id = outcome_id,
        outcome_label = outcome_label,
        family = family,
        parameterization_id = model_spec$parameterization_id[[1]],
        formula = paste(deparse(formula), collapse = " "),
        n_model_rows = nrow(d_model),
        n_model_authors = n_distinct(d_model$author),
        n_model_prior_subreddits = n_distinct(d_model$prior_subreddit),
        random_effects =
          "(1 | author) + (1 | prior_subreddit); pair random effect omitted because multi-only feedback rows have one row per sampled pair.",
        outcome_condition = spec$condition[[1]],
        source_status_requirement = spec$status_value[[1]],
        prior_quality_controls = paste(prior_quality_controls, collapse = " + ")
      )

      benchmark_contrasts[[benchmark_counter]] <- extract_benchmark_bin_contrasts(
        model = model,
        model_id = model_id,
        feedback_family = benchmark_spec$feedback_family[[1]],
        outcome_id = outcome_id,
        outcome_label = outcome_label,
        family = family,
        n_model_rows = nrow(d_model),
        n_authors = n_distinct(d_model$author),
        n_prior_subreddits = n_distinct(d_model$prior_subreddit),
        lower_contrast_label = benchmark_spec$lower_contrast_label[[1]],
        upper_contrast_label = benchmark_spec$upper_contrast_label[[1]]
      ) |>
        mutate(
          parameterization_id = model_spec$parameterization_id[[1]],
          .after = "model_id"
        )

      rm(model, d_model)
      gc()
    }
  }
}

benchmark_tidy_df <- bind_rows(benchmark_tidy)
benchmark_glance_df <- bind_rows(benchmark_glance)
benchmark_contrasts_df <- bind_rows(benchmark_contrasts)
benchmark_formula_audit_df <- bind_rows(benchmark_formula_audit)
benchmark_readiness_df <- bind_rows(benchmark_readiness)


model_tidy_df <- bind_rows(model_tidy)
model_glance_df <- bind_rows(model_glance)
relative_contrasts_df <- bind_rows(relative_contrasts)
continuous_trends_df <- bind_rows(continuous_trends)
continuous_time_tests_df <- bind_rows(continuous_time_tests)
formula_audit_df <- bind_rows(formula_audit)
readiness_df <- bind_rows(readiness_rows)

if (nrow(model_tidy_df) == 0) {
  stop(
    "No prior-feedback models were fitted. Inspect source availability and ",
    "prior-feedback baseline support."
  )
}

write_csv_if_nonempty(
  model_tidy_df,
  "cumulative_def1_prior_feedback_models_tidy.csv"
)
write_csv_if_nonempty(
  model_glance_df,
  "cumulative_def1_prior_feedback_models_glance.csv"
)
write_csv_if_nonempty(
  relative_contrasts_df,
  "cumulative_def1_prior_feedback_relative_bin_contrasts_raw.csv"
)
write_csv_if_nonempty(
  continuous_trends_df,
  "cumulative_def1_prior_feedback_continuous_trends_raw.csv"
)
write_csv_if_nonempty(
  continuous_time_tests_df,
  "cumulative_def1_prior_feedback_continuous_time_tests_raw.csv"
)
write_csv_if_nonempty(
  formula_audit_df,
  "cumulative_def1_prior_feedback_formula_audit.csv",
  AUDIT_DIR
)
write_csv_if_nonempty(
  readiness_df,
  "cumulative_def1_prior_feedback_outcome_readiness.csv",
  AUDIT_DIR
)


write_csv_if_nonempty(
  benchmark_tidy_df,
  "cumulative_def1_prior_feedback_benchmark_models_tidy.csv"
)
write_csv_if_nonempty(
  benchmark_glance_df,
  "cumulative_def1_prior_feedback_benchmark_models_glance.csv"
)
write_csv_if_nonempty(
  benchmark_contrasts_df,
  "cumulative_def1_prior_feedback_benchmark_bin_contrasts_raw.csv"
)
write_csv_if_nonempty(
  benchmark_formula_audit_df,
  "cumulative_def1_prior_feedback_benchmark_formula_audit.csv",
  AUDIT_DIR
)
write_csv_if_nonempty(
  benchmark_readiness_df,
  "cumulative_def1_prior_feedback_benchmark_outcome_readiness.csv",
  AUDIT_DIR
)

output_index <- tibble(
  file = c(
    "cumulative_def1_prior_feedback_models_tidy.csv",
    "cumulative_def1_prior_feedback_models_glance.csv",
    "cumulative_def1_prior_feedback_relative_bin_contrasts_raw.csv",
    "cumulative_def1_prior_feedback_continuous_trends_raw.csv",
    "cumulative_def1_prior_feedback_continuous_time_tests_raw.csv",
    "cumulative_def1_prior_feedback_benchmark_models_tidy.csv",
    "cumulative_def1_prior_feedback_benchmark_models_glance.csv",
    "cumulative_def1_prior_feedback_benchmark_bin_contrasts_raw.csv",
    "design_audit/cumulative_def1_prior_feedback_formula_audit.csv",
    "design_audit/cumulative_def1_prior_feedback_outcome_readiness.csv",
    "design_audit/cumulative_def1_prior_feedback_benchmark_formula_audit.csv",
    "design_audit/cumulative_def1_prior_feedback_benchmark_outcome_readiness.csv",
    "design_audit/prior_feedback_source_availability.csv"
  ),
  purpose = c(
    "Fixed-effect coefficients and odds ratios for the author-relative feedback models.",
    "Model fit diagnostics and sample sizes for the author-relative feedback models.",
    "Unadjusted marginal worse/better-than-typical author-relative contrasts by time bin.",
    "Within-author-subreddit feedback slopes by time bin.",
    "Unadjusted pairwise time-bin slope comparisons.",
    "Fixed-effect coefficients and odds ratios for raw-score and subreddit-benchmark feedback models.",
    "Model fit diagnostics and sample sizes for the raw-score and subreddit-benchmark feedback models.",
    "Marginal category contrasts by time bin for raw, mean-plus-or-minus-SD, and extreme-1,000 feedback categories.",
    "Exact formulas, sample sizes, and control sets for author-relative models.",
    "Outcome-specific support after score-status and conditioning filters for author-relative models.",
    "Exact formulas, sample sizes, and control sets for raw-score and subreddit-benchmark models.",
    "Outcome-specific support and category counts for raw-score and subreddit-benchmark models.",
    "Availability of BigQuery feature and annotation sources."
  )
)
write_csv_if_nonempty(
  output_index,
  "cumulative_def1_prior_feedback_output_index.csv"
)

message_ts("Done. Outputs written to: ", OUT_DIR)
