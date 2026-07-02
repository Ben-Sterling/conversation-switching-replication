# ============================================================
# 008b_plot_cumulative_def1_state_only_category_tests_WITH_AUXILIARY_DVS.R
#
# Purpose:
# Plot all enabled cumulative Definition 1, state-only mixed models:
#   - core outcomes (karma, commented again, length),
#   - SentenceBERT outcomes,
#   - OpenAI toxicity,
#   - auxiliary outcomes (connective P > .50, connective P > .70, URL presence).
#
# The original core P > .50 connective model is intentionally superseded in
# this plotting suite by the auxiliary P > .50 model. This makes the P > .50
# and P > .70 visuals exactly comparable: same outcome join, status filter,
# model formula, and narrow state-only fitting module.
#
# Outputs:
#   1. State-effect figures for every enabled outcome.
#   2. Tukey-adjusted direct category-difference figures for every outcome.
#   3. A threshold-overlay figure for connective P > .50 vs P > .70.
#   4. A direct descriptive OR(.70)/OR(.50) threshold-change figure.
#
# Threshold-change plots intentionally do NOT attach a p value or CI to the
# .70-versus-.50 change: the DVs are nested and models share observations.
# ============================================================

# ============================================================
# 0. Packages
# ============================================================

required_packages <- c(
  "tidyverse",
  "readr",
  "stringr",
  "forcats",
  "scales",
  "emmeans"
)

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
# This plotting module reads local model outputs and does not query BigQuery.
source("R/lib/config.R")
source("R/lib/paths.R")

CFG <- cs_load_config(require_live_values = FALSE)
PATHS <- cs_paths(CFG, create = TRUE)

RUN_ID <- cs_require_string(CFG, "run.run_id")

ANALYSIS_DEFINITION <- "cumulative_def1_lookback"
COMPARISON_IMPLEMENTATION <- "cumulative_lookback"
MULTI_DEFINITION <- "def1_cumulative_exclusive_singleton"
PARAMETERIZATION <- "conversation_state_only"

PLOT_CORE_OUTCOMES <- TRUE
PLOT_SBERT_OUTCOMES <- TRUE
PLOT_OPENAI_TOXICITY <- TRUE
PLOT_AUXILIARY_DVS <- TRUE
PLOT_CONNECTIVE_THRESHOLD_SENSITIVITY <- TRUE

WINDOW_LEVELS <- c("0-5m", "5-10m", "10-15m")

STATE_LEVELS <- c(
  "single_conversation",
  "multi_after_same_target_thread",
  "multi_after_different_political",
  "multi_after_nonpolitical"
)

STATE_CONTRAST_ORDER <- c(
  "same_target_thread_multi_minus_single",
  "different_political_multi_minus_single",
  "nonpolitical_multi_minus_single"
)

PAIRWISE_LABEL_LEVELS <- c(
  "Same target − different political",
  "Same target − nonpolitical",
  "Different political − nonpolitical"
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

# The first three are the nonduplicated core outcomes. The auxiliary .50
# connective model replaces the original core connective model in this suite.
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
  "Scored connective-language anchors; re-fit in the auxiliary-DV module.",

  "connective_language_threshold_070", "auxiliary",
  "cumulative_def1_auxiliary_dv_state_only", "binomial",
  "Current connective language (classifier probability > 0.70)",
  "Same auxiliary-DV module and anchor set as the P > 0.50 connective model.",

  "url_presence", "auxiliary",
  "cumulative_def1_auxiliary_dv_state_only", "binomial",
  "URL present in raw current-comment body",
  "Anchors with raw text available for URL classification."
)

OUTCOME_REGISTRY <- OUTCOME_REGISTRY |>
  filter(
    (model_source != "core" | PLOT_CORE_OUTCOMES),
    (model_source != "sbert" | PLOT_SBERT_OUTCOMES),
    (model_source != "toxicity" | PLOT_OPENAI_TOXICITY),
    (model_source != "auxiliary" | PLOT_AUXILIARY_DVS)
  )

if (nrow(OUTCOME_REGISTRY) == 0) {
  stop("No outcome modules are enabled. Set at least one PLOT_* flag to TRUE.")
}

# ============================================================
# 2. Paths and generic helpers
# ============================================================

MODEL_OUT_DIR <- file.path(
  PATHS$run_root,
  "switching_models_legacy_def1_vs_cumulative_def1"
)
MODEL_DIR <- file.path(MODEL_OUT_DIR, "models")
AUXILIARY_MODEL_DIR <- file.path(MODEL_DIR, "auxiliary_dvs")
AUDIT_DIR <- file.path(MODEL_OUT_DIR, "design_audit")

VIS_DIR <- file.path(
  MODEL_OUT_DIR,
  "model_visualizations_cumulative_def1_state_only_category_tests"
)
TABLE_DIR <- file.path(VIS_DIR, "tables")
dir.create(VIS_DIR, recursive = TRUE, showWarnings = FALSE)
dir.create(TABLE_DIR, recursive = TRUE, showWarnings = FALSE)

FIG_DPI <- 300

message_ts <- function(...) {
  message(format(Sys.time(), "%Y-%m-%d %H:%M:%S"), " | ", ...)
}

read_required_csv <- function(path, description) {
  if (!file.exists(path)) {
    stop(
      "Missing ", description, ": ", path,
      "\nRun the corresponding state-only model module before plotting, or disable its PLOT_* flag."
    )
  }
  message_ts("Reading: ", path)
  readr::read_csv(path, show_col_types = FALSE)
}

write_table <- function(data, filename) {
  if (is.null(data) || nrow(data) == 0) {
    message_ts("Skipping empty table: ", filename)
    return(invisible(NULL))
  }
  path <- file.path(TABLE_DIR, filename)
  readr::write_csv(data, path)
  message_ts("Wrote table: ", path)
  invisible(path)
}

save_plot <- function(plot, filename, width, height) {
  png_path <- file.path(VIS_DIR, paste0(filename, ".png"))
  pdf_path <- file.path(VIS_DIR, paste0(filename, ".pdf"))
  ggplot2::ggsave(png_path, plot, width = width, height = height, dpi = FIG_DPI)
  ggplot2::ggsave(pdf_path, plot, width = width, height = height)
  message_ts("Wrote plot: ", png_path)
  invisible(png_path)
}

theme_model <- function(base_size = 10.5) {
  ggplot2::theme_minimal(base_size = base_size) +
    ggplot2::theme(
      panel.grid.minor = element_blank(),
      panel.grid.major.y = element_blank(),
      plot.title.position = "plot",
      plot.caption.position = "plot",
      strip.text = element_text(face = "bold", size = 8.8),
      axis.text.x = element_text(size = 8.4),
      plot.subtitle = element_text(size = 8.2),
      plot.caption = element_text(size = 7.6, hjust = 0)
    )
}

make_stub <- function(x) {
  x |>
    tolower() |>
    stringr::str_replace_all("[^a-z0-9]+", "_") |>
    stringr::str_replace_all("^_|_$", "")
}

ensure_column <- function(data, column, value = NA) {
  if (!column %in% names(data)) data[[column]] <- value
  data
}

first_existing_column <- function(data, candidates) {
  matches <- candidates[candidates %in% names(data)]
  if (length(matches) == 0) return(NULL)
  matches[[1]]
}

get_numeric_column <- function(data, candidates) {
  column <- first_existing_column(data, candidates)
  if (is.null(column)) return(rep(NA_real_, nrow(data)))
  suppressWarnings(as.numeric(data[[column]]))
}

first_nonmissing <- function(x, default = NA_character_) {
  values <- x[!is.na(x) & x != ""]
  if (length(values) == 0) return(default)
  values[[1]]
}

format_p <- function(p) {
  dplyr::case_when(
    is.na(p) ~ "p = NA",
    p < .001 ~ "p < .001",
    TRUE ~ paste0("p = ", scales::number(p, accuracy = .001))
  )
}

format_pairwise_effect <- function(value, family) {
  ifelse(
    family == "binomial",
    paste0("OR ratio = ", scales::number(value, accuracy = .001)),
    paste0("Δ = ", scales::number(value, accuracy = .001))
  )
}

pretty_state_contrast <- function(x) {
  dplyr::recode(
    as.character(x),
    same_target_thread_multi_minus_single = "Same target\nother thread",
    different_political_multi_minus_single = "Different\npolitical",
    nonpolitical_multi_minus_single = "Nonpolitical",
    .default = as.character(x)
  )
}

pairwise_key <- function(x) {
  dplyr::case_when(
    stringr::str_detect(x, "same_target_thread.*different_political") ~ "same_vs_different",
    stringr::str_detect(x, "same_target_thread.*nonpolitical") ~ "same_vs_nonpolitical",
    stringr::str_detect(x, "different_political.*nonpolitical") ~ "different_vs_nonpolitical",
    TRUE ~ as.character(x)
  )
}

pretty_pairwise_contrast <- function(x) {
  dplyr::recode(
    pairwise_key(x),
    same_vs_different = "Same target − different political",
    same_vs_nonpolitical = "Same target − nonpolitical",
    different_vs_nonpolitical = "Different political − nonpolitical",
    .default = as.character(x)
  )
}

safe_model_id <- function(...) {
  paste(..., sep = "__") |>
    stringr::str_replace_all("[^A-Za-z0-9_\\-]+", "_")
}

model_id_for <- function(model_source, window_label, outcome_id) {
  switch(
    model_source,
    core = safe_model_id(
      "switching", "legacy_formula_replication", ANALYSIS_DEFINITION,
      window_label, PARAMETERIZATION, outcome_id
    ),
    sbert = safe_model_id(
      "cumulative_def1_sentencebert_state_only", window_label, outcome_id
    ),
    toxicity = safe_model_id(
      "cumulative_def1_openai_toxicity_state_only", window_label, outcome_id
    ),
    auxiliary = safe_model_id(
      "cumulative_def1_auxiliary_dv_state_only", window_label, outcome_id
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

axis_title <- function(outcome_id, family, pairwise = FALSE) {
  if (pairwise) {
    return(
      ifelse(
        family == "binomial",
        "Ratio of category-specific multi-versus-single odds ratios",
        "Difference between category-specific multi-minus-single effects"
      )
    )
  }

  dplyr::case_when(
    outcome_id == "comment_karma_cube_root" ~
      "Adjusted multi-minus-single difference\nin current karma (cube-root score)",
    outcome_id == "commented_again" ~
      "Adjusted odds ratio for commenting again\n(multi conversation versus single conversation)",
    outcome_id == "comment_length_log_z" ~
      "Adjusted multi-minus-single difference\nin current comment length (log z-score)",
    outcome_id == "post_topic_relevance_cosine_similarity" ~
      "Adjusted multi-minus-single difference\nin post-topic cosine similarity",
    outcome_id == "direct_parent_responsiveness_cosine_similarity" ~
      "Adjusted multi-minus-single difference\nin direct-parent cosine similarity",
    outcome_id == "openai_toxicity_binary" ~
      "Adjusted odds ratio for toxic-comment annotation\n(multi conversation versus single conversation)",
    outcome_id == "connective_language_threshold_050" ~
      "Adjusted odds ratio for connective language\n(classifier probability > 0.50; multi versus single)",
    outcome_id == "connective_language_threshold_070" ~
      "Adjusted odds ratio for connective language\n(classifier probability > 0.70; multi versus single)",
    outcome_id == "url_presence" ~
      "Adjusted odds ratio for URL presence\n(multi conversation versus single conversation)",
    family == "binomial" ~ "Adjusted odds ratio (multi versus single)",
    TRUE ~ "Adjusted model contrast"
  )
}

common_y_limits <- function(ci_low, ci_high, reference, reserve_annotation = FALSE) {
  lower_observed <- min(c(ci_low, reference), na.rm = TRUE)
  upper_observed <- max(c(ci_high, reference), na.rm = TRUE)

  if (!is.finite(lower_observed) || !is.finite(upper_observed)) {
    return(c(-1, 1))
  }

  span <- upper_observed - lower_observed
  if (!is.finite(span) || span <= 0) {
    span <- max(abs(c(lower_observed, upper_observed, reference)), 1) * 0.20
  }

  lower_padding <- if (reserve_annotation) 0.62 else 0.10
  lower <- lower_observed - lower_padding * span
  upper <- upper_observed + 0.15 * span

  if (identical(reference, 1) && lower_observed > 0) lower <- max(0.01, lower)

  c(lower, upper)
}

# ============================================================
# 3. Read contrast and formula-audit outputs
# ============================================================

core_contrasts <- tibble()
core_formula_audit <- tibble()
if (PLOT_CORE_OUTCOMES) {
  core_contrasts <- read_required_csv(
    file.path(MODEL_OUT_DIR, "switching_contrasts.csv"),
    "core 007b switching contrasts"
  ) |>
    mutate(model_source = "core")

  core_formula_audit <- read_required_csv(
    file.path(AUDIT_DIR, "switching_formula_audit.csv"),
    "core 007b switching formula audit"
  ) |>
    mutate(model_source = "core")
}

sbert_contrasts <- tibble()
sbert_formula_audit <- tibble()
if (PLOT_SBERT_OUTCOMES) {
  sbert_contrasts <- read_required_csv(
    file.path(MODEL_OUT_DIR, "cumulative_def1_sentencebert_state_only_contrasts.csv"),
    "SentenceBERT state-only contrasts"
  ) |>
    mutate(model_source = "sbert")

  sbert_formula_audit <- read_required_csv(
    file.path(AUDIT_DIR, "cumulative_def1_sentencebert_state_only_formula_audit.csv"),
    "SentenceBERT state-only formula audit"
  ) |>
    mutate(model_source = "sbert")
}

toxicity_contrasts <- tibble()
toxicity_formula_audit <- tibble()
if (PLOT_OPENAI_TOXICITY) {
  toxicity_contrasts <- read_required_csv(
    file.path(MODEL_OUT_DIR, "cumulative_def1_openai_toxicity_state_only_contrasts.csv"),
    "OpenAI toxicity state-only contrasts"
  ) |>
    mutate(model_source = "toxicity")

  toxicity_formula_audit <- read_required_csv(
    file.path(AUDIT_DIR, "cumulative_def1_openai_toxicity_state_only_formula_audit.csv"),
    "OpenAI toxicity state-only formula audit"
  ) |>
    mutate(model_source = "toxicity")
}

auxiliary_contrasts <- tibble()
auxiliary_formula_audit <- tibble()
if (PLOT_AUXILIARY_DVS) {
  auxiliary_contrasts <- read_required_csv(
    file.path(MODEL_OUT_DIR, "cumulative_def1_auxiliary_dv_state_only_contrasts.csv"),
    "auxiliary-DV state-only contrasts"
  ) |>
    mutate(model_source = "auxiliary")

  auxiliary_formula_audit <- read_required_csv(
    file.path(AUDIT_DIR, "cumulative_def1_auxiliary_dv_state_only_formula_audit.csv"),
    "auxiliary-DV state-only formula audit"
  ) |>
    mutate(model_source = "auxiliary")
}

all_contrasts_raw <- bind_rows(
  core_contrasts,
  sbert_contrasts,
  toxicity_contrasts,
  auxiliary_contrasts
) |>
  ensure_column("n_complete_outcome_pairs", NA_real_) |>
  ensure_column("n_model_rows", NA_real_) |>
  ensure_column("n_model_pairs", NA_real_) |>
  ensure_column("family", NA_character_) |>
  ensure_column("parameterization_id", NA_character_)

all_contrasts_raw$plot_conf_low_raw <- get_numeric_column(
  all_contrasts_raw,
  c("conf.low", "lower.CL", "asymp.LCL")
)
all_contrasts_raw$plot_conf_high_raw <- get_numeric_column(
  all_contrasts_raw,
  c("conf.high", "upper.CL", "asymp.UCL")
)

all_formula_audit_raw <- bind_rows(
  core_formula_audit,
  sbert_formula_audit,
  toxicity_formula_audit,
  auxiliary_formula_audit
) |>
  ensure_column("formula", NA_character_) |>
  ensure_column("parameterization_id", NA_character_)

# ============================================================
# 4. Standardize state effects and formula catalog
# ============================================================

state_effects <- all_contrasts_raw |>
  inner_join(
    OUTCOME_REGISTRY |>
      select(
        outcome_id,
        model_source,
        model_family_expected = model_family,
        family_expected = family,
        outcome_label,
        sample_note
      ),
    by = c("outcome_id", "model_source")
  ) |>
  filter(
    analysis_definition == ANALYSIS_DEFINITION,
    comparison_implementation == COMPARISON_IMPLEMENTATION,
    multi_definition == MULTI_DEFINITION,
    model_family == model_family_expected,
    parameterization_id == PARAMETERIZATION,
    contrast_type == "state_multi_minus_single",
    contrast %in% STATE_CONTRAST_ORDER
  ) |>
  mutate(
    family = dplyr::coalesce(as.character(family), family_expected),
    window_label = factor(as.character(window_label), levels = WINDOW_LEVELS),
    contrast = factor(as.character(contrast), levels = STATE_CONTRAST_ORDER),
    category_label = factor(
      pretty_state_contrast(contrast),
      levels = pretty_state_contrast(STATE_CONTRAST_ORDER)
    ),
    estimate = suppressWarnings(as.numeric(estimate)),
    conf.low = suppressWarnings(as.numeric(plot_conf_low_raw)),
    conf.high = suppressWarnings(as.numeric(plot_conf_high_raw)),
    n_model_rows = suppressWarnings(as.numeric(n_model_rows)),
    n_model_pairs = suppressWarnings(as.numeric(n_model_pairs)),
    n_complete_outcome_pairs = suppressWarnings(as.numeric(n_complete_outcome_pairs)),
    plot_estimate = if_else(family == "binomial", exp(estimate), estimate),
    plot_ci_low = if_else(family == "binomial", exp(conf.low), conf.low),
    plot_ci_high = if_else(family == "binomial", exp(conf.high), conf.high),
    reference_value = if_else(family == "binomial", 1, 0)
  )

if (nrow(state_effects) == 0) {
  stop(
    "No cumulative Def. 1 state-only outcome contrasts were found after filtering. ",
    "Confirm that the enabled model modules wrote their CSV outputs."
  )
}

expected_effect_rows <-
  nrow(OUTCOME_REGISTRY) * length(WINDOW_LEVELS) * length(STATE_CONTRAST_ORDER)
if (nrow(state_effects) != expected_effect_rows) {
  missing_cells <- tidyr::expand_grid(
    outcome_id = OUTCOME_REGISTRY$outcome_id,
    window_label = WINDOW_LEVELS,
    contrast = STATE_CONTRAST_ORDER
  ) |>
    anti_join(
      state_effects |>
        transmute(
          outcome_id,
          window_label = as.character(window_label),
          contrast = as.character(contrast)
        ),
      by = c("outcome_id", "window_label", "contrast")
    )

  warning(
    "Some enabled outcome × time-bin × category effects are missing. ",
    "Incomplete outcomes will be skipped. Missing cells:\n",
    paste(capture.output(print(missing_cells, n = Inf)), collapse = "\n")
  )
}

formula_catalog <- all_formula_audit_raw |>
  inner_join(
    OUTCOME_REGISTRY |>
      select(outcome_id, model_source, model_family_expected = model_family),
    by = c("outcome_id", "model_source")
  ) |>
  filter(
    analysis_definition == ANALYSIS_DEFINITION,
    comparison_implementation == COMPARISON_IMPLEMENTATION,
    multi_definition == MULTI_DEFINITION,
    model_family == model_family_expected,
    parameterization_id == PARAMETERIZATION
  ) |>
  group_by(outcome_id) |>
  summarise(
    formula = first_nonmissing(formula, "Formula unavailable in model audit."),
    .groups = "drop"
  ) |>
  mutate(formula = stringr::str_wrap(stringr::str_squish(formula), width = 155))

# ============================================================
# 5. Recompute Tukey and omnibus category tests from saved fits
# ============================================================

extract_pairwise_and_omnibus_tests <- function(registry_row, window_value) {
  outcome_id <- registry_row$outcome_id[[1]]
  model_source <- registry_row$model_source[[1]]
  model_family <- registry_row$model_family[[1]]
  family <- registry_row$family[[1]]

  model_id <- model_id_for(model_source, window_value, outcome_id)
  model_path <- model_path_for(model_source, window_value, outcome_id)

  if (!file.exists(model_path)) {
    message_ts("Missing saved model, skipping category tests: ", model_path)
    return(list(pairwise = tibble(), omnibus = tibble()))
  }

  message_ts("Reading saved model for category tests: ", model_id)
  model <- readRDS(model_path)

  emm <- tryCatch(
    emmeans::emmeans(model, ~ conversation_state, weights = "proportional"),
    error = function(e) {
      message_ts("FAILED emmeans: ", model_id, " | ", conditionMessage(e))
      NULL
    }
  )
  if (is.null(emm)) return(list(pairwise = tibble(), omnibus = tibble()))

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
        family = family,
        contrast = as.character(contrast),
        estimate = get_numeric_column(pairwise_raw, c("estimate")),
        std.error = get_numeric_column(pairwise_raw, c("SE", "std.error")),
        df = get_numeric_column(pairwise_raw, c("df")),
        statistic = get_numeric_column(pairwise_raw, c("t.ratio", "z.ratio")),
        conf.low = get_numeric_column(pairwise_raw, c("lower.CL", "asymp.LCL", "conf.low")),
        conf.high = get_numeric_column(pairwise_raw, c("upper.CL", "asymp.UCL", "conf.high")),
        p.value_tukey = get_numeric_column(pairwise_raw, c("p.value")),
        odds_ratio_ratio = if_else(family == "binomial", exp(estimate), NA_real_),
        odds_ratio_ratio_conf.low = if_else(family == "binomial", exp(conf.low), NA_real_),
        odds_ratio_ratio_conf.high = if_else(family == "binomial", exp(conf.high), NA_real_),
        p_adjustment = "Tukey, three pairwise category comparisons within outcome × lag bin"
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
        family = family,
        null_hypothesis = "same-target = different-political = nonpolitical multi-minus-single effects",
        n_category_effects_tested = 3L,
        numerator_df = get_numeric_column(omnibus_raw, c("df1", "num.df")),
        denominator_df = get_numeric_column(omnibus_raw, c("df2", "den.df", "df")),
        F_ratio = get_numeric_column(omnibus_raw, c("F.ratio")),
        chi_square = get_numeric_column(omnibus_raw, c("Chisq", "chisq")),
        p.value = get_numeric_column(omnibus_raw, c("p.value")),
        test_description = "Joint two-df test that the three category-specific multi-minus-single effects are equal."
      )
  }

  rm(model, emm, state_effects_emm, omnibus_emm)
  gc()
  list(pairwise = pairwise_out, omnibus = omnibus_out)
}

test_results <- list()
index <- 0L
for (i in seq_len(nrow(OUTCOME_REGISTRY))) {
  registry_row <- OUTCOME_REGISTRY[i, ]
  for (window_value in WINDOW_LEVELS) {
    index <- index + 1L
    test_results[[index]] <- extract_pairwise_and_omnibus_tests(registry_row, window_value)
  }
}

pairwise_tests <- bind_rows(purrr::map(test_results, "pairwise")) |>
  inner_join(
    OUTCOME_REGISTRY |>
      select(outcome_id, outcome_label, sample_note),
    by = "outcome_id"
  ) |>
  mutate(
    window_label = factor(as.character(window_label), levels = WINDOW_LEVELS),
    pairwise_key = pairwise_key(contrast),
    pairwise_label = factor(
      pretty_pairwise_contrast(contrast),
      levels = PAIRWISE_LABEL_LEVELS
    ),
    plot_estimate = if_else(family == "binomial", odds_ratio_ratio, estimate),
    plot_ci_low = if_else(family == "binomial", odds_ratio_ratio_conf.low, conf.low),
    plot_ci_high = if_else(family == "binomial", odds_ratio_ratio_conf.high, conf.high),
    reference_value = if_else(family == "binomial", 1, 0),
    pairwise_line = paste0(
      dplyr::case_when(
        pairwise_key == "same_vs_different" ~ "ST−DP",
        pairwise_key == "same_vs_nonpolitical" ~ "ST−NP",
        pairwise_key == "different_vs_nonpolitical" ~ "DP−NP",
        TRUE ~ as.character(pairwise_label)
      ),
      ": ", format_pairwise_effect(plot_estimate, family),
      "; Tukey ", format_p(p.value_tukey)
    )
  )

omnibus_tests <- bind_rows(purrr::map(test_results, "omnibus")) |>
  inner_join(
    OUTCOME_REGISTRY |>
      select(outcome_id, outcome_label, sample_note),
    by = "outcome_id"
  ) |>
  mutate(
    window_label = factor(as.character(window_label), levels = WINDOW_LEVELS),
    omnibus_line = paste0("Category heterogeneity: ", format_p(p.value))
  )

if (nrow(pairwise_tests) == 0 || nrow(omnibus_tests) == 0) {
  stop(
    "No pairwise or omnibus category-test results were produced. ",
    "Confirm that all enabled state-only models were fitted and saved as RDS files."
  )
}

write_table(
  pairwise_tests,
  "cumulative_def1_state_only_all_enabled_outcomes_pairwise_category_tests_tukey.csv"
)
write_table(
  omnibus_tests,
  "cumulative_def1_state_only_all_enabled_outcomes_omnibus_category_heterogeneity_tests.csv"
)

# ============================================================
# 6. Panel metadata, annotations, and threshold comparison data
# ============================================================

panel_meta <- state_effects |>
  group_by(outcome_id, family, window_label) |>
  summarise(
    n_model_rows = first(n_model_rows),
    n_model_pairs = first(n_model_pairs),
    n_complete_outcome_pairs = first(n_complete_outcome_pairs),
    .groups = "drop"
  ) |>
  mutate(
    window_display = stringr::str_replace_all(as.character(window_label), "-", "–"),
    pair_note = dplyr::case_when(
      !is.na(n_complete_outcome_pairs) ~ paste0(
        " | ", scales::comma(n_complete_outcome_pairs), " complete outcome pairs"
      ),
      TRUE ~ ""
    ),
    facet_label = paste0(
      window_display,
      "\nN = ", scales::comma(n_model_rows), " rows | ",
      scales::comma(n_model_pairs), " pair IDs", pair_note
    )
  )

pairwise_annotation <- pairwise_tests |>
  mutate(
    pairwise_order = match(
      pairwise_key,
      c("same_vs_different", "same_vs_nonpolitical", "different_vs_nonpolitical")
    )
  ) |>
  arrange(outcome_id, window_label, pairwise_order) |>
  group_by(outcome_id, window_label) |>
  summarise(
    pairwise_lines = paste(pairwise_line, collapse = "\n"),
    .groups = "drop"
  ) |>
  left_join(
    omnibus_tests |>
      select(outcome_id, window_label, omnibus_line),
    by = c("outcome_id", "window_label")
  ) |>
  left_join(
    panel_meta,
    by = c("outcome_id", "window_label")
  ) |>
  mutate(
    annotation_text = paste(omnibus_line, pairwise_lines, sep = "\n"),
    annotation_x = "Same target\nother thread"
  )

threshold_effects_for_comparison <- state_effects |>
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
    category_label,
    threshold_id,
    estimate,
    conf.low,
    conf.high,
    plot_estimate,
    plot_ci_low,
    plot_ci_high,
    n_model_rows,
    n_model_pairs,
    n_complete_outcome_pairs
  )

threshold_comparison <- tibble()
if (nrow(threshold_effects_for_comparison) > 0 &&
    all(c("050", "070") %in% unique(threshold_effects_for_comparison$threshold_id))) {
  threshold_comparison <- threshold_effects_for_comparison |>
    pivot_wider(
      names_from = threshold_id,
      values_from = c(
        estimate,
        conf.low,
        conf.high,
        plot_estimate,
        plot_ci_low,
        plot_ci_high,
        n_model_rows,
        n_model_pairs,
        n_complete_outcome_pairs
      ),
      names_glue = "{.value}_threshold_{threshold_id}"
    ) |>
    mutate(
      log_odds_ratio_change_070_minus_050 =
        estimate_threshold_070 - estimate_threshold_050,
      odds_ratio_ratio_070_over_050 =
        plot_estimate_threshold_070 / plot_estimate_threshold_050,
      comparison_note = paste(
        "Descriptive only: no CI or p value for the .70 versus .50 change because",
        "the thresholded DVs are nested and fitted on overlapping observations."
      )
    ) |>
    arrange(window_label, contrast)
} else {
  message_ts(
    "Threshold-sensitivity comparison table skipped: both P > 0.50 and P > 0.70 ",
    "auxiliary state effects are not available."
  )
}

write_table(
  state_effects,
  "cumulative_def1_state_only_all_enabled_outcomes_effect_plot_data.csv"
)
write_table(
  pairwise_annotation,
  "cumulative_def1_state_only_all_enabled_outcomes_panel_annotations.csv"
)
write_table(
  threshold_comparison,
  "cumulative_def1_connective_threshold_050_vs_070_effect_descriptive_comparison.csv"
)

# ============================================================
# 7. Main figures: category-specific switching effects by time facet
# ============================================================

for (outcome_value in OUTCOME_REGISTRY$outcome_id) {
  registry_row <- OUTCOME_REGISTRY |>
    filter(outcome_id == outcome_value)

  d <- state_effects |>
    filter(outcome_id == outcome_value) |>
    left_join(
      panel_meta |>
        select(outcome_id, window_label, facet_label),
      by = c("outcome_id", "window_label")
    ) |>
    mutate(
      facet_label = factor(
        facet_label,
        levels = panel_meta |>
          filter(outcome_id == outcome_value) |>
          arrange(window_label) |>
          pull(facet_label)
      )
    )

  annotations <- pairwise_annotation |>
    filter(outcome_id == outcome_value) |>
    mutate(facet_label = factor(facet_label, levels = levels(d$facet_label)))

  formula_text <- formula_catalog |>
    filter(outcome_id == outcome_value) |>
    pull(formula) |>
    first_nonmissing("Formula unavailable in model audit.")

  if (nrow(d) != length(WINDOW_LEVELS) * length(STATE_CONTRAST_ORDER) ||
      nrow(annotations) != length(WINDOW_LEVELS)) {
    message_ts("Skipping incomplete outcome plot: ", outcome_value)
    next
  }

  y_limits <- common_y_limits(
    d$plot_ci_low,
    d$plot_ci_high,
    unique(d$reference_value)[1],
    reserve_annotation = TRUE
  )
  y_span <- diff(y_limits)
  annotation_y <- y_limits[1] + 0.035 * y_span

  annotations <- annotations |>
    mutate(annotation_y = annotation_y)

  p <- ggplot(d, aes(x = category_label, y = plot_estimate)) +
    geom_hline(
      yintercept = unique(d$reference_value)[1],
      linetype = "dashed", linewidth = 0.45, color = "grey40"
    ) +
    geom_errorbar(
      aes(ymin = plot_ci_low, ymax = plot_ci_high),
      width = 0.10, linewidth = 0.50
    ) +
    geom_point(size = 2.6) +
    geom_label(
      data = annotations,
      aes(x = annotation_x, y = annotation_y, label = annotation_text),
      inherit.aes = FALSE,
      hjust = 0,
      vjust = 0,
      size = 2.40,
      label.size = 0.18,
      lineheight = 0.95,
      show.legend = FALSE
    ) +
    facet_wrap(~facet_label, nrow = 1, scales = "fixed") +
    coord_cartesian(ylim = y_limits, clip = "off") +
    labs(
      title = paste0(
        "Cumulative Definition 1 · State-only model · ",
        registry_row$outcome_label[[1]]
      ),
      subtitle = paste0(
        "Points are adjusted multi-conversation minus single-conversation effects. ",
        "ST = same target, different thread; DP = different political subreddit; NP = nonpolitical subreddit.\n",
        registry_row$sample_note[[1]], "\nFormula: ", formula_text
      ),
      x = "Prior-conversation category",
      y = axis_title(outcome_value, registry_row$family[[1]], pairwise = FALSE),
      caption = paste0(
        "Facet strips report fitted-model rows and pair IDs. Where shown, complete outcome pairs require both members of a matched pair to have the outcome observed. ",
        "The annotation reports a two-df omnibus category-heterogeneity test plus Tukey-adjusted pairwise category tests. ",
        "For binary outcomes, points are odds ratios and annotation values are ratios of odds ratios."
      )
    ) +
    theme_model(base_size = 10.4) +
    theme(
      axis.text.x = element_text(size = 8.5),
      plot.margin = margin(7, 7, 7, 7)
    )

  save_plot(
    p,
    paste0("01_cumulative_def1_state_only_effects_by_time__", make_stub(outcome_value)),
    width = 17,
    height = 8.6
  )
}

# ============================================================
# 8. Companion figures: direct pairwise category differences
# ============================================================

for (outcome_value in OUTCOME_REGISTRY$outcome_id) {
  registry_row <- OUTCOME_REGISTRY |>
    filter(outcome_id == outcome_value)

  d <- pairwise_tests |>
    filter(outcome_id == outcome_value) |>
    left_join(
      panel_meta |>
        select(outcome_id, window_label, facet_label),
      by = c("outcome_id", "window_label")
    ) |>
    mutate(
      facet_label = factor(
        facet_label,
        levels = panel_meta |>
          filter(outcome_id == outcome_value) |>
          arrange(window_label) |>
          pull(facet_label)
      ),
      p_label = paste0("Tukey ", format_p(p.value_tukey))
    )

  omnibus_for_plot <- omnibus_tests |>
    filter(outcome_id == outcome_value) |>
    left_join(
      panel_meta |>
        select(outcome_id, window_label, facet_label),
      by = c("outcome_id", "window_label")
    ) |>
    mutate(facet_label = factor(facet_label, levels = levels(d$facet_label)))

  formula_text <- formula_catalog |>
    filter(outcome_id == outcome_value) |>
    pull(formula) |>
    first_nonmissing("Formula unavailable in model audit.")

  if (nrow(d) != length(WINDOW_LEVELS) * length(PAIRWISE_LABEL_LEVELS) ||
      nrow(omnibus_for_plot) != length(WINDOW_LEVELS)) {
    message_ts("Skipping incomplete pairwise plot: ", outcome_value)
    next
  }

  y_limits <- common_y_limits(
    d$plot_ci_low,
    d$plot_ci_high,
    unique(d$reference_value)[1],
    reserve_annotation = FALSE
  )
  y_span <- diff(y_limits)
  top_label_y <- y_limits[2] - 0.025 * y_span

  omnibus_for_plot <- omnibus_for_plot |>
    mutate(
      omnibus_y = top_label_y,
      annotation_x = PAIRWISE_LABEL_LEVELS[[1]]
    )

  p <- ggplot(d, aes(x = pairwise_label, y = plot_estimate)) +
    geom_hline(
      yintercept = unique(d$reference_value)[1],
      linetype = "dashed", linewidth = 0.45, color = "grey40"
    ) +
    geom_errorbar(
      aes(ymin = plot_ci_low, ymax = plot_ci_high),
      width = 0.10, linewidth = 0.50
    ) +
    geom_point(size = 2.6) +
    geom_text(
      aes(label = p_label),
      vjust = -0.85,
      size = 2.8,
      show.legend = FALSE
    ) +
    geom_label(
      data = omnibus_for_plot,
      aes(x = annotation_x, y = omnibus_y, label = omnibus_line),
      inherit.aes = FALSE,
      hjust = 0,
      vjust = 1,
      size = 2.65,
      label.size = 0.18,
      show.legend = FALSE
    ) +
    facet_wrap(~facet_label, nrow = 1, scales = "fixed") +
    coord_cartesian(ylim = y_limits, clip = "off") +
    labs(
      title = paste0(
        "Cumulative Definition 1 · Direct pairwise category differences · ",
        registry_row$outcome_label[[1]]
      ),
      subtitle = paste0(
        "Each point compares two category-specific multi-minus-single effects. ",
        "All displayed pairwise p values are Tukey-adjusted within outcome × lag bin.\n",
        registry_row$sample_note[[1]], "\nFormula: ", formula_text
      ),
      x = "Pairwise comparison of prior-conversation categories",
      y = axis_title(outcome_value, registry_row$family[[1]], pairwise = TRUE),
      caption = paste0(
        "Reference line: 0 for Gaussian outcomes and 1 for binary outcomes. ",
        "For binary outcomes, an odds-ratio ratio above 1 indicates a larger multi-versus-single odds ratio for the first named category."
      )
    ) +
    theme_model(base_size = 10.4) +
    theme(
      axis.text.x = element_text(angle = 15, hjust = 1, size = 8.3),
      plot.margin = margin(7, 7, 7, 7)
    )

  save_plot(
    p,
    paste0("02_cumulative_def1_state_only_pairwise_differences_by_time__", make_stub(outcome_value)),
    width = 17,
    height = 8.6
  )
}

# ============================================================
# 9. Dedicated P > .50 versus P > .70 connective-threshold figures
# ============================================================

if (PLOT_CONNECTIVE_THRESHOLD_SENSITIVITY) {
  threshold_effects_long <- state_effects |>
    filter(
      outcome_id %in% c(
        "connective_language_threshold_050",
        "connective_language_threshold_070"
      )
    ) |>
    mutate(
      threshold = recode(
        outcome_id,
        connective_language_threshold_050 = "P > 0.50",
        connective_language_threshold_070 = "P > 0.70"
      ),
      threshold = factor(threshold, levels = c("P > 0.50", "P > 0.70")),
      facet_window = factor(as.character(window_label), levels = WINDOW_LEVELS)
    )

  expected_threshold_effect_rows <-
    length(WINDOW_LEVELS) * length(STATE_CONTRAST_ORDER) * 2L

  if (nrow(threshold_effects_long) != expected_threshold_effect_rows ||
      nrow(threshold_comparison) != length(WINDOW_LEVELS) * length(STATE_CONTRAST_ORDER)) {
    message_ts(
      "Skipping threshold-sensitivity figures because threshold effect data are incomplete. ",
      "Run 007b_cumulative_def1_state_only_auxiliary_dvs.R first."
    )
  } else {
    # Figure 03: display the two independently estimated effect series with
    # their own 95% CIs. The log scale makes proportional changes in odds
    # ratios readable on either side of OR = 1.
    threshold_overlay_plot <- ggplot(
      threshold_effects_long,
      aes(
        x = category_label,
        y = plot_estimate,
        shape = threshold,
        group = threshold
      )
    ) +
      geom_hline(yintercept = 1, linetype = "dashed", linewidth = 0.45, color = "grey40") +
      geom_errorbar(
        aes(
          ymin = plot_ci_low,
          ymax = plot_ci_high,
          group = threshold
        ),
        width = 0.10,
        linewidth = 0.50,
        position = position_dodge(width = 0.38)
      ) +
      geom_point(
        size = 2.7,
        position = position_dodge(width = 0.38)
      ) +
      facet_wrap(~facet_window, nrow = 1) +
      scale_y_log10() +
      labs(
        title = "Connective-language threshold sensitivity: P > 0.50 versus P > 0.70",
        subtitle = paste(
          "Each point is the adjusted multi-conversation versus single-conversation odds ratio from the same auxiliary state-only module.",
          "Error bars are the individual model 95% CIs; they are not CIs for the difference between thresholds."
        ),
        x = "Prior-conversation category",
        y = "Adjusted multi-versus-single odds ratio\n(log scale)",
        shape = "Connective definition",
        caption = paste(
          "ST = same target, different thread; DP = different political subreddit; NP = nonpolitical subreddit.",
          "The two outcomes are nested and use overlapping observations; visual separation is descriptive, not a threshold-difference significance test."
        )
      ) +
      theme_model(base_size = 10.6) +
      theme(
        legend.position = "top",
        axis.text.x = element_text(size = 8.7),
        plot.margin = margin(7, 7, 7, 7)
      )

    save_plot(
      threshold_overlay_plot,
      "03_cumulative_def1_connective_threshold_050_vs_070_effects_by_time",
      width = 16.5,
      height = 7.4
    )

    # Figure 04: directly shows what changes when only the cutoff changes.
    # The plotted value is OR(P > .70) / OR(P > .50); it has no displayed CI
    # because the separately fitted effects are correlated.
    threshold_ratio_plot_data <- threshold_comparison |>
      mutate(
        category_label = factor(
          pretty_state_contrast(contrast),
          levels = pretty_state_contrast(STATE_CONTRAST_ORDER)
        ),
        facet_window = factor(as.character(window_label), levels = WINDOW_LEVELS),
        ratio_label = paste0(
          "×", scales::number(odds_ratio_ratio_070_over_050, accuracy = 0.01)
        )
      )

    threshold_ratio_plot <- ggplot(
      threshold_ratio_plot_data,
      aes(x = category_label, y = odds_ratio_ratio_070_over_050)
    ) +
      geom_hline(yintercept = 1, linetype = "dashed", linewidth = 0.45, color = "grey40") +
      geom_point(size = 2.8) +
      geom_text(
        aes(label = ratio_label),
        vjust = -0.80,
        size = 3.0,
        show.legend = FALSE
      ) +
      facet_wrap(~facet_window, nrow = 1) +
      scale_y_log10() +
      labs(
        title = "How the P > 0.70 cutoff changes the estimated connective-language switching effect",
        subtitle = paste(
          "Each point is OR(P > 0.70) / OR(P > 0.50) for the same prior-conversation category and time bin.",
          "A value of 1 means the estimated multi-versus-single odds ratio is unchanged by the cutoff."
        ),
        x = "Prior-conversation category",
        y = "Ratio of estimated odds ratios:\nP > 0.70 divided by P > 0.50 (log scale)",
        caption = paste(
          "Descriptive comparison only: no CI or p value is shown because the two thresholded DVs are nested and their fitted effects are correlated.",
          "Values above 1 indicate a larger estimated multi-versus-single OR at P > 0.70; values below 1 indicate a smaller one."
        )
      ) +
      theme_model(base_size = 10.6) +
      theme(
        axis.text.x = element_text(size = 8.7),
        plot.margin = margin(7, 7, 7, 7)
      )

    save_plot(
      threshold_ratio_plot,
      "04_cumulative_def1_connective_threshold_070_over_050_ratio_by_time",
      width = 16.5,
      height = 7.4
    )
  }
}

# ============================================================
# 10. Plot index
# ============================================================

plot_index <- tibble::tribble(
  ~file_prefix, ~purpose,
  "01_cumulative_def1_state_only_effects_by_time", "Primary state-only figures: category-specific multi-minus-single effects faceted by lag bin, with model-sample counts, exact formula, omnibus category heterogeneity, and Tukey-adjusted pairwise category differences.",
  "02_cumulative_def1_state_only_pairwise_differences_by_time", "Companion direct pairwise forest figures: category-specific switching-effect differences by lag bin, with Tukey-adjusted p values and the omnibus category-heterogeneity test.",
  "03_cumulative_def1_connective_threshold_050_vs_070_effects_by_time", "Threshold-overlay figure: separately estimated P > .50 and P > .70 connective state effects with individual-model 95% CIs.",
  "04_cumulative_def1_connective_threshold_070_over_050_ratio_by_time", "Direct descriptive threshold-change figure: OR(P > .70) / OR(P > .50) for each category × lag bin, with no threshold-difference CI or p value.",
  "cumulative_def1_state_only_all_enabled_outcomes_pairwise_category_tests_tukey", "Self-contained Tukey-adjusted category tests recomputed from all enabled state-only saved model fits.",
  "cumulative_def1_state_only_all_enabled_outcomes_omnibus_category_heterogeneity_tests", "Self-contained two-df joint tests of equality among same-target, different-political, and nonpolitical switching effects.",
  "cumulative_def1_connective_threshold_050_vs_070_effect_descriptive_comparison", "Underlying descriptive threshold-sensitivity table used by the two dedicated connective cutoff figures."
)

write_table(plot_index, "cumulative_def1_state_only_all_enabled_outcomes_plot_index.csv")
message_ts("Done. Plot outputs written to: ", VIS_DIR)
