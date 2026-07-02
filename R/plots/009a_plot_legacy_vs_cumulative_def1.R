# ============================================================
# 008_legacy_binned_vs_cumulative_def1_visualization_suite.R
#
# Purpose:
#   Visualize the two v2 Def 1 designs estimated by
#   007b_expanded_switching_models_legacy_def1_vs_cumulative_def1.R:
#
#   1. Legacy bin-local Def 1
#      Exactly one analytic prior in the declared disjoint lag bin.
#   2. Cumulative-lookback Def 1
#      Exactly one analytic prior in the full lookback through the declared
#      bin end, located in the declared bin, with no more-recent activity.
#
# Primary comparison:
#   Legacy bin-local Def 1 versus cumulative-lookback Def 1.
#
# Plotting principles:
#   - One outcome per figure.
#   - One estimator / model family per figure.
#   - Both designs appear in each comparison figure.
#   - Facets always use a shared y-axis within a figure. This is intentional:
#     effect magnitudes across prior-context strata and lag bins can be compared directly.
#   - A second figure orientation facets by lag bin and places the three
#     conversation categories on the x-axis within each facet.
#   - Binary outcomes are plotted as odds ratios. Gaussian outcomes are plotted
#     on their native model-coefficient scale.
#   - The formal implementation-difference model is supplementary. Its
#     coefficient is cumulative (multi minus single) minus legacy
#     (multi minus single), not a raw difference in means.
#
# Required upstream outputs:
#   outputs/<RUN_ID>/switching_models_legacy_def1_vs_cumulative_def1/
# ============================================================

# ============================================================
# 0. Packages
# ============================================================

required_packages <- c(
  "tidyverse",
  "readr",
  "stringr",
  "forcats",
  "scales"
)

missing_required <- required_packages[
  !vapply(required_packages, requireNamespace, logical(1), quietly = TRUE)
]
if (length(missing_required) > 0) {
  install.packages(missing_required, repos = "https://cloud.r-project.org")
}
invisible(lapply(required_packages, library, character.only = TRUE))


# ============================================================
# 1. Configuration and paths
# ============================================================

# Shared public/private configuration contract.
# This plotting module reads local model outputs and does not query BigQuery.
source("R/lib/config.R")
source("R/lib/paths.R")

CFG <- cs_load_config(require_live_values = FALSE)
PATHS <- cs_paths(CFG, create = TRUE)

RUN_ID <- cs_require_string(CFG, "run.run_id")

MODEL_OUT_DIR <- file.path(
  PATHS$run_root,
  "switching_models_legacy_def1_vs_cumulative_def1"
)
AUDIT_DIR <- file.path(MODEL_OUT_DIR, "design_audit")

VIS_DIR <- file.path(
  MODEL_OUT_DIR,
  "model_visualizations_legacy_binned_vs_cumulative_def1"
)
TABLE_DIR <- file.path(VIS_DIR, "tables")
dir.create(VIS_DIR, recursive = TRUE, showWarnings = FALSE)
dir.create(TABLE_DIR, recursive = TRUE, showWarnings = FALSE)

FIG_DPI <- 300

ANALYSIS_DEFINITION_LEVELS <- c(
  "legacy_def1_bin_local",
  "cumulative_def1_lookback"
)
WINDOW_LEVELS <- c("0-5m", "5-10m", "10-15m")
PRIOR_CONTEXT_TYPE_LEVELS <- c(
  "same_target_subreddit_different_thread",
  "different_political_subreddit",
  "nonpolitical_subreddit"
)
SWITCHING_PARAMETERIZATION_LEVELS <- c(
  "conversation_state_only",
  "conversation_state_plus_matched_prior_context",
  "interaction_prior_context_x_conversation_type"
)
OUTCOME_LEVELS <- c(
  "comment_karma_cube_root",
  "connective_language",
  "commented_again",
  "comment_length_log_z"
)
PRIOR_OUTCOME_LEVELS <- c(
  "current_comment_karma_cube_root",
  "current_connective_language",
  "current_commented_again",
  "current_comment_length_log_z"
)
PRIOR_FEEDBACK_PARAMETERIZATION_LEVELS <- c(
  "feedback_bin_only",
  "feedback_bin_x_time_bin",
  "feedback_bin_x_time_bin_plus_context",
  "feedback_bin_x_time_bin_x_context"
)
PLOT_PRIOR_FEEDBACK_SAMPLES <- c("all_prior_levels")


# ============================================================
# 2. Helpers
# ============================================================

message_ts <- function(...) {
  message(format(Sys.time(), "%Y-%m-%d %H:%M:%S"), " | ", ...)
}

read_csv_if_exists <- function(path) {
  if (!file.exists(path)) {
    message_ts("Missing file; returning empty tibble: ", path)
    return(tibble())
  }

  message_ts("Reading: ", path)
  readr::read_csv(path, show_col_types = FALSE)
}

write_table <- function(df, filename) {
  if (is.null(df) || nrow(df) == 0) {
    message_ts("Skipping empty table: ", filename)
    return(invisible(NULL))
  }

  path <- file.path(TABLE_DIR, filename)
  readr::write_csv(df, path)
  message_ts("Wrote table: ", path)
  invisible(path)
}

save_plot <- function(plot, filename, width = 12, height = 8) {
  png_path <- file.path(VIS_DIR, paste0(filename, ".png"))
  pdf_path <- file.path(VIS_DIR, paste0(filename, ".pdf"))

  ggplot2::ggsave(png_path, plot, width = width, height = height, dpi = FIG_DPI)
  ggplot2::ggsave(pdf_path, plot, width = width, height = height)
  message_ts("Wrote plot: ", png_path)
  invisible(png_path)
}

theme_model <- function(base_size = 12) {
  ggplot2::theme_minimal(base_size = base_size) +
    ggplot2::theme(
      panel.grid.minor = element_blank(),
      panel.grid.major.y = element_blank(),
      legend.position = "bottom",
      plot.title.position = "plot",
      plot.caption.position = "plot",
      strip.text = element_text(face = "bold"),
      axis.text.x = element_text(angle = 0, hjust = 0.5)
    )
}

make_stub <- function(x) {
  x |>
    tolower() |>
    stringr::str_replace_all("[^a-z0-9]+", "_") |>
    stringr::str_replace_all("^_|_$", "")
}

first_existing_col <- function(df, candidates) {
  found <- candidates[candidates %in% names(df)]
  if (length(found) == 0) return(NULL)
  found[[1]]
}

get_ci_low <- function(df) {
  col <- first_existing_col(df, c("asymp.LCL", "lower.CL", "conf.low", "ci_low"))
  if (is.null(col)) return(rep(NA_real_, nrow(df)))
  suppressWarnings(as.numeric(df[[col]]))
}

get_ci_high <- function(df) {
  col <- first_existing_col(df, c("asymp.UCL", "upper.CL", "conf.high", "ci_high"))
  if (is.null(col)) return(rep(NA_real_, nrow(df)))
  suppressWarnings(as.numeric(df[[col]]))
}

normalize_window_label <- function(df) {
  if ("window_label" %in% names(df)) return(as.character(df$window_label))

  if ("window_minutes" %in% names(df)) {
    return(dplyr::case_when(
      as.integer(df$window_minutes) == 5L ~ "0-5m",
      as.integer(df$window_minutes) == 10L ~ "5-10m",
      as.integer(df$window_minutes) == 15L ~ "10-15m",
      TRUE ~ as.character(df$window_minutes)
    ))
  }

  rep(NA_character_, nrow(df))
}

pretty_design <- function(x) {
  dplyr::recode(
    as.character(x),
    legacy_def1_bin_local = "Legacy bin-local Def 1",
    cumulative_def1_lookback = "Cumulative-lookback Def 1",
    .default = as.character(x)
  )
}

pretty_model_family <- function(x) {
  dplyr::recode(
    as.character(x),
    legacy_formula_replication = "Legacy-formula replication",
    legacy_formula_target_adjusted = "Legacy formula + target random intercept",
    matched_pair_fixed_effect = "Matched-pair fixed-effect model",
    pooled_matched_pair_fixed_effect = "Pooled matched-pair fixed-effect model",
    implementation_difference_matched_pair_fixed_effect = "Formal implementation-difference model",
    .default = as.character(x)
  )
}

pretty_parameterization <- function(x) {
  dplyr::recode(
    as.character(x),
    conversation_state_only = "State-only model",
    conversation_state_plus_matched_prior_context = "State + matched-context model",
    interaction_prior_context_x_conversation_type = "Context × conversation-type model",
    feedback_bin_only = "Prior-feedback bin-only model",
    feedback_bin_x_time_bin = "Prior-feedback × lag-bin model",
    feedback_bin_x_time_bin_plus_context = "Prior-feedback × lag-bin + context model",
    feedback_bin_x_time_bin_x_context = "Prior-feedback × lag-bin × context model",
    .default = as.character(x)
  )
}

pretty_outcome <- function(x) {
  dplyr::recode(
    as.character(x),
    comment_karma_cube_root = "Current comment karma\n(cube-root score)",
    connective_language = "Current connective language",
    commented_again = "Commented again in focal thread",
    comment_length_log_z = "Current comment length\n(log z-score)",
    current_comment_karma_cube_root = "Current comment karma\n(cube-root score)",
    current_connective_language = "Current connective language",
    current_commented_again = "Commented again in focal thread",
    current_comment_length_log_z = "Current comment length\n(log z-score)",
    .default = as.character(x)
  )
}

pretty_context <- function(x) {
  dplyr::recode(
    as.character(x),
    same_target_subreddit_different_thread = "Prior: same target, different thread",
    different_political_subreddit = "Prior: different political subreddit",
    nonpolitical_subreddit = "Prior: nonpolitical subreddit",
    .default = as.character(x)
  )
}

pretty_state_contrast <- function(x) {
  dplyr::recode(
    as.character(x),
    same_target_thread_multi_minus_single = "Multi after same target\nvs single conversation",
    different_political_multi_minus_single = "Multi after different political\nvs single conversation",
    nonpolitical_multi_minus_single = "Multi after nonpolitical\nvs single conversation",
    multi_minus_single = "Multi conversation\nvs single conversation",
    .default = as.character(x)
  )
}

pretty_prior_term <- function(term) {
  as.character(term) |>
    stringr::str_replace_all("prior_score_binbelow_default", "Prior score < 1 vs = 1") |>
    stringr::str_replace_all("prior_score_binabove_default", "Prior score > 1 vs = 1") |>
    stringr::str_replace_all("window_factorbin_5_10m", "5–10m vs 0–5m") |>
    stringr::str_replace_all("window_factorbin_10_15m", "10–15m vs 0–5m") |>
    stringr::str_replace_all("prior_context_typesame_target_subreddit_different_thread", "same target, different thread") |>
    stringr::str_replace_all("prior_context_typedifferent_political_subreddit", "different political subreddit") |>
    stringr::str_replace_all("prior_context_typenonpolitical_subreddit", "nonpolitical subreddit") |>
    stringr::str_replace_all(":", " × ") |>
    stringr::str_replace_all("_", " ") |>
    stringr::str_squish()
}

pretty_pooled_term <- function(term) {
  x <- as.character(term)
  if (identical(x, "multi_indicator")) {
    return("Multi vs single\nbase: 0–5m, same-target context")
  }

  x |>
    stringr::str_replace_all("multi_indicator", "Multi-vs-single effect") |>
    stringr::str_replace_all("window_factorbin_5_10m", "5–10m versus 0–5m") |>
    stringr::str_replace_all("window_factorbin_10_15m", "10–15m versus 0–5m") |>
    stringr::str_replace_all("prior_context_typesame_target_subreddit_different_thread", "same-target context") |>
    stringr::str_replace_all("prior_context_typedifferent_political_subreddit", "different-political context") |>
    stringr::str_replace_all("prior_context_typenonpolitical_subreddit", "nonpolitical context") |>
    stringr::str_replace_all(":", " × ") |>
    stringr::str_replace_all("_", " ") |>
    stringr::str_squish()
}

switching_axis_title <- function(outcome_id, family) {
  dplyr::case_when(
    outcome_id %in% c("comment_karma_cube_root", "current_comment_karma_cube_root") ~
      "Estimated multi-minus-single difference\nin current karma (cube-root score)",
    outcome_id %in% c("connective_language", "current_connective_language") && family == "binomial" ~
      "Estimated odds ratio for current connective language\n(multi conversation vs single conversation)",
    outcome_id %in% c("commented_again", "current_commented_again") && family == "binomial" ~
      "Estimated odds ratio for commenting again\n(multi conversation vs single conversation)",
    outcome_id %in% c("comment_length_log_z", "current_comment_length_log_z") ~
      "Estimated multi-minus-single difference\nin current comment length (log z-score)",
    family == "binomial" ~ "Estimated odds ratio (multi vs single)",
    TRUE ~ "Estimated model coefficient"
  )
}

implementation_difference_axis_title <- function(outcome_id, family) {
  dplyr::case_when(
    outcome_id %in% c("comment_karma_cube_root", "current_comment_karma_cube_root") ~
      "Cumulative-minus-legacy difference\nin the multi-minus-single karma effect",
    outcome_id %in% c("comment_length_log_z", "current_comment_length_log_z") ~
      "Cumulative-minus-legacy difference\nin the multi-minus-single length effect",
    family == "binomial" ~
      "Ratio of odds ratios:\n(cumulative multi-vs-single) / (legacy multi-vs-single)",
    TRUE ~ "Cumulative-minus-legacy difference in switching effect"
  )
}

shared_y_limits <- function(data, reference_value) {
  values <- c(data$plot_ci_low, data$plot_ci_high, reference_value)
  values <- values[is.finite(values)]
  if (length(values) == 0) return(NULL)

  lower <- min(values)
  upper <- max(values)

  if (isTRUE(all.equal(lower, upper))) {
    spread <- ifelse(lower == 0, 0.10, abs(lower) * 0.10)
    return(c(lower - spread, upper + spread))
  }

  # Gaussian effects are easiest to compare when the visual range is
  # symmetric around the null value of zero.
  if (identical(reference_value, 0)) {
    bound <- max(abs(lower), abs(upper))
    return(c(-1.08 * bound, 1.08 * bound))
  }

  padding <- 0.06 * (upper - lower)
  c(lower - padding, upper + padding)
}

add_shared_y_scale <- function(plot, data, reference_value) {
  limits <- shared_y_limits(data, reference_value)
  if (is.null(limits)) return(plot)

  # `scales = "fixed"` is deliberately paired with one explicit coordinate
  # range. Every facet therefore displays the identical y-axis range.
  plot + coord_cartesian(ylim = limits)
}

wrap_formula <- function(x, width = 145) {
  x <- stringr::str_squish(as.character(x))
  stringr::str_wrap(x, width = width)
}


# ============================================================
# 3. Read model outputs
# ============================================================

switching_contrasts_raw <- read_csv_if_exists(file.path(
  MODEL_OUT_DIR, "switching_contrasts.csv"
))
matched_pair_effects_raw <- read_csv_if_exists(file.path(
  MODEL_OUT_DIR, "matched_pair_switching_multi_minus_single_effects_by_design.csv"
))
pooled_pair_tidy_raw <- read_csv_if_exists(file.path(
  MODEL_OUT_DIR, "pooled_matched_pair_switching_models_tidy.csv"
))
implementation_difference_raw <- read_csv_if_exists(file.path(
  MODEL_OUT_DIR, "implementation_difference_in_switching_effects.csv"
))
prior_tidy_raw <- read_csv_if_exists(file.path(
  MODEL_OUT_DIR, "prior_feedback_predicts_current_quality_tidy.csv"
))

switching_formula_raw <- read_csv_if_exists(file.path(
  AUDIT_DIR, "switching_formula_audit.csv"
))
matched_pair_formula_raw <- read_csv_if_exists(file.path(
  AUDIT_DIR, "matched_pair_switching_formula_audit.csv"
))
pooled_pair_formula_raw <- read_csv_if_exists(file.path(
  AUDIT_DIR, "pooled_matched_pair_switching_formula_audit.csv"
))
implementation_difference_formula_raw <- read_csv_if_exists(file.path(
  AUDIT_DIR, "implementation_difference_matched_pair_formula_audit.csv"
))
prior_formula_raw <- read_csv_if_exists(file.path(
  AUDIT_DIR, "prior_feedback_formula_audit.csv"
))


# ============================================================
# 4. Normalize output schemas
# ============================================================

normalize_model_output <- function(df) {
  if (nrow(df) == 0) return(tibble())

  out <- df
  out$window_label <- normalize_window_label(out)
  out$conf.low <- get_ci_low(out)
  out$conf.high <- get_ci_high(out)

  required_character <- c(
    "analysis_definition", "comparison_implementation", "multi_definition",
    "model_family", "parameterization_id", "outcome_id", "family", "term",
    "contrast", "contrast_type", "prior_context_type", "prior_feedback_sample"
  )
  for (column in required_character) {
    if (!column %in% names(out)) out[[column]] <- NA_character_
  }

  required_numeric <- c("estimate", "std.error", "n_model_rows", "n_model_pairs")
  for (column in required_numeric) {
    if (!column %in% names(out)) out[[column]] <- NA_real_
  }

  out |>
    mutate(
      across(any_of(c("estimate", "std.error", "conf.low", "conf.high", "n_model_rows", "n_model_pairs")), ~ suppressWarnings(as.numeric(.x))),
      across(any_of(required_character), as.character),
      window_label = factor(as.character(window_label), levels = WINDOW_LEVELS),
      analysis_definition = factor(
        as.character(analysis_definition),
        levels = ANALYSIS_DEFINITION_LEVELS
      ),
      n_label = if_else(
        !is.na(n_model_rows),
        paste0("n = ", scales::comma(n_model_rows)),
        ""
      )
    )
}

normalize_formula_audit <- function(df, audit_type) {
  if (nrow(df) == 0) return(tibble())

  out <- df
  required_cols <- c(
    "analysis_definition", "model_family", "parameterization_id",
    "outcome_id", "prior_feedback_sample", "window_label", "formula"
  )
  for (column in required_cols) {
    if (!column %in% names(out)) out[[column]] <- NA_character_
  }

  out |>
    transmute(
      audit_type = audit_type,
      analysis_definition = as.character(analysis_definition),
      model_family = as.character(model_family),
      parameterization_id = as.character(parameterization_id),
      outcome_id = as.character(outcome_id),
      prior_feedback_sample = as.character(prior_feedback_sample),
      window_label = as.character(window_label),
      formula = as.character(formula)
    ) |>
    distinct()
}

switching_contrasts <- normalize_model_output(switching_contrasts_raw)
matched_pair_effects <- normalize_model_output(matched_pair_effects_raw)
pooled_pair_tidy <- normalize_model_output(pooled_pair_tidy_raw)
implementation_difference <- normalize_model_output(implementation_difference_raw)
prior_tidy <- normalize_model_output(prior_tidy_raw)

formula_catalog <- bind_rows(
  normalize_formula_audit(switching_formula_raw, "switching"),
  normalize_formula_audit(matched_pair_formula_raw, "matched_pair"),
  normalize_formula_audit(pooled_pair_formula_raw, "pooled_pair"),
  normalize_formula_audit(implementation_difference_formula_raw, "implementation_difference"),
  normalize_formula_audit(prior_formula_raw, "prior_feedback")
)

write_table(formula_catalog, "formula_catalog_all_plotted_models.csv")

formula_for_plot <- function(audit_type_value,
                             model_family_value,
                             outcome_value,
                             analysis_definition_value = NULL,
                             parameterization_value = NULL,
                             prior_feedback_sample_value = NULL) {
  d <- formula_catalog |>
    filter(
      audit_type == audit_type_value,
      model_family == model_family_value,
      outcome_id == outcome_value
    )

  if (!is.null(analysis_definition_value)) {
    d <- d |> filter(analysis_definition == analysis_definition_value)
  }
  if (!is.null(parameterization_value)) {
    d <- d |> filter(parameterization_id == parameterization_value)
  }
  if (!is.null(prior_feedback_sample_value)) {
    d <- d |> filter(prior_feedback_sample == prior_feedback_sample_value)
  }

  if (nrow(d) == 0 || all(is.na(d$formula))) {
    return("Formula unavailable in the model audit.")
  }

  wrap_formula(d$formula[which(!is.na(d$formula))[1]])
}

prepare_switching_scale <- function(df) {
  if (nrow(df) == 0) return(df)

  df |>
    mutate(
      plot_estimate = if_else(family == "binomial", exp(estimate), estimate),
      plot_ci_low = if_else(family == "binomial", exp(conf.low), conf.low),
      plot_ci_high = if_else(family == "binomial", exp(conf.high), conf.high),
      ref_value = if_else(family == "binomial", 1, 0),
      design_label = factor(
        pretty_design(analysis_definition),
        levels = pretty_design(ANALYSIS_DEFINITION_LEVELS)
      ),
      outcome_label = pretty_outcome(outcome_id),
      y_axis_title = purrr::map2_chr(outcome_id, family, switching_axis_title)
    )
}

prepare_implementation_difference_scale <- function(df) {
  if (nrow(df) == 0) return(df)

  df |>
    mutate(
      plot_estimate = if_else(family == "binomial", exp(estimate), estimate),
      plot_ci_low = if_else(family == "binomial", exp(conf.low), conf.low),
      plot_ci_high = if_else(family == "binomial", exp(conf.high), conf.high),
      ref_value = if_else(family == "binomial", 1, 0),
      outcome_label = pretty_outcome(outcome_id),
      y_axis_title = purrr::map2_chr(
        outcome_id,
        family,
        implementation_difference_axis_title
      )
    )
}

add_switching_contrast_label <- function(df) {
  if (nrow(df) == 0) return(df)

  df |>
    mutate(
      contrast_label = case_when(
        parameterization_id == "interaction_prior_context_x_conversation_type" ~
          pretty_context(prior_context_type),
        TRUE ~ pretty_state_contrast(contrast)
      ),
      contrast_label = factor(
        contrast_label,
        levels = c(
          "Multi after same target\nvs single conversation",
          "Multi after different political\nvs single conversation",
          "Multi after nonpolitical\nvs single conversation",
          "Prior: same target, different thread",
          "Prior: different political subreddit",
          "Prior: nonpolitical subreddit"
        )
      )
    )
}


# ============================================================
# 5. Mixed-model design comparison figures
# ============================================================

plot_mixed_design_comparison <- function(model_family_value,
                                         parameterization_value,
                                         outcome_value) {
  expected_contrast_type <- if (
    parameterization_value == "interaction_prior_context_x_conversation_type"
  ) {
    "within_context_multi_minus_single"
  } else {
    "state_multi_minus_single"
  }

  d <- switching_contrasts |>
    filter(
      model_family == model_family_value,
      parameterization_id == parameterization_value,
      outcome_id == outcome_value,
      contrast_type == expected_contrast_type,
      analysis_definition %in% ANALYSIS_DEFINITION_LEVELS
    ) |>
    add_switching_contrast_label() |>
    prepare_switching_scale()

  if (nrow(d) == 0) {
    message_ts(
      "No mixed design-comparison rows: ", model_family_value,
      " | ", parameterization_value, " | ", outcome_value
    )
    return(invisible(NULL))
  }

  formula_text <- formula_for_plot(
    audit_type_value = "switching",
    model_family_value = model_family_value,
    outcome_value = outcome_value,
    analysis_definition_value = "legacy_def1_bin_local",
    parameterization_value = parameterization_value
  )

  ref <- unique(d$ref_value)[1]
  pd <- position_dodge(width = 0.34)

  p <- ggplot(
    d,
    aes(
      x = window_label,
      y = plot_estimate,
      color = design_label,
      group = design_label
    )
  ) +
    geom_hline(
      yintercept = ref,
      linetype = "dashed",
      linewidth = 0.4,
      color = "grey40"
    ) +
    geom_errorbar(
      aes(ymin = plot_ci_low, ymax = plot_ci_high),
      width = 0.08,
      linewidth = 0.45,
      position = pd
    ) +
    geom_point(position = pd, size = 2.45) +
    geom_text(
      aes(label = n_label),
      position = pd,
      vjust = -0.85,
      size = 2.75,
      show.legend = FALSE
    ) +
    # CRITICAL: fixed scales and one shared coordinate range are intentional.
    facet_wrap(~ contrast_label, ncol = 1, scales = "fixed") +
    labs(
      title = paste0(
        pretty_model_family(model_family_value), " · ",
        pretty_parameterization(parameterization_value), " · ",
        unique(d$outcome_label)[1]
      ),
      subtitle = paste0(
        "Legacy bin-local versus cumulative-lookback Def 1. Each point is a model-estimated ",
        "multi-conversation minus single-conversation contrast. All facets share one y-axis.\n",
        "Formula: ", formula_text
      ),
      x = "Declared prior-conversation lag bin",
      y = unique(d$y_axis_title)[1],
      color = "Def 1 implementation",
      caption = paste(
        "Points and intervals are model-based estimates with 95% confidence intervals, not raw outcome means.",
        "The 0–5m candidate universes are definitionally identical; any displayed difference there reflects independent deterministic sampling.",
        "The 5–10m and 10–15m cumulative conditions exclude more-recent prior activity."
      )
    ) +
    theme_model(base_size = 10.75) +
    theme(
      strip.text = element_text(size = 9),
      plot.subtitle = element_text(size = 8.4),
      plot.caption = element_text(size = 7.8)
    )

  p <- add_shared_y_scale(p, d, ref)

  save_plot(
    p,
    paste0(
      "01_mixed_design_comparison__",
      make_stub(model_family_value), "__",
      make_stub(parameterization_value), "__",
      make_stub(outcome_value)
    ),
    width = 11,
    height = 9
  )

  invisible(p)
}

for (model_family_value in c(
  "legacy_formula_replication",
  "legacy_formula_target_adjusted"
)) {
  for (parameterization_value in SWITCHING_PARAMETERIZATION_LEVELS) {
    for (outcome_value in OUTCOME_LEVELS) {
      plot_mixed_design_comparison(
        model_family_value,
        parameterization_value,
        outcome_value
      )
    }
  }
}


# ============================================================
# 6. Matched-pair design comparison figures
# ============================================================

plot_matched_pair_design_comparison <- function(outcome_value) {
  d <- matched_pair_effects |>
    filter(
      outcome_id == outcome_value,
      term == "multi_indicator",
      analysis_definition %in% ANALYSIS_DEFINITION_LEVELS
    ) |>
    mutate(
      context_label = factor(
        pretty_context(prior_context_type),
        levels = pretty_context(PRIOR_CONTEXT_TYPE_LEVELS)
      )
    ) |>
    prepare_switching_scale()

  if (nrow(d) == 0) {
    message_ts("No matched-pair design-comparison rows: ", outcome_value)
    return(invisible(NULL))
  }

  formula_text <- formula_for_plot(
    audit_type_value = "matched_pair",
    model_family_value = "matched_pair_fixed_effect",
    outcome_value = outcome_value,
    analysis_definition_value = "legacy_def1_bin_local"
  )

  ref <- unique(d$ref_value)[1]
  pd <- position_dodge(width = 0.34)

  p <- ggplot(
    d,
    aes(
      x = window_label,
      y = plot_estimate,
      color = design_label,
      group = design_label
    )
  ) +
    geom_hline(
      yintercept = ref,
      linetype = "dashed",
      linewidth = 0.4,
      color = "grey40"
    ) +
    geom_errorbar(
      aes(ymin = plot_ci_low, ymax = plot_ci_high),
      width = 0.08,
      linewidth = 0.45,
      position = pd
    ) +
    geom_point(position = pd, size = 2.45) +
    geom_text(
      aes(label = n_label),
      position = pd,
      vjust = -0.85,
      size = 2.75,
      show.legend = FALSE
    ) +
    # Shared y-axis across the three prior-context facets.
    facet_wrap(~ context_label, ncol = 1, scales = "fixed") +
    labs(
      title = paste0(
        "Matched-pair fixed-effect model · ", unique(d$outcome_label)[1]
      ),
      subtitle = paste0(
        "Legacy bin-local versus cumulative-lookback Def 1. Each estimate is the within-pair ",
        "multi-conversation minus matched single-conversation effect. All facets share one y-axis.\n",
        "Formula: ", formula_text
      ),
      x = "Declared prior-conversation lag bin",
      y = unique(d$y_axis_title)[1],
      color = "Def 1 implementation",
      caption = paste(
        "Pair fixed effects absorb the matched pair. Standard errors are clustered by author.",
        "For binary outcomes, points and intervals are odds ratios."
      )
    ) +
    theme_model(base_size = 10.75) +
    theme(
      strip.text = element_text(size = 9),
      plot.subtitle = element_text(size = 8.4)
    )

  p <- add_shared_y_scale(p, d, ref)

  save_plot(
    p,
    paste0("02_matched_pair_design_comparison__", make_stub(outcome_value)),
    width = 11,
    height = 9
  )

  invisible(p)
}

for (outcome_value in OUTCOME_LEVELS) {
  plot_matched_pair_design_comparison(outcome_value)
}


# ============================================================
# 6b. Alternate orientation: time-bin facets with categories within panels
# ============================================================
#
# These figures display the same direct switching estimates as Sections 5 and
# 6. Lag bin determines the facet, while the three conversation categories
# appear on the x-axis within each panel. The y-axis is deliberately fixed and
# explicitly shared across all three time facets within a figure.

plot_mixed_design_comparison_by_time_facet <- function(model_family_value,
                                                       parameterization_value,
                                                       outcome_value) {
  expected_contrast_type <- if (
    parameterization_value == "interaction_prior_context_x_conversation_type"
  ) {
    "within_context_multi_minus_single"
  } else {
    "state_multi_minus_single"
  }

  d <- switching_contrasts |>
    filter(
      model_family == model_family_value,
      parameterization_id == parameterization_value,
      outcome_id == outcome_value,
      contrast_type == expected_contrast_type,
      analysis_definition %in% ANALYSIS_DEFINITION_LEVELS
    ) |>
    add_switching_contrast_label() |>
    prepare_switching_scale() |>
    mutate(
      window_label = factor(as.character(window_label), levels = WINDOW_LEVELS),
      contrast_label = factor(
        as.character(contrast_label),
        levels = c(
          "Multi after same target\nvs single conversation",
          "Multi after different political\nvs single conversation",
          "Multi after nonpolitical\nvs single conversation",
          "Prior: same target, different thread",
          "Prior: different political subreddit",
          "Prior: nonpolitical subreddit"
        )
      )
    )

  if (nrow(d) == 0) {
    message_ts(
      "No mixed time-facet rows: ", model_family_value,
      " | ", parameterization_value, " | ", outcome_value
    )
    return(invisible(NULL))
  }

  formula_text <- formula_for_plot(
    audit_type_value = "switching",
    model_family_value = model_family_value,
    outcome_value = outcome_value,
    analysis_definition_value = "legacy_def1_bin_local",
    parameterization_value = parameterization_value
  )

  ref <- unique(d$ref_value)[1]
  pd <- position_dodge(width = 0.46)

  p <- ggplot(
    d,
    aes(
      x = contrast_label,
      y = plot_estimate,
      color = design_label,
      group = design_label
    )
  ) +
    geom_hline(
      yintercept = ref,
      linetype = "dashed",
      linewidth = 0.4,
      color = "grey40"
    ) +
    geom_errorbar(
      aes(ymin = plot_ci_low, ymax = plot_ci_high),
      width = 0.10,
      linewidth = 0.45,
      position = pd
    ) +
    geom_point(position = pd, size = 2.45) +
    geom_text(
      aes(label = n_label),
      position = pd,
      vjust = -0.85,
      size = 2.65,
      show.legend = FALSE
    ) +
    facet_wrap(~ window_label, nrow = 1, scales = "fixed") +
    labs(
      title = paste0(
        pretty_model_family(model_family_value), " · ",
        pretty_parameterization(parameterization_value), " · ",
        unique(d$outcome_label)[1]
      ),
      subtitle = paste0(
        "Legacy bin-local versus cumulative-lookback Def 1. Each panel is a declared lag bin; ",
        "each x-axis category is its multi-conversation minus single-conversation contrast. ",
        "All time-bin facets share one y-axis.\nFormula: ", formula_text
      ),
      x = "Conversation category (each contrast relative to single conversation)",
      y = unique(d$y_axis_title)[1],
      color = "Def 1 implementation",
      caption = paste(
        "Points and intervals are model-based estimates with 95% confidence intervals, not raw outcome means.",
        "The 0–5m candidate universes are definitionally identical; any displayed difference there reflects independent deterministic sampling.",
        "The 5–10m and 10–15m cumulative conditions exclude more-recent prior activity."
      )
    ) +
    theme_model(base_size = 10.25) +
    theme(
      axis.text.x = element_text(angle = 18, hjust = 1),
      strip.text = element_text(size = 9),
      plot.subtitle = element_text(size = 8.15),
      plot.caption = element_text(size = 7.6)
    )

  p <- add_shared_y_scale(p, d, ref)

  save_plot(
    p,
    paste0(
      "01b_mixed_design_comparison_by_time_facet__",
      make_stub(model_family_value), "__",
      make_stub(parameterization_value), "__",
      make_stub(outcome_value)
    ),
    width = 15,
    height = 7.8
  )

  invisible(p)
}

plot_matched_pair_design_comparison_by_time_facet <- function(outcome_value) {
  d <- matched_pair_effects |>
    filter(
      outcome_id == outcome_value,
      term == "multi_indicator",
      analysis_definition %in% ANALYSIS_DEFINITION_LEVELS
    ) |>
    prepare_switching_scale() |>
    mutate(
      window_label = factor(as.character(window_label), levels = WINDOW_LEVELS),
      context_label = factor(
        pretty_context(prior_context_type),
        levels = pretty_context(PRIOR_CONTEXT_TYPE_LEVELS)
      )
    )

  if (nrow(d) == 0) {
    message_ts("No matched-pair time-facet rows: ", outcome_value)
    return(invisible(NULL))
  }

  formula_text <- formula_for_plot(
    audit_type_value = "matched_pair",
    model_family_value = "matched_pair_fixed_effect",
    outcome_value = outcome_value,
    analysis_definition_value = "legacy_def1_bin_local"
  )

  ref <- unique(d$ref_value)[1]
  pd <- position_dodge(width = 0.46)

  p <- ggplot(
    d,
    aes(
      x = context_label,
      y = plot_estimate,
      color = design_label,
      group = design_label
    )
  ) +
    geom_hline(
      yintercept = ref,
      linetype = "dashed",
      linewidth = 0.4,
      color = "grey40"
    ) +
    geom_errorbar(
      aes(ymin = plot_ci_low, ymax = plot_ci_high),
      width = 0.10,
      linewidth = 0.45,
      position = pd
    ) +
    geom_point(position = pd, size = 2.45) +
    geom_text(
      aes(label = n_label),
      position = pd,
      vjust = -0.85,
      size = 2.65,
      show.legend = FALSE
    ) +
    facet_wrap(~ window_label, nrow = 1, scales = "fixed") +
    labs(
      title = paste0(
        "Matched-pair fixed-effect model · ", unique(d$outcome_label)[1]
      ),
      subtitle = paste0(
        "Legacy bin-local versus cumulative-lookback Def 1. Each panel is a declared lag bin; ",
        "each x-axis category is a within-pair multi-conversation minus matched single-conversation effect. ",
        "All time-bin facets share one y-axis.\nFormula: ", formula_text
      ),
      x = "Prior-conversation category (within-pair multi minus matched single)",
      y = unique(d$y_axis_title)[1],
      color = "Def 1 implementation",
      caption = paste(
        "Pair fixed effects absorb the matched pair. Standard errors are clustered by author.",
        "For binary outcomes, points and intervals are odds ratios."
      )
    ) +
    theme_model(base_size = 10.25) +
    theme(
      axis.text.x = element_text(angle = 18, hjust = 1),
      strip.text = element_text(size = 9),
      plot.subtitle = element_text(size = 8.15)
    )

  p <- add_shared_y_scale(p, d, ref)

  save_plot(
    p,
    paste0(
      "02b_matched_pair_design_comparison_by_time_facet__",
      make_stub(outcome_value)
    ),
    width = 15,
    height = 7.8
  )

  invisible(p)
}

for (model_family_value in c(
  "legacy_formula_replication",
  "legacy_formula_target_adjusted"
)) {
  for (parameterization_value in SWITCHING_PARAMETERIZATION_LEVELS) {
    for (outcome_value in OUTCOME_LEVELS) {
      plot_mixed_design_comparison_by_time_facet(
        model_family_value,
        parameterization_value,
        outcome_value
      )
    }
  }
}

for (outcome_value in OUTCOME_LEVELS) {
  plot_matched_pair_design_comparison_by_time_facet(outcome_value)
}


# ============================================================
# 7. Formal implementation-difference figures
# ============================================================

plot_implementation_difference <- function(outcome_value) {
  d <- implementation_difference |>
    filter(outcome_id == outcome_value) |>
    mutate(
      context_label = factor(
        pretty_context(prior_context_type),
        levels = pretty_context(PRIOR_CONTEXT_TYPE_LEVELS)
      )
    ) |>
    prepare_implementation_difference_scale()

  if (nrow(d) == 0) {
    message_ts("No formal implementation-difference rows: ", outcome_value)
    return(invisible(NULL))
  }

  formula_text <- formula_for_plot(
    audit_type_value = "implementation_difference",
    model_family_value = "implementation_difference_matched_pair_fixed_effect",
    outcome_value = outcome_value
  )

  ref <- unique(d$ref_value)[1]

  p <- ggplot(d, aes(x = window_label, y = plot_estimate)) +
    geom_hline(
      yintercept = ref,
      linetype = "dashed",
      linewidth = 0.4,
      color = "grey40"
    ) +
    geom_errorbar(
      aes(ymin = plot_ci_low, ymax = plot_ci_high),
      width = 0.08,
      linewidth = 0.45
    ) +
    geom_point(size = 2.45) +
    geom_text(aes(label = n_label), vjust = -0.85, size = 2.75) +
    # Shared y-axis across all context facets.
    facet_wrap(~ context_label, ncol = 1, scales = "fixed") +
    labs(
      title = paste0(
        "Formal cumulative-versus-legacy switching-effect difference · ",
        unique(d$outcome_label)[1]
      ),
      subtitle = paste0(
        "Each point estimates [cumulative (multi minus single)] minus [legacy (multi minus single)]. ",
        "All facets share one y-axis.\nFormula: ", formula_text
      ),
      x = "Declared prior-conversation lag bin",
      y = unique(d$y_axis_title)[1],
      caption = paste(
        "For binary outcomes, points are ratios of odds ratios. A value of 1 indicates no implementation difference.",
        "For Gaussian outcomes, a value of 0 indicates no implementation difference."
      )
    ) +
    theme_model(base_size = 10.75) +
    theme(
      strip.text = element_text(size = 9),
      plot.subtitle = element_text(size = 8.4)
    )

  p <- add_shared_y_scale(p, d, ref)

  save_plot(
    p,
    paste0("03_formal_implementation_difference__", make_stub(outcome_value)),
    width = 11,
    height = 9
  )

  invisible(p)
}

for (outcome_value in OUTCOME_LEVELS) {
  plot_implementation_difference(outcome_value)
}


# ============================================================
# 7b. Formal implementation difference by time-bin facet
# ============================================================

plot_implementation_difference_by_time_facet <- function(outcome_value) {
  d <- implementation_difference |>
    filter(outcome_id == outcome_value) |>
    prepare_implementation_difference_scale() |>
    mutate(
      window_label = factor(as.character(window_label), levels = WINDOW_LEVELS),
      context_label = factor(
        pretty_context(prior_context_type),
        levels = pretty_context(PRIOR_CONTEXT_TYPE_LEVELS)
      )
    )

  if (nrow(d) == 0) {
    message_ts("No formal implementation-difference time-facet rows: ", outcome_value)
    return(invisible(NULL))
  }

  formula_text <- formula_for_plot(
    audit_type_value = "implementation_difference",
    model_family_value = "implementation_difference_matched_pair_fixed_effect",
    outcome_value = outcome_value
  )

  ref <- unique(d$ref_value)[1]

  p <- ggplot(d, aes(x = context_label, y = plot_estimate)) +
    geom_hline(
      yintercept = ref,
      linetype = "dashed",
      linewidth = 0.4,
      color = "grey40"
    ) +
    geom_errorbar(
      aes(ymin = plot_ci_low, ymax = plot_ci_high),
      width = 0.10,
      linewidth = 0.45
    ) +
    geom_point(size = 2.45) +
    geom_text(aes(label = n_label), vjust = -0.85, size = 2.65) +
    facet_wrap(~ window_label, nrow = 1, scales = "fixed") +
    labs(
      title = paste0(
        "Formal cumulative-versus-legacy switching-effect difference · ",
        unique(d$outcome_label)[1]
      ),
      subtitle = paste0(
        "Each panel is a declared lag bin. Each category estimates [cumulative (multi minus single)] ",
        "minus [legacy (multi minus single)]. All time-bin facets share one y-axis.\nFormula: ",
        formula_text
      ),
      x = "Prior-conversation category",
      y = unique(d$y_axis_title)[1],
      caption = paste(
        "For binary outcomes, points are ratios of odds ratios. A value of 1 indicates no implementation difference.",
        "For Gaussian outcomes, a value of 0 indicates no implementation difference."
      )
    ) +
    theme_model(base_size = 10.25) +
    theme(
      axis.text.x = element_text(angle = 18, hjust = 1),
      strip.text = element_text(size = 9),
      plot.subtitle = element_text(size = 8.15)
    )

  p <- add_shared_y_scale(p, d, ref)

  save_plot(
    p,
    paste0(
      "03b_formal_implementation_difference_by_time_facet__",
      make_stub(outcome_value)
    ),
    width = 15,
    height = 7.8
  )

  invisible(p)
}

for (outcome_value in OUTCOME_LEVELS) {
  plot_implementation_difference_by_time_facet(outcome_value)
}


# ============================================================
# 8. Pooled matched-pair coefficient figures
# ============================================================

plot_pooled_design_coefficients <- function(outcome_value) {
  d <- pooled_pair_tidy |>
    filter(
      outcome_id == outcome_value,
      stringr::str_detect(term, "multi_indicator"),
      analysis_definition %in% ANALYSIS_DEFINITION_LEVELS
    ) |>
    prepare_switching_scale() |>
    mutate(
      term_label = pretty_pooled_term(term),
      term_label = forcats::fct_rev(forcats::fct_inorder(term_label))
    )

  if (nrow(d) == 0) {
    message_ts("No pooled matched-pair rows: ", outcome_value)
    return(invisible(NULL))
  }

  formula_text <- formula_for_plot(
    audit_type_value = "pooled_pair",
    model_family_value = "pooled_matched_pair_fixed_effect",
    outcome_value = outcome_value,
    analysis_definition_value = "legacy_def1_bin_local"
  )

  ref <- unique(d$ref_value)[1]
  pd <- position_dodge(width = 0.45)

  p <- ggplot(
    d,
    aes(
      x = plot_estimate,
      y = term_label,
      color = design_label,
      group = design_label
    )
  ) +
    geom_vline(
      xintercept = ref,
      linetype = "dashed",
      linewidth = 0.4,
      color = "grey40"
    ) +
    geom_errorbarh(
      aes(xmin = plot_ci_low, xmax = plot_ci_high),
      height = 0.16,
      linewidth = 0.45,
      position = pd
    ) +
    geom_point(position = pd, size = 2.35) +
    facet_wrap(~ design_label, ncol = 1, scales = "fixed") +
    labs(
      title = paste0(
        "Pooled matched-pair fixed-effect coefficients · ", unique(d$outcome_label)[1]
      ),
      subtitle = paste0(
        "Legacy bin-local and cumulative-lookback Def 1 pooled models. ",
        "Both design facets share one x-axis, allowing direct coefficient-scale comparison.\n",
        "Formula: ", formula_text
      ),
      x = unique(d$y_axis_title)[1],
      y = "Coefficient term",
      color = "Def 1 implementation",
      caption = "For binary outcomes, coefficients are exponentiated: main effects are odds ratios and interaction terms are odds-ratio multipliers."
    ) +
    theme_model(base_size = 10) +
    theme(
      strip.text = element_text(size = 9),
      plot.subtitle = element_text(size = 8.25)
    )

  save_plot(
    p,
    paste0("04_pooled_matched_pair_coefficients_by_design__", make_stub(outcome_value)),
    width = 13,
    height = max(7, 0.58 * dplyr::n_distinct(d$term_label) + 4)
  )

  invisible(p)
}

for (outcome_value in OUTCOME_LEVELS) {
  plot_pooled_design_coefficients(outcome_value)
}


# ============================================================
# 9. Prior-feedback design comparison figures
# ============================================================

plot_prior_feedback_design_comparison <- function(model_family_value,
                                                  prior_sample_value,
                                                  parameterization_value,
                                                  outcome_value) {
  d <- prior_tidy |>
    filter(
      model_family == model_family_value,
      prior_feedback_sample == prior_sample_value,
      parameterization_id == parameterization_value,
      outcome_id == outcome_value,
      analysis_definition %in% ANALYSIS_DEFINITION_LEVELS,
      stringr::str_detect(term, "prior_score_bin")
    ) |>
    prepare_switching_scale() |>
    mutate(
      term_label = pretty_prior_term(term),
      term_label = forcats::fct_rev(forcats::fct_inorder(term_label))
    )

  if (nrow(d) == 0) {
    message_ts(
      "No prior-feedback design-comparison rows: ", model_family_value,
      " | ", parameterization_value, " | ", outcome_value
    )
    return(invisible(NULL))
  }

  formula_text <- formula_for_plot(
    audit_type_value = "prior_feedback",
    model_family_value = model_family_value,
    outcome_value = outcome_value,
    analysis_definition_value = "legacy_def1_bin_local",
    parameterization_value = parameterization_value,
    prior_feedback_sample_value = prior_sample_value
  )

  ref <- unique(d$ref_value)[1]
  pd <- position_dodge(width = 0.50)

  p <- ggplot(
    d,
    aes(
      x = plot_estimate,
      y = term_label,
      color = design_label,
      group = design_label
    )
  ) +
    geom_vline(
      xintercept = ref,
      linetype = "dashed",
      linewidth = 0.4,
      color = "grey40"
    ) +
    geom_errorbarh(
      aes(xmin = plot_ci_low, xmax = plot_ci_high),
      height = 0.18,
      linewidth = 0.45,
      position = pd
    ) +
    geom_point(position = pd, size = 2.35) +
    labs(
      title = paste0(
        pretty_model_family(model_family_value), " · ",
        pretty_parameterization(parameterization_value), " · ",
        unique(d$outcome_label)[1]
      ),
      subtitle = paste0(
        "Legacy bin-local versus cumulative-lookback Def 1 prior-feedback models. ",
        "Reference prior score category: exactly 1.\nFormula: ", formula_text
      ),
      x = unique(d$y_axis_title)[1],
      y = "Prior-feedback coefficient term",
      color = "Def 1 implementation",
      caption = "For binary outcomes, x values are exponentiated coefficients. Interaction terms are multiplicative changes relative to their reference category."
    ) +
    theme_model(base_size = 10) +
    theme(plot.subtitle = element_text(size = 8.25))

  save_plot(
    p,
    paste0(
      "05_prior_feedback_design_comparison__",
      make_stub(model_family_value), "__",
      make_stub(prior_sample_value), "__",
      make_stub(parameterization_value), "__",
      make_stub(outcome_value)
    ),
    width = 13,
    height = max(6, 0.55 * dplyr::n_distinct(d$term_label) + 3)
  )

  invisible(p)
}

for (model_family_value in c(
  "legacy_formula_replication",
  "legacy_formula_target_adjusted"
)) {
  for (prior_sample_value in PLOT_PRIOR_FEEDBACK_SAMPLES) {
    for (parameterization_value in PRIOR_FEEDBACK_PARAMETERIZATION_LEVELS) {
      for (outcome_value in PRIOR_OUTCOME_LEVELS) {
        plot_prior_feedback_design_comparison(
          model_family_value,
          prior_sample_value,
          parameterization_value,
          outcome_value
        )
      }
    }
  }
}


# ============================================================
# 10. Export plot-ready tables and index
# ============================================================

mixed_comparison_table <- switching_contrasts |>
  filter(
    model_family %in% c(
      "legacy_formula_replication",
      "legacy_formula_target_adjusted"
    ),
    analysis_definition %in% ANALYSIS_DEFINITION_LEVELS,
    parameterization_id %in% SWITCHING_PARAMETERIZATION_LEVELS,
    outcome_id %in% OUTCOME_LEVELS,
    contrast_type %in% c(
      "state_multi_minus_single",
      "within_context_multi_minus_single"
    )
  ) |>
  add_switching_contrast_label() |>
  prepare_switching_scale() |>
  select(
    analysis_definition, comparison_implementation, multi_definition,
    model_family, parameterization_id, outcome_id, family,
    window_label, prior_context_type, contrast, contrast_type, contrast_label,
    estimate, conf.low, conf.high, plot_estimate, plot_ci_low, plot_ci_high,
    n_model_rows, n_model_pairs, model_id
  ) |>
  arrange(model_family, parameterization_id, outcome_id, contrast_label, window_label, analysis_definition)
write_table(mixed_comparison_table, "legacy_vs_cumulative_mixed_switching_contrasts.csv")

matched_pair_comparison_table <- matched_pair_effects |>
  filter(
    analysis_definition %in% ANALYSIS_DEFINITION_LEVELS,
    term == "multi_indicator"
  ) |>
  prepare_switching_scale() |>
  select(
    analysis_definition, comparison_implementation, multi_definition,
    outcome_id, family, window_label, prior_context_type,
    estimate, conf.low, conf.high, plot_estimate, plot_ci_low, plot_ci_high,
    n_model_rows, n_model_pairs, model_id
  ) |>
  arrange(outcome_id, prior_context_type, window_label, analysis_definition)
write_table(
  matched_pair_comparison_table,
  "legacy_vs_cumulative_matched_pair_multi_minus_single_effects.csv"
)

implementation_difference_table <- implementation_difference |>
  prepare_implementation_difference_scale() |>
  select(
    outcome_id, family, window_label, prior_context_type, term,
    estimate, conf.low, conf.high, plot_estimate, plot_ci_low, plot_ci_high,
    n_model_rows, n_model_pairs, model_id
  ) |>
  arrange(outcome_id, prior_context_type, window_label)
write_table(
  implementation_difference_table,
  "formal_cumulative_minus_legacy_switching_effect_difference.csv"
)

prior_feedback_comparison_table <- prior_tidy |>
  filter(
    analysis_definition %in% ANALYSIS_DEFINITION_LEVELS,
    stringr::str_detect(term, "prior_score_bin")
  ) |>
  prepare_switching_scale() |>
  mutate(term_label = pretty_prior_term(term)) |>
  select(
    analysis_definition, comparison_implementation, multi_definition,
    model_family, prior_feedback_sample, parameterization_id,
    outcome_id, family, term, term_label,
    estimate, conf.low, conf.high, plot_estimate, plot_ci_low, plot_ci_high,
    n_model_rows, n_model_pairs, model_id
  ) |>
  arrange(model_family, prior_feedback_sample, parameterization_id, outcome_id, term_label, analysis_definition)
write_table(
  prior_feedback_comparison_table,
  "legacy_vs_cumulative_prior_feedback_coefficients.csv"
)

plot_index <- tibble::tribble(
  ~file_prefix, ~purpose,
  "01_mixed_design_comparison", "Mixed-model legacy-formula replication and target-adjusted comparisons. Legacy bin-local and cumulative-lookback Def 1 appear together. Prior-context/state facets use a shared y-axis within each figure.",
  "01b_mixed_design_comparison_by_time_facet", "Alternate mixed-model orientation. Each lag bin is a side-by-side facet, and conversation categories appear on the x-axis within panels. All three time facets share one y-axis.",
  "02_matched_pair_design_comparison", "Primary matched-pair fixed-effect or conditional-logit multi-minus-single effects. The three context facets share a y-axis within each outcome figure.",
  "02b_matched_pair_design_comparison_by_time_facet", "Alternate matched-pair orientation. Each lag bin is a side-by-side facet, and prior-conversation categories appear on the x-axis within panels. All three time facets share one y-axis.",
  "03_formal_implementation_difference", "Supplementary formal coefficient for cumulative multi-minus-single effect minus legacy multi-minus-single effect. For binary outcomes, this is a ratio of odds ratios.",
  "03b_formal_implementation_difference_by_time_facet", "Alternate formal-difference orientation. Each lag bin is a side-by-side facet and prior-conversation categories appear on the x-axis. All three time facets share one y-axis.",
  "04_pooled_matched_pair_coefficients_by_design", "Pooled matched-pair coefficient plots, with a shared x-axis across the two design facets.",
  "05_prior_feedback_design_comparison", "Prior-feedback models among multi-conversation anchors, comparing the two Def 1 implementations."
)
write_table(plot_index, "model_visualization_plot_index.csv")

message_ts("Done. Plot outputs written to: ", VIS_DIR)

