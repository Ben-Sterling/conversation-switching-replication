# ============================================================
# 008b_plot_cumulative_def1_focal_vs_elsewhere_one_hour_state_only.R
#
# Purpose
# Plot the cumulative Definition 1 state-only one-hour focal-versus-elsewhere
# first-next-comment destination model. The outcome is conditional on the
# author making any observed next comment within one hour:
#
#   1 = first next comment is in the focal anchor post/thread
#   0 = first next comment is in another post/thread
#
# It produces:
#   A. Category-specific multi-minus-single relative focal-return odds ratios,
#      faceted by prior-lag bin.
#   B. Direct pairwise category-effect differences, as ratios of the
#      category-specific odds ratios, faceted by prior-lag bin.
#
# Prerequisites
#   1. 007b_cumulative_def1_focal_vs_elsewhere_one_hour_state_only.R
#   2. 007c_extract_cumulative_def1_focal_vs_elsewhere_one_hour_category_tests.R
# ============================================================

# ============================================================
# 0. Packages
# ============================================================

required_packages <- c("tidyverse", "readr", "stringr", "forcats", "scales")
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
MODEL_FAMILY <- "cumulative_def1_focal_vs_elsewhere_one_hour_state_only"
OUTCOME_ID <- "focal_vs_elsewhere_first_next_comment_one_hour"

WINDOW_LEVELS <- c("0-5m", "5-10m", "10-15m")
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

FIG_DPI <- 300


# ============================================================
# 2. Paths and helpers
# ============================================================

message_ts <- function(...) {
  message(format(Sys.time(), "%Y-%m-%d %H:%M:%S"), " | ", ...)
}

read_required_csv <- function(path, description) {
  if (!file.exists(path)) {
    stop(
      "Missing ", description, ": ", path,
      "\nRun the corresponding one-hour 007b/007c scripts first."
    )
  }
  message_ts("Reading: ", path)
  readr::read_csv(path, show_col_types = FALSE)
}

write_table <- function(data, filename, table_dir) {
  if (is.null(data) || nrow(data) == 0) {
    message_ts("Skipping empty table: ", filename)
    return(invisible(NULL))
  }
  path <- file.path(table_dir, filename)
  readr::write_csv(data, path)
  message_ts("Wrote table: ", path)
  invisible(path)
}

save_plot <- function(plot, filename, vis_dir) {
  png_path <- file.path(vis_dir, paste0(filename, ".png"))
  pdf_path <- file.path(vis_dir, paste0(filename, ".pdf"))
  ggplot2::ggsave(png_path, plot, width = 17, height = 8.6, dpi = FIG_DPI)
  ggplot2::ggsave(pdf_path, plot, width = 17, height = 8.6)
  message_ts("Wrote plot: ", png_path)
  invisible(png_path)
}

theme_model <- function(base_size = 10.5) {
  ggplot2::theme_minimal(base_size = base_size) +
    ggplot2::theme(
      panel.grid.minor = element_blank(),
      panel.grid.major.y = element_blank(),
      legend.position = "none",
      plot.title.position = "plot",
      plot.caption.position = "plot",
      strip.text = element_text(face = "bold", size = 8.8),
      axis.text.x = element_text(size = 8.4),
      plot.subtitle = element_text(size = 8.2),
      plot.caption = element_text(size = 7.6, hjust = 0)
    )
}

first_existing_column <- function(data, candidates) {
  found <- candidates[candidates %in% names(data)]
  if (length(found) == 0) return(NULL)
  found[[1]]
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

format_or <- function(value) {
  paste0("OR = ", scales::number(value, accuracy = .001))
}

format_or_ratio <- function(value) {
  paste0("OR ratio = ", scales::number(value, accuracy = .001))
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

common_y_limits <- function(ci_low, ci_high, reference, reserve_annotation = FALSE) {
  lower_observed <- min(c(ci_low, reference), na.rm = TRUE)
  upper_observed <- max(c(ci_high, reference), na.rm = TRUE)

  if (!is.finite(lower_observed) || !is.finite(upper_observed)) return(c(0.5, 1.5))

  span <- upper_observed - lower_observed
  if (!is.finite(span) || span <= 0) {
    span <- max(abs(c(lower_observed, upper_observed, reference)), 1) * 0.20
  }

  lower_padding <- if (reserve_annotation) 0.62 else 0.10
  lower <- lower_observed - lower_padding * span
  upper <- upper_observed + 0.15 * span
  if (reference == 1 && lower_observed > 0) lower <- max(0.01, lower)

  c(lower, upper)
}

MODEL_OUT_DIR <- file.path(
  PATHS$run_root,
  "switching_models_legacy_def1_vs_cumulative_def1"
)
AUDIT_DIR <- file.path(MODEL_OUT_DIR, "design_audit")
CATEGORY_TEST_DIR <- file.path(
  MODEL_OUT_DIR,
  "focal_vs_elsewhere_one_hour_category_difference_tests"
)
VIS_DIR <- file.path(
  MODEL_OUT_DIR,
  "model_visualizations_cumulative_def1_focal_vs_elsewhere_one_hour_state_only"
)
TABLE_DIR <- file.path(VIS_DIR, "tables")
dir.create(VIS_DIR, recursive = TRUE, showWarnings = FALSE)
dir.create(TABLE_DIR, recursive = TRUE, showWarnings = FALSE)


# ============================================================
# 3. Read model and category-test outputs
# ============================================================

contrasts_raw <- read_required_csv(
  file.path(
    MODEL_OUT_DIR,
    "cumulative_def1_focal_vs_elsewhere_one_hour_state_only_contrasts.csv"
  ),
  "one-hour state-only contrasts"
)

formula_audit_raw <- read_required_csv(
  file.path(
    AUDIT_DIR,
    "cumulative_def1_focal_vs_elsewhere_one_hour_state_only_formula_audit.csv"
  ),
  "one-hour state-only formula audit"
)

pairwise_raw <- read_required_csv(
  file.path(
    CATEGORY_TEST_DIR,
    "cumulative_def1_focal_vs_elsewhere_one_hour_state_only_pairwise_category_tests_tukey.csv"
  ),
  "one-hour Tukey category tests"
)

omnibus_raw <- read_required_csv(
  file.path(
    CATEGORY_TEST_DIR,
    "cumulative_def1_focal_vs_elsewhere_one_hour_state_only_omnibus_category_heterogeneity_tests.csv"
  ),
  "one-hour omnibus category tests"
)


# ============================================================
# 4. Standardize model results and panel metadata
# ============================================================

required_effect_columns <- c(
  "analysis_definition", "comparison_implementation", "multi_definition",
  "model_family", "parameterization_id", "outcome_id", "contrast_type",
  "contrast", "window_label", "estimate", "conf.low", "conf.high",
  "n_model_rows", "n_model_pairs", "n_complete_active_pairs",
  "n_focal_first_next", "n_elsewhere_first_next"
)
missing_effect_columns <- setdiff(required_effect_columns, names(contrasts_raw))
if (length(missing_effect_columns) > 0) {
  stop(
    "One-hour contrasts CSV is missing required columns: ",
    paste(missing_effect_columns, collapse = ", ")
  )
}

state_effects <- contrasts_raw |>
  filter(
    analysis_definition == ANALYSIS_DEFINITION,
    comparison_implementation == COMPARISON_IMPLEMENTATION,
    multi_definition == MULTI_DEFINITION,
    model_family == MODEL_FAMILY,
    parameterization_id == PARAMETERIZATION,
    outcome_id == OUTCOME_ID,
    contrast_type == "state_multi_minus_single",
    contrast %in% STATE_CONTRAST_ORDER
  ) |>
  mutate(
    window_label = factor(as.character(window_label), levels = WINDOW_LEVELS),
    contrast = factor(as.character(contrast), levels = STATE_CONTRAST_ORDER),
    category_label = factor(
      pretty_state_contrast(contrast),
      levels = pretty_state_contrast(STATE_CONTRAST_ORDER)
    ),
    estimate = suppressWarnings(as.numeric(estimate)),
    conf.low = suppressWarnings(as.numeric(conf.low)),
    conf.high = suppressWarnings(as.numeric(conf.high)),
    n_model_rows = suppressWarnings(as.numeric(n_model_rows)),
    n_model_pairs = suppressWarnings(as.numeric(n_model_pairs)),
    n_complete_active_pairs = suppressWarnings(as.numeric(n_complete_active_pairs)),
    n_focal_first_next = suppressWarnings(as.numeric(n_focal_first_next)),
    n_elsewhere_first_next = suppressWarnings(as.numeric(n_elsewhere_first_next)),
    plot_estimate = exp(estimate),
    plot_ci_low = exp(conf.low),
    plot_ci_high = exp(conf.high),
    reference_value = 1
  )

if (nrow(state_effects) != length(WINDOW_LEVELS) * length(STATE_CONTRAST_ORDER)) {
  stop(
    "Expected ", length(WINDOW_LEVELS) * length(STATE_CONTRAST_ORDER),
    " state-effect rows but found ", nrow(state_effects),
    ". Confirm that all three one-hour 007b models completed."
  )
}

required_pairwise_columns <- c(
  "analysis_definition", "comparison_implementation", "multi_definition",
  "model_family", "parameterization_id", "outcome_id", "contrast",
  "window_label", "estimate", "conf.low", "conf.high", "p.value_tukey"
)
missing_pairwise_columns <- setdiff(required_pairwise_columns, names(pairwise_raw))
if (length(missing_pairwise_columns) > 0) {
  stop(
    "One-hour pairwise-test CSV is missing required columns: ",
    paste(missing_pairwise_columns, collapse = ", ")
  )
}

pairwise_tests <- pairwise_raw |>
  filter(
    analysis_definition == ANALYSIS_DEFINITION,
    comparison_implementation == COMPARISON_IMPLEMENTATION,
    multi_definition == MULTI_DEFINITION,
    model_family == MODEL_FAMILY,
    parameterization_id == PARAMETERIZATION,
    outcome_id == OUTCOME_ID
  ) |>
  mutate(
    window_label = factor(as.character(window_label), levels = WINDOW_LEVELS),
    pairwise_key = pairwise_key(contrast),
    pairwise_label = factor(
      pretty_pairwise_contrast(contrast),
      levels = PAIRWISE_LABEL_LEVELS
    ),
    estimate = suppressWarnings(as.numeric(estimate)),
    conf.low = suppressWarnings(as.numeric(conf.low)),
    conf.high = suppressWarnings(as.numeric(conf.high)),
    p.value_tukey = suppressWarnings(as.numeric(p.value_tukey)),
    plot_estimate = exp(estimate),
    plot_ci_low = exp(conf.low),
    plot_ci_high = exp(conf.high),
    reference_value = 1,
    pairwise_line = paste0(
      dplyr::case_when(
        pairwise_key == "same_vs_different" ~ "ST−DP",
        pairwise_key == "same_vs_nonpolitical" ~ "ST−NP",
        pairwise_key == "different_vs_nonpolitical" ~ "DP−NP",
        TRUE ~ as.character(pairwise_label)
      ),
      ": ", format_or_ratio(plot_estimate),
      "; Tukey ", format_p(p.value_tukey)
    )
  )

required_omnibus_columns <- c(
  "analysis_definition", "comparison_implementation", "multi_definition",
  "model_family", "parameterization_id", "outcome_id", "window_label", "p.value"
)
missing_omnibus_columns <- setdiff(required_omnibus_columns, names(omnibus_raw))
if (length(missing_omnibus_columns) > 0) {
  stop(
    "One-hour omnibus-test CSV is missing required columns: ",
    paste(missing_omnibus_columns, collapse = ", ")
  )
}

omnibus_tests <- omnibus_raw |>
  filter(
    analysis_definition == ANALYSIS_DEFINITION,
    comparison_implementation == COMPARISON_IMPLEMENTATION,
    multi_definition == MULTI_DEFINITION,
    model_family == MODEL_FAMILY,
    parameterization_id == PARAMETERIZATION,
    outcome_id == OUTCOME_ID
  ) |>
  mutate(
    window_label = factor(as.character(window_label), levels = WINDOW_LEVELS),
    p.value = suppressWarnings(as.numeric(p.value)),
    omnibus_line = paste0("Category heterogeneity: ", format_p(p.value))
  )

if (nrow(pairwise_tests) != length(WINDOW_LEVELS) * length(PAIRWISE_LABEL_LEVELS) ||
    nrow(omnibus_tests) != length(WINDOW_LEVELS)) {
  stop(
    "Unexpected one-hour category-test row counts. Expected three pairwise and one omnibus result per lag bin."
  )
}

formula_text <- formula_audit_raw |>
  filter(
    analysis_definition == ANALYSIS_DEFINITION,
    comparison_implementation == COMPARISON_IMPLEMENTATION,
    multi_definition == MULTI_DEFINITION,
    model_family == MODEL_FAMILY,
    parameterization_id == PARAMETERIZATION,
    outcome_id == OUTCOME_ID
  ) |>
  pull(formula) |>
  first_nonmissing("Formula unavailable in model audit.") |>
  stringr::str_squish() |>
  stringr::str_wrap(width = 155)

panel_meta <- state_effects |>
  group_by(window_label) |>
  summarise(
    n_model_rows = first(n_model_rows),
    n_model_pairs = first(n_model_pairs),
    n_complete_active_pairs = first(n_complete_active_pairs),
    n_focal_first_next = first(n_focal_first_next),
    n_elsewhere_first_next = first(n_elsewhere_first_next),
    .groups = "drop"
  ) |>
  mutate(
    window_display = stringr::str_replace_all(as.character(window_label), "-", "–"),
    facet_label = paste0(
      window_display,
      "\nN = ", scales::comma(n_model_rows), " active rows | ",
      scales::comma(n_model_pairs), " pair IDs",
      "\nFocal first next = ", scales::comma(n_focal_first_next),
      " | elsewhere = ", scales::comma(n_elsewhere_first_next)
    )
  )

pairwise_annotation <- pairwise_tests |>
  mutate(
    pairwise_order = match(
      pairwise_key,
      c("same_vs_different", "same_vs_nonpolitical", "different_vs_nonpolitical")
    )
  ) |>
  arrange(window_label, pairwise_order) |>
  group_by(window_label) |>
  summarise(
    pairwise_lines = paste(pairwise_line, collapse = "\n"),
    .groups = "drop"
  ) |>
  left_join(
    omnibus_tests |>
      select(window_label, omnibus_line),
    by = "window_label"
  ) |>
  left_join(panel_meta, by = "window_label") |>
  mutate(
    annotation_text = paste(omnibus_line, pairwise_lines, sep = "\n"),
    annotation_x = "Same target\nother thread"
  )

write_table(
  state_effects,
  "cumulative_def1_focal_vs_elsewhere_one_hour_state_only_effect_plot_data.csv",
  TABLE_DIR
)
write_table(
  pairwise_annotation,
  "cumulative_def1_focal_vs_elsewhere_one_hour_state_only_panel_annotations.csv",
  TABLE_DIR
)


# ============================================================
# 5. Figure 1: Category-specific effects by prior-lag bin
# ============================================================

effects_data <- state_effects |>
  left_join(
    panel_meta |>
      select(window_label, facet_label),
    by = "window_label"
  ) |>
  mutate(
    facet_label = factor(
      facet_label,
      levels = panel_meta |>
        arrange(window_label) |>
        pull(facet_label)
    )
  )

annotation_data <- pairwise_annotation |>
  mutate(facet_label = factor(facet_label, levels = levels(effects_data$facet_label)))

y_limits_effects <- common_y_limits(
  effects_data$plot_ci_low,
  effects_data$plot_ci_high,
  reference = 1,
  reserve_annotation = TRUE
)
annotation_y <- y_limits_effects[1] + 0.035 * diff(y_limits_effects)
annotation_data <- annotation_data |>
  mutate(annotation_y = annotation_y)

p_effects <- ggplot(effects_data, aes(x = category_label, y = plot_estimate)) +
  geom_hline(yintercept = 1, linetype = "dashed", linewidth = 0.45, color = "grey40") +
  geom_errorbar(
    aes(ymin = plot_ci_low, ymax = plot_ci_high),
    width = 0.10,
    linewidth = 0.50
  ) +
  geom_point(size = 2.6) +
  geom_label(
    data = annotation_data,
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
  coord_cartesian(ylim = y_limits_effects, clip = "off") +
  labs(
    title = "Cumulative Definition 1 · One-hour focal versus elsewhere destination",
    subtitle = paste0(
      "Points are adjusted multi-conversation versus single-conversation odds ratios for the first next comment returning to the focal anchor thread rather than going elsewhere.\n",
      "The model is conditional on an observed first next comment within one hour. ST = same target, different thread; DP = different political subreddit; NP = nonpolitical subreddit.\n",
      "Formula: ", formula_text
    ),
    x = "Prior-conversation category",
    y = "Adjusted odds ratio for focal-thread return versus elsewhere\n(first next comment within one hour; multi versus single)",
    caption = paste0(
      "Reference line = 1. Facet strips report only anchors with a first observed next comment within one hour. ",
      "Annotations report a two-df omnibus category-heterogeneity test plus Tukey-adjusted pairwise category tests."
    )
  ) +
  theme_model(base_size = 10.4) +
  theme(
    axis.text.x = element_text(size = 8.5),
    plot.margin = margin(7, 7, 7, 7)
  )

save_plot(
  p_effects,
  "01_cumulative_def1_focal_vs_elsewhere_one_hour_state_only_effects_by_time",
  VIS_DIR
)


# ============================================================
# 6. Figure 2: Direct pairwise category differences by prior-lag bin
# ============================================================

pairwise_plot_data <- pairwise_tests |>
  left_join(
    panel_meta |>
      select(window_label, facet_label),
    by = "window_label"
  ) |>
  mutate(
    facet_label = factor(facet_label, levels = levels(effects_data$facet_label)),
    p_label = paste0("Tukey ", format_p(p.value_tukey))
  )

omnibus_for_plot <- omnibus_tests |>
  left_join(
    panel_meta |>
      select(window_label, facet_label),
    by = "window_label"
  ) |>
  mutate(facet_label = factor(facet_label, levels = levels(effects_data$facet_label)))

y_limits_pairwise <- common_y_limits(
  pairwise_plot_data$plot_ci_low,
  pairwise_plot_data$plot_ci_high,
  reference = 1,
  reserve_annotation = FALSE
)
top_label_y <- y_limits_pairwise[2] - 0.025 * diff(y_limits_pairwise)
omnibus_for_plot <- omnibus_for_plot |>
  mutate(
    omnibus_y = top_label_y,
    annotation_x = PAIRWISE_LABEL_LEVELS[[1]]
  )

p_pairwise <- ggplot(pairwise_plot_data, aes(x = pairwise_label, y = plot_estimate)) +
  geom_hline(yintercept = 1, linetype = "dashed", linewidth = 0.45, color = "grey40") +
  geom_errorbar(
    aes(ymin = plot_ci_low, ymax = plot_ci_high),
    width = 0.10,
    linewidth = 0.50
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
  coord_cartesian(ylim = y_limits_pairwise, clip = "off") +
  labs(
    title = "Cumulative Definition 1 · Direct category differences in one-hour focal return",
    subtitle = paste0(
      "Each point is the ratio of two category-specific multi-versus-single odds ratios for focal-thread return rather than elsewhere first-next-comment destination.\n",
      "All pairwise p values are Tukey-adjusted within prior-lag bin. Conditional on any observed first next comment within one hour.\n",
      "Formula: ", formula_text
    ),
    x = "Pairwise comparison of prior-conversation categories",
    y = "Ratio of category-specific multi-versus-single odds ratios\nfor focal-thread return versus elsewhere",
    caption = paste0(
      "Reference line = 1. Values above 1 indicate a larger multi-versus-single focal-return odds ratio for the first named category. ",
      "The label reports the two-df omnibus category-heterogeneity test."
    )
  ) +
  theme_model(base_size = 10.4) +
  theme(
    axis.text.x = element_text(angle = 15, hjust = 1, size = 8.3),
    plot.margin = margin(7, 7, 7, 7)
  )

save_plot(
  p_pairwise,
  "02_cumulative_def1_focal_vs_elsewhere_one_hour_state_only_pairwise_differences_by_time",
  VIS_DIR
)


# ============================================================
# 7. Plot index
# ============================================================

plot_index <- tibble::tribble(
  ~file_prefix, ~purpose,
  "01_cumulative_def1_focal_vs_elsewhere_one_hour_state_only_effects_by_time",
  "Primary state-only figures: category-specific multi-versus-single odds ratios for focal-thread first-next-comment return relative to elsewhere, conditional on any observed next comment within one hour.",
  "02_cumulative_def1_focal_vs_elsewhere_one_hour_state_only_pairwise_differences_by_time",
  "Companion direct category-comparison figures: ratios of category-specific multi-versus-single odds ratios, with Tukey-adjusted p values and an omnibus category-heterogeneity test.",
  "cumulative_def1_focal_vs_elsewhere_one_hour_state_only_effect_plot_data",
  "Plot-ready state-effect data for the conditional one-hour destination model.",
  "cumulative_def1_focal_vs_elsewhere_one_hour_state_only_panel_annotations",
  "Per-facet Tukey-adjusted pairwise and omnibus category-test annotations."
)
write_table(
  plot_index,
  "cumulative_def1_focal_vs_elsewhere_one_hour_state_only_plot_index.csv",
  TABLE_DIR
)

message_ts("Done. Plot outputs written to: ", VIS_DIR)
