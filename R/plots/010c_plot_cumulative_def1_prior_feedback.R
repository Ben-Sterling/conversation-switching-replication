# ============================================================
# 010c_plot_cumulative_def1_prior_feedback.R
#
# Plot prior-feedback associations by lag bin. One outcome is written
# per figure so Gaussian and binomial scales remain interpretable.
#
# The script produces separate figures for author-relative feedback and
# raw-score / prior-subreddit benchmark categories because their reference
# categories and estimands are not interchangeable.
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
TEST_DIR <- file.path(OUT_DIR, "tests")
VIS_DIR <- file.path(OUT_DIR, "visualizations")
TABLE_DIR <- file.path(VIS_DIR, "tables")
dir.create(VIS_DIR, recursive = TRUE, showWarnings = FALSE)
dir.create(TABLE_DIR, recursive = TRUE, showWarnings = FALSE)

read_csv_if_exists <- function(path) {
  if (!file.exists(path)) return(tibble())
  readr::read_csv(path, show_col_types = FALSE)
}

save_plot <- function(plot, filename, width = 10, height = 6) {
  ggplot2::ggsave(
    file.path(VIS_DIR, paste0(filename, ".png")),
    plot,
    width = width,
    height = height,
    dpi = 300
  )
  ggplot2::ggsave(
    file.path(VIS_DIR, paste0(filename, ".pdf")),
    plot,
    width = width,
    height = height
  )
}

theme_model <- function(base_size = 11) {
  ggplot2::theme_minimal(base_size = base_size) +
    ggplot2::theme(
      panel.grid.minor = element_blank(),
      panel.grid.major.y = element_blank(),
      legend.position = "bottom",
      plot.title.position = "plot",
      strip.text = element_text(face = "bold")
    )
}

make_stub <- function(x) {
  stringr::str_replace_all(
    stringr::str_to_lower(x),
    "[^a-z0-9]+",
    "_"
  ) |>
    stringr::str_replace_all("^_|_$", "")
}

relative_tests <- read_csv_if_exists(
  file.path(
    TEST_DIR,
    "cumulative_def1_prior_feedback_relative_bin_contrasts_holm.csv"
  )
)
continuous_trends <- read_csv_if_exists(
  file.path(
    OUT_DIR,
    "cumulative_def1_prior_feedback_continuous_trends_raw.csv"
  )
)
benchmark_tests <- read_csv_if_exists(
  file.path(
    TEST_DIR,
    "cumulative_def1_prior_feedback_benchmark_bin_contrasts_holm.csv"
  )
)

if (nrow(relative_tests) > 0) {
  get_ci_low <- function(data) {
    column <- c("ci_low", "lower.CL", "asymp.LCL", "conf.low")[c("ci_low", "lower.CL", "asymp.LCL", "conf.low") %in% names(data)][1]
    if (length(column) == 0 || is.na(column)) return(rep(NA_real_, nrow(data)))
    as.numeric(data[[column]])
  }
  get_ci_high <- function(data) {
    column <- c("ci_high", "upper.CL", "asymp.UCL", "conf.high")[c("ci_high", "upper.CL", "asymp.UCL", "conf.high") %in% names(data)][1]
    if (length(column) == 0 || is.na(column)) return(rep(NA_real_, nrow(data)))
    as.numeric(data[[column]])
  }

  relative_plot_data <- relative_tests |>
    filter(
      parameterization_id == "relative_feedback_bin_x_time"
    )

  relative_plot_data$ci_low <- get_ci_low(relative_plot_data)
  relative_plot_data$ci_high <- get_ci_high(relative_plot_data)

  relative_plot_data <- relative_plot_data |>
    mutate(
      window_label = factor(
        as.character(window_factor),
        levels = c("bin_0_5m", "bin_5_10m", "bin_10_15m"),
        labels = c("0-5m", "5-10m", "10-15m")
      ),
      contrast_label = recode(
        contrast,
        worse_minus_typical = "Worse than usual versus typical",
        better_minus_typical = "Better than usual versus typical"
      ),
      plot_estimate = if_else(family == "binomial", exp(estimate), estimate),
      plot_low = if_else(
        family == "binomial",
        exp(as.numeric(ci_low)),
        as.numeric(ci_low)
      ),
      plot_high = if_else(
        family == "binomial",
        exp(as.numeric(ci_high)),
        as.numeric(ci_high)
      ),
      reference_value = if_else(family == "binomial", 1, 0),
      p_label = paste0("Holm p ", p.value_holm_label),
      baseline_label = recode(
        baseline_sample,
        any_author_subreddit_history = "Any same-subreddit history",
        reliable_author_subreddit_history = "Reliable same-subreddit history"
      )
    )

  readr::write_csv(
    relative_plot_data,
    file.path(
      TABLE_DIR,
      "cumulative_def1_prior_feedback_relative_bin_plot_data.csv"
    )
  )

  for (outcome_value in unique(relative_plot_data$outcome_id)) {
    d <- relative_plot_data |>
      filter(outcome_id == outcome_value)

    reference <- unique(d$reference_value)[1]
    y_label <- if (unique(d$family)[1] == "binomial") {
      "Adjusted odds ratio relative to typical prior reception"
    } else {
      "Adjusted outcome contrast relative to typical prior reception"
    }

    p <- ggplot(
      d,
      aes(
        x = window_label,
        y = plot_estimate,
        ymin = plot_low,
        ymax = plot_high,
        shape = baseline_label,
        group = baseline_label
      )
    ) +
      geom_hline(yintercept = reference, linetype = "dashed", linewidth = 0.4) +
      geom_errorbar(
        position = position_dodge(width = 0.45),
        width = 0.12,
        linewidth = 0.5
      ) +
      geom_point(
        position = position_dodge(width = 0.45),
        size = 2.4
      ) +
      facet_wrap(~ contrast_label, nrow = 1, scales = "free_y") +
      labs(
        title = unique(d$outcome_label)[1],
        subtitle = "Prior reception relative to the author's earlier reception in the same prior subreddit.",
        x = "Prior-comment lag bin",
        y = y_label,
        shape = "Baseline-support sample",
        caption = "Error bars are 95% confidence intervals. Labels and values are available in the accompanying CSV."
      ) +
      theme_model()

    save_plot(
      p,
      paste0(
        "01_cumulative_def1_prior_feedback_relative_bins__",
        make_stub(outcome_value)
      ),
      width = 12,
      height = 6.5
    )
  }
}


# ============================================================
# Raw-score and prior-subreddit benchmark-category plots
#
# The benchmark models have no author-history baseline-support samples.
# Each feedback family is plotted separately because the reference category
# differs across the raw-score, mean ± SD, and extreme-1,000 definitions.
# ============================================================

if (nrow(benchmark_tests) > 0) {
  get_ci_low_benchmark <- function(data) {
    candidates <- c("ci_low", "lower.CL", "asymp.LCL", "conf.low")
    column <- candidates[candidates %in% names(data)][1]
    if (length(column) == 0 || is.na(column)) {
      return(rep(NA_real_, nrow(data)))
    }
    as.numeric(data[[column]])
  }

  get_ci_high_benchmark <- function(data) {
    candidates <- c("ci_high", "upper.CL", "asymp.UCL", "conf.high")
    column <- candidates[candidates %in% names(data)][1]
    if (length(column) == 0 || is.na(column)) {
      return(rep(NA_real_, nrow(data)))
    }
    as.numeric(data[[column]])
  }

  benchmark_plot_data <- benchmark_tests |>
    filter(parameterization_id == "benchmark_bin_x_time")

  benchmark_plot_data$ci_low <- get_ci_low_benchmark(benchmark_plot_data)
  benchmark_plot_data$ci_high <- get_ci_high_benchmark(benchmark_plot_data)

  benchmark_plot_data <- benchmark_plot_data |>
    mutate(
      window_label = factor(
        as.character(window_factor),
        levels = c("bin_0_5m", "bin_5_10m", "bin_10_15m"),
        labels = c("0-5m", "5-10m", "10-15m")
      ),
      feedback_family_label = recode(
        feedback_family,
        raw_prior_score_default = "Raw prior-score category",
        prior_score_relative_to_subreddit_mean_sd =
          "Prior score relative to prior-subreddit mean",
        prior_score_subreddit_extreme_1000 =
          "Prior-subreddit score-distribution extreme"
      ),
      benchmark_subtitle = case_when(
        feedback_family == "raw_prior_score_default" ~
          "Reference category: designated prior comment score = 1.",
        feedback_family == "prior_score_relative_to_subreddit_mean_sd" ~
          "Reference category: designated prior score within ±1 raw-score SD of its prior subreddit's observed mean.",
        feedback_family == "prior_score_subreddit_extreme_1000" ~
          "Reference category: middle of the observed prior-subreddit score distribution; extreme groups are the lowest or highest 1,000 scored comments.",
        TRUE ~ "Prior-reception benchmark category."
      ),
      contrast_label = case_when(
        contrast == "below_1_minus_score_equal_1" ~
          "Prior score < 1 versus score = 1",
        contrast == "above_1_minus_score_equal_1" ~
          "Prior score > 1 versus score = 1",
        contrast == "one_sd_below_subreddit_mean_minus_within_one_sd" ~
          "≥1 SD below mean versus within ±1 SD",
        contrast == "one_sd_above_subreddit_mean_minus_within_one_sd" ~
          "≥1 SD above mean versus within ±1 SD",
        contrast == "lowest_1000_minus_middle_score" ~
          "Lowest 1,000 versus middle score distribution",
        contrast == "highest_1000_minus_middle_score" ~
          "Highest 1,000 versus middle score distribution",
        TRUE ~ as.character(contrast)
      ),
      plot_estimate = if_else(family == "binomial", exp(estimate), estimate),
      plot_low = if_else(
        family == "binomial",
        exp(as.numeric(ci_low)),
        as.numeric(ci_low)
      ),
      plot_high = if_else(
        family == "binomial",
        exp(as.numeric(ci_high)),
        as.numeric(ci_high)
      ),
      reference_value = if_else(family == "binomial", 1, 0),
      p_label = paste0("Holm p ", p.value_holm_label)
    )

  readr::write_csv(
    benchmark_plot_data,
    file.path(
      TABLE_DIR,
      "cumulative_def1_prior_feedback_benchmark_bin_plot_data.csv"
    )
  )

  for (feedback_family_value in unique(benchmark_plot_data$feedback_family)) {
    for (outcome_value in unique(
      benchmark_plot_data$outcome_id[
        benchmark_plot_data$feedback_family == feedback_family_value
      ]
    )) {
      d <- benchmark_plot_data |>
        filter(
          feedback_family == feedback_family_value,
          outcome_id == outcome_value
        )

      if (nrow(d) == 0) next

      reference <- unique(d$reference_value)[1]
      y_label <- if (unique(d$family)[1] == "binomial") {
        "Adjusted odds ratio relative to the reference prior-reception category"
      } else {
        "Adjusted outcome contrast relative to the reference prior-reception category"
      }

      p <- ggplot(
        d,
        aes(
          x = window_label,
          y = plot_estimate,
          ymin = plot_low,
          ymax = plot_high,
          group = contrast_label
        )
      ) +
        geom_hline(
          yintercept = reference,
          linetype = "dashed",
          linewidth = 0.4
        ) +
        geom_errorbar(
          position = position_dodge(width = 0.45),
          width = 0.12,
          linewidth = 0.5
        ) +
        geom_point(
          position = position_dodge(width = 0.45),
          size = 2.4
        ) +
        facet_wrap(~ contrast_label, nrow = 1, scales = "free_y") +
        labs(
          title = paste0(
            unique(d$feedback_family_label)[1],
            ": ",
            unique(d$outcome_label)[1]
          ),
          subtitle = unique(d$benchmark_subtitle)[1],
          x = "Prior-comment lag bin",
          y = y_label,
          caption = "Error bars are 95% confidence intervals. Holm-adjusted p-values and estimates are available in the accompanying CSV."
        ) +
        theme_model()

      save_plot(
        p,
        paste0(
          "01b_cumulative_def1_prior_feedback_benchmark_bins__",
          make_stub(feedback_family_value),
          "__",
          make_stub(outcome_value)
        ),
        width = 12,
        height = 6.5
      )
    }
  }
}

if (nrow(continuous_trends) > 0) {
  trend_column <- if ("estimate" %in% names(continuous_trends)) {
    "estimate"
  } else {
    grep("\\.trend$", names(continuous_trends), value = TRUE)[1]
  }

  get_ci_low_cont <- function(data) {
    column <- c("lower.CL", "asymp.LCL")[c("lower.CL", "asymp.LCL") %in% names(data)][1]
    if (length(column) == 0 || is.na(column)) return(rep(NA_real_, nrow(data)))
    as.numeric(data[[column]])
  }
  get_ci_high_cont <- function(data) {
    column <- c("upper.CL", "asymp.UCL")[c("upper.CL", "asymp.UCL") %in% names(data)][1]
    if (length(column) == 0 || is.na(column)) return(rep(NA_real_, nrow(data)))
    as.numeric(data[[column]])
  }

  if (!is.na(trend_column) && length(trend_column) > 0) {
    continuous_plot_data <- continuous_trends
    continuous_plot_data$ci_low <- get_ci_low_cont(continuous_plot_data)
    continuous_plot_data$ci_high <- get_ci_high_cont(continuous_plot_data)

    continuous_plot_data <- continuous_plot_data |>
      mutate(
        window_label = factor(
          as.character(window_factor),
          levels = c("bin_0_5m", "bin_5_10m", "bin_10_15m"),
          labels = c("0-5m", "5-10m", "10-15m")
        ),
        plot_estimate = .data[[trend_column]],
        plot_low = ci_low,
        plot_high = ci_high,
        baseline_label = recode(
          baseline_sample,
          any_author_subreddit_history = "Any same-subreddit history",
          reliable_author_subreddit_history = "Reliable same-subreddit history"
        )
      )

    if ("family" %in% names(continuous_plot_data)) {
      continuous_plot_data <- continuous_plot_data |>
        mutate(
          plot_estimate = if_else(family == "binomial", exp(plot_estimate), plot_estimate),
          plot_low = if_else(family == "binomial", exp(plot_low), plot_low),
          plot_high = if_else(family == "binomial", exp(plot_high), plot_high),
          reference_value = if_else(family == "binomial", 1, 0)
        )
    }

    readr::write_csv(
      continuous_plot_data,
      file.path(
        TABLE_DIR,
        "cumulative_def1_prior_feedback_continuous_trend_plot_data.csv"
      )
    )

    for (outcome_value in unique(continuous_plot_data$outcome_id)) {
      d <- continuous_plot_data |>
        filter(outcome_id == outcome_value)

      reference <- unique(d$reference_value)[1]
      y_label <- if (unique(d$family)[1] == "binomial") {
        "Odds-ratio multiplier per one-unit feedback deviation"
      } else {
        "Outcome change per one-unit feedback deviation"
      }

      p <- ggplot(
        d,
        aes(
          x = window_label,
          y = plot_estimate,
          ymin = plot_low,
          ymax = plot_high,
          shape = baseline_label,
          group = baseline_label
        )
      ) +
        geom_hline(yintercept = reference, linetype = "dashed", linewidth = 0.4) +
        geom_errorbar(
          position = position_dodge(width = 0.45),
          width = 0.12,
          linewidth = 0.5
        ) +
        geom_point(
          position = position_dodge(width = 0.45),
          size = 2.4
        ) +
        labs(
          title = paste0("Continuous prior-feedback slope: ", unique(d$outcome_label)[1]),
          subtitle = "Higher values indicate better prior reception relative to the author's own same-subreddit history.",
          x = "Prior-comment lag bin",
          y = y_label,
          shape = "Baseline-support sample"
        ) +
        theme_model()

      save_plot(
        p,
        paste0(
          "02_cumulative_def1_prior_feedback_continuous_slopes__",
          make_stub(outcome_value)
        ),
        width = 10,
        height = 6.5
      )
    }
  }
}

plot_index <- tibble::tribble(
  ~file_prefix, ~purpose,
  "01_cumulative_def1_prior_feedback_relative_bins",
  "Worse-than-usual and better-than-usual author-relative prior-reception contrasts relative to typical reception, shown separately by lag bin and baseline-support sample.",
  "01b_cumulative_def1_prior_feedback_benchmark_bins",
  "Raw-score, prior-subreddit mean ± SD, and prior-subreddit extreme-1,000 category contrasts, shown separately by feedback family and lag bin.",
  "02_cumulative_def1_prior_feedback_continuous_slopes",
  "Continuous within-author-subreddit feedback slopes by lag bin and baseline-support sample."
)
readr::write_csv(
  plot_index,
  file.path(
    TABLE_DIR,
    "cumulative_def1_prior_feedback_plot_index.csv"
  )
)

