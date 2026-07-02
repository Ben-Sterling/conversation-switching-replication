# Shared configuration helpers for the conversation-switching pipeline.
#
# Usage from the repository root:
#   source("R/lib/config.R")
#   cfg <- cs_load_config()
#
# Configuration precedence:
#   1. Explicit `path` argument
#   2. CONVERSATION_SWITCHING_CONFIG environment variable
#   3. config.local.yml in the repository root
#   4. config.example.yml in the repository root
#
# `config.local.yml` is intentionally ignored by Git. Copy the example file
# before configuring a real private run:
#   cp config.example.yml config.local.yml

if (!requireNamespace("yaml", quietly = TRUE)) {
  stop(
    "The R package `yaml` is required. Install project dependencies before ",
    "running the pipeline."
  )
}

cs_message <- function(...) {
  message(format(Sys.time(), "%Y-%m-%d %H:%M:%S"), " | ", ...)
}

cs_find_repo_root <- function(start = NULL) {
  if (is.null(start)) {
    start <- Sys.getenv("CONVERSATION_SWITCHING_REPO_ROOT", unset = getwd())
  }

  current <- normalizePath(start, winslash = "/", mustWork = TRUE)

  repeat {
    is_repo_root <- file.exists(file.path(current, "config.example.yml")) &&
      dir.exists(file.path(current, "R")) &&
      dir.exists(file.path(current, "sql_templates"))

    if (is_repo_root) {
      return(current)
    }

    parent <- dirname(current)
    if (identical(parent, current)) {
      break
    }
    current <- parent
  }

  stop(
    "Could not locate the conversation-switching repository root. ",
    "Run the script from inside the repository, or set ",
    "CONVERSATION_SWITCHING_REPO_ROOT."
  )
}

cs_config_value <- function(config, dotted_path, default = NULL, required = FALSE) {
  keys <- strsplit(dotted_path, "\\.", fixed = FALSE)[[1]]
  value <- config

  for (key in keys) {
    if (!is.list(value) || is.null(value[[key]])) {
      if (required) {
        stop("Missing required configuration key: ", dotted_path)
      }
      return(default)
    }
    value <- value[[key]]
  }

  value
}

cs_require_string <- function(config, dotted_path) {
  value <- cs_config_value(config, dotted_path, required = TRUE)

  if (!is.character(value) || length(value) != 1L || !nzchar(trimws(value))) {
    stop("Configuration value must be one non-empty string: ", dotted_path)
  }

  trimws(value)
}

cs_is_placeholder <- function(value) {
  is.character(value) &&
    length(value) == 1L &&
    (
      grepl("^YOUR_", value) ||
        identical(value, "example_run") ||
        grepl("YOUR_[A-Z0-9_]+", value)
    )
}

cs_normalize_character_list <- function(value, dotted_path) {
  if (is.null(value)) {
    return(character(0))
  }

  if (is.character(value)) {
    return(value)
  }

  # yaml::read_yaml() may represent [] as list() rather than character(0).
  if (is.list(value) && length(value) == 0L) {
    return(character(0))
  }

  stop("Configuration value must be a character vector or an empty YAML list: ", dotted_path)
}

cs_validate_config <- function(config, require_live_values = FALSE) {
  required_paths <- c(
    "paths.sql_templates",
    "paths.rendered_sql_example",
    "paths.rendered_sql_local",
    "paths.notebooks",
    "paths.r_scripts",
    "paths.outputs",
    "paths.logs",
    "gcp.project_id",
    "gcp.source_dataset",
    "gcp.output_dataset",
    "gcp.political_subreddit_table",
    "gcp.comments_wildcard",
    "gcp.raw_comments_dataset",
    "gcp.raw_posts_dataset",
    "run.run_id",
    "run.seed",
    "run.start_month",
    "run.end_month",
    "context.context_lookup_start_month",
    "sampling.n_target_subreddits",
    "sampling.n_users_per_target",
    "sampling.min_political_comments",
    "sampling.pair_max_gap_days",
    "sampling.pairs_per_target_context_bin",
    "windows.bins_minutes",
    "windows.one_hour_seconds",
    "filters.exclude_subreddits",
    "filters.excluded_authors",
    "audit.fail_on_critical_audit_checks"
  )

  for (key in required_paths) {
    cs_config_value(config, key, required = TRUE)
  }

  integer_keys <- c(
    "sampling.n_target_subreddits",
    "sampling.n_users_per_target",
    "sampling.min_political_comments",
    "sampling.pair_max_gap_days",
    "sampling.pairs_per_target_context_bin",
    "windows.one_hour_seconds"
  )

  for (key in integer_keys) {
    value <- cs_config_value(config, key, required = TRUE)
    if (length(value) != 1L || is.na(suppressWarnings(as.integer(value))) ||
      as.integer(value) <= 0L) {
      stop("Configuration value must be a positive integer: ", key)
    }
  }

  bins <- cs_config_value(config, "windows.bins_minutes", required = TRUE)
  if (!is.list(bins) || length(bins) == 0L) {
    stop("Configuration value windows.bins_minutes must be a non-empty list.")
  }

  previous_end <- -1L
  for (i in seq_along(bins)) {
    bin <- bins[[i]]
    if (length(bin) != 2L || any(is.na(suppressWarnings(as.integer(bin))))) {
      stop(
        "Each windows.bins_minutes entry must contain two integers. ",
        "Invalid entry at index ", i, "."
      )
    }

    start <- as.integer(bin[[1]])
    end <- as.integer(bin[[2]])
    if (start < 0L || start >= end || start < previous_end) {
      stop(
        "Window bins must be ordered, non-overlapping, and satisfy start < end. ",
        "Invalid entry at index ", i, "."
      )
    }
    previous_end <- end
  }

  if (!is.logical(cs_config_value(config, "audit.fail_on_critical_audit_checks")) ||
    length(cs_config_value(config, "audit.fail_on_critical_audit_checks")) != 1L) {
    stop("Configuration value audit.fail_on_critical_audit_checks must be TRUE or FALSE.")
  }

  config$filters$exclude_subreddits <- cs_normalize_character_list(
    cs_config_value(config, "filters.exclude_subreddits"),
    "filters.exclude_subreddits"
  )
  config$filters$excluded_authors <- cs_normalize_character_list(
    cs_config_value(config, "filters.excluded_authors"),
    "filters.excluded_authors"
  )

  if (require_live_values) {
    live_keys <- c(
      "gcp.project_id",
      "gcp.source_dataset",
      "gcp.output_dataset",
      "gcp.political_subreddit_table",
      "gcp.comments_wildcard",
      "gcp.raw_comments_dataset",
      "gcp.raw_posts_dataset",
      "run.run_id"
    )

    placeholders <- vapply(
      live_keys,
      function(key) cs_is_placeholder(cs_config_value(config, key, required = TRUE)),
      logical(1)
    )

    if (any(placeholders)) {
      stop(
        "Live execution requires non-placeholder values in: ",
        paste(live_keys[placeholders], collapse = ", "),
        ". Update config.local.yml first."
      )
    }
  }

  invisible(config)
}

cs_resolve_config_path <- function(path = NULL, repo_root = cs_find_repo_root()) {
  explicit <- path
  if (is.null(explicit) || !nzchar(explicit)) {
    explicit <- Sys.getenv("CONVERSATION_SWITCHING_CONFIG", unset = "")
  }

  if (nzchar(explicit)) {
    candidate <- normalizePath(explicit, winslash = "/", mustWork = FALSE)
    if (!file.exists(candidate)) {
      stop("Explicit configuration file does not exist: ", candidate)
    }
    return(candidate)
  }

  local_path <- file.path(repo_root, "config.local.yml")
  example_path <- file.path(repo_root, "config.example.yml")

  if (file.exists(local_path)) {
    return(local_path)
  }

  if (file.exists(example_path)) {
    return(example_path)
  }

  stop(
    "Neither config.local.yml nor config.example.yml exists at the repository root."
  )
}

cs_load_config <- function(
  path = NULL,
  repo_root = cs_find_repo_root(),
  require_live_values = FALSE
) {
  config_path <- cs_resolve_config_path(path = path, repo_root = repo_root)
  config <- yaml::read_yaml(config_path)

  if (!is.list(config)) {
    stop("Configuration must be a YAML mapping: ", config_path)
  }

  config <- cs_validate_config(config, require_live_values = require_live_values)

  attr(config, "config_path") <- normalizePath(config_path, winslash = "/", mustWork = TRUE)
  attr(config, "repo_root") <- normalizePath(repo_root, winslash = "/", mustWork = TRUE)

  cs_message("Loaded configuration: ", attr(config, "config_path"))
  config
}

cs_config_path <- function(config) {
  path <- attr(config, "config_path")
  if (is.null(path)) {
    stop("Configuration object is missing its config_path attribute. Use cs_load_config().")
  }
  path
}

cs_repo_root <- function(config) {
  root <- attr(config, "repo_root")
  if (is.null(root)) {
    stop("Configuration object is missing its repo_root attribute. Use cs_load_config().")
  }
  root
}

cs_require_live_config <- function(config) {
  cs_validate_config(config, require_live_values = TRUE)
  invisible(config)
}
