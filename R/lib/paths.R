# Shared path helpers for the conversation-switching pipeline.
#
# Usage from the repository root:
#   source("R/lib/config.R")
#   source("R/lib/paths.R")
#   cfg <- cs_load_config()
#   paths <- cs_paths(cfg, create = TRUE)

if (!exists("cs_load_config", mode = "function")) {
  stop(
    "Load R/lib/config.R before R/lib/paths.R:\n",
    '  source("R/lib/config.R")'
  )
}

cs_from_repo <- function(config, ...) {
  file.path(cs_repo_root(config), ...)
}

cs_configured_path <- function(config, dotted_path, ...) {
  relative <- cs_require_string(config, dotted_path)
  cs_from_repo(config, relative, ...)
}

cs_paths <- function(config, create = FALSE) {
  run_id <- cs_require_string(config, "run.run_id")

  paths <- list(
    repo_root = cs_repo_root(config),
    config = cs_config_path(config),
    sql_templates = cs_configured_path(config, "paths.sql_templates"),
    rendered_sql_example = cs_configured_path(config, "paths.rendered_sql_example"),
    rendered_sql_local_root = cs_configured_path(config, "paths.rendered_sql_local"),
    rendered_sql_run = cs_configured_path(
      config,
      "paths.rendered_sql_local",
      run_id
    ),
    notebooks = cs_configured_path(config, "paths.notebooks"),
    r_scripts = cs_configured_path(config, "paths.r_scripts"),
    outputs_root = cs_configured_path(config, "paths.outputs"),
    run_root = cs_configured_path(config, "paths.outputs", run_id),
    model_root = cs_configured_path(config, "paths.outputs", run_id, "models"),
    postprocess_root = cs_configured_path(config, "paths.outputs", run_id, "postprocess"),
    figures_root = cs_configured_path(config, "paths.outputs", run_id, "figures"),
    tables_root = cs_configured_path(config, "paths.outputs", run_id, "tables"),
    logs_root = cs_configured_path(config, "paths.logs"),
    logs_run = cs_configured_path(config, "paths.logs", run_id)
  )

  if (isTRUE(create)) {
    directories <- unlist(
      paths[c(
        "rendered_sql_run",
        "outputs_root",
        "run_root",
        "model_root",
        "postprocess_root",
        "figures_root",
        "tables_root",
        "logs_root",
        "logs_run"
      )],
      use.names = FALSE
    )

    for (directory in unique(directories)) {
      dir.create(directory, recursive = TRUE, showWarnings = FALSE)
    }
  }

  paths
}

cs_output_path <- function(config, ..., create_parent = FALSE) {
  path <- file.path(cs_configured_path(config, "paths.outputs"), ...)
  if (isTRUE(create_parent)) {
    dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
  }
  path
}

cs_model_path <- function(config, ..., create_parent = FALSE) {
  path <- file.path(cs_configured_path(config, "paths.outputs"), cs_require_string(config, "run.run_id"), "models", ...)
  if (isTRUE(create_parent)) {
    dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
  }
  path
}

cs_postprocess_path <- function(config, ..., create_parent = FALSE) {
  path <- file.path(cs_configured_path(config, "paths.outputs"), cs_require_string(config, "run.run_id"), "postprocess", ...)
  if (isTRUE(create_parent)) {
    dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
  }
  path
}

cs_figure_path <- function(config, ..., create_parent = FALSE) {
  path <- file.path(cs_configured_path(config, "paths.outputs"), cs_require_string(config, "run.run_id"), "figures", ...)
  if (isTRUE(create_parent)) {
    dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
  }
  path
}

cs_table_path <- function(config, ..., create_parent = FALSE) {
  path <- file.path(cs_configured_path(config, "paths.outputs"), cs_require_string(config, "run.run_id"), "tables", ...)
  if (isTRUE(create_parent)) {
    dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
  }
  path
}

cs_log_path <- function(config, ..., create_parent = FALSE) {
  path <- file.path(cs_configured_path(config, "paths.logs"), cs_require_string(config, "run.run_id"), ...)
  if (isTRUE(create_parent)) {
    dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
  }
  path
}

cs_require_file <- function(path, description = basename(path)) {
  if (!file.exists(path)) {
    stop("Missing ", description, ": ", path)
  }
  normalizePath(path, winslash = "/", mustWork = TRUE)
}

cs_write_csv <- function(data, path, ...) {
  if (!requireNamespace("readr", quietly = TRUE)) {
    stop("The R package `readr` is required to write CSV output.")
  }

  dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
  readr::write_csv(data, path, ...)
  cs_message("Wrote: ", path)
  invisible(path)
}
