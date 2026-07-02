#!/usr/bin/env Rscript

# Install the R packages required by the public replication pipeline.
#
# Usage:
#   Rscript R/setup_packages.R
#
# `glmmTMB` is optional because the model runners fall back to lme4 where
# appropriate. Install it when the platform supports it for the intended
# binomial mixed-model implementation.

options(repos = c(CRAN = "https://cloud.r-project.org"))

required_packages <- c(
  "yaml",
  "tidyverse",
  "arrow",
  "bigrquery",
  "glue",
  "lme4",
  "broom",
  "broom.mixed",
  "emmeans",
  "fixest",
  "survival"
)

optional_packages <- c("glmmTMB")

install_missing <- function(packages, required = TRUE) {
  missing <- packages[
    !vapply(packages, requireNamespace, logical(1), quietly = TRUE)
  ]

  if (length(missing) == 0) {
    message("Already available: ", paste(packages, collapse = ", "))
    return(invisible(TRUE))
  }

  message("Installing: ", paste(missing, collapse = ", "))

  succeeded <- vapply(
    missing,
    function(package) {
      tryCatch(
        {
          utils::install.packages(package, dependencies = TRUE)
          requireNamespace(package, quietly = TRUE)
        },
        error = function(e) FALSE
      )
    },
    logical(1)
  )

  failed <- missing[!succeeded]
  if (length(failed) == 0) return(invisible(TRUE))

  message("Could not install: ", paste(failed, collapse = ", "))
  if (required) {
    stop(
      "Required R packages failed to install. Resolve the platform-specific ",
      "dependency issue and rerun this script."
    )
  }

  warning(
    "Optional packages were not installed: ", paste(failed, collapse = ", "),
    ". The model scripts can use their documented fallbacks."
  )
  invisible(FALSE)
}

install_missing(required_packages, required = TRUE)
install_missing(optional_packages, required = FALSE)

message("R dependency setup complete.")
