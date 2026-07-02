# Conversation Switching on Reddit: Replication Pipeline

This repository contains the public analysis pipeline for a study of how a user's immediately preceding Reddit conversation context relates to the quality and destination of a subsequent comment in a focal political discussion.

The pipeline is designed for researchers with authorized access to compatible Reddit data in BigQuery. It does **not** include raw Reddit text, BigQuery tables, trained model outputs, API credentials, or completed analysis artifacts.

## What the pipeline estimates

The core analyses compare a single-conversation reference state with three multi-conversation prior-context states:

- a prior comment in a different thread within the focal subreddit
- a prior comment in a different political subreddit
- a prior comment in a nonpolitical subreddit

The principal design uses cumulative Definition 1 eligibility: an anchor has exactly one eligible analytic prior in the relevant cumulative lookback, located in the declared lag bin, with no more-recent eligible activity. The lag bins are 0–5, 5–10, and 10–15 minutes before the focal anchor comment.

The repository also includes a one-hour conditional destination analysis. Among anchors followed by an observed next comment within one hour, it models whether that first subsequent comment returns to the focal thread rather than occurring elsewhere.

## Repository layout

```text
config.example.yml            Public configuration template
python/render_sql.py          SQL-template renderer and validator
sql_templates/                Canonical BigQuery stages 001–008
notebooks/                    Connective, SentenceBERT, auxiliary-DV, and toxicity stages
R/lib/                        Shared R configuration and path helpers
R/models/                     Mixed-model estimation modules
R/postprocess/                Category-effect extraction and omnibus tests
R/plots/                      Figure and table generation
R/setup_packages.R            R dependency installer
requirements.txt              Local Python renderer dependency
requirements-colab.txt        Supplemental notebook dependencies
docs/pipeline.md              Detailed execution map
```

Generated SQL, local configuration, model objects, tables, figures, and other run artifacts are intentionally ignored by Git.

## Requirements

- A current Python 3 installation with `pip`
- A current R installation with package-compilation support
- Authorized access to the required Reddit source tables in Google BigQuery
- A Google Cloud project with permission to create and query the configured output dataset
- A Google Colab or equivalent Python environment for the four annotation notebooks
- An OpenAI API credential for the toxicity notebook, when that stage is enabled

## Setup

Clone the repository, then create a private local configuration file:

```bash
cp config.example.yml config.local.yml
```

Edit `config.local.yml` with your project, source/output datasets, table wildcards, input-file locations, run ID, sampling settings, and target-subreddit metadata. Do not commit this file.

Install local dependencies:

```bash
python -m pip install -r requirements.txt
Rscript R/setup_packages.R
```

For Google Colab, install the notebook dependencies in a notebook cell:

```python
%pip install -q -r requirements-colab.txt
```

For notebook execution, either place the repository under the generic default path used in the notebooks or set the relevant environment variables before running:

```text
CS_REPO_DIR
CONNECTIVE_CLASSIFIER_DIR
CONNECTIVE_MODEL_DIR
```

The toxicity notebook should obtain its OpenAI credential from an environment variable or the Colab secrets interface. Do not place credentials in a notebook, YAML configuration, or source file.

## SQL rendering and execution

Validate the public configuration contract:

```bash
python python/render_sql.py --config config.example.yml --check
```

Render SQL for a private run:

```bash
python python/render_sql.py --config config.local.yml
```

The renderer writes generated files under the ignored `sql_rendered/` directory. Execute the rendered SQL in numeric order using your preferred BigQuery workflow.

The canonical SQL templates are:

| Stage | Template | Role |
|---|---|---|
| 001 | `001_build_target_sample.sql.template` | Build the target-subreddit and author sampling frame |
| 002 | `002_audit_target_sample.sql.template` | Audit the target sample |
| 003 | `003_build_binned_candidates.sql.template` | Construct disjoint prior-lag candidate records |
| 004 | `004_build_cumulative_def1_candidates.sql.template` | Construct cumulative Definition 1 candidates |
| 005 | `005_pair_and_sample_candidates.sql.template` | Pair and deterministically sample eligible records |
| 006 | `006_build_sentencebert_context.sql.template` | Materialize text/context inputs for semantic scoring |
| 007 | `007_build_model_features.sql.template` | Assemble model-ready analysis features |
| 008 | `008_build_one_hour_destination_outcome.sql.template` | Materialize the one-hour focal-versus-elsewhere outcome |

## Annotation notebooks

The notebooks supply outcomes and covariates that are intentionally computed outside SQL:

| Notebook | Purpose |
|---|---|
| `005_score_connective_language.ipynb` | Score connective-language measures |
| `006a_score_sentencebert_relevance.ipynb` | Score post-topic relevance and direct-parent responsiveness |
| `006b_materialize_auxiliary_dvs.ipynb` | Materialize auxiliary outcomes, including URL presence |
| `006c_score_openai_toxicity.ipynb` | Create and retrieve OpenAI toxicity annotations |

Each notebook exposes configuration near the top. Review table names, paths, write behavior, and any API-batch controls before execution. The OpenAI stage should remain in a non-submitting mode until the input manifest, API credential, cost implications, and output path have been checked.

## R analysis sequence

Model runners:

```bash
Rscript R/models/007a_fit_legacy_vs_cumulative_def1_models.R
Rscript R/models/007b_fit_cumulative_def1_auxiliary_outcomes.R
Rscript R/models/008a_fit_one_hour_destination_models.R
```

Postprocessing:

```bash
Rscript R/postprocess/007c_extract_cumulative_def1_category_tests.R
Rscript R/postprocess/008b_extract_one_hour_category_tests.R
```

Plots and publication-ready tables:

```bash
Rscript R/plots/009a_plot_legacy_vs_cumulative_def1.R
Rscript R/plots/009b_plot_cumulative_def1_state_only_outcomes.R
Rscript R/plots/009c_plot_one_hour_destination.R
```

Model runners require a live private configuration because they query BigQuery when cached local artifacts are unavailable. Postprocessing and plot modules read local saved artifacts and can be inspected with the public example configuration.

## Validation checks

Before committing or releasing a replication package, run:

```bash
python python/render_sql.py --config config.example.yml --check
```

```bash
for f in R/lib/*.R R/models/*.R R/postprocess/*.R R/plots/*.R; do
  Rscript -e 'p <- commandArgs(trailingOnly = TRUE)[1]; invisible(parse(p)); cat("Parse OK: ", p, "\n", sep = "")' "$f" || exit 1
done
```

The repository deliberately omits raw data and generated outputs. A successful public release should therefore validate source structure and configuration contracts without attempting to reproduce confidential source tables.

<!-- PRIOR_FEEDBACK_EXTENSION_V1 -->

## Cumulative Definition 1 prior-feedback extension

The repository also contains a multi-conversation prior-feedback analysis. It measures whether the designated prior comment was received unusually well or poorly relative to the same author's earlier reception in the same prior subreddit. The implementation is cumulative Definition 1 only and documents both any-history and reliable-history support samples.

```bash
Rscript R/models/010a_fit_cumulative_def1_prior_feedback_models.R
Rscript R/postprocess/010b_extract_cumulative_def1_prior_feedback_tests.R
Rscript R/plots/010c_plot_cumulative_def1_prior_feedback.R
```

See `docs/prior_feedback.md` for the exposure definition, outcome registry, and the reason these models do not include a pair random intercept.
