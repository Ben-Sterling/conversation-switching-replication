# Pipeline execution map

This document describes the public replication architecture. It separates four concerns that should remain distinct in a reproducible deployment:

1. BigQuery candidate construction and deterministic sampling
2. Python/Colab annotation of text-derived outcomes
3. Feature assembly and mixed-model estimation
4. Postprocessing, tables, and figures

## Configuration boundary

`config.example.yml` is safe to publish. Copy it to `config.local.yml` and fill in all private values for a real run.

The private local file controls:

- cloud project and dataset identifiers
- raw Reddit table locations or wildcard patterns
- source metadata such as the political-content file
- output run ID and output root
- target-subreddit and author-sampling settings
- time windows and pairing constraints
- audit behavior

`config.local.yml` is ignored by Git. Generated SQL and analysis outputs are also ignored.

## Canonical SQL stages

### 001: target sample

Build the target-subreddit, eligible-author, and sampling-frame artifacts. This stage is parameterized by the configured target count, eligibility threshold, deterministic seed, and target metadata.

### 002: target-sample audit

Check the constructed target sample before producing downstream candidates. Treat failed or surprising audit results as a stopping point rather than a cosmetic report.

### 003: binned candidates

Construct candidate focal anchors and prior comments in the disjoint 0–5, 5–10, and 10–15 minute lag bins.

### 004: cumulative Definition 1 candidates

Construct the cumulative-lookback Definition 1 design. The defining condition is exclusive eligibility in the cumulative lookback, with the analytic prior located in the declared lag bin and no more-recent eligible activity.

### 005: pairing and deterministic sampling

Match eligible multi-conversation and single-conversation records, assign reproducible sampled-pair identifiers, and preserve the IDs and raw text required by downstream notebooks.

### 006: SentenceBERT context preparation

Materialize the text and context fields needed for semantic relevance and responsiveness scoring.

### 007: model features

Join score-derived outputs, auxiliary outcomes, feedback variables, metadata, and analysis filters into model-ready tables.

### 008: one-hour destination outcome

Among anchors with a valid observed next comment within one hour, construct the conditional destination outcome:

- `1`: first subsequent comment returns to the focal anchor thread
- `0`: first subsequent comment occurs in another thread or post

This is a conditional relative-destination analysis, not an unconditional probability-of-return analysis.

## Text-annotation stages

The notebooks intentionally operate after the sampling stages so that expensive annotation is applied only to records retained by the design.

- `005_score_connective_language.ipynb` writes connective-language measures.
- `006a_score_sentencebert_relevance.ipynb` writes semantic relevance and direct-parent responsiveness measures.
- `006b_materialize_auxiliary_dvs.ipynb` writes auxiliary outcomes.
- `006c_score_openai_toxicity.ipynb` handles toxicity annotation. Confirm batch controls and cost implications before enabling submission.

The exact source and destination tables are defined in notebook configuration cells and in `config.local.yml`.

## R analysis stages

### Estimation

- `R/models/007a_fit_legacy_vs_cumulative_def1_models.R` estimates the core legacy and cumulative Definition 1 models.
- `R/models/007b_fit_cumulative_def1_auxiliary_outcomes.R` estimates auxiliary state-only outcomes.
- `R/models/008a_fit_one_hour_destination_models.R` estimates the conditional one-hour focal-versus-elsewhere model.

### Postprocessing

- `R/postprocess/007c_extract_cumulative_def1_category_tests.R` extracts category-specific multi-minus-single contrasts, Tukey-adjusted pairwise tests, and omnibus heterogeneity tests.
- `R/postprocess/008b_extract_one_hour_category_tests.R` performs the corresponding category tests for the one-hour destination model.

### Visual output

- `R/plots/009a_plot_legacy_vs_cumulative_def1.R` compares legacy and cumulative Definition 1 results.
- `R/plots/009b_plot_cumulative_def1_state_only_outcomes.R` visualizes cumulative state-only core, semantic, toxicity, and auxiliary outcomes.
- `R/plots/009c_plot_one_hour_destination.R` visualizes the conditional one-hour destination results.

## Reproducibility invariants

A public run should preserve the following:

- Use a fixed deterministic seed and recorded run ID.
- Retain sampled-pair IDs across all downstream stages.
- Keep raw text only where required for a documented annotation stage.
- Retain audit tables and formula-audit outputs.
- Treat output directories as run-specific and disposable.
- Do not merge local secrets, raw data, or completed model artifacts into Git.

## Minimal release checks

1. `python python/render_sql.py --config config.example.yml --check`
2. Parse each R script.
3. Confirm notebook JSON validity and absence of embedded outputs.
4. Run the repository-wide privacy scan.
5. Review `git status --short` before staging.

<!-- PRIOR_FEEDBACK_EXTENSION_V1 -->

## Prior-feedback extension

The Stage 007 template additionally materializes
`expanded_cumulative_def1_author_subreddit_prior_feedback_features_<RUN_ID>`.
It compares a designated prior comment's cube-root score with the same author's
earlier cube-root scores in the same prior subreddit. The corresponding R
modules are:

- `R/models/010a_fit_cumulative_def1_prior_feedback_models.R`
- `R/postprocess/010b_extract_cumulative_def1_prior_feedback_tests.R`
- `R/plots/010c_plot_cumulative_def1_prior_feedback.R`

This is a multi-conversation-only analysis. It adjusts for the three
multi-conversation states but does not include a sampled-pair random intercept,
because only one retained multi-conversation row remains per pair.
