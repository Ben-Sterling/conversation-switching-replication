# Cumulative Definition 1 prior-feedback extension

## Scope

This extension estimates whether a designated prior comment's feedback predicts later anchor-comment outcomes among the cumulative-lookback Definition 1 multi-conversation sample.

It is intentionally distinct from the principal switching-state estimand:

- the primary state-only models compare multi-conversation states with the matched single-conversation reference;
- the prior-feedback models include only multi-conversation rows because single-conversation anchors have no designated prior comment and therefore no prior-feedback exposure.

Within the multi-conversation population, `conversation_state` is retained as a three-category adjustment:

1. prior same target subreddit, different thread;
2. prior different political subreddit;
3. prior nonpolitical subreddit.

No separate `prior_context_type` control is added. This follows the state-only parameterization.

## Exposure definition

For each designated prior comment, the pipeline computes the author's historical feedback baseline from earlier comments in the same prior subreddit:

- same author;
- same subreddit;
- strictly before the designated prior comment;
- designated prior excluded from its own baseline.

The transformed prior-score exposure is:

```text
cube_root(prior score) - mean[cube_root(historical same-author, same-subreddit scores)]
```

The historical universe is `target_expansion_comments_annotated_<RUN_ID>`, which contains all valid comments by union-sampled authors over the configured analysis period. The baseline is therefore left-truncated at the configured start month.

## Baseline-support samples

Two analytic samples are retained:

- **Any same-subreddit history:** at least one prior historical comment. Relative bins use a raw cube-root-score deviation of `<= -0.25`, `(-0.25, 0.25)`, and `>= 0.25`.
- **Reliable same-subreddit history:** at least five historical comments and a positive within-author-subreddit score SD. Relative bins use standardized deviations of `<= -0.5 SD`, `(-0.5, 0.5 SD)`, and `>= 0.5 SD`.

## Models

The primary continuous model is:

```text
outcome ~ feedback deviation × lag bin
        + author-subreddit mean historical reception
        + conversation state
        + comment-level and post controls
        + (1 | author)
```

The interpretable robustness model replaces the continuous exposure with relative-feedback bins.

Where available, a sensitivity specification adds prior-comment length, prior connective-language probability, and prior lag.

A sampled-pair random intercept is intentionally omitted. Restricting to multi-conversation rows leaves one retained observation per sampled pair, so a pair-level random intercept is not identified as a within-pair adjustment.

## Outcome registry

The runner uses the current public data products when available:

- current karma
- current comment length
- commented again in the focal thread
- feature-table connective label
- connective probability thresholds at 0.50 and 0.70
- URL presence
- post-topic relevance
- direct-parent responsiveness
- OpenAI toxicity
- conditional one-hour focal-thread-versus-elsewhere destination

The final outcome is conditional on an observed next comment within one hour. It is not an unconditional return-probability model.

## Run order

1. Re-run SQL Stage 007 after applying the extension.
2. Complete the annotation notebooks that create any desired auxiliary, SentenceBERT, and toxicity outputs.
3. Run:

```bash
Rscript R/models/010a_fit_cumulative_def1_prior_feedback_models.R
Rscript R/postprocess/010b_extract_cumulative_def1_prior_feedback_tests.R
Rscript R/plots/010c_plot_cumulative_def1_prior_feedback.R
```
