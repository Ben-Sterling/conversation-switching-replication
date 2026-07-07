#!/usr/bin/env python3
"""Render the canonical conversation-switching SQL pipeline.

This script is intentionally the sole renderer for the public repository.
It reads a YAML configuration, substitutes ${PLACEHOLDER} tokens in the
canonical SQL templates, checks for unresolved tokens, and writes rendered SQL
to a private local directory by default.

Examples
--------
# Validate a private configuration without writing files.
python python/render_sql.py --config config.local.yml --check

# Render all canonical SQL templates for a private run.
python python/render_sql.py --config config.local.yml

# Render the public example configuration into the committed example directory.
python python/render_sql.py --config config.example.yml --output-dir sql_rendered/example
"""

from __future__ import annotations

import argparse
import hashlib
import json
import re
import sys
from dataclasses import dataclass
from datetime import datetime, timezone
from pathlib import Path
from typing import Any, Iterable, Mapping

try:
    import yaml
except ImportError as exc:  # pragma: no cover
    raise SystemExit(
        "Missing dependency: PyYAML. Install it with `pip install pyyaml`."
    ) from exc


PLACEHOLDER_PATTERN = re.compile(r"\$\{([A-Z][A-Z0-9_]*)\}")
SAFE_IDENTIFIER_PATTERN = re.compile(r"^[A-Za-z0-9_][A-Za-z0-9_-]*$")


@dataclass(frozen=True)
class TemplateSpec:
    """One canonical SQL source file and its rendered filename."""

    code: str
    source_name: str
    rendered_name: str
    description: str


TEMPLATES: tuple[TemplateSpec, ...] = (
    TemplateSpec(
        "001",
        "001_build_target_sample.sql.template",
        "001_build_target_sample.sql",
        "Build target sample and annotated union-author comment universe.",
    ),
    TemplateSpec(
        "002",
        "002_audit_target_sample.sql.template",
        "002_audit_target_sample.sql",
        "Audit target selection and author sampling.",
    ),
    TemplateSpec(
        "003",
        "003_build_binned_candidates.sql.template",
        "003_build_binned_candidates.sql",
        "Build bin-local single and multi-conversation candidate pools.",
    ),
    TemplateSpec(
        "004",
        "004_build_cumulative_def1_candidates.sql.template",
        "004_build_cumulative_def1_candidates.sql",
        "Build cumulative-lookback Definition 1 candidate pools.",
    ),
    TemplateSpec(
        "005",
        "005_pair_and_sample_candidates.sql.template",
        "005_pair_and_sample_candidates.sql",
        "Pair and deterministically sample legacy and cumulative candidates.",
    ),
    TemplateSpec(
        "006",
        "006_build_sentencebert_context.sql.template",
        "006_build_sentencebert_context.sql",
        "Build SentenceBERT relevance-context input for cumulative Definition 1.",
    ),
    TemplateSpec(
        "007",
        "007_build_model_features.sql.template",
        "007_build_model_features.sql",
        "Build model-ready paired-anchor feature table.",
    ),
    TemplateSpec(
        "008",
        "008_build_one_hour_destination_outcome.sql.template",
        "008_build_one_hour_destination_outcome.sql",
        "Build one-hour focal-thread versus elsewhere destination outcome.",
    ),
    TemplateSpec(
        "009",
        "009_build_cumulative_def1_prior_subreddit_score_reference.sql.template",
        "009_build_cumulative_def1_prior_subreddit_score_reference.sql",
        "Build prior-subreddit score benchmark categories for cumulative Def. 1 feedback models.",
    ),
)


def repo_root() -> Path:
    return Path(__file__).resolve().parents[1]


def parse_args() -> argparse.Namespace:
    parser = argparse.ArgumentParser(
        description="Render canonical SQL templates from a YAML configuration."
    )
    parser.add_argument(
        "--config",
        type=Path,
        default=repo_root() / "config.local.yml",
        help=(
            "YAML configuration file. Defaults to config.local.yml, which should "
            "remain untracked."
        ),
    )
    parser.add_argument(
        "--output-dir",
        type=Path,
        default=None,
        help=(
            "Override the output directory. Defaults to "
            "sql_rendered/local/<run_id>, except config.example.yml defaults to "
            "sql_rendered/example."
        ),
    )
    parser.add_argument(
        "--only",
        choices=[spec.code for spec in TEMPLATES],
        action="append",
        help="Render only one numbered template. Repeat the option for multiple files.",
    )
    parser.add_argument(
        "--check",
        action="store_true",
        help="Validate configuration and template substitution without writing files.",
    )
    parser.add_argument(
        "--list",
        action="store_true",
        help="List the canonical template registry and exit.",
    )
    return parser.parse_args()


def load_yaml(path: Path) -> dict[str, Any]:
    if not path.exists():
        raise FileNotFoundError(
            f"Configuration file not found: {path}\n"
            "Create a private copy with:\n"
            "  cp config.example.yml config.local.yml"
        )

    with path.open("r", encoding="utf-8") as handle:
        payload = yaml.safe_load(handle)

    if not isinstance(payload, dict):
        raise ValueError(f"Configuration must be a YAML mapping: {path}")

    return payload


def nested_get(config: Mapping[str, Any], dotted_path: str) -> Any:
    current: Any = config
    for key in dotted_path.split("."):
        if not isinstance(current, Mapping) or key not in current:
            raise KeyError(dotted_path)
        current = current[key]
    return current


def first_available(
    config: Mapping[str, Any],
    *dotted_paths: str,
    default: Any = None,
    required: bool = False,
) -> Any:
    for dotted_path in dotted_paths:
        try:
            value = nested_get(config, dotted_path)
        except KeyError:
            continue
        if value is not None:
            return value

    if required:
        options = " or ".join(dotted_paths)
        raise KeyError(f"Missing required configuration value: {options}")

    return default


def as_nonempty_string(value: Any, name: str) -> str:
    text = str(value).strip()
    if not text:
        raise ValueError(f"Configuration value {name} must be a non-empty string.")
    return text


def as_positive_int(value: Any, name: str) -> int:
    try:
        integer = int(value)
    except (TypeError, ValueError) as exc:
        raise ValueError(f"Configuration value {name} must be an integer.") from exc

    if integer <= 0:
        raise ValueError(f"Configuration value {name} must be positive.")
    return integer


def as_bool(value: Any, name: str) -> bool:
    if isinstance(value, bool):
        return value
    if isinstance(value, str):
        normalized = value.strip().lower()
        if normalized in {"true", "yes", "1"}:
            return True
        if normalized in {"false", "no", "0"}:
            return False
    raise ValueError(f"Configuration value {name} must be true or false.")


def normalize_string_list(value: Any, name: str) -> list[str]:
    if value is None:
        return []
    if not isinstance(value, list):
        raise ValueError(f"Configuration value {name} must be a YAML list.")
    return [as_nonempty_string(item, f"{name} item") for item in value]


def quote_sql_string(value: str) -> str:
    """Return a Standard SQL single-quoted literal."""
    return "'" + value.replace("\\", "\\\\").replace("'", "\\'") + "'"


def sql_string_array(values: Iterable[str]) -> str:
    values = list(values)
    if not values:
        return "ARRAY<STRING>[]"
    return "[" + ", ".join(quote_sql_string(value) for value in values) + "]"


def sql_window_struct_array(value: Any) -> str:
    if not isinstance(value, list) or not value:
        raise ValueError("windows.bins_minutes must be a non-empty YAML list.")

    structs: list[str] = []
    previous_end = -1

    for index, pair in enumerate(value, start=1):
        if not isinstance(pair, list) or len(pair) != 2:
            raise ValueError(
                "Each windows.bins_minutes item must have exactly two integers, "
                f"for example [0, 5]. Bad item {index}: {pair!r}"
            )

        start = as_positive_or_zero_int(pair[0], f"windows.bins_minutes[{index}][0]")
        end = as_positive_int(pair[1], f"windows.bins_minutes[{index}][1]")

        if start >= end:
            raise ValueError(
                f"Window {index} must have start < end. Received [{start}, {end}]."
            )
        if start < previous_end:
            raise ValueError(
                "Window bins must be ordered and non-overlapping. "
                f"Window {index} starts at {start} but the prior bin ended at {previous_end}."
            )

        structs.append(
            "STRUCT("
            f"{start} AS window_start_minutes, "
            f"{end} AS window_end_minutes"
            ")"
        )
        previous_end = end

    return "[" + ", ".join(structs) + "]"


def as_positive_or_zero_int(value: Any, name: str) -> int:
    try:
        integer = int(value)
    except (TypeError, ValueError) as exc:
        raise ValueError(f"Configuration value {name} must be an integer.") from exc

    if integer < 0:
        raise ValueError(f"Configuration value {name} must be zero or positive.")
    return integer


def validate_identifier(value: str, name: str) -> str:
    if not SAFE_IDENTIFIER_PATTERN.fullmatch(value):
        raise ValueError(
            f"Configuration value {name} contains characters unsafe for a BigQuery "
            f"identifier: {value!r}"
        )
    return value


def validate_table_reference(value: str, name: str) -> str:
    if value.startswith("`") or value.endswith("`"):
        raise ValueError(
            f"Configuration value {name} must omit surrounding backticks: {value!r}"
        )
    if " " in value or value.count(".") < 2:
        raise ValueError(
            f"Configuration value {name} must be a fully qualified BigQuery table "
            f"or wildcard reference, for example project.dataset.table: {value!r}"
        )
    return value


def build_mapping(config: Mapping[str, Any]) -> dict[str, str]:
    """Build the complete placeholder map used by canonical SQL templates."""

    project_id = validate_identifier(
        as_nonempty_string(first_available(config, "gcp.project_id", required=True), "gcp.project_id"),
        "gcp.project_id",
    )
    source_dataset = validate_identifier(
        as_nonempty_string(
            first_available(config, "gcp.source_dataset", required=True),
            "gcp.source_dataset",
        ),
        "gcp.source_dataset",
    )
    output_dataset = validate_identifier(
        as_nonempty_string(
            first_available(config, "gcp.output_dataset", required=True),
            "gcp.output_dataset",
        ),
        "gcp.output_dataset",
    )
    run_id = validate_identifier(
        as_nonempty_string(first_available(config, "run.run_id", required=True), "run.run_id"),
        "run.run_id",
    )

    political_content_table = validate_table_reference(
        as_nonempty_string(
            first_available(
                config,
                "gcp.political_content_table",
                "gcp.political_subreddit_table",
                required=True,
            ),
            "gcp.political_content_table",
        ),
        "gcp.political_content_table",
    )
    comments_wildcard = validate_table_reference(
        as_nonempty_string(first_available(config, "gcp.comments_wildcard", required=True), "gcp.comments_wildcard"),
        "gcp.comments_wildcard",
    )
    raw_comments_dataset = validate_identifier(
        as_nonempty_string(
            first_available(config, "gcp.raw_comments_dataset", required=True),
            "gcp.raw_comments_dataset",
        ),
        "gcp.raw_comments_dataset",
    )
    raw_posts_dataset = validate_identifier(
        as_nonempty_string(
            first_available(config, "gcp.raw_posts_dataset", required=True),
            "gcp.raw_posts_dataset",
        ),
        "gcp.raw_posts_dataset",
    )
    context_lookup_start_month = as_nonempty_string(
        first_available(config, "context.context_lookup_start_month", required=True),
        "context.context_lookup_start_month",
    )

    window_bins = first_available(config, "windows.bins_minutes", required=True)
    exclude_subreddits = normalize_string_list(
        first_available(config, "filters.exclude_subreddits", default=[]),
        "filters.exclude_subreddits",
    )
    excluded_authors = normalize_string_list(
        first_available(config, "filters.excluded_authors", default=[]),
        "filters.excluded_authors",
    )

    # These are rendered into SQL raw string literals already present in template 001.
    bot_author_regex = as_nonempty_string(
        first_available(
            config,
            "filters.bot_author_regex",
            default=r"(?i)(^automoderator$|bot)",
        ),
        "filters.bot_author_regex",
    )
    bot_suffix_regex = as_nonempty_string(
        first_available(
            config,
            "filters.bot_suffix_regex",
            default=r"(?i)bot$",
        ),
        "filters.bot_suffix_regex",
    )
    removal_body_regex = as_nonempty_string(
        first_available(
            config,
            "filters.removal_body_regex",
            default=r"(?i)^\[(deleted|removed)\]$",
        ),
        "filters.removal_body_regex",
    )

    mapping = {
        "PROJECT_ID": project_id,
        "SOURCE_DATASET": source_dataset,
        "OUTPUT_DATASET": output_dataset,
        "POLITICAL_CONTENT_CSV": political_content_table,
        "COMMENTS_WILDCARD": comments_wildcard,
        "RAW_COMMENTS_DATASET": raw_comments_dataset,
        "RAW_POSTS_DATASET": raw_posts_dataset,
        "CONTEXT_LOOKUP_START_MONTH": context_lookup_start_month,
        "START_MONTH": as_nonempty_string(
            first_available(config, "run.start_month", required=True),
            "run.start_month",
        ),
        "END_MONTH": as_nonempty_string(
            first_available(config, "run.end_month", required=True),
            "run.end_month",
        ),
        "RUN_ID": run_id,
        "SEED": as_nonempty_string(first_available(config, "run.seed", required=True), "run.seed"),
        "N_TARGET_SUBREDDITS": str(
            as_positive_int(
                first_available(config, "sampling.n_target_subreddits", required=True),
                "sampling.n_target_subreddits",
            )
        ),
        "N_USERS_PER_TARGET": str(
            as_positive_int(
                first_available(config, "sampling.n_users_per_target", required=True),
                "sampling.n_users_per_target",
            )
        ),
        "MIN_POLITICAL_COMMENTS": str(
            as_positive_int(
                first_available(config, "sampling.min_political_comments", required=True),
                "sampling.min_political_comments",
            )
        ),
        # Compatibility alias for a known documentation-only placeholder in template 001.
        "N_MIN_POLITICAL_COMMENTS": str(
            as_positive_int(
                first_available(config, "sampling.min_political_comments", required=True),
                "sampling.min_political_comments",
            )
        ),
        "PAIR_MAX_GAP_DAYS": str(
            as_positive_int(
                first_available(config, "sampling.pair_max_gap_days", required=True),
                "sampling.pair_max_gap_days",
            )
        ),
        # Compatibility alias retained for a legacy placeholder in one template.
        "P_MAX_PAIR_GAP_DAYS": str(
            as_positive_int(
                first_available(config, "sampling.pair_max_gap_days", required=True),
                "sampling.pair_max_gap_days",
            )
        ),
        "PAIRS_PER_TARGET_CONTEXT_BIN": str(
            as_positive_int(
                first_available(config, "sampling.pairs_per_target_context_bin", required=True),
                "sampling.pairs_per_target_context_bin",
            )
        ),
        "WINDOW_BINS_SQL": sql_window_struct_array(window_bins),
        "ONE_HOUR_SECONDS": str(
            as_positive_int(
                first_available(config, "windows.one_hour_seconds", required=True),
                "windows.one_hour_seconds",
            )
        ),
        "EXCLUDE_SUBREDDITS": sql_string_array(exclude_subreddits),
        "EXCLUDED_AUTHORS": sql_string_array(excluded_authors),
        "BOT_AUTHOR_REGEX": bot_author_regex,
        "BOT_SUFFIX_REGEX": bot_suffix_regex,
        "REMOVAL_BODY_REGEX": removal_body_regex,
        "FAIL_ON_CRITICAL_AUDIT_CHECKS": (
            "TRUE"
            if as_bool(
                first_available(
                    config,
                    "audit.fail_on_critical_audit_checks",
                    default=False,
                ),
                "audit.fail_on_critical_audit_checks",
            )
            else "FALSE"
        ),
    }

    return mapping


def render_template(source_text: str, mapping: Mapping[str, str], source_path: Path) -> str:
    missing: set[str] = set()

    def replace(match: re.Match[str]) -> str:
        key = match.group(1)
        if key not in mapping:
            missing.add(key)
            return match.group(0)
        return mapping[key]

    rendered = PLACEHOLDER_PATTERN.sub(replace, source_text)

    if missing:
        raise ValueError(
            f"{source_path.name} contains placeholders with no renderer mapping: "
            + ", ".join(sorted(missing))
        )

    unresolved = sorted(set(PLACEHOLDER_PATTERN.findall(rendered)))
    if unresolved:
        raise ValueError(
            f"{source_path.name} still contains unresolved placeholders: "
            + ", ".join(unresolved)
        )

    return rendered


def sha256_text(text: str) -> str:
    return hashlib.sha256(text.encode("utf-8")).hexdigest()


def chosen_templates(only: list[str] | None) -> tuple[TemplateSpec, ...]:
    if not only:
        return TEMPLATES

    selected = set(only)
    return tuple(spec for spec in TEMPLATES if spec.code in selected)


def default_output_dir(config_path: Path, mapping: Mapping[str, str]) -> Path:
    root = repo_root()
    if config_path.name == "config.example.yml":
        return root / "sql_rendered" / "example"
    return root / "sql_rendered" / "local" / mapping["RUN_ID"]


def write_manifest(
    output_dir: Path,
    config_path: Path,
    specs: Iterable[TemplateSpec],
    rendered_texts: Mapping[str, str],
) -> None:
    manifest = {
        "rendered_at_utc": datetime.now(timezone.utc).isoformat(),
        "config_path": str(config_path.resolve()),
        "templates": [
            {
                "code": spec.code,
                "source_name": spec.source_name,
                "rendered_name": spec.rendered_name,
                "sha256": sha256_text(rendered_texts[spec.code]),
            }
            for spec in specs
        ],
    }
    (output_dir / "render_manifest.json").write_text(
        json.dumps(manifest, indent=2, sort_keys=True) + "\n",
        encoding="utf-8",
    )


def main() -> int:
    args = parse_args()

    if args.list:
        for spec in TEMPLATES:
            print(f"{spec.code}  {spec.source_name}  ->  {spec.rendered_name}")
            print(f"     {spec.description}")
        return 0

    config_path = args.config.expanduser().resolve()
    config = load_yaml(config_path)
    mapping = build_mapping(config)

    template_dir = repo_root() / "sql_templates"
    specs = chosen_templates(args.only)
    rendered_texts: dict[str, str] = {}

    for spec in specs:
        source_path = template_dir / spec.source_name
        if not source_path.exists():
            raise FileNotFoundError(f"Missing canonical SQL template: {source_path}")

        source_text = source_path.read_text(encoding="utf-8")
        rendered_texts[spec.code] = render_template(source_text, mapping, source_path)

    output_dir = (
        args.output_dir.expanduser().resolve()
        if args.output_dir is not None
        else default_output_dir(config_path, mapping)
    )

    if args.check:
        print(f"Configuration valid: {config_path}")
        print(f"Templates validated: {', '.join(spec.code for spec in specs)}")
        print(f"Default output directory: {output_dir}")
        return 0

    output_dir.mkdir(parents=True, exist_ok=True)
    for spec in specs:
        output_path = output_dir / spec.rendered_name
        output_path.write_text(rendered_texts[spec.code], encoding="utf-8")
        print(f"Wrote {output_path.relative_to(repo_root())}")

    write_manifest(output_dir, config_path, specs, rendered_texts)
    print(f"Wrote {output_dir.relative_to(repo_root()) / 'render_manifest.json'}")
    return 0


if __name__ == "__main__":
    try:
        raise SystemExit(main())
    except (FileNotFoundError, KeyError, ValueError, yaml.YAMLError) as exc:
        print(f"ERROR: {exc}", file=sys.stderr)
        raise SystemExit(2)
