#!/usr/bin/env python3
"""Run validation, historical models, contextual analyses, and displays."""

from __future__ import annotations

import argparse
import csv
import os
import shutil
import subprocess
import sys
import tempfile
from pathlib import Path


RELEASE_ROOT = Path(__file__).resolve().parents[1]
DISPLAY_INDEX = RELEASE_ROOT / "analysis" / "results" / "06_figures_and_tables" / "display_index.csv"
CORE_MODELS = [
    # Measurement validation
    "analysis/workflows/01_measure_validation/01_run_whalen_benchmark.R",
    "analysis/workflows/01_measure_validation/02_run_historical_human_alignment.R",
    "analysis/workflows/01_measure_validation/03_run_chinese_period_validation.R",
    "analysis/workflows/01_measure_validation/04_run_lexical_semantic_validation.R",
    "analysis/workflows/01_measure_validation/05_run_genre_validation.R",
    # Historical trends and textual controls
    "analysis/workflows/02_historical_change/01_run_primary_year_trends.R",
    "analysis/workflows/02_historical_change/02_run_controlled_models.R",
    "analysis/workflows/02_historical_change/03_run_chinese_register_period_checks.R",
    # Measurement and sample sensitivity
    "analysis/workflows/03_robustness/01_run_outcome_aggregation.R",
    "analysis/workflows/03_robustness/02_run_chunk_prompt_sensitivity.R",
    "analysis/workflows/03_robustness/03_run_chunk_ordinal_year_trends.R",
    "analysis/workflows/03_robustness/04_run_chinese_portal_exploratory.R",
]
CONTEXTUAL_MODELS = [
    "analysis/workflows/04_macro_social_context/01_run_chapter_level_macro_models.R",
    "analysis/workflows/04_macro_social_context/02_run_language_year_macro_models.R",
    "analysis/workflows/05_semantic_context/01_run_cooperation_deception_context.R",
]


def parse_args() -> argparse.Namespace:
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument(
        "--mode",
        choices=["displays", "core-models", "contextual-models", "all-runnable"],
        required=True,
    )
    parser.add_argument(
        "--workspace",
        type=Path,
        help="Copy the release to this new directory and run there.",
    )
    parser.add_argument(
        "--resume-workspace",
        action="store_true",
        help="Reuse an existing --workspace after fixing or reviewing a failed stage.",
    )
    parser.add_argument(
        "--start-at",
        help="For core-model or display mode, start at the first matching entrypoint.",
    )
    parser.add_argument(
        "--in-place",
        action="store_true",
        help="Run inside the distributed package and overwrite generated outputs.",
    )
    args = parser.parse_args()
    if args.start_at and args.mode not in {"core-models", "displays"}:
        parser.error("--start-at requires --mode core-models or --mode displays")
    return args


def run(command: list[str], workspace: Path) -> None:
    print("\n$ " + " ".join(command), flush=True)
    env = os.environ.copy()
    # macOS R falls back to ASCII when the shell requests C.UTF-8.
    if sys.platform == "darwin" and env.get("LC_ALL", env.get("LANG")) in {"C.UTF-8", "C.utf8"}:
        env["LC_ALL"] = "en_US.UTF-8"
    subprocess.run(command, cwd=workspace, check=True, env=env)


def display_entrypoints() -> list[str]:
    with DISPLAY_INDEX.open(encoding="utf-8", newline="") as handle:
        rows = list(csv.DictReader(handle))
    seen = set()
    entrypoints = []
    for row in rows:
        entrypoint = row["entrypoint"]
        if entrypoint not in seen:
            seen.add(entrypoint)
            entrypoints.append(entrypoint)
    return entrypoints


def main() -> None:
    args = parse_args()
    if args.in_place and args.workspace is not None:
        raise SystemExit("Choose either --in-place or --workspace, not both.")
    if args.in_place:
        workspace = RELEASE_ROOT
    else:
        workspace = (
            args.workspace.resolve()
            if args.workspace is not None
            else Path(tempfile.mkdtemp(prefix="mental-embeddedness-release-run-"))
        )
        if args.workspace is not None and workspace.exists() and not args.resume_workspace:
            raise SystemExit(f"Workspace already exists: {workspace}; use --resume-workspace to reuse it")
        if args.resume_workspace:
            if args.workspace is None or not workspace.exists():
                raise SystemExit("--resume-workspace requires an existing --workspace")
            print(f"Resuming isolated workspace: {workspace}", flush=True)
        else:
            if args.workspace is not None:
                workspace.parent.mkdir(parents=True, exist_ok=True)
            print(f"Copying reproducibility package to isolated workspace: {workspace}", flush=True)
            # Exclude the destination when copying into a subdirectory of the release.
            def ignore_files(directory, names):
                return [
                    name for name in names
                    if name in {".git", "__pycache__", ".DS_Store"}
                    or Path(directory) / name == workspace
                ]

            shutil.copytree(
                RELEASE_ROOT,
                workspace,
                dirs_exist_ok=True,
                ignore=ignore_files,
            )

    if args.mode in {"core-models", "all-runnable"}:
        entrypoints = CORE_MODELS
        if args.start_at:
            matching = [i for i, path in enumerate(entrypoints) if args.start_at in path]
            if not matching:
                raise SystemExit(f"No core-model entrypoint contains: {args.start_at}")
            entrypoints = entrypoints[matching[0]:]
        for entrypoint in entrypoints:
            run(["Rscript", entrypoint], workspace)
    if args.mode in {"contextual-models", "all-runnable"}:
        for entrypoint in CONTEXTUAL_MODELS:
            run(["Rscript", entrypoint], workspace)
    if args.mode in {"displays", "all-runnable"}:
        entrypoints = display_entrypoints()
        if args.start_at:
            matching = [i for i, path in enumerate(entrypoints) if args.start_at in path]
            if not matching:
                raise SystemExit(f"No display entrypoint contains: {args.start_at}")
            entrypoints = entrypoints[matching[0]:]
        for entrypoint in entrypoints:
            run(["Rscript", entrypoint], workspace)
    if args.mode == "all-runnable":
        run([sys.executable, "scripts/check_reproduction.py", "--workspace", str(workspace)], workspace)
    print(f"Completed reproduction mode: {args.mode}")
    if workspace != RELEASE_ROOT:
        print(f"Generated outputs are preserved in: {workspace}")


if __name__ == "__main__":
    main()
