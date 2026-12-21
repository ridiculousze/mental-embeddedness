"""Measure syntactic complexity in batches of annotated chapters."""

from __future__ import annotations

import argparse
import platform
import re
import subprocess
import time
from concurrent.futures import ThreadPoolExecutor, as_completed
from copy import deepcopy
from datetime import datetime, timezone
from pathlib import Path
from typing import Any

from tom_llm_annotation.chunking import TextChunk, chunk_records_for_config
from tom_llm_annotation.config import load_config
from tom_llm_annotation.metrics.syntax_chinese import ChineseSyntaxProcessor
from tom_llm_annotation.metrics.syntax_common import METRIC_DEFINITION_VERSION, aggregate_chapter_metrics
from tom_llm_annotation.metrics.syntax_english import EnglishSyntaxProcessor
from tom_llm_annotation.metrics.syntax_french import FrenchSyntaxProcessor
from tom_llm_annotation.run_metadata import metadata_path, write_run_metadata

BATCH_ID_RE = re.compile(r"batch(\d{3})")


def require_pandas():
    try:
        import pandas as pd
    except ModuleNotFoundError as exc:
        raise RuntimeError("pandas is required. Install project requirements first.") from exc
    return pd


def normalize_batch_id(value: str) -> str:
    if value == "next":
        return value
    if value.isdigit():
        return f"batch{int(value):03d}"
    if not BATCH_ID_RE.fullmatch(value):
        raise ValueError(f"Batch id must look like batch002, or use next. Got: {value}")
    return value


def batch_number(batch_id: str) -> int:
    match = BATCH_ID_RE.fullmatch(batch_id)
    if not match:
        raise ValueError(f"Invalid batch id: {batch_id}")
    return int(match.group(1))


def sample_path_for_batch(config: dict[str, Any], batch_id: str) -> Path:
    current_path = Path(config["paths"]["sample_info"])
    if BATCH_ID_RE.search(str(current_path)):
        return Path(BATCH_ID_RE.sub(batch_id, str(current_path)))
    language = config.get("language", "language")
    return current_path.parent / f"{language}_{batch_id}_sampled_chapters.csv"


def existing_sample_batches(config: dict[str, Any]) -> dict[str, Path]:
    sample_path = Path(config["paths"]["sample_info"])
    if not sample_path.parent.exists():
        return {}
    batches = {}
    for path in sample_path.parent.glob("*_sampled_chapters.csv"):
        match = BATCH_ID_RE.search(path.name)
        if match:
            batches[f"batch{match.group(1)}"] = path
    return dict(sorted(batches.items(), key=lambda item: batch_number(item[0])))


def complexity_settings(config: dict[str, Any]) -> dict[str, Any]:
    settings = config.get("syntactic_complexity")
    if not isinstance(settings, dict):
        raise ValueError("Missing syntactic_complexity configuration block.")
    required = ["backend", "parser_model"]
    missing = [key for key in required if not settings.get(key)]
    if missing:
        raise ValueError(f"Missing syntactic_complexity settings: {', '.join(missing)}")
    return settings


def slug(value: str) -> str:
    return re.sub(r"[^a-z0-9]+", "-", value.lower()).strip("-")


def output_base_name(config: dict[str, Any], *, limit: int | None) -> str:
    settings = complexity_settings(config)
    base = (
        f"{config.get('language')}_{config.get('batch_id')}_syntactic_complexity_"
        f"{slug(str(settings['backend']))}-{slug(str(settings['parser_model']))}_"
        f"{slug(str(settings.get('metric_definition_version', METRIC_DEFINITION_VERSION)))}"
    )
    if limit is not None:
        base = f"{base}_limit{limit:03d}"
    return base


def output_paths(config: dict[str, Any], *, limit: int | None) -> dict[str, Path]:
    base = output_base_name(config, limit=limit)
    paths = config["paths"]
    checkpoint_dir = Path(paths["checkpoint_dir"]).parent / "syntactic_complexity" / "checkpoints"
    processed_dir = Path(paths["output_dir"]) / "syntactic_complexity"
    final_dir = Path(paths["final_dir"]) / "syntactic_complexity"
    if limit is not None:
        checkpoint_dir = checkpoint_dir / "sanity"
        processed_dir = processed_dir / "sanity"
        final_dir = final_dir / "sanity"

    for directory in [checkpoint_dir, processed_dir, final_dir]:
        directory.mkdir(parents=True, exist_ok=True)

    return {
        "checkpoint": checkpoint_dir / f"{base}_checkpoint.csv",
        "chunks": processed_dir / f"{base}_chunks.csv",
        "errors": processed_dir / f"{base}_errors.csv",
        "chapters": final_dir / f"{base}_chapters.csv",
        "base": Path(base),
    }


def expected_chapter_output_path(config: dict[str, Any], batch_id: str) -> Path:
    batch_config = deepcopy(config)
    batch_config["batch_id"] = batch_id
    base = output_base_name(batch_config, limit=None)
    return Path(batch_config["paths"]["final_dir"]) / "syntactic_complexity" / f"{base}_chapters.csv"


def complexity_batch_statuses(config: dict[str, Any]) -> dict[str, str]:
    """Classify sampled ToM batches as missing, partial, or complete."""
    pd = require_pandas()
    statuses = {}
    for batch_id, sample_path in existing_sample_batches(config).items():
        chapter_path = expected_chapter_output_path(config, batch_id)
        if not chapter_path.exists():
            statuses[batch_id] = "missing"
            continue

        try:
            sample_df = pd.read_csv(sample_path)
            chapter_df = pd.read_csv(chapter_path)
            complete = (
                "parse_status" in chapter_df.columns
                and len(chapter_df) == len(sample_df)
                and chapter_df["sample_id"].nunique() == len(sample_df)
                and chapter_df["parse_status"].eq("ok").all()
            )
            statuses[batch_id] = "complete" if complete else "partial"
        except Exception:
            statuses[batch_id] = "partial"
    return statuses


def batch_plan(config: dict[str, Any]) -> dict[str, Any]:
    samples = existing_sample_batches(config)
    statuses = complexity_batch_statuses(config)
    completed = [batch_id for batch_id, status in statuses.items() if status == "complete"]
    partial = [batch_id for batch_id, status in statuses.items() if status == "partial"]
    pending = [batch_id for batch_id in samples if statuses[batch_id] != "complete"]
    return {
        "language": config.get("language"),
        "sample_batches": samples,
        "completed_batches": completed,
        "partial_batches": partial,
        "pending_batches": pending,
        "next_batch": pending[0] if pending else None,
    }


def print_batch_plan(plan: dict[str, Any]) -> None:
    print(f"Language: {plan['language']}")
    print(f"ToM sample batches: {len(plan['sample_batches'])}")
    print(f"Completed syntactic-complexity batches: {len(plan['completed_batches'])}")
    print(f"Partial syntactic-complexity batches: {len(plan['partial_batches'])}")
    print(f"Pending syntactic-complexity batches: {len(plan['pending_batches'])}")
    print(f"Next batch: {plan['next_batch'] or '(none)'}")
    if plan["partial_batches"]:
        print("Partial (resume first):", ", ".join(plan["partial_batches"]))
    if plan["pending_batches"]:
        print("Pending:", ", ".join(plan["pending_batches"]))


def apply_batch_override(config: dict[str, Any], batch_id_arg: str | None) -> dict[str, Any]:
    if batch_id_arg is None:
        return config

    new_config = deepcopy(config)
    requested = normalize_batch_id(batch_id_arg)
    if requested == "next":
        next_batch = batch_plan(new_config)["next_batch"]
        if next_batch is None:
            raise ValueError("No ToM sample batch remains without syntactic-complexity final output.")
        requested = next_batch

    sample_path = sample_path_for_batch(new_config, requested)
    if not sample_path.exists():
        raise FileNotFoundError(f"ToM sample list does not exist for {requested}: {sample_path}")
    new_config["batch_id"] = requested
    new_config["paths"]["sample_info"] = str(sample_path)
    return new_config


def build_processor(config: dict[str, Any]):
    settings = complexity_settings(config)
    language = config.get("language")
    model_name = str(settings["parser_model"])
    if language == "english":
        return EnglishSyntaxProcessor(model_name)
    if language == "french":
        return FrenchSyntaxProcessor(model_name)
    if language == "chinese":
        return ChineseSyntaxProcessor(model_name)
    raise ValueError(f"Unsupported language for syntactic complexity: {language}")


def result_sort_key(row: dict[str, Any]) -> tuple[Any, ...]:
    return (
        int(row.get("file_index") or 0),
        int(row.get("chunk_id") or 0),
        0 if row.get("parse_status") == "ok" else 1,
    )


def write_checkpoint(pd, rows: dict[tuple[str, int], dict[str, Any]], path: Path) -> None:
    frame = pd.DataFrame(sorted(rows.values(), key=result_sort_key))
    temporary_path = path.with_suffix(path.suffix + ".tmp")
    frame.to_csv(temporary_path, index=False, encoding="utf-8-sig")
    temporary_path.replace(path)


def load_checkpoint(pd, path: Path) -> dict[tuple[str, int], dict[str, Any]]:
    if not path.exists():
        return {}
    frame = pd.read_csv(path)
    required = {"sample_id", "chunk_id"}
    if not required.issubset(frame.columns):
        raise ValueError(f"Checkpoint missing required columns {required}: {path}")

    rows: dict[tuple[str, int], dict[str, Any]] = {}
    for row in frame.to_dict(orient="records"):
        key = (str(row["sample_id"]), int(row["chunk_id"]))
        previous = rows.get(key)
        if previous is None or (row.get("parse_status") == "ok" and previous.get("parse_status") != "ok"):
            rows[key] = row
    return rows


def chunk_row(
    *,
    base: dict[str, Any],
    chunk_id: int,
    chunk: TextChunk,
    processor,
) -> dict[str, Any]:
    try:
        metrics = processor.analyze_chunk(chunk.text)
        if not metrics.get("num_sentences"):
            raise ValueError("No valid sentences returned by parser")
        return {
            **base,
            **processor.metadata(),
            **metrics,
            "chunk_id": chunk_id,
            "chunk_length": len(chunk.text) if base["chunk_unit"] == "character" else len(chunk.text.split()),
            "chunk_boundary_type": chunk.boundary_type,
            "created_at": datetime.now(timezone.utc).isoformat(),
            "parse_status": "ok",
            "error_message": None,
        }
    except Exception as exc:
        return {
            **base,
            **processor.metadata(),
            "chunk_id": chunk_id,
            "chunk_length": len(chunk.text) if base["chunk_unit"] == "character" else len(chunk.text.split()),
            "chunk_boundary_type": chunk.boundary_type,
            "num_sentences": None,
            "num_words": None,
            "avg_sentence_length": None,
            "mean_dependency_distance": None,
            "max_tree_depth": None,
            "dependency_distance_sum": None,
            "n_dependency_edges": None,
            "created_at": datetime.now(timezone.utc).isoformat(),
            "parse_status": "error",
            "error_message": str(exc)[:500],
        }


def process_file(
    row: dict[str, Any],
    *,
    file_index: int,
    total_files: int,
    config: dict[str, Any],
    processor,
    workers: int,
    completed_keys: set[tuple[str, int]],
) -> list[dict[str, Any]]:
    path = Path(row["relative_path"])
    try:
        text = path.read_text(encoding="utf-8", errors="replace")
    except Exception as exc:
        return [{
            "language": config.get("language"),
            "batch_id": config.get("batch_id"),
            "sample_id": row.get("sample_id"),
            "filename": row.get("file_name"),
            "source": row.get("source"),
            "relative_path": row.get("relative_path"),
            "file_index": file_index,
            "num_chunks": 1,
            "chunk_unit": config.get("chunking", {}).get("unit"),
            "metric_definition_version": complexity_settings(config).get("metric_definition_version", METRIC_DEFINITION_VERSION),
            **processor.metadata(),
            "chunk_id": 1,
            "chunk_length": None,
            "chunk_boundary_type": "unavailable",
            "num_sentences": None,
            "num_words": None,
            "avg_sentence_length": None,
            "mean_dependency_distance": None,
            "max_tree_depth": None,
            "dependency_distance_sum": None,
            "n_dependency_edges": None,
            "created_at": datetime.now(timezone.utc).isoformat(),
            "parse_status": "error",
            "error_message": f"Could not read text: {exc}"[:500],
        }]

    chunks = chunk_records_for_config(text, config.get("chunking", {}))
    print(f"[{file_index}/{total_files}] {row.get('file_name')} -> {len(chunks)} chunks", flush=True)
    base = {
        "language": config.get("language"),
        "batch_id": config.get("batch_id"),
        "sample_id": row.get("sample_id"),
        "filename": row.get("file_name"),
        "source": row.get("source"),
        "relative_path": row.get("relative_path"),
        "file_index": file_index,
        "num_chunks": len(chunks),
        "chunk_unit": config.get("chunking", {}).get("unit"),
        "metric_definition_version": complexity_settings(config).get("metric_definition_version", METRIC_DEFINITION_VERSION),
    }

    pending = [
        (chunk_id, chunk)
        for chunk_id, chunk in enumerate(chunks, start=1)
        if (str(row.get("sample_id")), chunk_id) not in completed_keys
    ]
    if not pending:
        return []

    if workers <= 1:
        return [chunk_row(base=base, chunk_id=chunk_id, chunk=chunk, processor=processor) for chunk_id, chunk in pending]

    rows = []
    with ThreadPoolExecutor(max_workers=workers) as executor:
        futures = {
            executor.submit(chunk_row, base=base, chunk_id=chunk_id, chunk=chunk, processor=processor): chunk_id
            for chunk_id, chunk in pending
        }
        for future in as_completed(futures):
            rows.append(future.result())
    return rows


def git_commit() -> str | None:
    try:
        return subprocess.run(
            ["git", "rev-parse", "HEAD"],
            check=True,
            capture_output=True,
            text=True,
        ).stdout.strip()
    except Exception:
        return None


def run(
    config: dict[str, Any],
    *,
    limit: int | None = None,
    workers: int | None = None,
    config_path: str,
) -> tuple[Path, Path]:
    pd = require_pandas()
    started_at = datetime.now(timezone.utc).isoformat()
    started = time.perf_counter()
    settings = complexity_settings(config)
    processor = build_processor(config)
    resolved_workers = workers if workers is not None else int(settings.get("workers", 1))
    if resolved_workers < 1:
        raise ValueError("workers must be >= 1")

    sample_path = Path(config["paths"]["sample_info"])
    sample_df = pd.read_csv(sample_path)
    required_columns = {"sample_id", "file_name", "source", "relative_path"}
    missing_columns = required_columns - set(sample_df.columns)
    if missing_columns:
        raise ValueError(f"Sample list missing columns: {sorted(missing_columns)}")
    if limit is not None:
        sample_df = sample_df.head(limit).copy()

    paths = output_paths(config, limit=limit)
    rows_by_key = load_checkpoint(pd, paths["checkpoint"])
    completed_keys = {key for key, row in rows_by_key.items() if row.get("parse_status") == "ok"}
    if rows_by_key:
        print(f"Loaded checkpoint: {paths['checkpoint']} ({len(completed_keys)} completed chunks)", flush=True)

    print(
        f"Syntactic complexity: language={config.get('language')}, batch={config.get('batch_id')}, "
        f"chapters={len(sample_df)}, backend={settings['backend']}, workers={resolved_workers}",
        flush=True,
    )

    for file_index, row in enumerate(sample_df.to_dict(orient="records"), start=1):
        file_rows = process_file(
            row,
            file_index=file_index,
            total_files=len(sample_df),
            config=config,
            processor=processor,
            workers=resolved_workers,
            completed_keys=completed_keys,
        )
        for result in file_rows:
            key = (str(result["sample_id"]), int(result["chunk_id"]))
            rows_by_key[key] = result
            if result["parse_status"] == "ok":
                completed_keys.add(key)
        if file_rows:
            write_checkpoint(pd, rows_by_key, paths["checkpoint"])
        if file_index % 10 == 0 or file_index == len(sample_df):
            print(f"Completed files: {file_index}/{len(sample_df)}", flush=True)

    chunk_df = pd.DataFrame(sorted(rows_by_key.values(), key=result_sort_key))
    chunk_df.to_csv(paths["chunks"], index=False, encoding="utf-8-sig")
    error_df = chunk_df[chunk_df["parse_status"] != "ok"].copy()
    error_df.to_csv(paths["errors"], index=False, encoding="utf-8-sig")

    chapter_rows = []
    for _, chapter_chunk_rows in chunk_df.groupby("sample_id", sort=False):
        chapter_rows.append(aggregate_chapter_metrics(chapter_chunk_rows.to_dict(orient="records")))
    chapter_df = pd.DataFrame(chapter_rows).sort_values(["batch_id", "sample_id"], kind="stable")
    chapter_df.to_csv(paths["chapters"], index=False, encoding="utf-8-sig")

    completed_at = datetime.now(timezone.utc).isoformat()
    metadata = {
        "task": f"{config.get('language')}_syntactic_complexity",
        "metric_definition_version": settings.get("metric_definition_version", METRIC_DEFINITION_VERSION),
        "mdd_punctuation_policy": "Exclude punctuation from dependency endpoints and positional indexing.",
        "chapter_aggregation": "Simple arithmetic mean of successful chunk-level metrics, per preregistration.",
        "config_path": config_path,
        "sample_path": str(sample_path),
        "parser": processor.metadata(),
        "chunking": config.get("chunking", {}),
        "workers": resolved_workers,
        "limit": limit,
        "started_at": started_at,
        "completed_at": completed_at,
        "runtime_seconds": time.perf_counter() - started,
        "input_chapter_count": len(sample_df),
        "chunk_row_count": len(chunk_df),
        "chapter_row_count": len(chapter_df),
        "chunk_ok_count": int((chunk_df["parse_status"] == "ok").sum()),
        "chunk_error_count": int((chunk_df["parse_status"] != "ok").sum()),
        "forced_boundary_chunk_count": int((chunk_df["chunk_boundary_type"] == "forced_boundary").sum()),
        "checkpoint_csv": str(paths["checkpoint"]),
        "chunks_csv": str(paths["chunks"]),
        "errors_csv": str(paths["errors"]),
        "chapters_csv": str(paths["chapters"]),
        "python_version": platform.python_version(),
        "platform": platform.platform(),
        "git_commit": git_commit(),
    }
    metadata_file = metadata_path(
        str(paths["base"]),
        sanity=limit is not None,
        batch_logs_dir=config.get("reports", {}).get("batch_logs_dir", "reports/batch_logs"),
    )
    write_run_metadata(metadata_file, metadata)

    print(f"Saved chunk metrics: {paths['chunks']}", flush=True)
    print(f"Saved chapter metrics: {paths['chapters']}", flush=True)
    print(f"Saved errors: {paths['errors']}", flush=True)
    print(f"Saved checkpoint: {paths['checkpoint']}", flush=True)
    print(f"Saved run metadata: {metadata_file}", flush=True)
    return paths["chunks"], paths["chapters"]


def main() -> None:
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--config", required=True)
    parser.add_argument("--batch-id", default=None, help="Use batch002, 2, or next. Never creates a new sample list.")
    parser.add_argument("--plan-batches", action="store_true", help="Show ToM sample batches lacking complexity chapter outputs, then exit.")
    parser.add_argument("--limit", type=int, default=None, help="Run only the first N chapters as a sanity check.")
    parser.add_argument("--workers", type=int, default=None, help="Chunk parser workers within a chapter. Defaults to config value.")
    args = parser.parse_args()

    config = load_config(args.config)
    if args.plan_batches:
        print_batch_plan(batch_plan(config))
        return

    config = apply_batch_override(config, args.batch_id)
    print(f"Using batch_id: {config.get('batch_id')}", flush=True)
    print(f"Using ToM sample list: {config['paths']['sample_info']}", flush=True)
    run(config, limit=args.limit, workers=args.workers, config_path=args.config)


if __name__ == "__main__":
    main()
