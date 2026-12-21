"""Batch pipeline for BGE-M3 psychophysical semantic intensity."""

from __future__ import annotations

import argparse
import platform
import re
import subprocess
import time
from copy import deepcopy
from datetime import datetime, timezone
from pathlib import Path
from typing import Any

from tom_llm_annotation.chunking import TextChunk, chunk_records_for_config
from tom_llm_annotation.config import load_config
from tom_llm_annotation.metrics.psychophysical_bge import (
    DEFAULT_MODEL_NAME,
    LEXICON_VERSION,
    METRIC_DEFINITION_VERSION,
    BGEPsychophysicalScorer,
    aggregate_chapter_scores,
)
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


def psychophysical_settings(config: dict[str, Any]) -> dict[str, Any]:
    defaults = {
        "backend": "bge-m3",
        "embedding_model": DEFAULT_MODEL_NAME,
        "metric_definition_version": METRIC_DEFINITION_VERSION,
        "lexicon_version": LEXICON_VERSION,
        "max_length": 8192,
        "batch_size": 12,
        "use_fp16": True,
    }
    settings = config.get("psychophysical_intensity", {})
    if settings is None:
        settings = {}
    if not isinstance(settings, dict):
        raise ValueError("psychophysical_intensity must be a mapping if provided.")
    return {**defaults, **settings}


def slug(value: str) -> str:
    return re.sub(r"[^a-z0-9]+", "-", value.lower()).strip("-")


def output_base_name(config: dict[str, Any], *, limit: int | None) -> str:
    settings = psychophysical_settings(config)
    base = (
        f"{config.get('language')}_{config.get('batch_id')}_psychophysical_intensity_"
        f"{slug(str(settings['backend']))}-{slug(str(settings['embedding_model']))}_"
        f"{slug(str(settings['lexicon_version']))}"
    )
    if limit is not None:
        base = f"{base}_limit{limit:03d}"
    return base


def output_paths(config: dict[str, Any], *, limit: int | None) -> dict[str, Path]:
    base = output_base_name(config, limit=limit)
    paths = config["paths"]
    checkpoint_dir = Path(paths["checkpoint_dir"]).parent / "psychophysical_intensity" / "checkpoints"
    processed_dir = Path(paths["output_dir"]) / "psychophysical_intensity"
    final_dir = Path(paths["final_dir"]) / "psychophysical_intensity"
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
    return Path(batch_config["paths"]["final_dir"]) / "psychophysical_intensity" / f"{base}_chapters.csv"


def batch_statuses(config: dict[str, Any]) -> dict[str, str]:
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
    statuses = batch_statuses(config)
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
    print(f"Completed psychophysical-intensity batches: {len(plan['completed_batches'])}")
    print(f"Partial psychophysical-intensity batches: {len(plan['partial_batches'])}")
    print(f"Pending psychophysical-intensity batches: {len(plan['pending_batches'])}")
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
        requested = batch_plan(new_config)["next_batch"]
        if requested is None:
            raise ValueError("No ToM sample batch remains without complete psychophysical-intensity output.")
    sample_path = sample_path_for_batch(new_config, requested)
    if not sample_path.exists():
        raise FileNotFoundError(f"ToM sample list does not exist for {requested}: {sample_path}")
    new_config["batch_id"] = requested
    new_config["paths"]["sample_info"] = str(sample_path)
    return new_config


def result_key(row: dict[str, Any]) -> tuple[str, int]:
    return str(row["sample_id"]), int(row["chunk_id"])


def result_sort_key(row: dict[str, Any]) -> tuple[Any, ...]:
    return int(row.get("file_index") or 0), int(row.get("chunk_id") or 0)


def write_checkpoint(pd, rows: dict[tuple[str, int], dict[str, Any]], path: Path) -> None:
    frame = pd.DataFrame(sorted(rows.values(), key=result_sort_key))
    temporary = path.with_suffix(path.suffix + ".tmp")
    frame.to_csv(temporary, index=False, encoding="utf-8-sig")
    temporary.replace(path)


def load_checkpoint(pd, path: Path) -> dict[tuple[str, int], dict[str, Any]]:
    if not path.exists():
        return {}
    frame = pd.read_csv(path)
    required = {"sample_id", "chunk_id"}
    if not required.issubset(frame.columns):
        raise ValueError(f"Checkpoint missing required columns {required}: {path}")
    rows = {}
    for row in frame.to_dict(orient="records"):
        key = result_key(row)
        previous = rows.get(key)
        if previous is None or (row.get("parse_status") == "ok" and previous.get("parse_status") != "ok"):
            rows[key] = row
    return rows


def read_chapter_chunks(row: dict[str, Any], *, file_index: int, total_files: int, config: dict[str, Any]) -> list[dict[str, Any]]:
    path = Path(row["relative_path"])
    language = config.get("language")
    try:
        text = path.read_text(encoding="utf-8", errors="replace")
    except Exception as exc:
        return [{
            "language": language,
            "batch_id": config.get("batch_id"),
            "sample_id": row.get("sample_id"),
            "filename": row.get("file_name"),
            "source": row.get("source"),
            "relative_path": row.get("relative_path"),
            "file_index": file_index,
            "num_chunks": 1,
            "chunk_unit": config.get("chunking", {}).get("unit"),
            "chunk_id": 1,
            "chunk_text": None,
            "chunk_length": None,
            "chunk_boundary_type": "unavailable",
            "parse_status": "error",
            "error_message": f"Could not read text: {exc}"[:500],
        }]

    chunks = chunk_records_for_config(text, config.get("chunking", {}))
    print(f"[{file_index}/{total_files}] {row.get('file_name')} -> {len(chunks)} chunks", flush=True)
    base = {
        "language": language,
        "batch_id": config.get("batch_id"),
        "sample_id": row.get("sample_id"),
        "filename": row.get("file_name"),
        "source": row.get("source"),
        "relative_path": row.get("relative_path"),
        "file_index": file_index,
        "num_chunks": len(chunks),
        "chunk_unit": config.get("chunking", {}).get("unit"),
    }
    return [chunk_record(base, chunk_id, chunk) for chunk_id, chunk in enumerate(chunks, start=1)]


def chunk_record(base: dict[str, Any], chunk_id: int, chunk: TextChunk) -> dict[str, Any]:
    unit = base.get("chunk_unit")
    return {
        **base,
        "chunk_id": chunk_id,
        "chunk_text": chunk.text,
        "chunk_length": len(chunk.text) if unit == "character" else len(chunk.text.split()),
        "chunk_boundary_type": chunk.boundary_type,
        "parse_status": "pending",
        "error_message": None,
    }


def score_pending_chunks(
    *,
    pd,
    rows_by_key: dict[tuple[str, int], dict[str, Any]],
    pending_rows: list[dict[str, Any]],
    scorer: BGEPsychophysicalScorer,
    checkpoint_path: Path,
) -> None:
    settings = scorer.metadata()
    batch_size = scorer.batch_size
    for start in range(0, len(pending_rows), batch_size):
        batch = pending_rows[start : start + batch_size]
        texts = [str(row["chunk_text"] or "") for row in batch]
        try:
            scores = scorer.score_texts(texts)
            for row, score in zip(batch, scores):
                row.update(settings)
                row.update(score.as_dict())
                row["created_at"] = datetime.now(timezone.utc).isoformat()
                row["parse_status"] = "ok"
                row["error_message"] = None
                row.pop("chunk_text", None)
                rows_by_key[result_key(row)] = row
        except Exception as exc:
            for row in batch:
                row.update(settings)
                row.update({
                    "mental_similarity": None,
                    "physical_verb_similarity": None,
                    "physical_descriptor_similarity": None,
                    "created_at": datetime.now(timezone.utc).isoformat(),
                    "parse_status": "error",
                    "error_message": str(exc)[:500],
                })
                row.pop("chunk_text", None)
                rows_by_key[result_key(row)] = row
        write_checkpoint(pd, rows_by_key, checkpoint_path)
        print(f"Encoded chunks: {min(start + batch_size, len(pending_rows))}/{len(pending_rows)}", flush=True)


def git_commit() -> str | None:
    try:
        return subprocess.run(["git", "rev-parse", "HEAD"], check=True, capture_output=True, text=True).stdout.strip()
    except Exception:
        return None


def run(config: dict[str, Any], *, limit: int | None = None, config_path: str) -> tuple[Path, Path]:
    pd = require_pandas()
    started_at = datetime.now(timezone.utc).isoformat()
    started = time.perf_counter()
    settings = psychophysical_settings(config)
    scorer = BGEPsychophysicalScorer(
        language=str(config.get("language")),
        model_name=str(settings["embedding_model"]),
        lexicon_version=str(settings["lexicon_version"]),
        use_fp16=bool(settings.get("use_fp16", True)),
        max_length=int(settings.get("max_length", 8192)),
        batch_size=int(settings.get("batch_size", 12)),
    )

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
        f"Psychophysical intensity: language={config.get('language')}, batch={config.get('batch_id')}, "
        f"chapters={len(sample_df)}, model={settings['embedding_model']}, batch_size={settings['batch_size']}",
        flush=True,
    )

    pending_rows: list[dict[str, Any]] = []
    for file_index, row in enumerate(sample_df.to_dict(orient="records"), start=1):
        chapter_rows = read_chapter_chunks(row, file_index=file_index, total_files=len(sample_df), config=config)
        for chunk in chapter_rows:
            key = result_key(chunk)
            if key not in completed_keys:
                if chunk.get("parse_status") == "error":
                    chunk.update(scorer.metadata())
                    chunk.update({
                        "mental_similarity": None,
                        "physical_verb_similarity": None,
                        "physical_descriptor_similarity": None,
                        "created_at": datetime.now(timezone.utc).isoformat(),
                    })
                    chunk.pop("chunk_text", None)
                    rows_by_key[key] = chunk
                else:
                    pending_rows.append(chunk)
        if file_index % 10 == 0 or file_index == len(sample_df):
            print(f"Prepared files: {file_index}/{len(sample_df)}", flush=True)

    if pending_rows:
        score_pending_chunks(
            pd=pd,
            rows_by_key=rows_by_key,
            pending_rows=pending_rows,
            scorer=scorer,
            checkpoint_path=paths["checkpoint"],
        )
    else:
        print("No pending chunks to encode.", flush=True)

    chunk_df = pd.DataFrame(sorted(rows_by_key.values(), key=result_sort_key))
    chunk_df.to_csv(paths["chunks"], index=False, encoding="utf-8-sig")
    error_df = chunk_df[chunk_df["parse_status"] != "ok"].copy()
    error_df.to_csv(paths["errors"], index=False, encoding="utf-8-sig")

    chapter_rows = []
    for _, chapter_chunk_rows in chunk_df.groupby("sample_id", sort=False):
        chapter_rows.append(aggregate_chapter_scores(chapter_chunk_rows.to_dict(orient="records")))
    chapter_df = pd.DataFrame(chapter_rows).sort_values(["batch_id", "sample_id"], kind="stable")
    chapter_df.to_csv(paths["chapters"], index=False, encoding="utf-8-sig")

    completed_at = datetime.now(timezone.utc).isoformat()
    metadata = {
        "task": f"{config.get('language')}_psychophysical_intensity",
        "config_path": config_path,
        "sample_path": str(sample_path),
        "scorer": scorer.metadata(),
        "chunking": config.get("chunking", {}),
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
    parser = argparse.ArgumentParser(description="Run BGE-M3 psychophysical semantic-intensity metrics for existing ToM batches.")
    parser.add_argument("--config", required=True)
    parser.add_argument("--batch-id", default=None, help="Use batch002, 2, or next. Never creates a new sample list.")
    parser.add_argument("--plan-batches", action="store_true", help="Show ToM sample batches lacking psychophysical chapter outputs, then exit.")
    parser.add_argument("--limit", type=int, default=None, help="Run only the first N chapters as a sanity check.")
    args = parser.parse_args()

    config = load_config(args.config)
    if args.plan_batches:
        print_batch_plan(batch_plan(config))
        return

    config = apply_batch_override(config, args.batch_id)
    print(f"Using batch_id: {config.get('batch_id')}", flush=True)
    print(f"Using ToM sample list: {config['paths']['sample_info']}", flush=True)
    run(config, limit=args.limit, config_path=args.config)


if __name__ == "__main__":
    main()
