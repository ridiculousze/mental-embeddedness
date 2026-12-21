"""Batch pipeline for LLM social-interaction annotation on existing ToM samples."""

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
from threading import Lock
from typing import Any

from tom_llm_annotation.chunking import TextChunk, chunk_records_for_config
from tom_llm_annotation.config import load_config
from tom_llm_annotation.json_parsing import parse_json_response
from tom_llm_annotation.llm import build_llm_client
from tom_llm_annotation.pipelines.run_whalen import load_dotenv_if_available, read_text, require_pandas, resolve_request_kwargs
from tom_llm_annotation.run_metadata import metadata_path, write_run_metadata

BATCH_ID_RE = re.compile(r"batch(\d{3})")


class RateLimiter:
    def __init__(self, calls_per_second: float | None) -> None:
        self.min_interval = 1.0 / calls_per_second if calls_per_second and calls_per_second > 0 else 0.0
        self.last_call = 0.0
        self.lock = Lock()

    def wait(self) -> None:
        if self.min_interval <= 0:
            return
        with self.lock:
            elapsed = time.perf_counter() - self.last_call
            if elapsed < self.min_interval:
                time.sleep(self.min_interval - elapsed)
            self.last_call = time.perf_counter()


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
    return current_path.parent / f"{config.get('language')}_{batch_id}_sampled_chapters.csv"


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


def social_settings(config: dict[str, Any]) -> dict[str, Any]:
    settings = config.get("social_interaction", {})
    if not isinstance(settings, dict):
        raise ValueError("social_interaction must be a mapping in the language config.")
    return settings


def social_prompt_path(config: dict[str, Any]) -> Path:
    path = config.get("prompts", {}).get("social_interaction")
    if not path:
        raise ValueError("Missing prompts.social_interaction in the language config.")
    return Path(path)


def prompt_version(config: dict[str, Any]) -> str:
    return str(config.get("prompts", {}).get("social_interaction_version", "social_interaction_en_v1"))


def slug(value: str) -> str:
    return re.sub(r"[^a-z0-9]+", "-", value.lower()).strip("-")


def output_base_name(config: dict[str, Any], *, limit: int | None, runs: int) -> str:
    model_name = slug(str(config["model"]["name"]))
    base = f"{config.get('language')}_{config.get('batch_id')}_social_interaction_{model_name}_{slug(prompt_version(config))}"
    if limit is not None:
        base = f"{base}_limit{limit:03d}_runs{runs}"
    return base


def output_paths(config: dict[str, Any], *, limit: int | None, runs: int) -> dict[str, Path]:
    base = output_base_name(config, limit=limit, runs=runs)
    paths = config["paths"]
    checkpoint_dir = Path(paths["checkpoint_dir"]).parent / "social_interaction" / "checkpoints"
    processed_dir = Path(paths["output_dir"]) / "social_interaction"
    final_dir = Path(paths["final_dir"]) / "social_interaction"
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


def expected_chapter_output_path(config: dict[str, Any], batch_id: str, runs: int) -> Path:
    batch_config = deepcopy(config)
    batch_config["batch_id"] = batch_id
    base = output_base_name(batch_config, limit=None, runs=runs)
    return Path(batch_config["paths"]["final_dir"]) / "social_interaction" / f"{base}_chapters.csv"


def configured_runs(config: dict[str, Any]) -> int:
    return int(social_settings(config).get("num_runs", 1))


def batch_statuses(config: dict[str, Any]) -> dict[str, str]:
    pd = require_pandas()
    runs = configured_runs(config)
    statuses = {}
    for batch_id, sample_path in existing_sample_batches(config).items():
        chapter_path = expected_chapter_output_path(config, batch_id, runs)
        if not chapter_path.exists():
            statuses[batch_id] = "missing"
            continue
        try:
            sample_df = pd.read_csv(sample_path)
            chapter_df = pd.read_csv(chapter_path)
            complete = (
                {"sample_id", "run_num", "parse_status"}.issubset(chapter_df.columns)
                and len(chapter_df) == len(sample_df) * runs
                and chapter_df[["sample_id", "run_num"]].drop_duplicates().shape[0] == len(sample_df) * runs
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
    print(f"Completed social-interaction batches: {len(plan['completed_batches'])}")
    print(f"Partial social-interaction batches: {len(plan['partial_batches'])}")
    print(f"Pending social-interaction batches: {len(plan['pending_batches'])}")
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
            raise ValueError("No ToM sample batch remains without complete social-interaction output.")
    sample_path = sample_path_for_batch(new_config, requested)
    if not sample_path.exists():
        raise FileNotFoundError(f"ToM sample list does not exist for {requested}: {sample_path}")
    new_config["batch_id"] = requested
    new_config["paths"]["sample_info"] = str(sample_path)
    return new_config


def build_prompt(template: str, story: str) -> str:
    if "{story}" not in template:
        raise ValueError("Social-interaction prompt must contain the {story} placeholder.")
    return template.replace("{story}", story)


def validate_scale_score(parsed: Any) -> int:
    if not isinstance(parsed, dict) or "scale_score" not in parsed:
        raise ValueError("Response must be a JSON object containing scale_score.")
    value = parsed["scale_score"]
    if isinstance(value, bool):
        raise ValueError("scale_score must be an integer from 1 to 7.")
    try:
        numeric = float(value)
    except (TypeError, ValueError) as exc:
        raise ValueError("scale_score must be an integer from 1 to 7.") from exc
    if not numeric.is_integer() or not 1 <= int(numeric) <= 7:
        raise ValueError("scale_score must be an integer from 1 to 7.")
    return int(numeric)


def query_score(client, prompt: str, request_kwargs: dict[str, Any], rate_limiter: RateLimiter | None, max_retries: int) -> tuple[int | None, str | None, str | None]:
    last_error = None
    last_response = None
    for attempt in range(1, max_retries + 1):
        try:
            if rate_limiter is not None:
                rate_limiter.wait()
            response = client.complete(prompt, **request_kwargs)
            last_response = response.text.strip()
            score = validate_scale_score(parse_json_response(last_response))
            return score, last_response, None
        except Exception as exc:
            last_error = str(exc)
            if attempt < max_retries:
                time.sleep(min(2 ** (attempt - 1), 8))
    return None, last_response, last_error or "Unknown social-interaction annotation error"


def result_key(row: dict[str, Any]) -> tuple[str, int, int]:
    return str(row["sample_id"]), int(row["chunk_id"]), int(row["run_num"])


def result_sort_key(row: dict[str, Any]) -> tuple[Any, ...]:
    return int(row.get("file_index") or 0), int(row.get("run_num") or 0), int(row.get("chunk_id") or 0)


def checkpoint_columns() -> list[str]:
    return [
        "language", "batch_id", "sample_id", "filename", "source", "relative_path", "file_index",
        "num_chunks", "chunk_id", "chunk_length", "chunk_boundary_type", "model", "prompt_version", "run_num",
        "created_at", "scale_score", "parse_status", "error_message",
    ]


def compact_results(pd, rows: dict[tuple[str, int, int], dict[str, Any]]):
    frame = pd.DataFrame(sorted(rows.values(), key=result_sort_key))
    columns = [column for column in checkpoint_columns() if column in frame.columns]
    return frame.loc[:, columns].copy()


def write_checkpoint(pd, rows: dict[tuple[str, int, int], dict[str, Any]], path: Path) -> None:
    frame = compact_results(pd, rows)
    temporary = path.with_suffix(path.suffix + ".tmp")
    frame.to_csv(temporary, index=False, encoding="utf-8-sig")
    temporary.replace(path)


def load_checkpoint(pd, path: Path) -> dict[tuple[str, int, int], dict[str, Any]]:
    if not path.exists():
        return {}
    frame = pd.read_csv(path)
    required = {"sample_id", "chunk_id", "run_num"}
    if not required.issubset(frame.columns):
        raise ValueError(f"Checkpoint missing required columns {required}: {path}")
    rows = {}
    for row in frame.to_dict(orient="records"):
        key = result_key(row)
        previous = rows.get(key)
        if previous is None or (row.get("parse_status") == "ok" and previous.get("parse_status") != "ok"):
            rows[key] = row
    return rows


def annotate_chunk(
    *,
    base: dict[str, Any],
    chunk_id: int,
    chunk: TextChunk,
    run_num: int,
    client,
    prompt_template: str,
    request_kwargs: dict[str, Any],
    rate_limiter: RateLimiter | None,
    max_retries: int,
) -> dict[str, Any]:
    score, raw_response, error = query_score(
        client,
        build_prompt(prompt_template, chunk.text),
        request_kwargs,
        rate_limiter,
        max_retries,
    )
    return {
        **base,
        "chunk_id": chunk_id,
        "chunk_length": len(chunk.text) if base["chunk_unit"] == "character" else len(chunk.text.split()),
        "chunk_boundary_type": chunk.boundary_type,
        "run_num": run_num,
        "created_at": datetime.now(timezone.utc).isoformat(),
        "scale_score": score,
        "parse_status": "ok" if error is None else "error",
        "error_message": error,
        # This is retained only for errors.csv, never checkpoint.csv or chunks.csv.
        "raw_response": raw_response if error is not None else None,
    }


def read_error_row(config: dict[str, Any], row: dict[str, Any], file_index: int, run_num: int, error: Exception) -> dict[str, Any]:
    return {
        "language": config.get("language"), "batch_id": config.get("batch_id"), "sample_id": row.get("sample_id"),
        "filename": row.get("file_name"), "source": row.get("source"), "relative_path": row.get("relative_path"),
        "file_index": file_index, "num_chunks": 1,
        "chunk_unit": config.get("chunking", {}).get("unit"), "model": config["model"]["name"],
        "prompt_version": prompt_version(config), "chunk_id": 1, "chunk_length": None,
        "chunk_boundary_type": "unavailable", "run_num": run_num, "created_at": datetime.now(timezone.utc).isoformat(),
        "scale_score": None, "parse_status": "error", "error_message": f"Could not read text: {error}"[:500], "raw_response": None,
    }


def process_file(
    row: dict[str, Any], *, file_index: int, total_files: int, config: dict[str, Any], client,
    prompt_template: str, request_kwargs: dict[str, Any], num_runs: int, chunk_workers: int,
    completed_keys: set[tuple[str, int, int]], rate_limiter: RateLimiter | None, max_retries: int,
) -> list[dict[str, Any]]:
    try:
        text = Path(row["relative_path"]).read_text(encoding="utf-8", errors="replace")
    except Exception as exc:
        return [read_error_row(config, row, file_index, run_num, exc) for run_num in range(1, num_runs + 1)]

    chunks = chunk_records_for_config(text, config.get("chunking", {}))
    print(f"[{file_index}/{total_files}] {row.get('file_name')} -> {len(chunks)} chunks", flush=True)
    if not chunks:
        return [{
            "language": config.get("language"), "batch_id": config.get("batch_id"), "sample_id": row.get("sample_id"),
            "filename": row.get("file_name"), "source": row.get("source"), "relative_path": row.get("relative_path"),
            "file_index": file_index, "num_chunks": 1,
            "chunk_unit": config.get("chunking", {}).get("unit"), "model": config["model"]["name"],
            "prompt_version": prompt_version(config), "chunk_id": 1, "chunk_length": 0,
            "chunk_boundary_type": "empty_text", "run_num": run_num, "created_at": datetime.now(timezone.utc).isoformat(),
            "scale_score": None, "parse_status": "error", "error_message": "No non-empty chunks after text chunking.", "raw_response": None,
        } for run_num in range(1, num_runs + 1)]
    base = {
        "language": config.get("language"), "batch_id": config.get("batch_id"), "sample_id": row.get("sample_id"),
        "filename": row.get("file_name"), "source": row.get("source"), "relative_path": row.get("relative_path"),
        "file_index": file_index, "num_chunks": len(chunks),
        "chunk_unit": config.get("chunking", {}).get("unit"), "model": config["model"]["name"],
        "prompt_version": prompt_version(config),
    }
    rows = []
    for run_num in range(1, num_runs + 1):
        pending = [(chunk_id, chunk) for chunk_id, chunk in enumerate(chunks, start=1) if (str(row.get("sample_id")), chunk_id, run_num) not in completed_keys]
        if chunk_workers <= 1:
            rows.extend(
                annotate_chunk(base=base, chunk_id=chunk_id, chunk=chunk, run_num=run_num, client=client,
                               prompt_template=prompt_template, request_kwargs=request_kwargs, rate_limiter=rate_limiter,
                               max_retries=max_retries)
                for chunk_id, chunk in pending
            )
        else:
            with ThreadPoolExecutor(max_workers=chunk_workers) as executor:
                futures = [
                    executor.submit(annotate_chunk, base=base, chunk_id=chunk_id, chunk=chunk, run_num=run_num,
                                    client=client, prompt_template=prompt_template, request_kwargs=request_kwargs,
                                    rate_limiter=rate_limiter, max_retries=max_retries)
                    for chunk_id, chunk in pending
                ]
                for future in as_completed(futures):
                    result = future.result()
                    if result["parse_status"] != "ok":
                        print(f"  social chunk error: {row.get('sample_id')} / chunk {result['chunk_id']}", flush=True)
                    rows.append(result)
    return rows


def aggregate_chapter(chunk_rows: list[dict[str, Any]]) -> dict[str, Any]:
    first = chunk_rows[0]
    ok_rows = [row for row in chunk_rows if row.get("parse_status") == "ok"]
    scores = [float(row["scale_score"]) for row in ok_rows if row.get("scale_score") is not None]
    return {
        "language": first.get("language"), "batch_id": first.get("batch_id"), "sample_id": first.get("sample_id"),
        "filename": first.get("filename"), "source": first.get("source"), "relative_path": first.get("relative_path"),
        "model": first.get("model"), "prompt_version": first.get("prompt_version"),
        "run_num": first.get("run_num"), "n_chunks_expected": int(first.get("num_chunks") or len(chunk_rows)),
        "n_chunks_ok": len(ok_rows), "n_chunks_error": len(chunk_rows) - len(ok_rows),
        "n_forced_boundary_chunks": sum(row.get("chunk_boundary_type") == "forced_boundary" for row in chunk_rows),
        "social_interaction_score_mean": sum(scores) / len(scores) if scores else None,
        "parse_status": "ok" if len(ok_rows) == len(chunk_rows) else ("partial" if ok_rows else "error"),
    }


def git_commit() -> str | None:
    try:
        return subprocess.run(["git", "rev-parse", "HEAD"], check=True, capture_output=True, text=True).stdout.strip()
    except Exception:
        return None


def run(config: dict[str, Any], *, limit: int | None, runs: int | None, workers: int | None,
        chapter_workers: int | None, calls_per_second: float | None, max_retries: int, config_path: str) -> tuple[Path, Path]:
    load_dotenv_if_available()
    pd = require_pandas()
    started_at = datetime.now(timezone.utc).isoformat()
    started = time.perf_counter()
    settings = social_settings(config)
    num_runs = runs or configured_runs(config)
    chunk_workers = workers or int(config["model"].get("max_workers", 10))
    max_chapter_workers = chapter_workers or int(settings.get("chapter_workers", 1))
    resolved_cps = calls_per_second if calls_per_second is not None else settings.get("calls_per_second")
    rate_limiter = RateLimiter(float(resolved_cps)) if resolved_cps else None
    request_kwargs = resolve_request_kwargs(config)
    prompt_path = social_prompt_path(config)
    prompt_template = read_text(prompt_path)
    client = build_llm_client(config["model"])

    sample_path = Path(config["paths"]["sample_info"])
    sample_df = pd.read_csv(sample_path)
    required = {"sample_id", "file_name", "source", "relative_path"}
    if missing := required - set(sample_df.columns):
        raise ValueError(f"Sample list missing columns: {sorted(missing)}")
    if limit is not None:
        sample_df = sample_df.head(limit).copy()

    paths = output_paths(config, limit=limit, runs=num_runs)
    rows_by_key = load_checkpoint(pd, paths["checkpoint"])
    completed_keys = {key for key, row in rows_by_key.items() if row.get("parse_status") == "ok"}
    if rows_by_key:
        print(f"Loaded checkpoint: {paths['checkpoint']} ({len(completed_keys)} completed chunks)", flush=True)
    print(f"Social interaction: language={config.get('language')}, batch={config.get('batch_id')}, chapters={len(sample_df)}, runs={num_runs}, chapter_workers={max_chapter_workers}, chunk_workers={chunk_workers}, calls_per_second={resolved_cps or 'unlimited'}", flush=True)

    records = sample_df.to_dict(orient="records")
    if max_chapter_workers <= 1:
        for file_index, row in enumerate(records, start=1):
            for result in process_file(row, file_index=file_index, total_files=len(records), config=config, client=client,
                                       prompt_template=prompt_template, request_kwargs=request_kwargs, num_runs=num_runs,
                                       chunk_workers=chunk_workers, completed_keys=completed_keys, rate_limiter=rate_limiter,
                                       max_retries=max_retries):
                rows_by_key[result_key(result)] = result
                if result["parse_status"] == "ok":
                    completed_keys.add(result_key(result))
            write_checkpoint(pd, rows_by_key, paths["checkpoint"])
            if file_index % 10 == 0 or file_index == len(records):
                print(f"Completed files: {file_index}/{len(records)}", flush=True)
    else:
        with ThreadPoolExecutor(max_workers=max_chapter_workers) as executor:
            futures = {
                executor.submit(process_file, row, file_index=file_index, total_files=len(records), config=config, client=client,
                                prompt_template=prompt_template, request_kwargs=request_kwargs, num_runs=num_runs,
                                chunk_workers=chunk_workers, completed_keys=completed_keys, rate_limiter=rate_limiter,
                                max_retries=max_retries): file_index
                for file_index, row in enumerate(records, start=1)
            }
            completed_files = 0
            for future in as_completed(futures):
                for result in future.result():
                    rows_by_key[result_key(result)] = result
                    if result["parse_status"] == "ok":
                        completed_keys.add(result_key(result))
                completed_files += 1
                write_checkpoint(pd, rows_by_key, paths["checkpoint"])
                if completed_files % 10 == 0 or completed_files == len(records):
                    print(f"Completed files: {completed_files}/{len(records)}", flush=True)

    compact_df = compact_results(pd, rows_by_key)
    compact_df.to_csv(paths["chunks"], index=False, encoding="utf-8-sig")
    full_df = pd.DataFrame(sorted(rows_by_key.values(), key=result_sort_key))
    errors_df = full_df[full_df["parse_status"] != "ok"].copy()
    errors_df.to_csv(paths["errors"], index=False, encoding="utf-8-sig")
    chapter_rows = [aggregate_chapter(group.to_dict(orient="records")) for _, group in compact_df.groupby(["sample_id", "run_num"], sort=False)]
    chapter_df = pd.DataFrame(chapter_rows).sort_values(["batch_id", "sample_id", "run_num"], kind="stable")
    chapter_df.to_csv(paths["chapters"], index=False, encoding="utf-8-sig")

    metadata = {
        "task": f"{config.get('language')}_social_interaction", "config_path": config_path,
        "sample_path": str(sample_path),
        "prompt_path": str(prompt_path), "prompt_version": prompt_version(config),
        "model": config["model"], "request_kwargs": request_kwargs, "chunking": config.get("chunking", {}),
        "runs": num_runs, "chapter_workers": max_chapter_workers, "chunk_workers": chunk_workers,
        "calls_per_second": resolved_cps, "max_retries": max_retries, "started_at": started_at,
        "completed_at": datetime.now(timezone.utc).isoformat(), "runtime_seconds": time.perf_counter() - started,
        "input_chapter_count": len(sample_df), "chunk_row_count": len(compact_df), "chapter_row_count": len(chapter_df),
        "chunk_ok_count": int((compact_df["parse_status"] == "ok").sum()),
        "chunk_error_count": int((compact_df["parse_status"] != "ok").sum()),
        "forced_boundary_chunk_count": int((compact_df["chunk_boundary_type"] == "forced_boundary").sum()),
        "checkpoint_csv": str(paths["checkpoint"]),
        "chunks_csv": str(paths["chunks"]),
        "errors_csv": str(paths["errors"]),
        "chapters_csv": str(paths["chapters"]),
        "python_version": platform.python_version(), "platform": platform.platform(), "git_commit": git_commit(),
        "output_schema": {"scale_score": "integer 1-7", "chapter_score": "mean of successful chunk scores"},
    }
    metadata_file = metadata_path(
        str(paths["base"]),
        sanity=limit is not None,
        batch_logs_dir=config.get("reports", {}).get("batch_logs_dir", "reports/batch_logs"),
    )
    write_run_metadata(metadata_file, metadata)
    print(f"Saved chunk results: {paths['chunks']}", flush=True)
    print(f"Saved chapter results: {paths['chapters']}", flush=True)
    print(f"Saved errors: {paths['errors']}", flush=True)
    print(f"Saved compact checkpoint: {paths['checkpoint']}", flush=True)
    print(f"Saved run metadata: {metadata_file}", flush=True)
    return paths["chunks"], paths["chapters"]


def main() -> None:
    parser = argparse.ArgumentParser(description="Run social-interaction annotation for existing ToM sample batches.")
    parser.add_argument("--config", required=True)
    parser.add_argument("--batch-id", default=None, help="Use batch002, 2, or next. Never creates a new sample list.")
    parser.add_argument("--plan-batches", action="store_true")
    parser.add_argument("--limit", type=int, default=None)
    parser.add_argument("--runs", type=int, default=None)
    parser.add_argument("--workers", type=int, default=None, help="Chunk API workers within a chapter.")
    parser.add_argument("--chapter-workers", type=int, default=None)
    parser.add_argument("--calls-per-second", type=float, default=None)
    parser.add_argument("--max-retries", type=int, default=3)
    args = parser.parse_args()
    config = load_config(args.config)
    if args.plan_batches:
        print_batch_plan(batch_plan(config))
        return
    config = apply_batch_override(config, args.batch_id)
    print(f"Using batch_id: {config.get('batch_id')}", flush=True)
    print(f"Using ToM sample list: {config['paths']['sample_info']}", flush=True)
    run(config, limit=args.limit, runs=args.runs, workers=args.workers, chapter_workers=args.chapter_workers,
        calls_per_second=args.calls_per_second, max_retries=args.max_retries, config_path=args.config)


if __name__ == "__main__":
    main()
