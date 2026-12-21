import argparse
import math
import re
import time
from concurrent.futures import ThreadPoolExecutor, as_completed
from copy import deepcopy
from datetime import datetime, timezone
from pathlib import Path
from threading import Lock
from typing import Any

from tom_llm_annotation.chunking import chunk_text_for_config
from tom_llm_annotation.config import load_config
from tom_llm_annotation.json_parsing import parse_json_response
from tom_llm_annotation.llm import build_llm_client
from tom_llm_annotation.pipelines.run_whalen import load_dotenv_if_available, model_slug, read_text, require_pandas, resolve_request_kwargs
from tom_llm_annotation.run_metadata import common_metadata, metadata_path, write_run_metadata
from tom_llm_annotation.sampling import sample_chapters, scan_text_files


BATCH_ID_RE = re.compile(r"batch(\d{3})")


class RateLimiter:
    def __init__(self, calls_per_second: float | None) -> None:
        self.calls_per_second = calls_per_second
        self.min_interval = 1.0 / calls_per_second if calls_per_second and calls_per_second > 0 else 0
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


def build_prompt(prompt_template: str, text_chunk: str) -> str:
    return prompt_template.replace("{story}", text_chunk)


def normalize_items(parsed: Any) -> list[dict[str, Any]]:
    if isinstance(parsed, list):
        return [item for item in parsed if isinstance(item, dict)]
    if isinstance(parsed, dict) and isinstance(parsed.get("instances"), list):
        return [item for item in parsed["instances"] if isinstance(item, dict)]
    return []


def query_tom(client, prompt: str, request_kwargs: dict[str, Any]) -> tuple[list[dict[str, Any]], str]:
    response = client.complete(prompt, **request_kwargs)
    text = response.text.strip()
    parsed = parse_json_response(text)
    return normalize_items(parsed), text


def output_base_name(config: dict[str, Any], *, limit: int | None, runs: int) -> str:
    language = config.get("language", "language")
    batch_id = config.get("batch_id", "batch001")
    model_name = model_slug(config["model"]["name"])
    prompt_version = config.get("prompts", {}).get("tom_version", "tom_prompt_v1")
    prompt_suffix = prompt_version.replace("tom_prompt_", "prompt-").replace("_", "-")
    base_name = f"{language}_{batch_id}_tom_instances_{model_name}_{prompt_suffix}"
    run_label = config.get("run_label") or config.get("validation_label")
    if run_label:
        label_slug = re.sub(r"[^A-Za-z0-9._-]+", "-", str(run_label)).strip("-")
        base_name = f"{base_name}_{label_slug}"
    if limit is not None:
        base_name = f"{base_name}_limit{limit:03d}_runs{runs}"
    return base_name


def output_paths(config: dict[str, Any], *, limit: int | None, runs: int) -> tuple[Path, Path]:
    base_name = output_base_name(config, limit=limit, runs=runs)
    if limit is not None:
        processed_dir = Path(config["paths"]["output_dir"]) / "sanity"
        final_dir = Path(config["paths"]["final_dir"]) / "sanity"
    else:
        processed_dir = Path(config["paths"]["output_dir"])
        final_dir = Path(config["paths"]["final_dir"])
    processed_dir.mkdir(parents=True, exist_ok=True)
    final_dir.mkdir(parents=True, exist_ok=True)
    return processed_dir / f"{base_name}_audit.csv", final_dir / f"{base_name}.csv"


def checkpoint_path(config: dict[str, Any], *, limit: int | None, runs: int) -> Path:
    base_name = output_base_name(config, limit=limit, runs=runs)
    checkpoint_dir = Path(config["paths"]["checkpoint_dir"])
    checkpoint_dir.mkdir(parents=True, exist_ok=True)
    return checkpoint_dir / f"{base_name}_checkpoint.csv"


def final_columns() -> list[str]:
    return [
        "language",
        "batch_id",
        "sample_id",
        "filename",
        "source",
        "chunk_id",
        "instance_id",
        "model",
        "prompt_version",
        "run_num",
        "tom_level",
        "formula",
        "verification",
        "parse_status",
    ]


def compact_checkpoint_columns() -> list[str]:
    return [
        "language",
        "batch_id",
        "sample_id",
        "filename",
        "source",
        "relative_path",
        "file_index",
        "num_chunks",
        "chunk_id",
        "chunk_length",
        "model",
        "prompt_version",
        "run_num",
        "created_at",
        "parse_status",
        "error_message",
        "instance_id",
        "tom_level",
        "formula",
        "verification",
    ]


def compact_result_df(result_df):
    columns = [column for column in compact_checkpoint_columns() if column in result_df.columns]
    return result_df.loc[:, columns].copy()


def audit_df_for_mode(result_df, audit_mode: str):
    if audit_mode == "none":
        return None
    if audit_mode == "full":
        return result_df.copy()
    if audit_mode == "compact":
        return compact_result_df(result_df)
    if audit_mode == "errors":
        if "parse_status" not in result_df.columns:
            return result_df.head(0).copy()
        return result_df[result_df["parse_status"] != "ok"].copy()
    raise ValueError(f"Unsupported audit mode: {audit_mode}")


def write_checkpoint(pd, rows: list[dict[str, Any]], path: Path) -> None:
    compact_df = compact_result_df(pd.DataFrame(rows))
    compact_df.to_csv(path, index=False, encoding="utf-8-sig")


def sort_result_df(result_df):
    sort_columns = [
        column
        for column in ["file_index", "run_num", "chunk_id", "instance_id", "parse_status"]
        if column in result_df.columns
    ]
    if not sort_columns:
        return result_df
    return result_df.sort_values(sort_columns, kind="stable", na_position="last").reset_index(drop=True)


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


def batch_id_for_number(number: int) -> str:
    if number < 1:
        raise ValueError(f"Batch number must be >= 1. Got: {number}")
    return f"batch{number:03d}"


def sample_path_for_batch(config: dict[str, Any], batch_id: str) -> Path:
    current_path = Path(config["paths"]["sample_info"])
    current_text = str(current_path)
    if BATCH_ID_RE.search(current_text):
        return Path(BATCH_ID_RE.sub(batch_id, current_text))

    language = config.get("language", "language")
    return current_path.parent / f"{language}_{batch_id}_sampled_chapters.csv"


def existing_sample_paths(config: dict[str, Any]) -> list[Path]:
    sample_path = Path(config["paths"]["sample_info"])
    if not sample_path.parent.exists():
        return []
    return sorted(sample_path.parent.glob("*_sampled_chapters.csv"))


def existing_batch_ids(config: dict[str, Any]) -> list[str]:
    batch_ids = []
    for path in existing_sample_paths(config):
        match = BATCH_ID_RE.search(path.name)
        if match:
            batch_ids.append(f"batch{match.group(1)}")
    return sorted(set(batch_ids), key=batch_number)


def next_batch_id(config: dict[str, Any]) -> str:
    batches = existing_batch_ids(config)
    if not batches:
        return config.get("batch_id", "batch001")
    return batch_id_for_number(max(batch_number(batch_id) for batch_id in batches) + 1)


def apply_batch_override(config: dict[str, Any], batch_id_arg: str | None) -> dict[str, Any]:
    if batch_id_arg is None:
        return config

    new_config = deepcopy(config)
    requested_batch = normalize_batch_id(batch_id_arg)
    resolved_batch = next_batch_id(new_config) if requested_batch == "next" else requested_batch
    new_config["batch_id"] = resolved_batch
    new_config["paths"]["sample_info"] = str(sample_path_for_batch(new_config, resolved_batch))
    return new_config


def sample_keys_from_df(df) -> set[tuple[str, str]]:
    if {"source", "file_name"}.issubset(df.columns):
        return set(zip(df["source"].astype(str), df["file_name"].astype(str)))
    if "relative_path" in df.columns:
        return set(("", value) for value in df["relative_path"].astype(str))
    return set()


def batch_plan(config: dict[str, Any], *, sample_size: int | None, pd) -> dict[str, Any]:
    raw_files = scan_text_files(config["paths"]["raw_sources"])
    batch_size = sample_size or int(config.get("sampling", {}).get("n_sample_chapters", 1000))
    sample_paths = existing_sample_paths(config)

    sampled_keys: set[tuple[str, str]] = set()
    sample_files = []
    for sample_path in sample_paths:
        sample_df = pd.read_csv(sample_path)
        sampled_keys.update(sample_keys_from_df(sample_df))
        match = BATCH_ID_RE.search(sample_path.name)
        sample_files.append(
            {
                "path": str(sample_path),
                "batch_id": f"batch{match.group(1)}" if match else None,
                "rows": int(len(sample_df)),
            }
        )

    total_raw = int(len(raw_files))
    sampled_unique = int(len(sampled_keys))
    remaining = max(total_raw - sampled_unique, 0)
    estimated_remaining_batches = math.ceil(remaining / batch_size) if batch_size else 0
    final_batch_size = remaining % batch_size if batch_size and remaining % batch_size else (batch_size if remaining else 0)

    batches = [item["batch_id"] for item in sample_files if item["batch_id"]]
    next_id = batch_id_for_number(max(batch_number(batch_id) for batch_id in batches) + 1) if batches else config.get("batch_id", "batch001")
    partial_sample_files = [item for item in sample_files if item["rows"] < batch_size]

    return {
        "language": config.get("language"),
        "total_raw_chapters": total_raw,
        "sampled_unique_chapters": sampled_unique,
        "remaining_chapters": remaining,
        "batch_size": batch_size,
        "existing_batches": sorted(set(batches), key=batch_number),
        "next_batch": next_id,
        "estimated_remaining_batches": estimated_remaining_batches,
        "final_batch_size": final_batch_size,
        "sample_files": sample_files,
        "partial_sample_files": partial_sample_files,
    }


def print_batch_plan(plan: dict[str, Any]) -> None:
    print(f"Language: {plan['language']}")
    print(f"Total raw chapters: {plan['total_raw_chapters']}")
    print(f"Already sampled unique chapters: {plan['sampled_unique_chapters']}")
    print(f"Remaining chapters: {plan['remaining_chapters']}")
    print(f"Batch size: {plan['batch_size']}")
    print(f"Existing batches: {', '.join(plan['existing_batches']) if plan['existing_batches'] else '(none)'}")
    print(f"Next batch: {plan['next_batch']}")
    print(f"Estimated remaining batches: {plan['estimated_remaining_batches']}")
    print(f"Final batch size: {plan['final_batch_size']}")
    if plan["sample_files"]:
        print("Sample files:")
        for item in plan["sample_files"]:
            batch_label = item["batch_id"] or "unknown"
            print(f"  {batch_label}: {item['rows']} rows - {item['path']}")
    if plan["partial_sample_files"]:
        print("Warning: these sample files have fewer rows than the requested batch size:")
        for item in plan["partial_sample_files"]:
            batch_label = item["batch_id"] or "unknown"
            print(f"  {batch_label}: {item['rows']} rows - {item['path']}")


def previous_sample_keys(sample_path: Path, pd) -> set[tuple[str, str]]:
    keys: set[tuple[str, str]] = set()
    if not sample_path.parent.exists():
        return keys

    for previous_path in sorted(sample_path.parent.glob("*_sampled_chapters.csv")):
        if previous_path.resolve() == sample_path.resolve():
            continue
        previous_df = pd.read_csv(previous_path)
        keys.update(sample_keys_from_df(previous_df))
    return keys


def exclude_previous_samples(files, sample_path: Path, pd):
    previous_keys = previous_sample_keys(sample_path, pd)
    if not previous_keys:
        return files

    source_file_keys = list(zip(files["source"].astype(str), files["file_name"].astype(str)))
    if set(source_file_keys) & previous_keys:
        keep_mask = [key not in previous_keys for key in source_file_keys]
    else:
        relative_path_keys = [("", value) for value in files["relative_path"].astype(str)]
        if not (set(relative_path_keys) & previous_keys):
            return files
        keep_mask = [key not in previous_keys for key in relative_path_keys]

    filtered = files.loc[keep_mask].reset_index(drop=True)
    print(f"Excluded {len(files) - len(filtered)} previously sampled chapters", flush=True)
    return filtered


def ensure_sample_list(config: dict[str, Any], *, sample_size: int | None, limit: int | None, pd) -> Any:
    sample_path = Path(config["paths"]["sample_info"])
    raw_sources = config["paths"]["raw_sources"]
    n_sample = sample_size or int(config.get("sampling", {}).get("n_sample_chapters", 1000))
    seed = int(config.get("sampling", {}).get("random_seed", 42))

    if sample_path.exists():
        sample_df = pd.read_csv(sample_path)
        if sample_size is not None and len(sample_df) != n_sample:
            print(
                f"Using existing sample list despite --sample-size {n_sample}: "
                f"{sample_path} has {len(sample_df)} rows. Delete it first to resample.",
                flush=True,
            )
    else:
        files = scan_text_files(raw_sources)
        if files.empty:
            raise FileNotFoundError(f"No .txt files found in raw sources: {raw_sources}")
        if config.get("sampling", {}).get("exclude_previous_batches", False):
            files = exclude_previous_samples(files, sample_path, pd)
        if files.empty:
            raise ValueError(f"No chapters remain after excluding previous samples for: {sample_path.parent}")
        sample_df = sample_chapters(files, n=n_sample, seed=seed)
        sample_df.insert(0, "language", config.get("language"))
        sample_df.insert(1, "batch_id", config.get("batch_id"))
        sample_df.insert(2, "random_seed", seed)
        sample_path.parent.mkdir(parents=True, exist_ok=True)
        sample_df.to_csv(sample_path, index=False, encoding="utf-8-sig")
        print(f"Saved sample list: {sample_path}", flush=True)

    if limit is not None:
        sample_df = sample_df.head(limit)
    return sample_df


def load_text(path: str | Path) -> str:
    return Path(path).read_text(encoding="utf-8", errors="replace")


def row_value(row: dict[str, Any], key: str) -> Any | None:
    value = row.get(key)
    if value is None:
        return None
    if isinstance(value, float) and math.isnan(value):
        return None
    if isinstance(value, str):
        value = value.strip()
        if not value or value.lower() == "nan":
            return None
    return value


def chunking_for_row(row: dict[str, Any], config: dict[str, Any]) -> dict[str, Any]:
    chunking = dict(config.get("chunking", {}))
    unit = row_value(row, "chunk_unit")
    if unit is not None:
        chunking["unit"] = str(unit)
    size = row_value(row, "chunk_size")
    if size is not None:
        chunking["size"] = int(float(size))
    tolerance = row_value(row, "chunk_tolerance")
    if tolerance is not None:
        chunking["tolerance"] = int(float(tolerance))
    return chunking


def rows_from_chunk(
    items: list[dict[str, Any]],
    *,
    base: dict[str, Any],
    chunk_id: int,
    chunk_text: str,
    model_name: str,
    prompt_version: str,
    run_num: int,
    raw_response: str | None,
    parse_status: str,
    error_message: str | None = None,
) -> list[dict[str, Any]]:
    common = {
        **base,
        "chunk_id": chunk_id,
        "chunk_length": len(chunk_text),
        "chunk_text": chunk_text,
        "model": model_name,
        "prompt_version": prompt_version,
        "run_num": run_num,
        "created_at": datetime.now(timezone.utc).isoformat(),
        "parse_status": parse_status,
        "error_message": error_message,
        "raw_response": raw_response,
    }
    if not items:
        return [{**common, "instance_id": None, "tom_level": None, "formula": None, "verification": None}]
    return [
        {
            **common,
            "instance_id": item.get("instance_id"),
            "tom_level": item.get("tom_level", item.get("tom_level_max")),
            "formula": item.get("formula"),
            "verification": item.get("verification"),
        }
        for item in items
    ]


def process_chunk(
    client,
    prompt_template: str,
    base: dict[str, Any],
    chunk_id: int,
    chunk_text: str,
    *,
    model_name: str,
    prompt_version: str,
    run_num: int,
    request_kwargs: dict[str, Any],
    rate_limiter: RateLimiter | None = None,
    max_retries: int = 3,
) -> list[dict[str, Any]]:
    prompt = build_prompt(prompt_template, chunk_text)
    last_error: Exception | None = None

    for attempt in range(1, max_retries + 1):
        try:
            if rate_limiter is not None:
                rate_limiter.wait()
            items, raw_response = query_tom(client, prompt, request_kwargs)
            return rows_from_chunk(
                items,
                base=base,
                chunk_id=chunk_id,
                chunk_text=chunk_text,
                model_name=model_name,
                prompt_version=prompt_version,
                run_num=run_num,
                raw_response=raw_response,
                parse_status="ok",
            )
        except Exception as exc:
            last_error = exc
            if attempt < max_retries:
                time.sleep(min(2 ** (attempt - 1), 8))

    return rows_from_chunk(
        [],
        base=base,
        chunk_id=chunk_id,
        chunk_text=chunk_text,
        model_name=model_name,
        prompt_version=prompt_version,
        run_num=run_num,
        raw_response=None,
        parse_status="error",
        error_message=str(last_error),
    )


def process_file(
    row: dict[str, Any],
    *,
    file_index: int,
    total_files: int,
    config: dict[str, Any],
    client,
    prompt_template: str,
    model_name: str,
    prompt_version: str,
    num_runs: int,
    request_kwargs: dict[str, Any],
    max_workers: int,
    processed_chunks: set[tuple[str, int, int]],
    progress_lock: Lock,
    progress_counter: list[int],
    rate_limiter: RateLimiter | None,
    max_retries: int,
) -> list[dict[str, Any]]:
    text = load_text(row["relative_path"])
    chunks = chunk_text_for_config(text, chunking_for_row(row, config))
    base = {
        "language": row_value(row, "language") or config.get("language"),
        "batch_id": config.get("batch_id"),
        "sample_id": row.get("sample_id"),
        "filename": row.get("file_name"),
        "source": row.get("source"),
        "relative_path": row.get("relative_path"),
        "file_index": file_index,
        "num_chunks": len(chunks),
    }
    print(f"[{file_index}/{total_files}] {row.get('file_name')} -> {len(chunks)} chunks", flush=True)

    file_rows: list[dict[str, Any]] = []
    for run_num in range(1, num_runs + 1):
        tasks = []
        with ThreadPoolExecutor(max_workers=max_workers) as executor:
            for chunk_id, chunk in enumerate(chunks, start=1):
                chunk_key = (str(row.get("sample_id")), chunk_id, run_num)
                if chunk_key in processed_chunks:
                    continue
                tasks.append(
                    executor.submit(
                        process_chunk,
                        client,
                        prompt_template,
                        base,
                        chunk_id,
                        chunk,
                        model_name=model_name,
                        prompt_version=prompt_version,
                        run_num=run_num,
                        request_kwargs=request_kwargs,
                        rate_limiter=rate_limiter,
                        max_retries=max_retries,
                    )
                )
            for future in as_completed(tasks):
                rows = future.result()
                file_rows.extend(rows)
                with progress_lock:
                    progress_counter[0] += 1
                    status = rows[0].get("parse_status") if rows else "unknown"
                    if status != "ok":
                        print(f"  chunk result {progress_counter[0]} - {status}", flush=True)
    return file_rows


def run(
    config: dict[str, Any],
    *,
    limit: int | None = None,
    sample_size: int | None = None,
    runs: int | None = None,
    workers: int | None = None,
    chapter_workers: int | None = None,
    calls_per_second: float | None = None,
    max_retries: int = 3,
    audit_mode: str = "errors",
    config_path: str = "annotation/configs/chinese.yaml",
) -> tuple[Path, Path]:
    started_at = datetime.now(timezone.utc).isoformat()
    start_time = time.perf_counter()
    load_dotenv_if_available()
    pd = require_pandas()

    model_config = config["model"]
    model_name = model_config["name"]
    prompt_version = config.get("prompts", {}).get("tom_version", "tom_prompt_v1")
    num_runs = runs or int(config.get("tom", {}).get("num_runs", 1))
    max_workers = workers or int(model_config.get("max_workers", 10))
    max_chapter_workers = chapter_workers or int(config.get("runtime", {}).get("chapter_workers", 1))
    resolved_calls_per_second = calls_per_second
    if resolved_calls_per_second is None:
        resolved_calls_per_second = config.get("runtime", {}).get("calls_per_second")
    rate_limiter = RateLimiter(float(resolved_calls_per_second)) if resolved_calls_per_second else None
    request_kwargs = resolve_request_kwargs(config)
    prompt_path = Path(config["prompts"]["tom"])
    prompt_template = read_text(prompt_path)
    sample_df = ensure_sample_list(config, sample_size=sample_size, limit=limit, pd=pd)

    client = build_llm_client(model_config)
    audit_csv, final_csv = output_paths(config, limit=limit, runs=num_runs)
    ckpt_csv = checkpoint_path(config, limit=limit, runs=num_runs)

    existing_rows = []
    processed_chunks: set[tuple[str, int, int]] = set()
    if ckpt_csv.exists():
        ckpt_df = pd.read_csv(ckpt_csv)
        if "parse_status" in ckpt_df.columns:
            completed_df = ckpt_df[ckpt_df["parse_status"] == "ok"].copy()
            skipped_rows = len(ckpt_df) - len(completed_df)
        else:
            completed_df = ckpt_df.copy()
            skipped_rows = 0
        existing_rows = completed_df.to_dict(orient="records")
        if {"sample_id", "chunk_id", "run_num"}.issubset(completed_df.columns):
            processed_chunks = set(zip(completed_df["sample_id"].astype(str), completed_df["chunk_id"].astype(int), completed_df["run_num"].astype(int)))
        print(
            f"Loaded checkpoint: {ckpt_csv} ({len(existing_rows)} ok rows; {skipped_rows} rows will be retried)",
            flush=True,
        )

    all_rows: list[dict[str, Any]] = list(existing_rows)
    total_files = len(sample_df)
    progress_lock = Lock()
    progress_counter = [0]

    sample_records = sample_df.to_dict(orient="records")
    print(
        f"Execution parallelism: chapter_workers={max_chapter_workers}, "
        f"chunk_workers={max_workers}, calls_per_second={resolved_calls_per_second or 'unlimited'}, "
        f"max_retries={max_retries}",
        flush=True,
    )

    if max_chapter_workers <= 1:
        for file_index, row in enumerate(sample_records, start=1):
            file_rows = process_file(
                row,
                file_index=file_index,
                total_files=total_files,
                config=config,
                client=client,
                prompt_template=prompt_template,
                model_name=model_name,
                prompt_version=prompt_version,
                num_runs=num_runs,
                request_kwargs=request_kwargs,
                max_workers=max_workers,
                processed_chunks=processed_chunks,
                progress_lock=progress_lock,
                progress_counter=progress_counter,
                rate_limiter=rate_limiter,
                max_retries=max_retries,
            )
            all_rows.extend(file_rows)
            write_checkpoint(pd, all_rows, ckpt_csv)
    else:
        with ThreadPoolExecutor(max_workers=max_chapter_workers) as chapter_executor:
            future_to_file = {
                chapter_executor.submit(
                    process_file,
                    row,
                    file_index=file_index,
                    total_files=total_files,
                    config=config,
                    client=client,
                    prompt_template=prompt_template,
                    model_name=model_name,
                    prompt_version=prompt_version,
                    num_runs=num_runs,
                    request_kwargs=request_kwargs,
                    max_workers=max_workers,
                    processed_chunks=processed_chunks,
                    progress_lock=progress_lock,
                    progress_counter=progress_counter,
                    rate_limiter=rate_limiter,
                    max_retries=max_retries,
                ): (file_index, row)
                for file_index, row in enumerate(sample_records, start=1)
            }

            completed_files = 0
            for future in as_completed(future_to_file):
                file_index, row = future_to_file[future]
                try:
                    file_rows = future.result()
                except Exception as exc:
                    completed_files += 1
                    print(f"[{file_index}/{total_files}] {row.get('file_name')} - file error: {exc}", flush=True)
                    continue
                all_rows.extend(file_rows)
                completed_files += 1
                write_checkpoint(pd, all_rows, ckpt_csv)
                print(f"Completed files: {completed_files}/{total_files}", flush=True)

    result_df = sort_result_df(pd.DataFrame(all_rows))
    audit_df = audit_df_for_mode(result_df, audit_mode)
    if audit_df is not None:
        audit_df.to_csv(audit_csv, index=False, encoding="utf-8-sig")

    available_final_columns = [column for column in final_columns() if column in result_df.columns]
    final_df = result_df.loc[:, available_final_columns].copy()
    final_df = final_df[final_df["parse_status"] == "ok"].reset_index(drop=True)
    final_df.to_csv(final_csv, index=False, encoding="utf-8-sig")

    completed_at = datetime.now(timezone.utc).isoformat()
    runtime_seconds = time.perf_counter() - start_time
    parse_counts = result_df["parse_status"].value_counts().to_dict() if "parse_status" in result_df else {}
    base_name = output_base_name(config, limit=limit, runs=num_runs)
    meta = common_metadata(
        task=f"{config.get('language')}_tom_instances",
        config_path=config_path,
        config=config,
        input_path=config["paths"]["sample_info"],
        prompt_path=prompt_path,
        limit=limit,
        runs=num_runs,
        workers=max_workers,
        request_kwargs=request_kwargs,
        started_at=started_at,
        completed_at=completed_at,
        runtime_seconds=runtime_seconds,
        audit_csv=audit_csv,
        final_csv=final_csv,
        input_item_count=len(sample_df),
        audit_row_count=0 if audit_df is None else len(audit_df),
        final_row_count=len(final_df),
        parse_ok_count=int(parse_counts.get("ok", 0)),
        parse_error_count=int(parse_counts.get("error", 0)),
        extra={
            "prompt_version": prompt_version,
            "sample_info": config["paths"]["sample_info"],
            "checkpoint_csv": str(ckpt_csv),
            "checkpoint_mode": "compact",
            "audit_mode": audit_mode,
            "chunking": config.get("chunking", {}),
            "chapter_workers": max_chapter_workers,
            "chunk_workers": max_workers,
            "calls_per_second": resolved_calls_per_second,
            "max_retries": max_retries,
            "run_label": config.get("run_label") or config.get("validation_label"),
            "output_schema": ["instance_id", "formula", "tom_level", "verification"],
        },
    )
    meta_path = metadata_path(
        base_name,
        sanity=limit is not None,
        batch_logs_dir=config.get("reports", {}).get("batch_logs_dir", "reports/batch_logs"),
    )
    write_run_metadata(meta_path, meta)

    if audit_df is None:
        print("Skipped audit results: audit_mode=none", flush=True)
    else:
        print(f"Saved audit results: {audit_csv}", flush=True)
    print(f"Saved final results: {final_csv}", flush=True)
    print(f"Saved compact checkpoint: {ckpt_csv}", flush=True)
    print(f"Saved run metadata: {meta_path}", flush=True)
    print(f"Audit rows: {0 if audit_df is None else len(audit_df)}", flush=True)
    print(f"Final rows: {len(final_df)}", flush=True)
    print(f"Runtime seconds: {runtime_seconds:.2f}", flush=True)
    return audit_csv, final_csv


def main() -> None:
    parser = argparse.ArgumentParser(description="Run multilingual ToM instance annotation with a configurable LLM provider.")
    parser.add_argument("--config", required=True)
    parser.add_argument("--limit", type=int, default=None, help="Run only the first N sampled files for a sanity check.")
    parser.add_argument("--sample-size", type=int, default=None, help="Override number of files to sample when creating a new sample list.")
    parser.add_argument("--runs", type=int, default=None, help="Override number of repeated runs.")
    parser.add_argument("--workers", type=int, default=None, help="Override parallel worker count for chunk API calls within each chapter.")
    parser.add_argument("--chapter-workers", type=int, default=None, help="Number of chapters to process concurrently. Default is 1 for conservative resumability.")
    parser.add_argument("--calls-per-second", type=float, default=None, help="Global API call rate limit across all workers. Example: 10.")
    parser.add_argument("--max-retries", type=int, default=3, help="Retries per chunk for transient API or JSON parse errors.")
    parser.add_argument(
        "--audit-mode",
        choices=["errors", "compact", "full", "none"],
        default="errors",
        help=(
            "Audit output detail. Default 'errors' writes only failed/non-ok rows with raw responses. "
            "'compact' writes all rows without chunk_text/raw_response; 'full' includes chunk text and raw responses; "
            "'none' skips audit CSV."
        ),
    )
    parser.add_argument(
        "--batch-id",
        default=None,
        help="Override config batch_id for this run. Use batch002, 2, or next. Does not modify the YAML config.",
    )
    parser.add_argument(
        "--plan-batches",
        action="store_true",
        help="Print raw/sample coverage and remaining batch estimate, then exit without annotation.",
    )
    args = parser.parse_args()

    config = load_config(args.config)
    pd = require_pandas()

    if args.plan_batches:
        plan = batch_plan(config, sample_size=args.sample_size, pd=pd)
        print_batch_plan(plan)
        return

    config = apply_batch_override(config, args.batch_id)
    if args.batch_id is not None:
        print(f"Using batch_id: {config.get('batch_id')}", flush=True)
        print(f"Using sample_info: {config['paths']['sample_info']}", flush=True)

    run(
        config,
        limit=args.limit,
        sample_size=args.sample_size,
        runs=args.runs,
        workers=args.workers,
        chapter_workers=args.chapter_workers,
        calls_per_second=args.calls_per_second,
        max_retries=args.max_retries,
        audit_mode=args.audit_mode,
        config_path=args.config,
    )


if __name__ == "__main__":
    main()
