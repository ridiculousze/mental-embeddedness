import argparse
import time
from concurrent.futures import ThreadPoolExecutor, as_completed
from datetime import datetime, timezone
from pathlib import Path
from threading import Lock
from typing import Any

from tom_llm_annotation.config import load_config
from tom_llm_annotation.json_parsing import parse_json_response
from tom_llm_annotation.llm import build_llm_client
from tom_llm_annotation.run_metadata import common_metadata, metadata_path, write_run_metadata


def load_dotenv_if_available() -> None:
    try:
        from dotenv import load_dotenv
    except ModuleNotFoundError:
        return
    load_dotenv(".env")


def require_pandas():
    try:
        import pandas as pd
    except ModuleNotFoundError as exc:
        raise ModuleNotFoundError(
            "pandas is required to run the Whalen pipeline. Install dependencies with "
            "`pip install -e .` or `pip install -r requirements.txt`."
        ) from exc
    return pd


def read_text(path: str | Path) -> str:
    return Path(path).read_text(encoding="utf-8")


def build_prompt(prompt_template: str, story: str) -> str:
    if "{story}" in prompt_template:
        return prompt_template.replace("{story}", story)
    return (
        f"{prompt_template.rstrip()}\n\n"
        f"STORY:\n\n{story}\n\n"
        "Return ONLY the JSON array, nothing else."
    )


def normalize_items(parsed: Any) -> list[dict[str, Any]]:
    if isinstance(parsed, list):
        return [item for item in parsed if isinstance(item, dict)]
    if isinstance(parsed, dict) and isinstance(parsed.get("instances"), list):
        return [item for item in parsed["instances"] if isinstance(item, dict)]
    return []


class TomParseError(ValueError):
    def __init__(self, message: str, raw_response: str) -> None:
        super().__init__(message)
        self.raw_response = raw_response


def query_tom(client, prompt: str, request_kwargs: dict[str, Any]) -> tuple[list[dict[str, Any]], str]:
    response = client.complete(prompt, **request_kwargs)
    text = response.text.strip()
    try:
        parsed = parse_json_response(text)
    except Exception as exc:
        raise TomParseError(str(exc), text) from exc
    return normalize_items(parsed), text


def rows_from_annotation(
    annotation_items: list[dict[str, Any]],
    base_row: dict[str, Any],
    *,
    model_name: str,
    prompt_version: str,
    run_num: int,
    raw_response: str | None,
    parse_status: str,
    error_message: str | None = None,
) -> list[dict[str, Any]]:
    timestamp = datetime.now(timezone.utc).isoformat()
    common = {
        **base_row,
        "model": model_name,
        "run_num": run_num,
        "prompt_version": prompt_version,
        "created_at": timestamp,
        "parse_status": parse_status,
        "error_message": error_message,
        "raw_response": raw_response,
    }

    if not annotation_items:
        return [
            {
                **common,
                "instance_id": None,
                "tom_level": None,
                "formula": None,
                "verification": None,
            }
        ]

    rows = []
    for item in annotation_items:
        rows.append(
            {
                **common,
                "instance_id": item.get("instance_id"),
                "tom_level": item.get("tom_level"),
                "formula": item.get("formula"),
                "verification": item.get("verification"),
            }
        )
    return rows


def process_item(
    client,
    prompt_template: str,
    row_dict: dict[str, Any],
    *,
    model_name: str,
    prompt_version: str,
    run_num: int,
    request_kwargs: dict[str, Any],
    progress_lock: Lock,
    progress_counter: list[int],
    total: int,
    max_retries: int,
) -> list[dict[str, Any]]:
    item_no = row_dict.get("item_no", "unknown")
    prompt = build_prompt(prompt_template, str(row_dict["text"]))
    last_error: Exception | None = None
    last_raw_response: str | None = None

    for attempt in range(1, max_retries + 1):
        with progress_lock:
            print(
                f"[Run {run_num}] {item_no} - requesting "
                f"(attempt {attempt}/{max_retries})",
                flush=True,
            )
        try:
            annotation_items, raw_response = query_tom(client, prompt, request_kwargs)
            rows = rows_from_annotation(
                annotation_items,
                row_dict,
                model_name=model_name,
                prompt_version=prompt_version,
                run_num=run_num,
                raw_response=raw_response,
                parse_status="ok",
            )
            status = "ok"
            break
        except Exception as exc:
            last_error = exc
            last_raw_response = getattr(exc, "raw_response", None)
            if attempt < max_retries:
                with progress_lock:
                    print(
                        f"[Run {run_num}] {item_no} - attempt {attempt} failed: {exc}; retrying",
                        flush=True,
                    )
                time.sleep(min(2 ** (attempt - 1), 8))
    else:
        rows = rows_from_annotation(
            [],
            row_dict,
            model_name=model_name,
            prompt_version=prompt_version,
            run_num=run_num,
            raw_response=last_raw_response,
            parse_status="error",
            error_message=str(last_error),
        )
        status = f"error after {max_retries} attempts: {last_error}"

    with progress_lock:
        progress_counter[0] += 1
        print(f"[Run {run_num}] [{progress_counter[0]}/{total}] {item_no} - {status}", flush=True)
    return rows


def resolve_request_kwargs(config: dict[str, Any]) -> dict[str, Any]:
    request_kwargs = dict(config.get("request", {}))
    model_config = config.get("model", {})
    if model_config.get("extra_body"):
        request_kwargs["extra_body"] = model_config["extra_body"]
    return request_kwargs


def model_slug(model_name: str) -> str:
    slug = model_name.replace("-", "_")
    return slug.replace("v4_pro", "v4pro")


def output_base_name(config: dict[str, Any], *, limit: int | None, runs: int) -> str:
    model_name = model_slug(config["model"]["name"])
    prompt_version = config.get("prompts", {}).get("tom_version", "tom_prompt_en_v1")
    prompt_suffix = prompt_version.replace("tom_prompt_", "prompt-").replace("_", "-")
    language_label = str(config.get("dataset", {}).get("stimulus_language", "")).strip().lower()
    language_suffix = f"_{language_label}" if language_label and language_label != "english" else ""
    base_name = f"whalen_2012{language_suffix}_tom_instances_{model_name}_{prompt_suffix}"
    if limit is not None:
        base_name = f"{base_name}_limit{limit:03d}_runs{runs}"
    return base_name


def output_paths(config: dict[str, Any], *, limit: int | None, runs: int) -> tuple[Path, Path]:
    base_name = output_base_name(config, limit=limit, runs=runs)

    if limit is not None:
        processed_dir = Path(config["outputs"]["output_dir"]) / "sanity"
        final_dir = Path(config["outputs"]["final_dir"]) / "sanity"
    else:
        processed_dir = Path(config["outputs"]["output_dir"])
        final_dir = Path(config["outputs"]["final_dir"])

    processed_dir.mkdir(parents=True, exist_ok=True)
    final_dir.mkdir(parents=True, exist_ok=True)
    audit_csv = processed_dir / f"{base_name}_audit.csv"
    final_csv = final_dir / f"{base_name}.csv"
    return audit_csv, final_csv


def final_columns() -> list[str]:
    return [
        "item_no",
        "n_actor",
        "n_level",
        "stimulus_language",
        "model",
        "run_num",
        "prompt_version",
        "instance_id",
        "tom_level",
        "formula",
        "verification",
        "parse_status",
    ]


def run(config: dict[str, Any], *, limit: int | None = None, runs: int | None = None, workers: int | None = None, config_path: str = "annotation/configs/whalen.yaml") -> tuple[Path, Path]:
    started_at = datetime.now(timezone.utc).isoformat()
    start_time = time.perf_counter()
    load_dotenv_if_available()
    pd = require_pandas()

    input_path = Path(config["dataset"]["input_csv"])
    if not input_path.exists():
        raise FileNotFoundError(f"Whalen input file not found: {input_path}")

    prompt_path = Path(config["prompts"]["tom"])
    prompt_template = read_text(prompt_path)
    df = pd.read_csv(input_path).rename(
        columns={"item_id": "item_no", "level": "n_level", "n_actors": "n_actor"}
    )
    if "item_no" not in df.columns:
        raise ValueError(f"Expected an `item_no` column in {input_path}. Found: {list(df.columns)}")
    # no.00 is a practice item and is excluded by the validation analysis.
    df = df.loc[df["item_no"] != "no.00"].copy()
    if limit is not None:
        df = df.head(limit)

    dataset_config = config.get("dataset", {})
    text_column = dataset_config.get("text_column", "english_text")
    if text_column not in df.columns:
        raise ValueError(
            f"Expected text column `{text_column}` in {input_path}. Found: {list(df.columns)}"
        )
    df = df.copy()
    df["text"] = df[text_column]
    df["stimulus_language"] = dataset_config.get("stimulus_language", "English")

    model_config = config["model"]
    model_name = model_config["name"]
    prompt_version = config.get("prompts", {}).get("tom_version", "tom_prompt_en_v1")
    num_runs = runs or config.get("whalen", {}).get("num_runs", 3)
    max_workers = workers or model_config.get("max_workers", 10)
    max_retries = int(config.get("whalen", {}).get("max_retries", 3))
    request_kwargs = resolve_request_kwargs(config)
    client = build_llm_client(model_config)

    all_rows: list[dict[str, Any]] = []
    records = df.to_dict(orient="records")

    for run_num in range(1, num_runs + 1):
        print(f"=== Whalen ToM annotation run {run_num}/{num_runs} ({len(records)} items) ===", flush=True)
        progress_lock = Lock()
        progress_counter = [0]
        with ThreadPoolExecutor(max_workers=max_workers) as executor:
            futures = [
                executor.submit(
                    process_item,
                    client,
                    prompt_template,
                    row,
                    model_name=model_name,
                    prompt_version=prompt_version,
                    run_num=run_num,
                    request_kwargs=request_kwargs,
                    progress_lock=progress_lock,
                    progress_counter=progress_counter,
                    total=len(records),
                    max_retries=max_retries,
                )
                for row in records
            ]
            for future in as_completed(futures):
                all_rows.extend(future.result())

    result_df = pd.DataFrame(all_rows)
    audit_csv, final_csv = output_paths(config, limit=limit, runs=num_runs)

    result_df.to_csv(audit_csv, index=False, encoding="utf-8-sig")

    available_final_columns = [column for column in final_columns() if column in result_df.columns]
    final_df = result_df.loc[:, available_final_columns].copy()
    final_df = final_df[final_df["parse_status"] == "ok"].reset_index(drop=True)
    final_df.to_csv(final_csv, index=False, encoding="utf-8-sig")

    completed_at = datetime.now(timezone.utc).isoformat()
    runtime_seconds = time.perf_counter() - start_time
    parse_counts = result_df["parse_status"].value_counts().to_dict() if "parse_status" in result_df else {}
    metadata = common_metadata(
        task="whalen_tom_instances",
        config_path=config_path,
        config=config,
        input_path=input_path,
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
        input_item_count=len(records),
        audit_row_count=len(result_df),
        final_row_count=len(final_df),
        parse_ok_count=int(parse_counts.get("ok", 0)),
        parse_error_count=int(parse_counts.get("error", 0)),
        extra={
            "prompt_version": config.get("prompts", {}).get("tom_version", "tom_prompt_en_v1"),
            "stimulus_language": dataset_config.get("stimulus_language", "English"),
            "text_column": text_column,
            "max_retries": max_retries,
            "request_timeout_seconds": model_config.get("timeout"),
            "output_schema": ["instance_id", "formula", "tom_level", "verification"],
        },
    )
    meta_path = metadata_path(
        output_base_name(config, limit=limit, runs=num_runs),
        sanity=limit is not None,
        batch_logs_dir=config.get("reports", {}).get("batch_logs_dir", "reports/batch_logs"),
    )
    write_run_metadata(meta_path, metadata)

    print(f"Saved Whalen audit results: {audit_csv}", flush=True)
    print(f"Saved Whalen final results: {final_csv}", flush=True)
    print(f"Saved Whalen run metadata: {meta_path}", flush=True)
    print(f"Audit rows: {len(result_df)}", flush=True)
    print(f"Final rows: {len(final_df)}", flush=True)
    print(f"Runtime seconds: {runtime_seconds:.2f}", flush=True)
    return audit_csv, final_csv


def main() -> None:
    parser = argparse.ArgumentParser(description="Run Whalen ToM annotation with a configurable LLM provider.")
    parser.add_argument("--config", required=True)
    parser.add_argument("--limit", type=int, default=None, help="Run only the first N stimuli for a sanity check.")
    parser.add_argument("--runs", type=int, default=None, help="Override number of repeated runs.")
    parser.add_argument("--workers", type=int, default=None, help="Override parallel worker count.")
    args = parser.parse_args()

    config = load_config(args.config)
    run(config, limit=args.limit, runs=args.runs, workers=args.workers, config_path=args.config)


if __name__ == "__main__":
    main()
