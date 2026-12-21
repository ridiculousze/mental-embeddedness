#!/usr/bin/env python3
"""Classify narrative orientations from work-level bibliographic metadata.

1. Select works and prepare title, author, and year batches.
2. Record the language-specific prompt and classification specification.
3. Request classifications and save validated responses.

Without --run-api, the script prepares inputs without making API requests.
"""

from __future__ import annotations

import argparse
import csv
import json
import os
import sys
import time
from datetime import datetime, timezone
from pathlib import Path
from typing import Any


PROJECT_ROOT = Path(__file__).resolve().parents[2]
PROMPT_DIR = PROJECT_ROOT / "annotation" / "prompts"

MODEL_DEFAULT = "gpt-4.1-2025-04-14"
PROMPT_VERSION = "metadata_genre_title_author_year_gpt41_v1"
VALID_LABELS = {"social_psychological", "action_event_driven", "neither"}

LANGUAGE_NAMES = {
    "english": "English",
    "french": "French",
}
PIPELINE_NAMES = {
    "english": "classify_metadata_genre_gpt41",
    "french": "classify_french_genre_gpt41",
}
SCHEMA_NAMES = {
    "english": "metadata_genre_batch",
    "french": "french_genre_metadata_batch",
}


def response_format(language: str) -> dict[str, Any]:
    return {
        "type": "json_schema",
        "json_schema": {
            "name": SCHEMA_NAMES[language],
            "strict": True,
            "schema": {
                "type": "object",
                "additionalProperties": False,
                "properties": {
                    "classifications": {
                        "type": "array",
                        "items": {
                            "type": "object",
                            "additionalProperties": False,
                            "properties": {
                                "work_id": {"type": "string"},
                                "label": {
                                    "type": "string",
                                    "enum": [
                                        "social_psychological",
                                        "action_event_driven",
                                        "neither",
                                    ],
                                },
                                "confidence": {
                                    "type": "number",
                                    "minimum": 0,
                                    "maximum": 1,
                                },
                                "brief_reason": {"type": "string"},
                            },
                            "required": [
                                "work_id",
                                "label",
                                "confidence",
                                "brief_reason",
                            ],
                        },
                    }
                },
                "required": ["classifications"],
            },
        },
    }


def parse_args() -> argparse.Namespace:
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--input", type=Path, default=PROJECT_ROOT / "data" / "works.csv")
    parser.add_argument("--language", choices=sorted(LANGUAGE_NAMES), required=True)
    parser.add_argument("--source-collection", default=None)
    parser.add_argument(
        "--output-dir",
        type=Path,
        default=None,
        help="Defaults to data/processed/validation/{language}_genre_gpt41.",
    )
    parser.add_argument("--model", default=MODEL_DEFAULT)
    parser.add_argument("--api-key-env", default="OPENAI_API_KEY")
    parser.add_argument("--batch-size", type=int, default=25)
    parser.add_argument("--limit", type=int, default=None)
    parser.add_argument("--max-retries", type=int, default=3)
    parser.add_argument("--retry-sleep", type=float, default=2.0)
    parser.add_argument("--timeout", type=float, default=180.0)
    parser.add_argument(
        "--run-api",
        action="store_true",
        help="Call the OpenAI API. Otherwise only prepare inputs.",
    )
    parser.add_argument(
        "--resume",
        action="store_true",
        help="Skip work_ids already present in the output CSV.",
    )
    parser.add_argument(
        "--overwrite",
        action="store_true",
        help="Overwrite existing output files before running.",
    )
    return parser.parse_args()


def load_dotenv_if_available() -> None:
    try:
        from dotenv import load_dotenv
    except ModuleNotFoundError:
        return

    for env_path in (Path.cwd() / ".env", PROJECT_ROOT / ".env"):
        if env_path.exists():
            load_dotenv(env_path, override=False)


def clean_year(value: str) -> str:
    value = (value or "").strip()
    if not value:
        return ""
    try:
        year = float(value)
    except ValueError:
        return value
    if year.is_integer():
        return str(int(year))
    return value


def load_works(
    path: Path,
    *,
    language: str,
    source_collection: str | None,
    limit: int | None,
) -> list[dict[str, str]]:
    rows: list[dict[str, str]] = []
    with path.open(encoding="utf-8-sig", newline="") as handle:
        reader = csv.DictReader(handle)
        required = {
            "language",
            "work_id",
            "title",
            "author",
            "publication_year",
            "source_collection",
        }
        missing = sorted(required - set(reader.fieldnames or []))
        if missing:
            raise ValueError(f"{path} is missing required columns: {', '.join(missing)}")
        for row in reader:
            if row.get("language") != language:
                continue
            if source_collection and row.get("source_collection") != source_collection:
                continue
            rows.append(
                {
                    "work_id": (row.get("work_id") or "").strip(),
                    "title": (row.get("title") or "").strip(),
                    "author": (row.get("author") or "").strip(),
                    "publication_year": clean_year(row.get("publication_year") or ""),
                }
            )
            if limit is not None and len(rows) >= limit:
                break
    if not rows:
        source_msg = f" and source_collection={source_collection}" if source_collection else ""
        raise ValueError(f"No works found for language={language}{source_msg} in {path}")
    return rows


def batched(rows: list[dict[str, str]], batch_size: int) -> list[list[dict[str, str]]]:
    if batch_size < 1:
        raise ValueError("--batch-size must be at least 1")
    return [rows[i : i + batch_size] for i in range(0, len(rows), batch_size)]


def append_jsonl(path: Path, record: dict[str, Any]) -> None:
    path.parent.mkdir(parents=True, exist_ok=True)
    with path.open("a", encoding="utf-8") as handle:
        handle.write(json.dumps(record, ensure_ascii=False, sort_keys=True) + "\n")


def load_completed_work_ids(path: Path) -> set[str]:
    if not path.exists():
        return set()
    with path.open(encoding="utf-8-sig", newline="") as handle:
        return {row["work_id"] for row in csv.DictReader(handle) if row.get("work_id")}


def append_classifications(path: Path, rows: list[dict[str, Any]]) -> None:
    path.parent.mkdir(parents=True, exist_ok=True)
    exists = path.exists()
    fields = [
        "work_id",
        "label",
        "confidence",
        "brief_reason",
        "model",
        "prompt_version",
        "classified_at",
    ]
    with path.open("a", encoding="utf-8", newline="") as handle:
        writer = csv.DictWriter(handle, fieldnames=fields)
        if not exists:
            writer.writeheader()
        for row in rows:
            writer.writerow({field: row.get(field, "") for field in fields})


def validate_classifications(
    batch: list[dict[str, str]],
    parsed: dict[str, Any],
) -> list[dict[str, Any]]:
    items = parsed.get("classifications")
    if not isinstance(items, list):
        raise ValueError("Response did not contain a classifications array.")
    expected_ids = [row["work_id"] for row in batch]
    returned_ids = [item.get("work_id") for item in items if isinstance(item, dict)]
    if sorted(returned_ids) != sorted(expected_ids):
        raise ValueError(
            f"Returned work_ids did not match batch. Expected {expected_ids}; got {returned_ids}.",
        )

    cleaned: list[dict[str, Any]] = []
    seen: set[str] = set()
    for item in items:
        if not isinstance(item, dict):
            raise ValueError("Each classification must be an object.")
        work_id = str(item.get("work_id", "")).strip()
        label = str(item.get("label", "")).strip()
        if work_id in seen:
            raise ValueError(f"Duplicate work_id in response: {work_id}")
        seen.add(work_id)
        if label not in VALID_LABELS:
            raise ValueError(f"Invalid label for {work_id}: {label}")
        try:
            confidence = float(item.get("confidence"))
        except (TypeError, ValueError) as exc:
            raise ValueError(f"Invalid confidence for {work_id}: {item.get('confidence')}") from exc
        if not 0 <= confidence <= 1:
            raise ValueError(f"Confidence outside 0-1 for {work_id}: {confidence}")
        cleaned.append(
            {
                "work_id": work_id,
                "label": label,
                "confidence": f"{confidence:.3f}",
                "brief_reason": str(item.get("brief_reason", "")).strip(),
            }
        )
    return cleaned


def classify_batch(
    client: Any,
    *,
    system_prompt: str,
    output_schema: dict[str, Any],
    model: str,
    batch: list[dict[str, str]],
    max_retries: int,
    retry_sleep: float,
) -> tuple[list[dict[str, Any]], dict[str, Any]]:
    user_content = json.dumps({"works": batch}, ensure_ascii=False, sort_keys=True)
    last_error = ""
    for attempt in range(1, max_retries + 1):
        try:
            response = client.chat.completions.create(
                model=model,
                messages=[
                    {"role": "system", "content": system_prompt},
                    {"role": "user", "content": user_content},
                ],
                temperature=0,
                response_format=output_schema,
            )
            content = response.choices[0].message.content or ""
            parsed = json.loads(content)
            cleaned = validate_classifications(batch, parsed)
            usage = response.usage.model_dump() if getattr(response, "usage", None) else {}
            raw = {
                "response_id": getattr(response, "id", ""),
                "model": model,
                "content": content,
                "usage": usage,
                "attempt": attempt,
            }
            return cleaned, raw
        except Exception as exc:
            last_error = f"{type(exc).__name__}: {exc}"
            if attempt < max_retries:
                time.sleep(retry_sleep * attempt)
    raise RuntimeError(last_error)


def main() -> None:
    args = parse_args()
    load_dotenv_if_available()

    outdir = args.output_dir or (
        PROJECT_ROOT / "data" / "processed" / "validation"
        / f"{args.language}_genre_gpt41"
    )
    outdir.mkdir(parents=True, exist_ok=True)
    stem_parts = [args.language]
    if args.source_collection:
        stem_parts.append(args.source_collection)
    stem_parts.append("genre_gpt41")
    stem = "_".join(stem_parts)
    output_schema = response_format(args.language)
    prompt_path = PROMPT_DIR / f"{PROMPT_VERSION}_{args.language}.txt"
    system_prompt = prompt_path.read_text(encoding="utf-8")

    input_jsonl = outdir / f"{stem}_title_author_year_input.jsonl"
    output_csv = outdir / f"{stem}_classifications.csv"
    raw_jsonl = outdir / f"{stem}_raw_responses.jsonl"
    failures_jsonl = outdir / f"{stem}_failures.jsonl"
    metadata_json = outdir / f"{stem}_run_metadata.json"

    if args.overwrite:
        for path in [output_csv, raw_jsonl, failures_jsonl]:
            if path.exists():
                path.unlink()

    # 1. Select works and prepare metadata batches.
    rows = load_works(
        args.input,
        language=args.language,
        source_collection=args.source_collection,
        limit=args.limit,
    )
    batches = batched(rows, args.batch_size)
    prepared_batches = [
        {
            "batch_id": f"{stem}_batch_{idx:04d}",
            "model": args.model,
            "prompt_version": PROMPT_VERSION,
            "records": batch,
        }
        for idx, batch in enumerate(batches, start=1)
    ]
    with input_jsonl.open("w", encoding="utf-8") as handle:
        for record in prepared_batches:
            handle.write(json.dumps(record, ensure_ascii=False, sort_keys=True) + "\n")

    # 2. Record the prompt and classification specification.
    metadata = {
        "created_at": datetime.now(timezone.utc).isoformat(),
        "pipeline": PIPELINE_NAMES[args.language],
        "prompt_version": PROMPT_VERSION,
        "model": args.model,
        "input_file": str(args.input),
        "fields_sent_to_model": ["work_id", "title", "author", "publication_year"],
        "language_filter": args.language,
        "source_collection_filter": args.source_collection,
        "n_works": len(rows),
        "batch_size": args.batch_size,
        "n_batches": len(batches),
        "run_api": args.run_api,
        "system_prompt": system_prompt,
        "response_format": output_schema,
        "outputs": {
            "input_jsonl": str(input_jsonl),
            "classifications_csv": str(output_csv),
            "raw_responses_jsonl": str(raw_jsonl),
            "failures_jsonl": str(failures_jsonl),
        },
    }
    metadata_json.write_text(
        json.dumps(metadata, indent=2, ensure_ascii=False, sort_keys=True),
        encoding="utf-8",
    )

    if not args.run_api:
        source_msg = f" ({args.source_collection})" if args.source_collection else ""
        print(f"Prepared {len(rows)} {args.language}{source_msg} works in {len(batches)} batches.")
        print(f"Input JSONL: {input_jsonl}")
        print("No API call was made. Add --run-api to submit batches to GPT-4.1.")
        return

    # 3. Request classifications and save validated responses.
    api_key = os.environ.get(args.api_key_env)
    if not api_key:
        raise RuntimeError(f"Missing {args.api_key_env}; set it before using --run-api.")

    try:
        from openai import OpenAI
    except ModuleNotFoundError as exc:
        raise ModuleNotFoundError("The openai package is required for --run-api.") from exc

    client = OpenAI(api_key=api_key, timeout=args.timeout, max_retries=0)
    completed = load_completed_work_ids(output_csv) if args.resume else set()
    classified_at = datetime.now(timezone.utc).isoformat()

    for idx, batch in enumerate(batches, start=1):
        pending = [row for row in batch if row["work_id"] not in completed]
        if not pending:
            print(f"Batch {idx}/{len(batches)} already complete.")
            continue
        batch_id = f"{stem}_batch_{idx:04d}"
        try:
            classifications, raw = classify_batch(
                client,
                system_prompt=system_prompt,
                output_schema=output_schema,
                model=args.model,
                batch=pending,
                max_retries=args.max_retries,
                retry_sleep=args.retry_sleep,
            )
            for row in classifications:
                row["model"] = args.model
                row["prompt_version"] = PROMPT_VERSION
                row["classified_at"] = classified_at
            append_classifications(output_csv, classifications)
            append_jsonl(
                raw_jsonl,
                {"batch_id": batch_id, "work_ids": [row["work_id"] for row in pending], **raw},
            )
            completed.update(row["work_id"] for row in classifications)
            print(f"Batch {idx}/{len(batches)} complete: {len(classifications)} works.")
        except Exception as exc:
            failure = {
                "batch_id": batch_id,
                "work_ids": [row["work_id"] for row in pending],
                "error": f"{type(exc).__name__}: {exc}",
                "failed_at": datetime.now(timezone.utc).isoformat(),
            }
            append_jsonl(failures_jsonl, failure)
            print(
                f"Batch {idx}/{len(batches)} failed; recorded in {failures_jsonl}.",
                file=sys.stderr,
            )

    print(f"Saved classifications to {output_csv}")


if __name__ == "__main__":
    main()
