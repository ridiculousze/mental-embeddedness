import json
import platform
from datetime import datetime, timezone
from pathlib import Path
from typing import Any


def metadata_path(
    base_name: str,
    *,
    sanity: bool,
    batch_logs_dir: str | Path = "reports/batch_logs",
) -> Path:
    directory = Path(batch_logs_dir) / ("sanity" if sanity else "")
    directory.mkdir(parents=True, exist_ok=True)
    return directory / f"{base_name}_run-metadata.json"


def write_run_metadata(path: str | Path, metadata: dict[str, Any]) -> Path:
    path = Path(path)
    path.parent.mkdir(parents=True, exist_ok=True)
    metadata = dict(metadata)
    metadata["metadata_created_at"] = datetime.now(timezone.utc).isoformat()
    path.write_text(json.dumps(metadata, indent=2, ensure_ascii=False, default=str), encoding="utf-8")
    return path


def common_metadata(
    *,
    task: str,
    config_path: str,
    config: dict[str, Any],
    input_path: str | Path,
    prompt_path: str | Path,
    limit: int | None,
    runs: int,
    workers: int,
    request_kwargs: dict[str, Any],
    started_at: str,
    completed_at: str,
    runtime_seconds: float,
    audit_csv: str | Path,
    final_csv: str | Path,
    input_item_count: int,
    audit_row_count: int,
    final_row_count: int,
    parse_ok_count: int,
    parse_error_count: int,
    extra: dict[str, Any] | None = None,
) -> dict[str, Any]:
    input_path = Path(input_path)
    prompt_path = Path(prompt_path)
    metadata = {
        "task": task,
        "dataset": config.get("dataset", {}).get("name"),
        "config_path": config_path,
        "input_path": str(input_path),
        "prompt_path": str(prompt_path),
        "model": config.get("model", {}),
        "request_kwargs": request_kwargs,
        "limit": limit,
        "runs": runs,
        "workers": workers,
        "started_at": started_at,
        "completed_at": completed_at,
        "runtime_seconds": runtime_seconds,
        "input_item_count": input_item_count,
        "audit_row_count": audit_row_count,
        "final_row_count": final_row_count,
        "parse_ok_count": parse_ok_count,
        "parse_error_count": parse_error_count,
        "audit_csv": str(audit_csv),
        "final_csv": str(final_csv),
        "python_version": platform.python_version(),
        "platform": platform.platform(),
    }
    if extra:
        metadata.update(extra)
    return metadata
