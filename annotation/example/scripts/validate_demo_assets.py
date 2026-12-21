#!/usr/bin/env python3
"""Validate demonstration inputs and reference annotations."""

from __future__ import annotations

import json
import re
from pathlib import Path


DEMO_ROOT = Path(__file__).resolve().parents[1]
INPUT_PATH = DEMO_ROOT / "inputs" / "demo_vignettes.jsonl"
EXPECTED_PATH = DEMO_ROOT / "expected_outputs" / "demo_annotations.jsonl"
PROMPT_PATH = DEMO_ROOT / "prompts" / "tom_prompt_entext_en_v1.txt"
SCHEMA_PATH = DEMO_ROOT / "schemas" / "annotation_output.schema.json"
MENTAL_STATE_RE = re.compile(r"MentalState\d+\(")


def read_jsonl(path: Path) -> list[dict]:
    records = []
    for line_number, line in enumerate(path.read_text(encoding="utf-8").splitlines(), start=1):
        if not line.strip():
            continue
        try:
            record = json.loads(line)
        except json.JSONDecodeError as error:
            raise ValueError(f"{path}:{line_number}: invalid JSON: {error}") from error
        if not isinstance(record, dict):
            raise ValueError(f"{path}:{line_number}: expected a JSON object")
        records.append(record)
    return records


def validate_annotation(annotation: dict, example_id: str, position: int) -> None:
    required = {"instance_id", "formula", "tom_level", "verification"}
    if set(annotation) != required:
        raise ValueError(f"{example_id} annotation {position}: fields must be {sorted(required)}")
    if annotation["instance_id"] != position:
        raise ValueError(f"{example_id}: instance_id values must be sequential from 1")
    if not isinstance(annotation["tom_level"], int) or annotation["tom_level"] < 0:
        raise ValueError(f"{example_id}: tom_level must be a non-negative integer")
    if not isinstance(annotation["formula"], str) or not annotation["formula"]:
        raise ValueError(f"{example_id}: formula must be a non-empty string")
    if not isinstance(annotation["verification"], str) or not annotation["verification"]:
        raise ValueError(f"{example_id}: verification must be a non-empty string")
    counted_level = len(MENTAL_STATE_RE.findall(annotation["formula"]))
    if counted_level != annotation["tom_level"]:
        raise ValueError(
            f"{example_id}: formula contains {counted_level} MentalState terms "
            f"but tom_level is {annotation['tom_level']}"
        )


def main() -> None:
    inputs = read_jsonl(INPUT_PATH)
    expected = read_jsonl(EXPECTED_PATH)
    input_by_id = {record["example_id"]: record for record in inputs}
    expected_by_id = {record["example_id"]: record for record in expected}

    if len(input_by_id) != len(inputs):
        raise ValueError("Input example_id values must be unique")
    if len(expected_by_id) != len(expected):
        raise ValueError("Expected-output example_id values must be unique")
    if set(input_by_id) != set(expected_by_id):
        raise ValueError("Input and expected-output example_id sets differ")

    designed_levels = {record["designed_level"] for record in inputs}
    if designed_levels != set(range(6)):
        raise ValueError("Demonstration inputs must cover designed levels 0-5")

    for example_id, output_record in expected_by_id.items():
        annotations = output_record.get("annotations")
        if not isinstance(annotations, list) or not annotations:
            raise ValueError(f"{example_id}: annotations must be a non-empty list")
        for position, annotation in enumerate(annotations, start=1):
            if not isinstance(annotation, dict):
                raise ValueError(f"{example_id} annotation {position}: expected an object")
            validate_annotation(annotation, example_id, position)
        expected_max = max(item["tom_level"] for item in annotations)
        if expected_max != input_by_id[example_id]["designed_level"]:
            raise ValueError(
                f"{example_id}: expected maximum {expected_max} does not match designed_level "
                f"{input_by_id[example_id]['designed_level']}"
            )

    prompt = PROMPT_PATH.read_text(encoding="utf-8")
    if prompt.count("{story}") != 1:
        raise ValueError("Prompt must contain exactly one {story} placeholder")
    schema = json.loads(SCHEMA_PATH.read_text(encoding="utf-8"))
    if schema.get("type") != "array" or schema.get("minItems") != 1:
        raise ValueError("Schema must describe a non-empty array response")

    print(f"Validated {len(inputs)} synthetic examples, expected annotations, prompt, and schema.")


if __name__ == "__main__":
    main()

