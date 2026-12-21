#!/usr/bin/env python3
"""Render exact demo prompts without calling an external model."""

from __future__ import annotations

import argparse
import json
from pathlib import Path


DEMO_ROOT = Path(__file__).resolve().parents[1]
INPUT_PATH = DEMO_ROOT / "inputs" / "demo_vignettes.jsonl"
PROMPT_PATH = DEMO_ROOT / "prompts" / "tom_prompt_entext_en_v1.txt"


def parse_args() -> argparse.Namespace:
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--output-dir", type=Path, required=True)
    return parser.parse_args()


def main() -> None:
    args = parse_args()
    args.output_dir.mkdir(parents=True, exist_ok=True)
    template = PROMPT_PATH.read_text(encoding="utf-8")
    if template.count("{story}") != 1:
        raise ValueError("Prompt must contain exactly one {story} placeholder")

    rendered_count = 0
    for line_number, line in enumerate(INPUT_PATH.read_text(encoding="utf-8").splitlines(), start=1):
        if not line.strip():
            continue
        record = json.loads(line)
        example_id = record["example_id"]
        story = record["text"]
        output_path = args.output_dir / f"{example_id}.txt"
        output_path.write_text(template.replace("{story}", story), encoding="utf-8")
        rendered_count += 1

    print(f"Rendered {rendered_count} prompts to {args.output_dir.resolve()}")


if __name__ == "__main__":
    main()

