#!/usr/bin/env python3
"""Count mental-state, physical-action, and physical-description terms.

1. Read the reviewed dictionaries and select languages.
2. Count lexical matches, normalize by length, and join chapter depths.
3. Write chapter scores and coverage summaries.
"""

from __future__ import annotations

import argparse
import re
import unicodedata
from pathlib import Path
from typing import Iterable

import pandas as pd

PROJECT_ROOT = Path(__file__).resolve().parents[3]
OUTPUT_DIR = PROJECT_ROOT / "data" / "validation" / "lexical_semantic"

LEXICON_PATH = PROJECT_ROOT / "data" / "lexicons" / "mental_physical_final_terms.csv"
BATCH_ID = "batch001"
LANGUAGES = ("chinese", "english", "french")
PROMPT_SUFFIX = {"chinese": "zhtext-en-v1", "english": "entext-en-v1", "french": "frtext-en-v1"}
TOKEN_RE = re.compile(r"[a-z]+(?:'[a-z]+)?")
CJK_RE = re.compile(r"[\u3400-\u4dbf\u4e00-\u9fff\uf900-\ufaff]")


def strip_accents(text: str) -> str:
    return "".join(
        ch
        for ch in unicodedata.normalize("NFKD", text)
        if not unicodedata.combining(ch)
    )


def normalize_latin(text: str) -> str:
    text = strip_accents(str(text).lower())
    return re.sub(r"[’‘`´]", "'", text)


def latin_tokens(text: str) -> list[str]:
    return TOKEN_RE.findall(normalize_latin(text))


def count_latin_terms(text: str, terms: Iterable[str]) -> int:
    normalized = normalize_latin(text)
    tokens = latin_tokens(text)
    token_counts = pd.Series(tokens).value_counts().to_dict() if tokens else {}
    hits = 0
    for term in terms:
        t = normalize_latin(term).strip()
        if not t:
            continue
        if " " in t:
            pattern = re.compile(rf"(?<![a-z]){re.escape(t)}(?![a-z])")
            hits += len(pattern.findall(normalized))
        else:
            hits += int(token_counts.get(t, 0))
    return hits


def count_chinese_terms(text: str, terms: Iterable[str]) -> int:
    text = str(text)
    return sum(text.count(term) for term in terms if term)


def text_length_units(language: str, text: str) -> int:
    return len(CJK_RE.findall(str(text))) if language == "chinese" else len(latin_tokens(text))


def score_text(
    language: str,
    text: str,
    lexicon: dict[str, list[str]],
) -> dict[str, int | float | str | None]:
    counter = count_chinese_terms if language == "chinese" else count_latin_terms
    mental = counter(text, lexicon["mental"])
    physical_action = counter(text, lexicon["physical_action"])
    physical_description = counter(text, lexicon["physical_description"])
    length = text_length_units(language, text)
    denom = length if length > 0 else None

    def per_1000(value: int) -> float | None:
        return None if denom is None else value / denom * 1000

    return {
        "text_length_units": length,
        "text_length_unit": "hanzi_chars" if language == "chinese" else "latin_tokens",
        "mental_hits": mental,
        "physical_action_hits": physical_action,
        "physical_description_hits": physical_description,
        "mental_hits_per_1000": per_1000(mental),
        "physical_action_hits_per_1000": per_1000(physical_action),
        "physical_description_hits_per_1000": per_1000(physical_description),
    }


def load_tom_chapter(language: str, raw_root: Path) -> pd.DataFrame:
    path = (
        raw_root / "data" / "final" / language
        / f"{language}_{BATCH_ID}_tom_instances_deepseek_v4pro_prompt-{PROMPT_SUFFIX[language]}.csv"
    )
    df = pd.read_csv(path, low_memory=False)
    df = df[df["batch_id"] == BATCH_ID].copy()
    df["tom_level_numeric"] = pd.to_numeric(df["tom_level"], errors="coerce")
    chapter = (
        df.groupby(
            [
                "language",
                "batch_id",
                "sample_id",
                "filename",
                "source",
                "run_num",
            ],
            dropna=False,
        )
        .agg(
            tom_level_chapter_max=("tom_level_numeric", "max"),
        )
        .reset_index()
    )
    return chapter


def score_language(
    language: str,
    lexicon: dict[str, list[str]],
    limit: int | None,
    raw_root: Path,
) -> pd.DataFrame:
    sample_file = (
        raw_root / "data" / "samples" / language
        / f"{language}_{BATCH_ID}_sampled_chapters.csv"
    )
    samples = pd.read_csv(sample_file, low_memory=False)
    if limit is not None:
        samples = samples.head(limit)
    tom = load_tom_chapter(language, raw_root)
    rows = []
    for i, row in samples.iterrows():
        path = raw_root / str(row["relative_path"])
        text = path.read_text(encoding="utf-8", errors="replace")
        rows.append({
            "language": language,
            "batch_id": row["batch_id"],
            "sample_id": row["sample_id"],
            "filename": row["file_name"],
            "source": row["source"],
            "relative_path": row["relative_path"],
            **score_text(language, text, lexicon),
        })
        if (len(rows) % 250 == 0) or (limit is not None):
            print(f"{language}: scored {len(rows):,}/{len(samples):,} chapters", flush=True)
    scored = pd.DataFrame(rows)
    return tom.merge(
        scored,
        on=["language", "batch_id", "sample_id", "filename", "source"],
        how="inner",
    )


def parse_args() -> argparse.Namespace:
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--raw-root", type=Path, default=PROJECT_ROOT)
    parser.add_argument("--language", choices=["all", *LANGUAGES], default="all")
    parser.add_argument(
        "--limit",
        type=int,
        default=None,
        help="Score the first N sampled chapters per language.",
    )
    parser.add_argument("--output-dir", type=Path, default=OUTPUT_DIR)
    return parser.parse_args()


def main() -> None:
    args = parse_args()
    args.output_dir.mkdir(parents=True, exist_ok=True)

    # 1. Read the reviewed dictionaries and select languages.
    lexicon_data = pd.read_csv(LEXICON_PATH)
    lexicon = {
        language: {
            field: sorted(group["term"].dropna().astype(str).unique())
            for field, group in language_data.groupby("semantic_field")
        }
        for language, language_data in lexicon_data.groupby("language")
    }
    languages = LANGUAGES if args.language == "all" else (args.language,)

    # 2. Count lexical matches, normalize by length, and join chapter depths.
    data = pd.concat(
        [
            score_language(language, lexicon[language], args.limit, args.raw_root)
            for language in languages
        ],
        ignore_index=True,
    )

    # 3. Write chapter scores and coverage summaries.
    output_suffix = f"_limit{args.limit:03d}" if args.limit is not None else ""
    chapter_file = args.output_dir / f"batch001_mental_physical_frequency_chapters{output_suffix}.csv"
    coverage_file = args.output_dir / f"batch001_mental_physical_frequency_coverage{output_suffix}.csv"

    coverage = (
        data.groupby("language")
        .agg(
            n_chapters=("sample_id", "nunique"),
            n_with_tom=("tom_level_chapter_max", lambda x: x.notna().sum()),
            mean_text_length_units=("text_length_units", "mean"),
            mean_mental_hits_per_1000=("mental_hits_per_1000", "mean"),
            mean_physical_action_hits_per_1000=("physical_action_hits_per_1000", "mean"),
            mean_physical_description_hits_per_1000=("physical_description_hits_per_1000", "mean"),
        )
        .reset_index()
    )
    data.to_csv(chapter_file, index=False)
    coverage.to_csv(coverage_file, index=False)

    print("Saved:", chapter_file, flush=True)
    print("Saved:", coverage_file, flush=True)
    print(coverage.to_string(index=False), flush=True)


if __name__ == "__main__":
    main()
