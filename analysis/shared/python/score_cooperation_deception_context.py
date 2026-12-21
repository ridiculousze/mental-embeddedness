#!/usr/bin/env python3
"""Count cooperation and deception terms in annotated text chunks.

1. Align chapter metadata with valid chunk-level annotations.
2. Reconstruct the original chunks and count dictionary matches.
3. Write lexical counts and maximum mental-state levels for each chunk.

Chunks without detected mental-state content remain in the output as level 0.
"""

from __future__ import annotations

import argparse
import re
import sys
import unicodedata
from pathlib import Path
from typing import Any

PROJECT_ROOT = Path(__file__).resolve().parents[3]
ANNOTATION_SRC = PROJECT_ROOT / "annotation" / "src"
if str(ANNOTATION_SRC) not in sys.path:
    sys.path.insert(0, str(ANNOTATION_SRC))

import pandas as pd

from tom_llm_annotation.chunking import chunk_records_for_config
from tom_llm_annotation.config import load_config

LANGUAGES = ("chinese", "english", "french")
LEXICON_PATH = (
    PROJECT_ROOT / "data" / "lexicons" / "cooperation_deception_final_terms.csv"
)
TOM_FILE_PATTERNS = {
    "chinese": "chinese_batch*_tom_instances_deepseek_v4pro_prompt-zhtext-en-v1.csv",
    "english": "english_batch*_tom_instances_deepseek_v4pro_prompt-entext-en-v1.csv",
    "french": "french_batch*_tom_instances_deepseek_v4pro_prompt-frtext-en-v1.csv",
}
DEFAULT_OUTPUT_DIR = PROJECT_ROOT / "data" / "semantic_context"

BATCH_RE = re.compile(r"batch\d{3}")
USECOLS = {
    "language",
    "batch_id",
    "sample_id",
    "filename",
    "source",
    "chunk_id",
    "tom_level",
    "parse_status",
}


def load_lexicon() -> dict[str, dict[str, list[str]]]:
    terms = pd.read_csv(LEXICON_PATH)
    lexicon: dict[str, dict[str, list[str]]] = {}
    for row in terms.itertuples(index=False):
        lexicon.setdefault(row.language, {}).setdefault(
            row.semantic_field, []
        ).append(str(row.term))
    return lexicon


def normalize_latin(text: str) -> str:
    normalized = "".join(
        character
        for character in unicodedata.normalize("NFKD", str(text).lower())
        if not unicodedata.combining(character)
    )
    return re.sub(r"[’']", "'", normalized)


TOKEN_RE = re.compile(r"[a-z]+(?:'[a-z]+)?")


def make_token_lexicons(
    lexicon: dict[str, dict[str, list[str]]],
) -> dict[tuple[str, str], set[str]]:
    return {
        (language, semantic_field): {
            normalize_latin(term) for term in terms
        }
        for language, fields in lexicon.items()
        if language != "chinese"
        for semantic_field, terms in fields.items()
    }


def score_latin_text(
    text: str,
    language: str,
    token_lexicons: dict[tuple[str, str], set[str]],
) -> tuple[int, int]:
    tokens = TOKEN_RE.findall(normalize_latin(text))
    cooperation_terms = token_lexicons[(language, "cooperation")]
    deception_terms = token_lexicons[(language, "deception")]
    cooperation = sum(token in cooperation_terms for token in tokens)
    deception = sum(token in deception_terms for token in tokens)
    return cooperation, deception


def score_chinese_text(text: str, lexicon: dict[str, dict[str, list[str]]]) -> tuple[int, int]:
    cooperation = sum(
        str(text).count(term) for term in lexicon["chinese"]["cooperation"]
    )
    deception = sum(
        str(text).count(term) for term in lexicon["chinese"]["deception"]
    )
    return cooperation, deception


def batch_id_from_path(path: Path) -> str:
    match = BATCH_RE.search(path.name)
    if not match:
        raise ValueError(f"Could not infer batch id from {path}")
    return match.group(0)


def load_chapter_metadata() -> pd.DataFrame:
    chapters = pd.read_csv(
        PROJECT_ROOT / "data" / "chapters.csv",
        usecols=["language", "batch_id", "sample_id", "relative_path"],
        low_memory=False,
    )
    chapters["sample_id"] = chapters["sample_id"].astype(str)
    return chapters.drop_duplicates(["language", "batch_id", "sample_id"])


def load_chunk_maxima(tom_path: Path, batch_id: str) -> pd.DataFrame:
    df = pd.read_csv(
        tom_path,
        usecols=lambda column: column in USECOLS,
        low_memory=False,
    )
    df["batch_id"] = batch_id
    # Align the annotation ID with the chapter metadata.
    df["sample_id"] = df["sample_id"].astype(str).str.replace(
        r"^pg1147_tagged 2_", "pg43520_", regex=True
    )
    df["chunk_id"] = pd.to_numeric(df["chunk_id"], errors="coerce")
    df["tom_level_numeric"] = pd.to_numeric(df["tom_level"], errors="coerce")
    if "parse_status" in df.columns:
        df = df[df["parse_status"].eq("ok")].copy()
    df = df[df["chunk_id"].notna() & df["tom_level_numeric"].notna()].copy()
    df["chunk_id"] = df["chunk_id"].astype(int)
    grouped = (
        df.groupby(
            [
                "language",
                "batch_id",
                "sample_id",
                "filename",
                "source",
                "chunk_id",
            ],
            dropna=False,
        )
        .agg(
            chunk_max_tom=("tom_level_numeric", "max"),
        )
        .reset_index()
    )
    return grouped


def score_language(
    language: str,
    output_dir: Path,
    raw_root: Path,
    lexicon: dict[str, dict[str, list[str]]],
    overwrite: bool,
    progress_every: int,
) -> Path:

    # 1. Align chapter metadata with valid chunk-level annotations.
    config = load_config(
        PROJECT_ROOT / "annotation" / "configs" / f"{language}.yaml"
    )
    chunking = config["chunking"]
    token_lexicons = make_token_lexicons(lexicon)
    metadata = load_chapter_metadata()
    metadata = metadata[metadata["language"] == language].copy()

    tom_files = sorted(
        (raw_root / "data" / "final" / language).glob(TOM_FILE_PATTERNS[language])
    )
    if not tom_files:
        raise FileNotFoundError(f"No ToM final files found for {language}")

    out_path = output_dir / f"{language}_annotated_chunks_tom_level_cooperation_deception.csv.gz"
    if out_path.exists() and not overwrite:
        raise FileExistsError(f"Output exists; use --overwrite to replace: {out_path}")
    output_dir.mkdir(parents=True, exist_ok=True)

    header = True
    total_rows = 0
    missing_chunks = 0
    processed_chapters = 0

    for file_index, tom_path in enumerate(tom_files, start=1):
        batch_id = batch_id_from_path(tom_path)
        chunk_max = load_chunk_maxima(tom_path, batch_id)
        if chunk_max.empty:
            print(f"{language} {batch_id}: no parsed chunk rows", flush=True)
            continue

        # 2. Reconstruct the original chunks and count dictionary matches.
        samples = metadata[metadata["batch_id"] == batch_id].copy()

        needed = (
            chunk_max.groupby("sample_id")["chunk_id"]
            .apply(lambda values: set(int(v) for v in values))
            .to_dict()
        )
        max_lookup = {
            (str(row.sample_id), int(row.chunk_id)): row
            for row in chunk_max.itertuples(index=False)
        }

        rows: list[dict[str, Any]] = []
        for sample in samples.itertuples(index=False):
            sample_id = str(sample.sample_id)
            if sample_id not in needed:
                continue
            text_path = raw_root / str(sample.relative_path)
            text = text_path.read_text(encoding="utf-8", errors="replace")
            chunks = chunk_records_for_config(text, chunking)
            for cid in sorted(needed[sample_id]):
                if cid < 1 or cid > len(chunks):
                    missing_chunks += 1
                    continue
                chunk = chunks[cid - 1]
                if language == "chinese":
                    cooperation, deception = score_chinese_text(chunk.text, lexicon)
                else:
                    cooperation, deception = score_latin_text(chunk.text, language, token_lexicons)
                info = max_lookup[(sample_id, cid)]
                rows.append(
                    {
                        "language": language,
                        "batch_id": batch_id,
                        "sample_id": sample_id,
                        "chunk_id": cid,
                        "chunk_max_tom": info.chunk_max_tom,
                        "cooperation_hits": cooperation,
                        "deception_hits": deception,
                    }
                )
            processed_chapters += 1
            if progress_every and processed_chapters % progress_every == 0:
                print(
                    f"{language}: processed {processed_chapters:,} chapters; "
                    f"rows={total_rows + len(rows):,}; missing_chunks={missing_chunks:,}",
                    flush=True,
                )

        # 3. Write lexical counts and maximum mental-state levels for each chunk.
        if rows:
            out_df = pd.DataFrame(rows)
            out_df.to_csv(out_path, mode=(
                "w"
                if header
                else "a"
            ), header=header, index=False, compression="gzip")
            header = False
            total_rows += len(out_df)
        print(
            f"{language} {batch_id}: wrote {len(rows):,} chunk rows ({file_index}/{len(tom_files)})",
            flush=True,
        )

    print(
        f"Saved {language}: {out_path} rows={total_rows:,} missing_chunks={missing_chunks:,}",
        flush=True,
    )
    return out_path


def parse_args() -> argparse.Namespace:
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--raw-root", type=Path, default=PROJECT_ROOT)
    parser.add_argument("--language", choices=["all", *LANGUAGES], default="all")
    parser.add_argument("--output-dir", type=Path, default=DEFAULT_OUTPUT_DIR)
    parser.add_argument("--overwrite", action="store_true")
    parser.add_argument("--progress-every", type=int, default=5000)
    return parser.parse_args()


def main() -> None:
    args = parse_args()
    languages = LANGUAGES if args.language == "all" else (args.language,)
    lexicon = load_lexicon()
    for language in languages:
        score_language(
            language,
            args.output_dir,
            args.raw_root,
            lexicon,
            overwrite=args.overwrite,
            progress_every=args.progress_every,
        )


if __name__ == "__main__":
    main()
