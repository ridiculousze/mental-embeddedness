#!/usr/bin/env python3
"""Train language-specific historical-corpus fastText models.

1. Prepare language-specific tokenized corpora.
2. Train historical-corpus fastText models.
3. Save full-corpus and limited-run models under separate filenames.

The models retrieve semantic neighbours for the mental/physical and
cooperation/deception dictionaries.
"""

from __future__ import annotations

import argparse
import re
import unicodedata
import zipfile
from pathlib import Path
from typing import Iterable

from tqdm import tqdm

PROJECT_ROOT = Path(__file__).resolve().parents[3]
LEXICON_DIR = PROJECT_ROOT / "data" / "lexicons"
RAW_DIRS = {
    "chinese": [
        Path("data/raw/chinese_historical/collection"),
        Path("data/raw/chinese_historical/non_collection"),
    ],
    "english": [
        Path("data/raw/english_historical/earlyprint"),
        Path("data/raw/english_historical/gutenberg"),
    ],
    "french": [Path("data/raw/french_historical/chapters")],
}
RAW_ZIPS = {
    "chinese": Path("data/raw/chinese_historical.zip"),
    "english": Path("data/raw/english_historical.zip"),
    "french": Path("data/raw/french_historical.zip"),
}
LANGUAGES = ("chinese", "english", "french")
TOKEN_RE = re.compile(r"[a-z]+(?:'[a-z]+)?")
CJK_RE = re.compile(r"[\u4e00-\u9fff]+")


def strip_accents(text: str) -> str:
    return "".join(
        ch
        for ch in unicodedata.normalize("NFKD", text)
        if not unicodedata.combining(ch)
    )


def normalize_latin(text: str) -> str:
    text = str(text).lower()
    text = strip_accents(text)
    text = re.sub(r"[’']", "'", text)
    return text


def tokenize_latin(text: str) -> list[str]:
    return TOKEN_RE.findall(normalize_latin(text))


def tokenize_chinese(text: str) -> list[str]:
    # Retain overlapping two- and three-character sequences as Chinese tokens.
    tokens: list[str] = []
    for seq in CJK_RE.findall(str(text)):
        n = len(seq)
        for k in (2, 3):
            if n >= k:
                tokens.extend(seq[i : i + k] for i in range(n - k + 1))
    return tokens


def tokenize(text: str, language: str) -> list[str]:
    return tokenize_chinese(text) if language == "chinese" else tokenize_latin(text)


def iter_raw_files(
    language: str,
    raw_root: Path,
    limit_docs: int | None = None,
) -> Iterable[Path]:
    files: list[Path] = []
    for raw_dir in RAW_DIRS[language]:
        files.extend(sorted((raw_root / raw_dir).glob("*.txt")))
    return files[:limit_docs] if limit_docs is not None else files


def prepare_tokenized_corpus(
    language: str,
    limit_docs: int | None,
    raw_root: Path,
    lexicon_dir: Path,
    overwrite: bool = False,
    prefer_files: bool = False,
) -> Path:
    # 1. Prepare language-specific tokenized corpora.
    corpus_dir = lexicon_dir / "corpora"
    corpus_dir.mkdir(parents=True, exist_ok=True)
    suffix = f"_limit{limit_docs}" if limit_docs is not None else ""
    out_path = corpus_dir / f"{language}_historical_fasttext_corpus{suffix}.txt"
    if out_path.exists() and not overwrite:
        return out_path

    zip_path = raw_root / RAW_ZIPS[language]
    with out_path.open("w", encoding="utf-8", newline="\n") as out:
        if zip_path.exists() and not prefer_files:
            with zipfile.ZipFile(zip_path) as zf:
                names = [name for name in zf.namelist() if name.endswith(".txt")]
                if limit_docs is not None:
                    names = names[:limit_docs]
                for name in tqdm(names, desc=f"prepare {language} zip"):
                    text = zf.read(name).decode("utf-8", errors="replace")
                    tokens = tokenize(text, language)
                    if tokens:
                        out.write(" ".join(tokens) + "\n")
        else:
            files = list(iter_raw_files(language, raw_root, limit_docs))
            for path in tqdm(files, desc=f"prepare {language} files"):
                tokens = tokenize(path.read_text(encoding="utf-8", errors="replace"), language)
                if tokens:
                    out.write(" ".join(tokens) + "\n")
    return out_path


class TokenizedCorpus:
    def __init__(
        self,
        language: str,
        limit_docs: int | None,
        overwrite_corpus: bool,
        prefer_files: bool,
        raw_root: Path,
        lexicon_dir: Path,
    ):
        self.path = prepare_tokenized_corpus(
            language,
            limit_docs,
            raw_root,
            lexicon_dir,
            overwrite=overwrite_corpus,
            prefer_files=prefer_files,
        )

    def __iter__(self):
        with self.path.open("r", encoding="utf-8") as f:
            for line in f:
                tokens = line.strip().split()
                if tokens:
                    yield tokens


def train_fasttext_model(args: argparse.Namespace, language: str):
    # 2. Train historical-corpus fastText models.
    try:
        from gensim.models import FastText
    except ImportError as exc:
        raise SystemExit(
            "Could not import gensim. Install the dependencies in requirements.txt."
        ) from exc

    corpus = TokenizedCorpus(
        language,
        args.limit_docs,
        args.overwrite_corpus,
        args.prefer_files,
        raw_root=args.raw_root,
        lexicon_dir=args.lexicon_dir,
    )
    model = FastText(
        vector_size=args.vector_size,
        window=args.window,
        min_count=args.min_count,
        sg=1,
        workers=args.workers,
        min_n=3 if language != "chinese" else 1,
        max_n=6 if language != "chinese" else 2,
        seed=args.seed,
        bucket=args.bucket,
        max_final_vocab=args.max_final_vocab,
    )
    print(f"Building fastText vocabulary for {language} from {corpus.path}...", flush=True)
    model.build_vocab(corpus_iterable=corpus)
    print(
        f"Training historical fastText model for {language}: "
        f"vocab={len(model.wv):,}, epochs={args.epochs}...",
        flush=True,
    )
    model.train(corpus_iterable=corpus, total_examples=model.corpus_count, epochs=args.epochs)
    return model


def parse_args() -> argparse.Namespace:
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--raw-root", type=Path, default=PROJECT_ROOT)
    parser.add_argument("--lexicon-dir", type=Path, default=LEXICON_DIR)
    parser.add_argument("--languages", nargs="+", choices=LANGUAGES, default=list(LANGUAGES))
    parser.add_argument("--vector-size", type=int, default=100)
    parser.add_argument("--window", type=int, default=5)
    parser.add_argument("--min-count", type=int, default=8)
    parser.add_argument("--epochs", type=int, default=5)
    parser.add_argument("--workers", type=int, default=4)
    parser.add_argument(
        "--bucket",
        type=int,
        default=200000,
        help="fastText subword bucket size; lower values reduce memory use.",
    )
    parser.add_argument(
        "--max-final-vocab",
        type=int,
        default=50000,
        help="Maximum retained vocabulary size after min-count trimming.",
    )
    parser.add_argument(
        "--limit-docs",
        type=int,
        default=None,
        help="Train on the first N input texts and save a separate limited-run model.",
    )
    parser.add_argument(
        "--overwrite-corpus",
        action="store_true",
        help="Rebuild tokenized corpus files even if cached files exist.",
    )
    parser.add_argument(
        "--prefer-files",
        action="store_true",
        help="Read extracted raw text files instead of raw zip archives.",
    )
    parser.add_argument(
        "--overwrite-model",
        action="store_true",
        help="Retrain and overwrite the selected full-corpus or limited-run model.",
    )
    parser.add_argument("--seed", type=int, default=20260718)
    return parser.parse_args()


def main() -> None:
    args = parse_args()
    args.lexicon_dir.mkdir(parents=True, exist_ok=True)

    # 3. Save full-corpus and limited-run models under separate filenames.
    for language in args.languages:
        suffix = f"_limit{args.limit_docs}" if args.limit_docs is not None else ""
        path = args.lexicon_dir / f"{language}_historical_fasttext{suffix}.model"
        if path.exists() and not args.overwrite_model:
            print(f"Model already exists, skipping {language}: {path}", flush=True)
            continue
        model = train_fasttext_model(args, language)
        model.save(str(path))
        print(f"Saved historical fastText model for {language}: {path}", flush=True)


if __name__ == "__main__":
    main()
