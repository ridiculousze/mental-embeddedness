"""Measure syntactic complexity in English with spaCy."""

from __future__ import annotations

from importlib import metadata
from typing import Any

from tom_llm_annotation.metrics.syntax_common import chunk_metrics, sentence_metrics


class EnglishSyntaxProcessor:
    backend = "spacy"

    def __init__(self, model_name: str) -> None:
        try:
            import spacy
        except ModuleNotFoundError as exc:
            raise RuntimeError("spaCy is required. Run: pip install spacy") from exc

        try:
            self.nlp = spacy.load(model_name, disable=["ner", "textcat"])
        except OSError as exc:
            raise RuntimeError(f"Missing spaCy model {model_name}. Run: python -m spacy download {model_name}") from exc

        self.model_name = model_name
        self.model_version = str(self.nlp.meta.get("version", "unknown"))
        self.package_version = metadata.version("spacy")

    def metadata(self) -> dict[str, str]:
        return {
            "backend": self.backend,
            "parser_model": self.model_name,
            "parser_model_version": self.model_version,
            "parser_package": "spacy",
            "parser_package_version": self.package_version,
        }

    def analyze_chunk(self, text: str) -> dict[str, Any]:
        doc = self.nlp(text)
        rows = []
        for sentence in doc.sents:
            tokens = [token.text for token in sentence]
            sentence_indices = {token.i: index for index, token in enumerate(sentence)}
            heads = [sentence_indices.get(token.head.i) for token in sentence]
            punctuation = [bool(token.is_punct or token.is_space) for token in sentence]
            rows.append(sentence_metrics(tokens, heads, punctuation))
        return chunk_metrics(rows)
