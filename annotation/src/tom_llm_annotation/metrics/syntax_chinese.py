"""Measure syntactic complexity in Chinese with LTP."""

from __future__ import annotations

import re
import unicodedata
from importlib import metadata
from typing import Any

from tom_llm_annotation.metrics.syntax_common import chunk_metrics, is_punctuation_token, sentence_metrics


def sanitize_ltp_input(text: str) -> str:
    """Remove non-text Unicode code points that make LTP sentence parsing fail."""
    return "".join(
        character
        for character in text
        if unicodedata.category(character) not in {"Cc", "Cf", "Co", "Cs"}
    )


class ChineseSyntaxProcessor:
    backend = "ltp"

    def __init__(self, model_name: str = "LTP") -> None:
        try:
            from ltp import LTP
        except ModuleNotFoundError as exc:
            raise RuntimeError("LTP is required. Run: pip install ltp==4.2.14") from exc

        self.ltp = LTP()
        self.model_name = model_name
        self.model_version = "runtime-default"
        self.package_version = metadata.version("ltp")

    def metadata(self) -> dict[str, str]:
        return {
            "backend": self.backend,
            "parser_model": self.model_name,
            "parser_model_version": self.model_version,
            "parser_package": "ltp",
            "parser_package_version": self.package_version,
            "parser_input_sanitization": "Removed Unicode Cc, Cf, Co, and Cs code points before LTP.",
        }

    def analyze_chunk(self, text: str) -> dict[str, Any]:
        # Sentence boundaries define independent dependency trees.
        sentences = [sentence.strip() for sentence in re.split(r"(?<=[。!?；])", text) if sentence.strip()]
        rows = []
        for sentence in sentences:
            sentence = sanitize_ltp_input(sentence)
            if not sentence:
                continue
            output = self.ltp.pipeline([sentence], tasks=["cws", "dep"])
            words = list(output.cws[0])
            dependency = output.dep[0]
            heads_1_based = list(dependency["head"] if isinstance(dependency, dict) else dependency.head)
            heads = [None if head == 0 else int(head) - 1 for head in heads_1_based]
            punctuation = [is_punctuation_token(word) for word in words]
            rows.append(sentence_metrics(words, heads, punctuation))
        return chunk_metrics(rows)
