"""BGE-M3 mental-versus-physical semantic similarity metrics."""

from __future__ import annotations

from dataclasses import dataclass
from typing import Any

import numpy as np

from tom_llm_annotation.metrics.mental_physical_seeds import THEORY_SEEDS


LEXICON_VERSION = "shared-theory-seeds-v1"
METRIC_DEFINITION_VERSION = "bge-m3-psychophysical-v1"
DEFAULT_MODEL_NAME = "BAAI/bge-m3"

THEORY_SEED_LEXICONS = {
    language: {
        "mental_verbs": fields["mental"],
        "physical_verbs": fields["physical_action"],
        "physical_descriptors": fields["physical_description"],
    }
    for language, fields in THEORY_SEEDS.items()
}


def require_flag_embedding():
    try:
        from FlagEmbedding import BGEM3FlagModel
    except ModuleNotFoundError as exc:
        raise RuntimeError(
            "FlagEmbedding is required for BGE-M3 psychophysical intensity. "
            "Install it with pip install FlagEmbedding."
        ) from exc
    return BGEM3FlagModel


def l2_normalize(matrix: np.ndarray) -> np.ndarray:
    matrix = np.asarray(matrix, dtype=np.float32)
    if matrix.ndim == 1:
        matrix = matrix.reshape(1, -1)
    norms = np.linalg.norm(matrix, axis=1, keepdims=True)
    norms[norms == 0] = 1.0
    return matrix / norms


@dataclass
class PsychophysicalScores:
    mental_similarity: float | None
    physical_verb_similarity: float | None
    physical_descriptor_similarity: float | None

    def as_dict(self) -> dict[str, float | None]:
        return {
            "mental_similarity": self.mental_similarity,
            "physical_verb_similarity": self.physical_verb_similarity,
            "physical_descriptor_similarity": self.physical_descriptor_similarity,
        }


class BGEPsychophysicalScorer:
    def __init__(
        self,
        *,
        language: str,
        model_name: str = DEFAULT_MODEL_NAME,
        lexicon_version: str = LEXICON_VERSION,
        use_fp16: bool = True,
        max_length: int = 8192,
        batch_size: int = 12,
    ) -> None:
        if lexicon_version != LEXICON_VERSION:
            raise ValueError(f"Unsupported psychophysical lexicon version: {lexicon_version}")
        if language not in THEORY_SEED_LEXICONS:
            raise ValueError(f"Unsupported psychophysical lexicon language: {language}")
        self.language = language
        self.model_name = model_name
        self.lexicon_version = lexicon_version
        self.use_fp16 = use_fp16
        self.max_length = max_length
        self.batch_size = batch_size
        self.lexicon = THEORY_SEED_LEXICONS[language]
        model_cls = require_flag_embedding()
        self.model = model_cls(model_name, use_fp16=use_fp16)
        self.seed_embeddings = self._embed_seed_lexicon()

    def metadata(self) -> dict[str, Any]:
        return {
            "psychophysical_backend": "FlagEmbedding",
            "embedding_model": self.model_name,
            "embedding_model_max_length": self.max_length,
            "embedding_batch_size": self.batch_size,
            "embedding_use_fp16": self.use_fp16,
            "metric_definition_version": METRIC_DEFINITION_VERSION,
            "lexicon_version": self.lexicon_version,
            "lexicon_language": self.language,
            "n_mental_terms": len(self.lexicon["mental_verbs"]),
            "n_physical_verb_terms": len(self.lexicon["physical_verbs"]),
            "n_physical_descriptor_terms": len(self.lexicon["physical_descriptors"]),
        }

    def _encode_dense(self, texts: list[str]) -> np.ndarray:
        if not texts:
            return np.empty((0, 0), dtype=np.float32)
        output = self.model.encode(
            texts,
            batch_size=self.batch_size,
            max_length=self.max_length,
            return_dense=True,
            return_sparse=False,
            return_colbert_vecs=False,
        )
        dense = output["dense_vecs"] if isinstance(output, dict) else output
        return l2_normalize(np.asarray(dense, dtype=np.float32))

    def _embed_seed_lexicon(self) -> dict[str, np.ndarray]:
        seeds = {
            "mental": self.lexicon["mental_verbs"],
            "physical_verb": self.lexicon["physical_verbs"],
            "physical_descriptor": self.lexicon["physical_descriptors"],
        }
        embeddings = {name: self._encode_dense(words) for name, words in seeds.items()}
        return embeddings

    def score_embeddings(self, chunk_embeddings: np.ndarray) -> list[PsychophysicalScores]:
        chunk_embeddings = l2_normalize(chunk_embeddings)
        rows = []
        for embedding in chunk_embeddings:
            mental = float((self.seed_embeddings["mental"] @ embedding).mean())
            physical_verb = float((self.seed_embeddings["physical_verb"] @ embedding).mean())
            physical_descriptor = float((self.seed_embeddings["physical_descriptor"] @ embedding).mean())
            rows.append(
                PsychophysicalScores(
                    mental_similarity=mental,
                    physical_verb_similarity=physical_verb,
                    physical_descriptor_similarity=physical_descriptor,
                )
            )
        return rows

    def score_texts(self, texts: list[str]) -> list[PsychophysicalScores]:
        embeddings = self._encode_dense(texts)
        return self.score_embeddings(embeddings)


def weighted_mean(values: list[float | None], weights: list[float]) -> float | None:
    numeric = [(float(value), float(weight)) for value, weight in zip(values, weights) if value is not None and weight > 0]
    if not numeric:
        return None
    total_weight = sum(weight for _, weight in numeric)
    if total_weight == 0:
        return None
    return float(sum(value * weight for value, weight in numeric) / total_weight)


def aggregate_chapter_scores(rows: list[dict[str, Any]]) -> dict[str, Any]:
    first = rows[0]
    ok_rows = [row for row in rows if row.get("parse_status") == "ok"]
    weights = [float(row.get("chunk_length") or 0) for row in ok_rows]
    return {
        "language": first.get("language"),
        "batch_id": first.get("batch_id"),
        "sample_id": first.get("sample_id"),
        "filename": first.get("filename"),
        "source": first.get("source"),
        "relative_path": first.get("relative_path"),
        "psychophysical_backend": first.get("psychophysical_backend"),
        "embedding_model": first.get("embedding_model"),
        "metric_definition_version": first.get("metric_definition_version"),
        "lexicon_version": first.get("lexicon_version"),
        "lexicon_language": first.get("lexicon_language"),
        "n_chunks_expected": int(first.get("num_chunks") or len(rows)),
        "n_chunks_ok": len(ok_rows),
        "n_chunks_error": len(rows) - len(ok_rows),
        "n_forced_boundary_chunks": sum(row.get("chunk_boundary_type") == "forced_boundary" for row in rows),
        "chapter_mental_similarity": weighted_mean([row.get("mental_similarity") for row in ok_rows], weights),
        "chapter_physical_verb_similarity": weighted_mean([row.get("physical_verb_similarity") for row in ok_rows], weights),
        "chapter_physical_descriptor_similarity": weighted_mean([row.get("physical_descriptor_similarity") for row in ok_rows], weights),
        "parse_status": "ok" if len(ok_rows) == len(rows) else ("partial" if ok_rows else "error"),
    }
