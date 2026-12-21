"""Calculate and aggregate syntactic complexity measures across languages."""

from __future__ import annotations

from collections.abc import Iterable
from typing import Any

METRIC_DEFINITION_VERSION = "syntax-preregistered-v1-word-mdd-no-punct"


def is_punctuation_token(token: str) -> bool:
    return bool(token) and all(not character.isalnum() and not character.isspace() for character in token)


def sentence_metrics(tokens: list[str], heads: list[int | None], punctuation: list[bool]) -> dict[str, float | int | None]:
    """Calculate syntactic complexity for one dependency-parsed sentence.

    `heads` uses zero-based token indices. A root is represented by its own index
    or `None`. Mean dependency distance excludes punctuation from both the
    dependency links and the word positions. Tree depth includes all tokens.
    """
    if not (len(tokens) == len(heads) == len(punctuation)):
        raise ValueError("tokens, heads, and punctuation must have equal length")

    token_count = len(tokens)
    word_indices = [index for index in range(token_count) if not punctuation[index]]
    word_positions = {index: position for position, index in enumerate(word_indices)}

    dependency_distances: list[int] = []
    for index in word_indices:
        head = heads[index]
        if head is None or head == index or head not in word_positions:
            continue
        dependency_distances.append(abs(word_positions[index] - word_positions[head]))

    def depth(index: int, visiting: set[int]) -> int:
        if index in visiting:
            return 0
        head = heads[index]
        if head is None or head == index or head < 0 or head >= token_count:
            return 1
        visiting.add(index)
        value = depth(head, visiting) + 1
        visiting.remove(index)
        return value

    depths = [depth(index, set()) for index in range(token_count)]
    return {
        "num_words": len(word_indices),
        "mean_dependency_distance": (sum(dependency_distances) / len(dependency_distances)) if dependency_distances else 0.0,
        "max_tree_depth": max(depths) if depths else 0,
        "dependency_distance_sum": sum(dependency_distances),
        "n_dependency_edges": len(dependency_distances),
    }


def chunk_metrics(sentence_results: Iterable[dict[str, float | int | None]]) -> dict[str, float | int | None]:
    """Aggregate sentence metrics into chunk-level summaries."""
    rows = list(sentence_results)
    if not rows:
        return {
            "num_sentences": 0,
            "num_words": 0,
            "avg_sentence_length": None,
            "mean_dependency_distance": None,
            "max_tree_depth": None,
            "dependency_distance_sum": 0,
            "n_dependency_edges": 0,
        }

    num_sentences = len(rows)
    num_words = sum(int(row["num_words"] or 0) for row in rows)
    mdds = [float(row["mean_dependency_distance"]) for row in rows if row["mean_dependency_distance"] is not None]
    max_depths = [float(row["max_tree_depth"]) for row in rows if row["max_tree_depth"] is not None]
    return {
        "num_sentences": num_sentences,
        "num_words": num_words,
        "avg_sentence_length": (num_words / num_sentences) if num_sentences else None,
        "mean_dependency_distance": (sum(mdds) / len(mdds)) if mdds else None,
        "max_tree_depth": max(max_depths) if max_depths else None,
        "dependency_distance_sum": sum(int(row["dependency_distance_sum"] or 0) for row in rows),
        "n_dependency_edges": sum(int(row["n_dependency_edges"] or 0) for row in rows),
    }


def aggregate_chapter_metrics(chunk_rows: list[dict[str, Any]]) -> dict[str, Any]:
    """Average each metric across successfully parsed chunks, giving each equal weight."""
    if not chunk_rows:
        raise ValueError("Cannot aggregate an empty chapter")

    first = chunk_rows[0]
    ok_rows = [row for row in chunk_rows if row.get("parse_status") == "ok"]
    metric_names = ["mean_dependency_distance", "max_tree_depth", "avg_sentence_length"]

    result = {
        "language": first.get("language"),
        "batch_id": first.get("batch_id"),
        "sample_id": first.get("sample_id"),
        "filename": first.get("filename"),
        "source": first.get("source"),
        "relative_path": first.get("relative_path"),
        "backend": first.get("backend"),
        "parser_model": first.get("parser_model"),
        "parser_model_version": first.get("parser_model_version"),
        "metric_definition_version": first.get("metric_definition_version"),
        "n_chunks_expected": int(first.get("num_chunks") or len(chunk_rows)),
        "n_chunks_ok": len(ok_rows),
        "n_chunks_error": len(chunk_rows) - len(ok_rows),
        "n_forced_boundary_chunks": sum(row.get("chunk_boundary_type") == "forced_boundary" for row in chunk_rows),
        "total_sentences": sum(int(row.get("num_sentences") or 0) for row in ok_rows),
        "total_words": sum(int(row.get("num_words") or 0) for row in ok_rows),
        "total_dependency_edges": sum(int(row.get("n_dependency_edges") or 0) for row in ok_rows),
        "dependency_distance_sum": sum(int(row.get("dependency_distance_sum") or 0) for row in ok_rows),
        "parse_status": "ok" if len(ok_rows) == len(chunk_rows) else ("partial" if ok_rows else "error"),
    }

    for metric_name in metric_names:
        values = [float(row[metric_name]) for row in ok_rows if row.get(metric_name) is not None]
        result[metric_name] = (sum(values) / len(values)) if values else None

    return result
