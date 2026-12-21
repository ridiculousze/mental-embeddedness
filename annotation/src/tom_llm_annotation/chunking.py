"""Shared text chunking for annotation and linguistic-metric pipelines."""

from dataclasses import dataclass
from typing import Any


@dataclass(frozen=True)
class TextChunk:
    text: str
    boundary_type: str


def chunk_by_words(text: str, size: int = 500) -> list[str]:
    words = str(text).split()
    return [" ".join(words[i : i + size]) for i in range(0, len(words), size)]


def chunk_by_characters(text: str, size: int = 500) -> list[str]:
    compact = "".join(str(text).split())
    return [compact[i : i + size] for i in range(0, len(compact), size)]


def chunk_by_characters_with_boundaries(text: str, size: int = 500, tolerance: int = 100) -> list[TextChunk]:
    compact = "".join(str(text).split())
    if not compact:
        return []

    chunks: list[TextChunk] = []
    start = 0
    text_len = len(compact)
    boundary_chars = set("。！？；：，、」』》）】〕〉…!?;:,.")

    while start < text_len:
        target_end = min(start + size, text_len)
        if target_end >= text_len:
            remaining = compact[start:].strip()
            if remaining:
                chunks.append(TextChunk(remaining, "document_end"))
            break

        min_pos = max(start + size - tolerance, start + size // 2)
        max_pos = min(start + size + tolerance, text_len - 1)
        split_pos = None

        for pos in range(target_end, max_pos + 1):
            if compact[pos] in boundary_chars:
                split_pos = pos + 1
                break
        if split_pos is None:
            for pos in range(target_end, min_pos - 1, -1):
                if compact[pos] in boundary_chars:
                    split_pos = pos + 1
                    break

        boundary_type = "sentence_boundary" if split_pos is not None else "forced_boundary"
        if split_pos is None:
            split_pos = target_end

        chunk = compact[start:split_pos].strip()
        if chunk:
            chunks.append(TextChunk(chunk, boundary_type))
        start = split_pos

    return chunks


def chunk_by_words_with_boundaries(text: str, size: int = 500, tolerance: int = 100) -> list[TextChunk]:
    words = str(text).split()
    if not words:
        return []

    chunks: list[TextChunk] = []
    start = 0
    total_words = len(words)
    sentence_ends = (".", "!", "?", ";", ":")

    while start < total_words:
        target_end = start + size
        if target_end >= total_words:
            chunks.append(TextChunk(" ".join(words[start:]), "document_end"))
            break

        min_word = max(start + size - tolerance, start + size // 2)
        max_word = min(start + size + tolerance, total_words)
        split_at = None

        for idx in range(target_end, max_word):
            if words[idx].rstrip('\"\'”’)]}»').endswith(sentence_ends):
                split_at = idx + 1
                break
        if split_at is None:
            for idx in range(target_end - 1, min_word - 1, -1):
                if words[idx].rstrip('\"\'”’)]}»').endswith(sentence_ends):
                    split_at = idx + 1
                    break

        boundary_type = "sentence_boundary" if split_at is not None else "forced_boundary"
        if split_at is None:
            split_at = target_end
        chunks.append(TextChunk(" ".join(words[start:split_at]), boundary_type))
        start = split_at

    return chunks


def chunk_records_for_config(text: str, chunking: dict[str, Any]) -> list[TextChunk]:
    unit = chunking.get("unit", "character")
    size = int(chunking.get("size", 500))
    tolerance = int(chunking.get("tolerance", 100))
    if unit == "character":
        return chunk_by_characters_with_boundaries(text, size=size, tolerance=tolerance)
    if unit == "word":
        return chunk_by_words_with_boundaries(text, size=size, tolerance=tolerance)
    raise ValueError(f"Unsupported chunk unit: {unit}")


def chunk_text_for_config(text: str, chunking: dict[str, Any]) -> list[str]:
    """Return the configured annotation chunks as text strings."""
    return [chunk.text for chunk in chunk_records_for_config(text, chunking)]


def chunk_text(text: str, unit: str, size: int) -> list[str]:
    if unit == "word":
        return chunk_by_words(text, size)
    if unit == "character":
        return chunk_by_characters(text, size)
    raise ValueError(f"Unsupported chunk unit: {unit}")
