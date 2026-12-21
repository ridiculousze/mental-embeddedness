import json
import re
from typing import Any


_JSON_FENCE_RE = re.compile(r"```(?:json)?\s*(.*?)```", re.IGNORECASE | re.DOTALL)


def _candidate_json_spans(text: str) -> list[str]:
    candidates: list[str] = []

    for match in _JSON_FENCE_RE.finditer(text):
        candidates.append(match.group(1).strip())

    for opener, closer in (("[", "]"), ("{", "}")):
        starts = [index for index, char in enumerate(text) if char == opener]
        for start in starts:
            end = text.rfind(closer)
            while end > start:
                candidates.append(text[start : end + 1].strip())
                end = text.rfind(closer, 0, end)

    return candidates


def parse_json_response(text: str) -> Any:
    """Parse strict JSON, with fallbacks for fenced or prefaced model output."""
    stripped = text.strip()
    try:
        return json.loads(stripped)
    except json.JSONDecodeError as first_error:
        last_error: Exception = first_error

    for candidate in _candidate_json_spans(stripped):
        if not candidate:
            continue
        try:
            return json.loads(candidate)
        except json.JSONDecodeError as error:
            last_error = error

    raise last_error
