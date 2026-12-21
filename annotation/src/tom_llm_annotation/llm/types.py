from dataclasses import dataclass, field
from typing import Any, Protocol


@dataclass(slots=True)
class LLMResponse:
    text: str
    provider: str
    model: str
    raw: Any | None = None
    usage: dict[str, Any] = field(default_factory=dict)


class LLMClient(Protocol):
    provider: str
    model: str

    def complete(self, prompt: str, *, system: str | None = None, **kwargs: Any) -> LLMResponse:
        """Return a single text completion for an annotation prompt."""
        ...
