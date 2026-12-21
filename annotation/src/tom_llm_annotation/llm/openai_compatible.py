import os
from typing import Any

from tom_llm_annotation.llm.types import LLMResponse


class OpenAICompatibleClient:
    """Adapter for chat-completions APIs compatible with the OpenAI SDK."""

    def __init__(
        self,
        *,
        provider: str,
        model: str,
        api_key_env: str,
        base_url: str | None = None,
        temperature: float = 0,
        timeout: float | None = None,
        max_retries: int | None = None,
    ) -> None:
        self.provider = provider
        self.model = model
        self.temperature = temperature
        self.timeout = timeout

        try:
            from openai import OpenAI
        except ModuleNotFoundError as exc:
            raise ModuleNotFoundError(
                "The openai package is required for OpenAI-compatible providers. "
                "Install dependencies with `pip install -e .` or `pip install -r requirements.txt`."
            ) from exc

        api_key = os.environ.get(api_key_env)
        if not api_key:
            raise RuntimeError(
                f"Missing API key environment variable: {api_key_env}. "
                "Set it in your shell, Colab secrets, or a local .env file before running annotation."
            )
        client_kwargs: dict[str, Any] = {"api_key": api_key}
        if base_url:
            client_kwargs["base_url"] = base_url
        if timeout:
            client_kwargs["timeout"] = timeout
        if max_retries is not None:
            client_kwargs["max_retries"] = max_retries
        self._client = OpenAI(**client_kwargs)

    def complete(self, prompt: str, *, system: str | None = None, **kwargs: Any) -> LLMResponse:
        messages = []
        if system:
            messages.append({"role": "system", "content": system})
        messages.append({"role": "user", "content": prompt})

        response = self._client.chat.completions.create(
            model=kwargs.pop("model", self.model),
            messages=messages,
            temperature=kwargs.pop("temperature", self.temperature),
            **kwargs,
        )
        text = response.choices[0].message.content or ""
        usage = response.usage.model_dump() if getattr(response, "usage", None) else {}
        return LLMResponse(
            text=text,
            provider=self.provider,
            model=self.model,
            raw=response,
            usage=usage,
        )
