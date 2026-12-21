from typing import Any

from tom_llm_annotation.llm.openai_compatible import OpenAICompatibleClient
from tom_llm_annotation.llm.types import LLMClient


PROVIDER_DEFAULTS = {
    "deepseek": {
        "api_key_env": "DEEPSEEK_API_KEY",
        "base_url": "https://api.deepseek.com",
    },
    "openai": {
        "api_key_env": "OPENAI_API_KEY",
        "base_url": None,
    },
    "openai_compatible": {
        "api_key_env": "OPENAI_COMPATIBLE_API_KEY",
        "base_url": None,
    },
    "local_openai_compatible": {
        "api_key_env": "LOCAL_OPENAI_COMPATIBLE_API_KEY",
        "base_url": "http://localhost:8000/v1",
    },
}


def build_llm_client(model_config: dict[str, Any]) -> LLMClient:
    provider = model_config.get("provider", "deepseek")
    defaults = PROVIDER_DEFAULTS.get(provider)
    if defaults is None:
        supported = ", ".join(sorted(PROVIDER_DEFAULTS))
        raise ValueError(f"Unsupported model provider: {provider}. Supported: {supported}")

    if provider in {"deepseek", "openai", "openai_compatible", "local_openai_compatible"}:
        return OpenAICompatibleClient(
            provider=provider,
            model=model_config["name"],
            api_key_env=model_config.get("api_key_env", defaults["api_key_env"]),
            base_url=model_config.get("base_url", defaults["base_url"]),
            temperature=model_config.get("temperature", 0),
            timeout=model_config.get("timeout"),
            max_retries=model_config.get("sdk_max_retries"),
        )

    raise AssertionError("unreachable")
