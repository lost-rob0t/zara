"""Persisted LLM provider selection for the session runtime.

The gadget writes an explicit user choice here; startup restores it unless a
ZARA_LLM_PROVIDER/ZARA_LLM_MODEL environment override pins the daemon (env >
persisted selection > ``[llm]`` config).
"""

from __future__ import annotations

import datetime
import json
import logging
import os
from pathlib import Path
from typing import Any, Optional

from ..llm import PROVIDER_DEFAULT_MODELS, SUPPORTED_LLM_PROVIDERS

logger = logging.getLogger(__name__)

STORE_FILENAME = "provider_selection.json"


class ProviderSelectionStore:
    """Atomic JSON file holding the last explicit provider/model selection."""

    def __init__(self, path: Path):
        self._path = Path(path)

    def load(self) -> Optional[tuple[str, Optional[str]]]:
        try:
            raw = self._path.read_text(encoding="utf-8")
        except OSError:
            return None
        try:
            document = json.loads(raw)
            provider = document["provider"]
            model = document.get("model")
        except (ValueError, KeyError, TypeError):
            logger.warning("[ProviderSelection] ignoring malformed selection store")
            return None
        if provider not in SUPPORTED_LLM_PROVIDERS:
            logger.warning(
                "[ProviderSelection] ignoring selection for unsupported provider %r",
                provider,
            )
            return None
        if model is not None and (not isinstance(model, str) or not model.strip()):
            model = None
        return provider, model or None

    def save(self, provider: str, model: Optional[str]) -> None:
        if provider not in SUPPORTED_LLM_PROVIDERS:
            raise ValueError(
                "provider must be one of: " + ", ".join(SUPPORTED_LLM_PROVIDERS)
            )
        document: dict[str, Any] = {
            "provider": provider,
            "model": model or None,
            "applied_at": _utc_now(),
        }
        payload = json.dumps(document, sort_keys=True)
        self._path.parent.mkdir(parents=True, exist_ok=True)
        temporary = self._path.with_name(f".{self._path.name}.{os.getpid()}.tmp")
        temporary.write_text(payload, encoding="utf-8")
        os.replace(temporary, self._path)

    def env_override_active(self) -> bool:
        return bool(os.getenv("ZARA_LLM_PROVIDER") or os.getenv("ZARA_LLM_MODEL"))


def _utc_now() -> str:
    return datetime.datetime.now(datetime.timezone.utc).isoformat()


def resolve_selection_model(provider: str, model: Optional[str]) -> Optional[str]:
    """Return the concrete model for display, falling back to the provider default."""
    if model and model.strip():
        return model
    return PROVIDER_DEFAULT_MODELS.get(provider)


__all__ = ["ProviderSelectionStore", "resolve_selection_model"]
