"""Resolve a chat model's input context window from provider metadata.

``[context].max_tokens`` stays the operator override; the model-derived
budget resolves in order:

1. the chat model's own ``profile["max_input_tokens"]`` when the provider
   ships one (OpenAI models do on the pinned versions);
2. provider metadata behind the same lazy seam: OpenAI-compatible
   ``GET {base}/models`` entries (OpenRouter, z.AI coding endpoint) and
   documented GLM input windows, Ollama ``POST /api/show`` model info
   with user-configured ``num_ctx`` honored, and the documented
   Anthropic window table;
3. ``None`` — the caller keeps the static 32000 anchor.

Every network touch is bounded by a short timeout and returns None on
any failure so offline startup stays safe; resolution is cached by the
caller.
"""

from __future__ import annotations

import http.client
import json
import logging
import re
import urllib.request
from typing import Any, Callable, Optional
from urllib.parse import urlsplit

logger = logging.getLogger(__name__)

_FETCH_TIMEOUT_SECONDS = 2.0

Fetch = Callable[..., Any]

# Documented context windows keyed by longest model-name prefix. GLM
# values come from docs.z.ai (GLM-4.5: 128K, GLM-4.6/4.7: 200K, GLM-5
# generation: 1M); the Anthropic values follow the platform.claude.com
# context-window table (1M models listed, everything else 200K).
_GLM_MODEL_WINDOWS = (
    ("glm-4.5", 128_000),
    ("glm-4.6", 200_000),
    ("glm-4.7", 200_000),
    ("glm-5", 1_000_000),
    ("glm-4", 128_000),
)
_ANTHROPIC_MODEL_WINDOWS = (
    ("claude-fable", 1_000_000),
    ("claude-mythos", 1_000_000),
    ("claude-opus-5", 1_000_000),
    ("claude-opus-4-8", 1_000_000),
    ("claude-opus-4-7", 1_000_000),
    ("claude-opus-4-6", 1_000_000),
    ("claude-opus-4", 200_000),
    ("claude-sonnet-5", 1_000_000),
    ("claude-sonnet-4-6", 1_000_000),
    ("claude-sonnet-4", 200_000),
    ("claude-haiku-5", 1_000_000),
    ("claude-haiku", 200_000),
    ("claude-3", 200_000),
    ("claude", 200_000),
)

_NUM_CTX_RE = re.compile(r"^num_ctx\s+(\d+)\s*$", re.MULTILINE)


def resolve_model_context_limit(client: Any, fetch: Fetch | None = None) -> Optional[int]:
    """Return the model's input window, or None when unknown/unreachable."""

    fetch = fetch or _fetch_json
    limit = _profile_limit(client)
    if limit is not None:
        return limit
    model = _model_name(client)
    base_url = getattr(client, "base_url", None)
    if isinstance(base_url, str) and base_url:
        return ollama_context_limit(
            base_url=base_url, model=model, num_ctx=getattr(client, "num_ctx", None), fetch=fetch,
        )
    if isinstance(getattr(client, "anthropic_api_url", None), str):
        return _window_for_model(_ANTHROPIC_MODEL_WINDOWS, model)
    if hasattr(client, "openai_api_base"):
        return openai_compatible_context_limit(
            model=model, api_base=getattr(client, "openai_api_base", None), fetch=fetch,
        )
    return None


def openai_compatible_context_limit(
    *, model: str | None, api_base: str | None, fetch: Fetch,
) -> Optional[int]:
    if isinstance(api_base, str) and api_base and isinstance(model, str) and model:
        window = _endpoint_model_window(api_base.rstrip("/") + "/models", model, fetch)
        if window is not None:
            return window
    return _window_for_model(_GLM_MODEL_WINDOWS, model)


def ollama_context_limit(
    *, base_url: str, model: str | None, num_ctx: Any = None, fetch: Fetch,
) -> Optional[int]:
    if _usable_window(num_ctx):
        return int(num_ctx)
    if not isinstance(model, str) or not model or not isinstance(base_url, str) or not base_url:
        return None
    payload = fetch(base_url.rstrip("/") + "/api/show", method="POST", body={"model": model})
    if not isinstance(payload, dict):
        return None
    return _ollama_payload_window(payload)


def _profile_limit(client: Any) -> Optional[int]:
    profile = getattr(client, "profile", None)
    if not isinstance(profile, dict):
        return None
    limit = profile.get("max_input_tokens")
    return limit if _usable_window(limit) else None


def _model_name(client: Any) -> Optional[str]:
    name = getattr(client, "model_name", None)
    if not isinstance(name, str) or not name:
        name = getattr(client, "model", None)
    return name if isinstance(name, str) and name else None


def _window_for_model(table, model: str | None) -> Optional[int]:
    for candidate in _model_keys(model):
        lowered = candidate.lower()
        best_prefix = ""
        window = None
        for prefix, value in table:
            if lowered.startswith(prefix) and len(prefix) > len(best_prefix) and _usable_window(value):
                best_prefix = prefix
                window = int(value)
        if window is not None:
            return window
    return None


def _model_keys(model: str | None) -> tuple[str, ...]:
    if not isinstance(model, str) or not model:
        return ()
    segment = model.rsplit("/", 1)[-1]
    return (model,) if segment == model else (model, segment)


def _endpoint_model_window(url: str, model: str, fetch: Fetch) -> Optional[int]:
    payload = fetch(url)
    if not isinstance(payload, dict) or not isinstance(payload.get("data"), list):
        return None
    for entry in payload["data"]:
        if not isinstance(entry, dict) or entry.get("id") != model:
            continue
        window = entry.get("context_length")
        return int(window) if _usable_window(window) else None
    return None


def _ollama_payload_window(payload: dict) -> Optional[int]:
    parameters = payload.get("parameters")
    if isinstance(parameters, str):
        match = _NUM_CTX_RE.search(parameters)
        if match is not None:
            return int(match.group(1))
    info = payload.get("model_info")
    if not isinstance(info, dict):
        return None
    for key, value in info.items():
        if key == "context_length" or key.endswith(".context_length"):
            if _usable_window(value):
                return int(value)
    return None


def _usable_window(value: Any) -> bool:
    return not isinstance(value, bool) and isinstance(value, int) and value >= 1


def _fetch_json(url: str, *, method: str = "GET", body: dict | None = None) -> Optional[Any]:
    try:
        data = None if body is None else json.dumps(body).encode("utf-8")
        request = urllib.request.Request(url, data=data, method=method)
        if data is not None:
            request.add_header("Content-Type", "application/json")
        with urllib.request.urlopen(request, timeout=_FETCH_TIMEOUT_SECONDS) as response:
            if getattr(response, "status", 200) != 200:
                return None
            return json.loads(response.read().decode("utf-8"))
    except (http.client.HTTPException, OSError, ValueError) as error:
        logger.warning(
            "[ContextLimit] model metadata unavailable host=%s error=%s",
            urlsplit(url).netloc, type(error).__name__,
        )
        return None
