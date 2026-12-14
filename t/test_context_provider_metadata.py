"""Provider-specific model context resolution.

Follow-up to issue #529 (context budget from the running model): the
model-derived budget was inert for the provider mix Zara actually runs —
ChatOllama, ChatAnthropic, and ChatOpenAI pointed at the z.AI coding
endpoint all ship no ``profile`` on the pinned versions, so every one of
them silently fell back to the static 32000 anchor with the
byte-inflated counter (the exact setup behind the #529 outage). The
budget now resolves provider metadata behind the same lazy seam: the
chat model's ``profile`` stays first, then OpenAI-compatible endpoint
metadata plus documented GLM input windows, Ollama ``/api/show`` model
info (with user-configured ``num_ctx`` honored), and the documented
Anthropic window table. Every network touch is lazy, bounded by a short
timeout, cached for the agent's lifetime, and returns None on any
failure so offline startup stays safe. Explicit ``[context].max_tokens``
still wins as the operator override; unknown models keep 32000. No test
here ever touches the network.
"""

from __future__ import annotations

import io
import urllib.error
import urllib.request

import pytest
from langchain_core.messages import HumanMessage

from zara.agent import AgentManager
from zara.agent.context import ContextBudgetError, ContextConfig, ContextManager
from zara.agent.model_limits import (
    openai_compatible_context_limit,
    ollama_context_limit,
    resolve_model_context_limit,
)


def _forbidden_fetch(url, **_kwargs):
    raise AssertionError(f"unexpected network fetch: {url}")


class _OllamaClient:
    def __init__(self, model="qwen3:0.6b", base_url="http://localhost:11434", num_ctx=None):
        self.model = model
        self.base_url = base_url
        self.num_ctx = num_ctx


class _OpenAICompatClient:
    def __init__(self, model="mystery-model", api_base=None):
        self.model_name = model
        self.openai_api_base = api_base


class _AnthropicClient:
    def __init__(self, model="claude-3-5-sonnet-20241022"):
        self.model = model
        self.anthropic_api_url = "https://api.anthropic.com"


class _ProfileClient:
    def __init__(self, profile, wrapped=None):
        self.profile = profile
        if wrapped is not None:
            self.__dict__.update(wrapped.__dict__)


def _show_payload(**overrides):
    payload = {
        "model_info": {
            "general.architecture": "qwen3",
            "qwen3.context_length": 40960,
        },
        "parameters": "top_p 0.95\ntemperature 0.6",
    }
    payload.update(overrides)
    return payload


# Static documented windows (GLM: docs.z.ai; Anthropic: platform.claude.com).


@pytest.mark.parametrize(
    ("model", "window"),
    [
        ("glm-4.5", 128000),
        ("glm-4.5-air", 128000),
        ("glm-4.6", 200000),
        ("glm-4.7", 200000),
        ("glm-5.4", 1000000),
        ("glm-5.3-flash", 1000000),
        ("glm-4-plus", 128000),
        ("z-ai/glm-4.6", 200000),
    ],
)
def test_glm_documented_windows_resolve_by_longest_prefix(model, window):
    assert (
        openai_compatible_context_limit(model=model, api_base=None, fetch=_forbidden_fetch)
        == window
    )


@pytest.mark.parametrize("model", ["glm-2", "gpt-4o", "mistral-7b", ""])
def test_openai_compatible_models_without_documented_window_stay_unresolved(model):
    assert (
        openai_compatible_context_limit(model=model, api_base=None, fetch=_forbidden_fetch)
        is None
    )


@pytest.mark.parametrize(
    ("model", "window"),
    [
        ("claude-3-5-sonnet-20241022", 200000),
        ("claude-opus-4-1", 200000),
        ("claude-opus-4-6", 1000000),
        ("claude-sonnet-4-5", 200000),
        ("claude-sonnet-4-6", 1000000),
        ("claude-haiku-4-5", 200000),
        ("claude-haiku-5-5", 1000000),
        ("claude-fable-5", 1000000),
    ],
)
def test_anthropic_documented_windows_resolve_by_longest_prefix(model, window):
    assert resolve_model_context_limit(_AnthropicClient(model), fetch=_forbidden_fetch) == window


# Provider dispatch on the client instance.


def test_profile_takes_precedence_over_provider_metadata():
    client = _ProfileClient({"max_input_tokens": 777}, wrapped=_OllamaClient(num_ctx=4096))
    assert resolve_model_context_limit(client, fetch=_forbidden_fetch) == 777


def test_ollama_client_dispatches_to_show_endpoint():
    seen = {}

    def fetch(url, **kwargs):
        seen.update(url=url, **kwargs)
        return _show_payload()

    client = _OllamaClient(model="qwen3:0.6b", base_url="http://localhost:11434/")
    assert resolve_model_context_limit(client, fetch=fetch) == 40960
    assert seen["url"] == "http://localhost:11434/api/show"
    assert seen["method"] == "POST"
    assert seen["body"] == {"model": "qwen3:0.6b"}


def test_openai_compatible_client_dispatches_to_models_endpoint():
    seen = {}

    def fetch(url, **kwargs):
        seen.update(url=url, **kwargs)
        return {"data": [{"id": "mystery-model", "context_length": 65536}]}

    client = _OpenAICompatClient(model="mystery-model", api_base="https://api.z.ai/api/coding/paas/v4")
    assert resolve_model_context_limit(client, fetch=fetch) == 65536
    assert seen["url"] == "https://api.z.ai/api/coding/paas/v4/models"


def test_client_without_provider_markers_stays_unresolved():
    class _Opaque:
        pass

    assert resolve_model_context_limit(_Opaque(), fetch=_forbidden_fetch) is None


def test_missing_client_stays_unresolved():
    assert resolve_model_context_limit(None, fetch=_forbidden_fetch) is None


def test_default_endpoint_never_fetches():
    client = _OpenAICompatClient(model="mystery-model", api_base=None)
    assert resolve_model_context_limit(client, fetch=_forbidden_fetch) is None


# OpenAI-compatible endpoint metadata.


def test_endpoint_models_entry_window_is_used():
    payload = {"data": [{"id": "other", "context_length": 1}, {"id": "mystery-model", "context_length": 65536}]}
    assert (
        openai_compatible_context_limit(
            model="mystery-model", api_base="https://openrouter.ai/api/v1", fetch=lambda url: payload
        )
        == 65536
    )


def test_endpoint_entry_without_window_falls_back_to_glm_table():
    payload = {"data": [{"id": "glm-4.6"}]}
    assert (
        openai_compatible_context_limit(
            model="glm-4.6", api_base="https://api.z.ai/api/coding/paas/v4", fetch=lambda url: payload
        )
        == 200000
    )


def test_endpoint_fetch_failure_falls_back_to_glm_table():
    assert (
        openai_compatible_context_limit(
            model="glm-5.4", api_base="https://api.z.ai/api/coding/paas/v4", fetch=lambda url: None
        )
        == 1000000
    )


def test_endpoint_payload_must_be_a_model_list():
    for payload in [None, {}, {"data": "nope"}, {"data": [None, 3]}]:
        assert (
            openai_compatible_context_limit(
                model="mystery-model",
                api_base="https://openrouter.ai/api/v1",
                fetch=lambda payload=payload: payload,
            )
            is None
        )


def test_endpoint_entry_without_usable_window_is_not_a_budget():
    payload = {"data": [{"id": "mystery-model", "context_length": 0}, {"id": "mystery-model", "context_length": True}]}
    assert (
        openai_compatible_context_limit(
            model="mystery-model", api_base="https://openrouter.ai/api/v1", fetch=lambda url: payload
        )
        is None
    )


# Ollama model metadata.


def test_instance_num_ctx_wins_without_network():
    client = _OllamaClient(num_ctx=8192)
    assert resolve_model_context_limit(client, fetch=_forbidden_fetch) == 8192


def test_show_parameters_num_ctx_beats_model_info_window():
    payload = _show_payload(parameters="stop <|im_end|>\nnum_ctx 8192\ntemperature 0.6")
    assert (
        ollama_context_limit(
            base_url="http://localhost:11434", model="qwen3:0.6b",
            num_ctx=None, fetch=lambda url, **_kwargs: payload,
        )
        == 8192
    )


def test_show_model_info_window_is_used():
    assert (
        ollama_context_limit(
            base_url="http://localhost:11434", model="qwen3:0.6b",
            num_ctx=None, fetch=lambda url, **_kwargs: _show_payload(),
        )
        == 40960
    )


def test_show_plain_context_length_key_is_supported():
    payload = _show_payload(model_info={"context_length": 2048})
    assert (
        ollama_context_limit(
            base_url="http://localhost:11434", model="qwen3:0.6b",
            num_ctx=None, fetch=lambda url, **_kwargs: payload,
        )
        == 2048
    )


def test_show_failures_stay_unresolved():
    base = "http://localhost:11434"
    for payload in [None, {"model_info": None}, {"model_info": {}}, {"model_info": {"qwen3.context_length": "big"}}]:
        assert (
            ollama_context_limit(
                base_url=base, model="qwen3:0.6b",
                num_ctx=None, fetch=lambda payload=payload, **_kwargs: payload,
            )
            is None
        )


def test_ollama_instance_number_context_rejects_non_positive_values():
    for num_ctx in [0, -4, True, "8192"]:
        seen = []
        client = _OllamaClient(num_ctx=num_ctx)
        limit = resolve_model_context_limit(
            client, fetch=lambda url, **_kwargs: seen.append(url) or _show_payload()
        )
        assert limit == 40960
        assert seen == ["http://localhost:11434/api/show"]


# Real transport: bounded, JSON, and None on any failure (urllib patched).


class _FakeResponse(io.BytesIO):
    status = 200

    def __enter__(self):
        return self

    def __exit__(self, *_exc):
        return False


def _patch_urlopen(monkeypatch, handler):
    seen = []

    def urlopen(request, timeout=None):
        seen.append((getattr(request, "full_url", request), request.get_method(), timeout))
        return handler(request)

    monkeypatch.setattr(urllib.request, "urlopen", urlopen)
    return seen


def test_fetch_json_posts_a_json_body_and_parses_the_response(monkeypatch):
    seen = _patch_urlopen(monkeypatch, lambda request: _FakeResponse(b'{"ok": true}'))
    from zara.agent.model_limits import _fetch_json

    assert _fetch_json("http://localhost:11434/api/show", method="POST", body={"model": "m"}) == {"ok": True}
    url, method, timeout = seen[0]
    assert url == "http://localhost:11434/api/show"
    assert method == "POST"
    assert timeout <= 5.0


def test_fetch_json_survives_transport_failures(monkeypatch):
    from zara.agent.model_limits import _fetch_json

    def http_error(_request):
        raise urllib.error.HTTPError("http://localhost/api/show", 404, "missing", None, io.BytesIO(b""))

    def timeout(_request):
        raise TimeoutError("slow endpoint")

    def garbage(_request):
        return _FakeResponse(b"<html>not json</html>")

    def server_error(_request):
        response = _FakeResponse(b"")
        response.status = 503
        return response

    for handler in [http_error, timeout, garbage, server_error]:
        _patch_urlopen(monkeypatch, handler)
        assert _fetch_json("http://localhost:11434/api/show") is None


def test_fetch_json_never_raises_on_socket_errors(monkeypatch):
    from zara.agent.model_limits import _fetch_json

    def refused(_request):
        raise ConnectionRefusedError("offline")

    _patch_urlopen(monkeypatch, refused)
    assert _fetch_json("http://localhost:11434/api/show") is None
