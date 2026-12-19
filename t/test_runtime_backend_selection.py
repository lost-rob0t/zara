from __future__ import annotations

import pytest

from zara.runtime.backend import LangGraphRuntimeBackend, create_runtime_backend
from zara.runtime.prolog_rlm import PrologRLMRuntimeBackend


class FakeConfig:
    def __init__(self, backend: str = "langgraph") -> None:
        self.backend = backend

    def get(self, section: str, key: str, default=None):
        if section == "agent" and key == "backend":
            return self.backend
        return default


def test_runtime_backend_defaults_to_langgraph() -> None:
    backend = create_runtime_backend(FakeConfig())
    assert isinstance(backend, LangGraphRuntimeBackend)


def test_prolog_rlm_backend_selects_real_sidecar() -> None:
    backend = create_runtime_backend(FakeConfig("prolog_rlm"))
    assert isinstance(backend, PrologRLMRuntimeBackend)


def test_prolog_rlm_backend_owns_canonical_context_store(tmp_path) -> None:
    from zara.context import ContextSensitivity
    from zara.principals import PrincipalContext

    backend = create_runtime_backend(FakeConfig("prolog_rlm"))
    context_id = backend.acquire_text_context(
        "body", conversation_id="conv-1", display_name="notes.txt",
        sensitivity=ContextSensitivity.PRIVATE,
    )
    assert context_id.startswith("ctx-")
    assert backend.principal_id == PrincipalContext.local_owner().principal_id
    assert backend.revoke_text_context(context_id, conversation_id="conv-1") is True


def test_unknown_backend_fails_closed() -> None:
    with pytest.raises(ValueError, match="Unsupported agent backend"):
        create_runtime_backend(FakeConfig("unknown"))
