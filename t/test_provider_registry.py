"""Generic provider registry consumption through PrologEngine.

Forgejo #621 slice 1: one fact surface for every provider family in
kb/config.pl with resolution in modules/provider_registry.pl, a legacy
llm_provider/1 projection shim, and Python consumption through
PrologEngine (never raw pyswip).
"""

import os

os.environ.setdefault("QT_QPA_PLATFORM", "offscreen")

from pathlib import Path
from typing import List, Optional

import pytest

from zara.prolog_engine import PrologEngine, _prolog_atom

REPO_ROOT = Path(__file__).resolve().parent.parent
CONFIG_PL = REPO_ROOT / "kb" / "config.pl"


def engine() -> PrologEngine:
    return PrologEngine(REPO_ROOT / "main.pl")


RESET_GOAL = (
    "retractall(kb_config:provider(_, _)), "
    "retractall(kb_config:provider_model(_, _)), "
    "retractall(kb_config:provider_endpoint(_, _)), "
    "retractall(kb_config:provider_models_allowlist(_, _)), "
    "retractall(kb_config:llm_provider(_)), "
    "retractall(kb_config:llm_model(_)), "
    "retractall(kb_config:llm_endpoint(_))"
)


def reset_provider_registry(eng: PrologEngine) -> None:
    # PySWIP is one process-wide runtime: asserted clauses persist across
    # engine instances, and operator config loaded during main.pl boot may
    # differ per host. Retract the registry and legacy provider facts, then
    # re-consult the packaged defaults for a deterministic base state.
    eng.query_all(RESET_GOAL)
    eng.consult(CONFIG_PL)


@pytest.fixture
def registry() -> PrologEngine:
    eng = engine()
    reset_provider_registry(eng)
    yield eng
    reset_provider_registry(eng)


def resolved_provider(eng: PrologEngine, family: str) -> Optional[str]:
    result = eng.query_once(
        f"provider_registry:resolved_provider({_prolog_atom(family)}, Id)"
    )
    return str(result["Id"]) if result else None


def assert_text_list(value: object, expected: List[str]) -> None:
    assert isinstance(value, list)
    assert [str(item) for item in value] == expected


def test_packaged_generic_defaults_resolve_through_engine(
    registry: PrologEngine,
) -> None:
    assert resolved_provider(registry, "image") == "gpt"
    assert resolved_provider(registry, "tts") == "llamacpp"
    assert resolved_provider(registry, "stt") == "faster-whisper"
    assert resolved_provider(registry, "search") == "brave"


def test_unknown_family_returns_none_cleanly(registry: PrologEngine) -> None:
    assert resolved_provider(registry, "nosuchfamily") is None
    assert (
        registry.query_once(
            "provider_registry:resolved_provider_model(nosuchfamily, M)"
        )
        is None
    )


def test_packaged_llm_default_resolves_through_legacy_shim(
    registry: PrologEngine,
) -> None:
    assert resolved_provider(registry, "llm") == "ollama"


def test_legacy_llm_override_projects_through_engine(
    registry: PrologEngine,
) -> None:
    registry.query_all(
        "retractall(kb_config:llm_provider(_)), "
        "assertz(kb_config:llm_provider(openai))"
    )
    assert resolved_provider(registry, "llm") == "openai"
    # The legacy consumer surface still answers for itself.
    row = registry.query_once("kb_config:llm_provider(P)")
    assert row is not None and str(row["P"]) == "openai"


def test_generic_fact_wins_over_legacy_through_engine(
    registry: PrologEngine,
) -> None:
    registry.query_all(
        "retractall(kb_config:llm_provider(_)), "
        "assertz(kb_config:llm_provider(openrouter)), "
        "assertz(kb_config:provider(family(llm), id(anthropic)))"
    )
    assert resolved_provider(registry, "llm") == "anthropic"


def test_first_clause_wins_through_engine(registry: PrologEngine) -> None:
    registry.query_all(
        "assertz(kb_config:provider(family(embeddings), id(openai))), "
        "assertz(kb_config:provider(family(embeddings), id(ollama)))"
    )
    assert resolved_provider(registry, "embeddings") == "openai"


def test_get_provider_convenience(registry: PrologEngine) -> None:
    assert registry.get_provider("image") == "gpt"
    assert registry.get_provider("nosuchfamily") is None


def test_full_surface_end_to_end(registry: PrologEngine) -> None:
    registry.query_all(
        "assertz(kb_config:provider_model(family(image), 'gpt-image-1')), "
        "assertz(kb_config:provider_endpoint("
        "family(image), 'https://image.example.test/v1')), "
        "assertz(kb_config:provider_models_allowlist("
        "family(image), ['gpt-image-1', 'gpt-image-2']))"
    )
    model = registry.query_once(
        "provider_registry:resolved_provider_model(image, M)"
    )
    assert model is not None and str(model["M"]) == "gpt-image-1"
    endpoint = registry.query_once(
        "provider_registry:resolved_provider_endpoint(image, E)"
    )
    assert endpoint is not None and str(endpoint["E"]) == (
        "https://image.example.test/v1"
    )
    allowlist = registry.query_once(
        "provider_registry:resolved_provider_models_allowlist(image, A)"
    )
    assert allowlist is not None
    assert_text_list(allowlist["A"], ["gpt-image-1", "gpt-image-2"])
