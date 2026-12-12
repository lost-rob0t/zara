"""KB model catalog: seeded multi-provider rows, validated idempotent mutation.

Forgejo #432 (epic #396 slice 1): kb/models.pl owns the shared model catalog
as a Prolog KB fact set with a runtime registration API for Python and UI
layers. Default model resolution stays untouched in this slice; the catalog
is additive authority.
"""

import os

os.environ.setdefault("QT_QPA_PLATFORM", "offscreen")

from pathlib import Path

import pytest

from zara.prolog_engine import (
    PrologEngine,
    PrologQueryError,
    _prolog_atom,
    _prolog_string,
)

REPO_ROOT = Path(__file__).resolve().parent.parent
MODELS_PL = REPO_ROOT / "kb" / "models.pl"

PROVIDER_KINDS = {"ollama", "openai", "anthropic", "openrouter", "z_ai_coding_plan"}
TAG_VOCABULARY = {"preset", "default", "fallback", "android", "bench"}
MAX_MODEL_ID_LENGTH = 128

SEEDS = {
    "ollama": {
        "llama3.2:latest": {"preset", "default"},
        "llama3": {"preset", "fallback"},
        "mistral": {"preset"},
    },
    "openai": {
        "gpt-4": {"preset", "fallback"},
        "gpt-4o": {"preset"},
        "gpt-4o-mini": {"preset", "fallback"},
        "glm-4.6": {"preset"},
    },
    "anthropic": {
        "claude-sonnet-4-20250514": {"preset", "default", "fallback"},
        "claude-3-5-sonnet-20241022": {"preset", "fallback"},
        "claude-opus-4-5-20251101": {"preset"},
    },
    "openrouter": {
        "anthropic/claude-sonnet-4.5": {"preset", "default"},
        "openai/gpt-4o-mini": {"preset"},
        "z-ai/glm-4.6": {"preset"},
        "deepseek/deepseek-chat": {"preset"},
        "openrouter/free": {"fallback"},
    },
    "z_ai_coding_plan": {
        "glm-4.6": {"android", "default"},
    },
}


def engine() -> PrologEngine:
    return PrologEngine(REPO_ROOT / "main.pl")


def _reset_catalog(eng: PrologEngine) -> None:
    # PySWIP is one process-wide runtime: mutations persist across engine
    # instances and re-consulting the packaged file does not retract dynamic
    # facts. Retract the whole catalog, then re-consult to restore the seeds.
    eng.query_all(
        "retractall(kb_models:model_provider(_, _)), "
        "retractall(kb_models:model_entry(_, _, _)), "
        "retractall(kb_models:provider_kind(_))"
    )
    eng.consult(MODELS_PL)


@pytest.fixture
def catalog() -> PrologEngine:
    eng = engine()
    _reset_catalog(eng)
    yield eng
    _reset_catalog(eng)


def catalog_rows(eng: PrologEngine) -> set:
    rows = eng.query_all("kb_models:model_entry(K, M, T)")
    return {
        (str(row["K"]), str(row["M"]), frozenset(str(tag) for tag in row["T"]))
        for row in rows
    }


def flat_rows(eng: PrologEngine) -> set:
    rows = eng.query_all("kb_models:model_provider(M, K)")
    return {(str(row["M"]), str(row["K"])) for row in rows}


def register_goal(kind: str, model_id: str, tags=None) -> str:
    if tags is None:
        return f"kb_models:model_register({_prolog_atom(kind)}, {_prolog_atom(model_id)})"
    tag_atoms = ", ".join(_prolog_atom(tag) for tag in tags)
    return (
        f"kb_models:model_register({_prolog_atom(kind)}, "
        f"{_prolog_atom(model_id)}, [{tag_atoms}])"
    )


def test_catalog_boots_alongside_kb_config(catalog: PrologEngine) -> None:
    rows = catalog.query_all("kb_models:model_entry(_, _, _)")
    assert rows, "the seeded catalog must not be empty"
    provider = catalog.query_once("kb_config:llm_provider(P)")
    assert provider is not None
    assert provider["P"] in PROVIDER_KINDS
    model = catalog.query_once("kb_config:llm_model(M)")
    assert model is not None
    assert model["M"]


def test_seed_rows_present_with_origin_tags(catalog: PrologEngine) -> None:
    expected_count = sum(len(models) for models in SEEDS.values())
    assert len(catalog_rows(catalog)) == expected_count
    for kind, models in SEEDS.items():
        for model_id, tags in models.items():
            row = catalog.query_once(
                f"kb_models:model_entry({_prolog_atom(kind)}, {_prolog_atom(model_id)}, T)"
            )
            assert row is not None, f"{kind}/{model_id} is missing from the catalog"
            assert set(str(tag) for tag in row["T"]) == tags


def test_seeded_provider_kinds_enumerate(catalog: PrologEngine) -> None:
    kinds = {
        str(row["K"])
        for row in catalog.query_all("kb_models:known_provider_kind(K)")
    }
    assert kinds == PROVIDER_KINDS


def test_every_catalog_row_is_well_formed(catalog: PrologEngine) -> None:
    for kind, model_id, tags in catalog_rows(catalog):
        assert kind in PROVIDER_KINDS, (kind, model_id)
        assert model_id, (kind, model_id)
        assert tags <= TAG_VOCABULARY, (kind, model_id, tags)


def test_flat_lookup_matches_catalog_rows(catalog: PrologEngine) -> None:
    from_catalog = {(model_id, kind) for kind, model_id, _ in catalog_rows(catalog)}
    assert flat_rows(catalog) == from_catalog


def test_models_helper_lists_provider_models(catalog: PrologEngine) -> None:
    rows = catalog.query_all("kb_models:model_models(openai, Ms)")
    assert len(rows) == 1
    models = [str(model) for model in rows[0]["Ms"]]
    expected = set(SEEDS["openai"])
    assert set(models) == expected
    assert models == sorted(models)


def test_registration_happy_path(catalog: PrologEngine) -> None:
    goal = register_goal("openai", "probe-model", ["preset", "bench"])
    assert catalog.query_once(goal) is not None
    row = catalog.query_once("kb_models:model_entry(openai, 'probe-model', T)")
    assert row is not None
    assert set(str(tag) for tag in row["T"]) == {"preset", "bench"}
    assert catalog.query_once("kb_models:model_provider('probe-model', openai)") is not None
    rows = catalog.query_all("kb_models:model_models(openai, Ms)")
    models = {str(model) for model in rows[0]["Ms"]}
    assert "probe-model" in models


def test_register_without_tags_defaults_to_preset(catalog: PrologEngine) -> None:
    assert catalog.query_once(register_goal("ollama", "probe-default")) is not None
    row = catalog.query_once("kb_models:model_entry(ollama, 'probe-default', T)")
    assert row is not None
    assert set(str(tag) for tag in row["T"]) == {"preset"}


def test_register_accepts_empty_tag_list(catalog: PrologEngine) -> None:
    assert catalog.query_once("kb_models:model_register(openai, 'probe-no-tags', [])") is not None
    row = catalog.query_once("kb_models:model_entry(openai, 'probe-no-tags', T)")
    assert row is not None
    assert [str(tag) for tag in row["T"]] == []
    assert catalog.query_once("kb_models:model_provider('probe-no-tags', openai)") is not None
    assert catalog.query_once("kb_models:model_unregister(openai, 'probe-no-tags')") is not None
    assert catalog.query_once("kb_models:model_entry(openai, 'probe-no-tags', _)") is None


def test_registration_is_idempotent_same_tags(catalog: PrologEngine) -> None:
    goal = register_goal("openai", "gpt-4o", ["preset"])
    assert catalog.query_once(goal) is not None
    assert catalog.query_once(goal) is not None
    entries = catalog.query_all("kb_models:model_entry(openai, 'gpt-4o', T)")
    assert len(entries) == 1
    assert set(str(tag) for tag in entries[0]["T"]) == {"preset"}


def test_registration_updates_tags_in_place(catalog: PrologEngine) -> None:
    flat_before = flat_rows(catalog)
    assert catalog.query_once(register_goal("openai", "gpt-4o", ["bench"])) is not None
    entries = catalog.query_all("kb_models:model_entry(openai, 'gpt-4o', T)")
    assert len(entries) == 1
    assert set(str(tag) for tag in entries[0]["T"]) == {"bench"}
    assert flat_rows(catalog) == flat_before


def test_register_canonicalizes_duplicate_tags(catalog: PrologEngine) -> None:
    tags = ["preset", "preset", "fallback", "fallback"]
    assert catalog.query_once(register_goal("openai", "dedupe-probe", tags)) is not None
    entries = catalog.query_all("kb_models:model_entry(openai, 'dedupe-probe', T)")
    assert len(entries) == 1
    assert [str(tag) for tag in entries[0]["T"]] == ["fallback", "preset"]
    assert catalog.query_once("kb_models:model_unregister(openai, 'dedupe-probe')") is not None


def test_registration_idempotent_across_atom_and_string(catalog: PrologEngine) -> None:
    assert catalog.query_once(register_goal("openai", "probe-dual", ["preset"])) is not None
    string_goal = (
        f"kb_models:model_register(openai, {_prolog_string('probe-dual')}, [preset])"
    )
    assert catalog.query_once(string_goal) is not None
    entries = catalog.query_all("kb_models:model_entry(openai, 'probe-dual', T)")
    assert len(entries) == 1
    assert len(flat_rows(catalog)) == len(catalog_rows(catalog))


def test_string_model_id_normalizes_to_the_atom_row(catalog: PrologEngine) -> None:
    string_goal = (
        f"kb_models:model_register(anthropic, {_prolog_string('probe-string')}, [bench])"
    )
    assert catalog.query_once(string_goal) is not None
    row = catalog.query_once("kb_models:model_entry(anthropic, 'probe-string', T)")
    assert row is not None
    assert set(str(tag) for tag in row["T"]) == {"bench"}


def test_boundary_length_model_ids(catalog: PrologEngine) -> None:
    longest = "x" * MAX_MODEL_ID_LENGTH
    assert catalog.query_once(register_goal("openai", longest, ["bench"])) is not None
    assert (
        catalog.query_once("kb_models:model_provider('" + longest + "', openai)")
        is not None
    )


REJECTIONS = [
    ("empty_atom_id", "kb_models:model_register(openai, '', [preset])"),
    ("empty_string_id", 'kb_models:model_register(openai, "", [preset])'),
    ("whitespace_only_id", "kb_models:model_register(openai, '   ', [preset])"),
    ("internal_space_id", "kb_models:model_register(openai, 'llama 3', [preset])"),
    ("control_char_id", "kb_models:model_register(openai, 'line\\nbreak', [preset])"),
    ("overlong_id", "kb_models:model_register(openai, '" + "x" * 129 + "', [preset])"),
    ("numeric_id", "kb_models:model_register(openai, 42, [preset])"),
    ("unknown_kind", "kb_models:model_register(not_a_provider, 'probe-junk', [preset])"),
    ("string_kind", 'kb_models:model_register("openai", \'probe-junk\', [preset])'),
    ("unknown_tag", "kb_models:model_register(openai, 'probe-junk', [preset, nope])"),
    ("string_tag", 'kb_models:model_register(openai, \'probe-junk\', ["preset"])'),
    ("non_list_tags", "kb_models:model_register(openai, 'probe-junk', preset)"),
    ("var_tags", "kb_models:model_register(openai, 'probe-junk', Tags)"),
    ("free_var_tag", "kb_models:model_register(openai, 'probe-junk', [Var])"),
    (
        "mixed_free_var_tag",
        "kb_models:model_register(openai, 'probe-junk', [preset, Var])",
    ),
]


@pytest.mark.parametrize("name,goal", REJECTIONS, ids=[name for name, _ in REJECTIONS])
def test_invalid_registration_rejects_without_mutating(
    catalog: PrologEngine, name: str, goal: str
) -> None:
    rows_before = catalog_rows(catalog)
    flat_before = flat_rows(catalog)
    with pytest.raises(PrologQueryError):
        catalog.query_once(goal)
    assert catalog_rows(catalog) == rows_before, name
    assert flat_rows(catalog) == flat_before, name


def test_unregister_removes_both_facts(catalog: PrologEngine) -> None:
    assert catalog.query_once(register_goal("openai", "probe-doomed", ["bench"])) is not None
    assert catalog.query_once("kb_models:model_unregister(openai, 'probe-doomed')") is not None
    assert (
        catalog.query_once("kb_models:model_entry(openai, 'probe-doomed', _)") is None
    )
    assert (
        catalog.query_once("kb_models:model_provider('probe-doomed', _)") is None
    )


def test_unregister_seed_row_keeps_other_kinds(catalog: PrologEngine) -> None:
    assert catalog.query_once("kb_models:model_unregister(openai, 'glm-4.6')") is not None
    assert catalog.query_once("kb_models:model_entry(openai, 'glm-4.6', _)") is None
    assert catalog.query_once("kb_models:model_provider('glm-4.6', openai)") is None
    row = catalog.query_once("kb_models:model_entry(z_ai_coding_plan, 'glm-4.6', T)")
    assert row is not None
    assert set(str(tag) for tag in row["T"]) == {"android", "default"}
    assert catalog.query_once("kb_models:model_provider('glm-4.6', z_ai_coding_plan)") is not None


def test_unregister_absent_pair_fails_cleanly(catalog: PrologEngine) -> None:
    rows_before = catalog_rows(catalog)
    assert catalog.query_once("kb_models:model_unregister(openai, 'never-registered')") is None
    assert catalog_rows(catalog) == rows_before


def test_unregister_junk_kind_throws_without_mutating(catalog: PrologEngine) -> None:
    rows_before = catalog_rows(catalog)
    with pytest.raises(PrologQueryError):
        catalog.query_once("kb_models:model_unregister(not_a_provider, mistral)")
    assert catalog_rows(catalog) == rows_before


def test_provider_kind_register_extends_the_kind_set(catalog: PrologEngine) -> None:
    assert catalog.query_once("kb_models:provider_kind_register(somatic)") is not None
    assert catalog.query_once("kb_models:known_provider_kind(somatic)") is not None
    assert catalog.query_once(register_goal("somatic", "probe-new-kind", ["bench"])) is not None
    row = catalog.query_once("kb_models:model_entry(somatic, 'probe-new-kind', T)")
    assert row is not None
    assert set(str(tag) for tag in row["T"]) == {"bench"}


def test_provider_kind_register_is_idempotent(catalog: PrologEngine) -> None:
    assert catalog.query_once("kb_models:provider_kind_register(somatic)") is not None
    assert catalog.query_once("kb_models:provider_kind_register(somatic)") is not None
    facts = catalog.query_all("kb_models:provider_kind(somatic)")
    assert len(facts) == 1


KIND_REJECTIONS = [
    ("numeric", "kb_models:provider_kind_register(42)"),
    ("float", "kb_models:provider_kind_register(3.14)"),
    ("empty", "kb_models:provider_kind_register('')"),
    ("whitespace", "kb_models:provider_kind_register('has space')"),
    ("control_char", "kb_models:provider_kind_register('tab\\there')"),
    ("string_term", 'kb_models:provider_kind_register("plain_string")'),
    ("compound", "kb_models:provider_kind_register(foo(bar))"),
    ("overlong", "kb_models:provider_kind_register('" + "y" * 129 + "')"),
]


@pytest.mark.parametrize(
    "name,goal", KIND_REJECTIONS, ids=[name for name, _ in KIND_REJECTIONS]
)
def test_provider_kind_register_rejects_junk(
    catalog: PrologEngine, name: str, goal: str
) -> None:
    with pytest.raises(PrologQueryError):
        catalog.query_once(goal)
    rows = catalog.query_all("kb_models:known_provider_kind(K)")
    assert {str(row["K"]) for row in rows} == PROVIDER_KINDS
