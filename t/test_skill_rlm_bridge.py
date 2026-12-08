"""Prolog-RLM skill bridge wiring tests.

Zara vendors prolog-rlm (flake input, PROLOG_RLM_HOME) and loads its tool
loader inside the engine, so prolog-rlm agents discover and invoke zara
skills through rlm_tool's own capability-gated ABI. Outside the flake
environment the bridge is dormant and the skill system is unaffected.
"""

from __future__ import annotations

import pathlib

import pytest

from zara.prolog_engine import PrologEngine
from zara.prolog_skills import PrologSkillRegistry

from test_prolog_skills import ECHO_SKILL, write_skill

REPO_ROOT = pathlib.Path(__file__).resolve().parent.parent

_ENGINE = None


def get_runtime_engine() -> PrologEngine:
    global _ENGINE
    if _ENGINE is None:
        _ENGINE = PrologEngine(REPO_ROOT / "main.pl")
    return _ENGINE


@pytest.fixture()
def skill_registry(tmp_path: pathlib.Path) -> PrologSkillRegistry:
    root = tmp_path / ".zara" / "skills"
    write_skill(root, "echo", ECHO_SKILL)
    registry = PrologSkillRegistry(get_runtime_engine(), [root])
    registry.discover()
    return registry


def test_flake_environment_carries_the_vendored_prolog_rlm():
    import os

    home = os.environ.get("PROLOG_RLM_HOME")
    assert home, "PROLOG_RLM_HOME must be set by the flake dev shell"
    assert (pathlib.Path(home) / "rlm_tool_loader.pl").is_file()


def test_bridge_is_active_in_the_flake_environment():
    engine = get_runtime_engine()
    assert engine.query_once(
        "skill_rlm_bridge:zara_rlm_bridge_active"
    ) is not None


def test_discover_syncs_the_catalog_into_the_rlm_pack(
    skill_registry: PrologSkillRegistry,
):
    engine = get_runtime_engine()
    row = engine.query_once(
        "rlm_tool_loader:tool_pack_manifest(zara_skills, Manifest)"
    )
    assert row is not None
    manifest = row["Manifest"]
    assert manifest["category"] == zara_skill_category()
    names = [tool["name"] for tool in manifest["tools"]]
    assert names == ["echo"]


def zara_skill_category():
    return "zara_skill"


def test_rlm_registry_loads_and_invokes_a_zara_skill(
    skill_registry: PrologSkillRegistry,
):
    engine = get_runtime_engine()
    goal = (
        "rlm_tool:tool_registry_create(Registry), "
        "rlm_tool_loader:rlm_load_tools(Registry, zara_skills, ok(_)), "
        "rlm_tool:tool_invoke(Registry, [tool(echo)], echo, "
        "_{text:\"hi\", prefix:\"~ \"}, [], ok(Execution), _), "
        "get_dict(value, Execution, Value), get_dict(text, Value, Text)"
    )
    row = engine.query_once(goal)
    assert row is not None
    assert row["Text"] == "~ hi"


def test_bridge_stays_dormant_without_prolog_rlm_home(tmp_path, monkeypatch):
    monkeypatch.delenv("PROLOG_RLM_HOME", raising=False)
    engine = PrologEngine(REPO_ROOT / "modules" / "skill_registry.pl")
    engine.consult(REPO_ROOT / "modules" / "skill_rlm_bridge.pl")
    assert engine.query_once(
        "skill_rlm_bridge:zara_rlm_bridge_active"
    ) is None
    root = tmp_path / "skills"
    write_skill(root, "echo", ECHO_SKILL)
    dormant = PrologSkillRegistry(engine, [root])
    dormant.discover()
    assert [d.name for d in dormant.catalog()] == ["echo"]
