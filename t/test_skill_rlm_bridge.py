"""Prolog-RLM skill bridge wiring tests.

Zara vendors prolog-rlm (flake input, PROLOG_RLM_HOME) and loads its tool
loader inside the engine, so prolog-rlm agents discover and invoke zara
skills through rlm_tool's own capability-gated ABI. Outside the flake
environment the bridge is dormant and the skill system is unaffected.
"""

from __future__ import annotations

import pathlib
import subprocess
import sys
import time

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


EXIT_WARNING = "Failed to stop Prolog threads"


def test_exit_after_bridge_invoke_emits_no_thread_warning(
    skill_registry: PrologSkillRegistry, tmp_path: pathlib.Path
):
    child = pathlib.Path(tmp_path) / "bridge_child.py"
    child.write_text(
        "import pathlib\n"
        "import sys\n"
        f"sys.path.insert(0, {str(REPO_ROOT)!r})\n"
        f"sys.path.insert(0, {str(REPO_ROOT / 't')!r})\n"
        "from zara.prolog_engine import PrologEngine\n"
        "from zara.prolog_skills import PrologSkillRegistry\n"
        "from test_prolog_skills import ECHO_SKILL, write_skill\n"
        f"root = pathlib.Path({str(tmp_path)!r}) / 'child_skills'\n"
        "write_skill(root, 'echo', ECHO_SKILL)\n"
        f"engine = PrologEngine({str(REPO_ROOT / 'main.pl')!r})\n"
        "registry = PrologSkillRegistry(engine, [root])\n"
        "registry.discover()\n"
        "goal = (\n"
        "    'rlm_tool:tool_registry_create(Registry), '\n"
        "    'rlm_tool_loader:rlm_load_tools(Registry, zara_skills, ok(_)), '\n"
        "    'rlm_tool:tool_invoke(Registry, [tool(echo)], echo, '\n"
        "    '_{text:\"hi\", prefix:\"~ \"}, [], ok(Execution), _), '\n"
        "    'get_dict(value, Execution, Value), get_dict(text, Value, Text)'\n"
        ")\n"
        "row = engine.query_once(goal)\n"
        "assert row is not None and row['Text'] == '~ hi', row\n"
        "print('CHILD_INVOKED')\n"
    )
    completed = subprocess.run(
        [sys.executable, str(child)],
        capture_output=True,
        text=True,
        timeout=300,
        check=False,
    )
    assert "CHILD_INVOKED" in completed.stdout, completed.stderr
    assert completed.returncode == 0, completed.stderr
    assert EXIT_WARNING not in completed.stderr, completed.stderr


def async_workers_present(engine: PrologEngine) -> bool:
    return engine.query_once("rlm_async:async_runtime(_, _, _)") is not None


def test_shutdown_stops_rlm_async_workers(skill_registry: PrologSkillRegistry):
    engine = get_runtime_engine()
    engine.query_once(
        "rlm_tool:tool_registry_create(Registry), "
        "rlm_tool_loader:rlm_load_tools(Registry, zara_skills, ok(_)), "
        "rlm_tool:tool_invoke(Registry, [tool(echo)], echo, "
        "_{text:\"hi\", prefix:\"~ \"}, [], ok(_), _)"
    )
    assert async_workers_present(engine)
    status = engine.shutdown()
    assert status == "stopped(8)"
    assert not async_workers_present(engine)


def test_shutdown_joins_workers_mid_task(skill_registry: PrologSkillRegistry):
    engine = get_runtime_engine()
    engine.query_once(
        "retractall(user:slow_value(_)), "
        "assertz((user:slow_value(Value) :- sleep(1), Value = done))"
    )
    engine.query_once("rlm_async:rlm_async_submit(user:slow_value, _)")
    started = time.monotonic()
    status = engine.shutdown()
    elapsed = time.monotonic() - started
    assert status == "stopped(8)"
    assert not async_workers_present(engine)
    assert elapsed >= 0.5, f"shutdown did not block on the busy worker: {elapsed:.3f}s"


def test_shutdown_is_idempotent(skill_registry: PrologSkillRegistry):
    engine = get_runtime_engine()
    engine.query_once("rlm_async:rlm_async_submit(true, _)")
    assert engine.shutdown() == "stopped(8)"
    assert engine.shutdown() == "inactive"


def test_shutdown_without_rlm_runtime_reports_inactive():
    engine = PrologEngine(REPO_ROOT / "modules" / "skill_registry.pl")
    engine.consult(REPO_ROOT / "modules" / "skill_rlm_bridge.pl")
    assert engine.shutdown() == "inactive"


def test_shutdown_gives_up_quietly_when_runtime_is_busy(
    skill_registry: PrologSkillRegistry,
):
    engine = get_runtime_engine()
    engine.query_once("rlm_async:rlm_async_submit(true, _)")
    assert engine._runtime_lock.acquire(timeout=5.0)
    try:
        started = time.monotonic()
        status = engine.shutdown(lock_timeout=0.05)
        elapsed = time.monotonic() - started
    finally:
        engine._runtime_lock.release()
    assert status is None
    assert elapsed < 2.0, f"shutdown did not give up on the busy lock: {elapsed:.3f}s"


def test_shutdown_without_bridge_module_returns_none(tmp_path: pathlib.Path):
    child = pathlib.Path(tmp_path) / "nobody_child.py"
    child.write_text(
        "import pathlib\n"
        "import sys\n"
        f"sys.path.insert(0, {str(REPO_ROOT)!r})\n"
        "from zara.prolog_engine import PrologEngine\n"
        f"engine = PrologEngine({str(REPO_ROOT / 'modules' / 'skill_registry.pl')!r})\n"
        "assert engine.shutdown() is None, engine.shutdown()\n"
        "print('CHILD_SHUTDOWN_NONE')\n"
    )
    completed = subprocess.run(
        [sys.executable, str(child)],
        capture_output=True,
        text=True,
        timeout=300,
        check=False,
    )
    assert "CHILD_SHUTDOWN_NONE" in completed.stdout, completed.stderr
    assert completed.returncode == 0, completed.stderr
    assert "Prolog engine shutdown failed" not in completed.stderr
