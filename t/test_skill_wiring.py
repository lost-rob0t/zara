"""ToolRegistry wiring for ZARA-SKILL/1 runtime skills."""

from __future__ import annotations

import pathlib

import pytest

from zara.agent.tools.registry import ToolRegistry
from zara.config import DEFAULT_CONFIG_TOML, ZaraConfig
from zara.prolog_engine import PrologEngine

from test_prolog_skills import ECHO_SKILL, write_skill

REPO_ROOT = pathlib.Path(__file__).resolve().parent.parent

_ENGINE = None


def get_runtime_engine() -> PrologEngine:
    """One real engine with the full main.pl runtime, cached for the module."""

    global _ENGINE
    if _ENGINE is None:
        _ENGINE = PrologEngine(REPO_ROOT / "main.pl")
    return _ENGINE


def make_registry(
    tmp_path: pathlib.Path, monkeypatch, config: ZaraConfig | None = None
) -> ToolRegistry:
    monkeypatch.setenv("HOME", str(tmp_path / "home"))
    monkeypatch.setenv("XDG_CONFIG_HOME", str(tmp_path / "xdg"))
    (tmp_path / "home").mkdir(exist_ok=True)
    (tmp_path / "xdg").mkdir(exist_ok=True)
    registry = ToolRegistry(
        prolog_engine=get_runtime_engine(), config=config
    )
    return registry


def test_default_config_wires_skill_tools(tmp_path, monkeypatch):
    config_path = tmp_path / "config.toml"
    config_path.write_text(DEFAULT_CONFIG_TOML)
    config = ZaraConfig(str(config_path))
    project = tmp_path / "project"
    project.mkdir()
    skills_dir = project / ".zara" / "skills"
    write_skill(skills_dir, "echo", ECHO_SKILL)
    config._config["skills"]["prolog_search_paths"] = [str(skills_dir)]

    registry = make_registry(tmp_path, monkeypatch, config)
    registry.load_builtin_tools()

    assert {"skill_list", "skill_run"}.issubset(registry.list_tools())
    result = registry.invoke_composed_tool(
        "skill_run", {"name": "echo", "args_json": '{"text": "hi"}'}
    )
    assert result == "hi"


def test_prolog_enabled_false_removes_skill_tools(tmp_path, monkeypatch):
    config_path = tmp_path / "config.toml"
    config_path.write_text(DEFAULT_CONFIG_TOML)
    config = ZaraConfig(str(config_path))
    config._config["skills"]["prolog_enabled"] = False

    registry = make_registry(tmp_path, monkeypatch, config)
    registry.load_builtin_tools()

    assert registry.list_tools() == [] or {
        "skill_list",
        "skill_run",
    }.isdisjoint(registry.list_tools())


def test_skills_enabled_false_removes_skill_tools(tmp_path, monkeypatch):
    config_path = tmp_path / "config.toml"
    config_path.write_text(DEFAULT_CONFIG_TOML)
    config = ZaraConfig(str(config_path))
    config._config["skills"]["enabled"] = False

    registry = make_registry(tmp_path, monkeypatch, config)
    registry.load_builtin_tools()

    assert {
        "skill_list",
        "skill_run",
    }.isdisjoint(registry.list_tools())


def test_broken_skill_disables_skill_tools_without_killing_startup(
    tmp_path, monkeypatch
):
    config_path = tmp_path / "config.toml"
    config_path.write_text(DEFAULT_CONFIG_TOML)
    config = ZaraConfig(str(config_path))
    project = tmp_path / "project"
    project.mkdir()
    config._config["skills"]["prolog_search_paths"] = [str(project)]

    skills_dir = project / ".zara" / "skills"
    write_skill(
        skills_dir,
        "broken",
        ":- module(zara_skill_broken, []).\nsyntax_error_here((",
    )
    config._config["skills"]["prolog_search_paths"] = [str(skills_dir)]
    registry = make_registry(tmp_path, monkeypatch, config)
    registry.load_builtin_tools()

    assert {
        "skill_list",
        "skill_run",
    }.isdisjoint(registry.list_tools())


def test_invalid_prolog_search_paths_fail_closed(tmp_path, monkeypatch):
    config_path = tmp_path / "config.toml"
    config_path.write_text(DEFAULT_CONFIG_TOML)
    config = ZaraConfig(str(config_path))
    config._config["skills"]["prolog_search_paths"] = "also-not-a-list"

    registry = make_registry(tmp_path, monkeypatch, config)
    with pytest.raises(ValueError, match="prolog_search_paths"):
        registry.load_builtin_tools()


def test_invalid_prolog_enabled_fail_closed(tmp_path, monkeypatch):
    config_path = tmp_path / "config.toml"
    config_path.write_text(DEFAULT_CONFIG_TOML)
    config = ZaraConfig(str(config_path))
    config._config["skills"]["prolog_enabled"] = "yes"

    registry = make_registry(tmp_path, monkeypatch, config)
    with pytest.raises(ValueError, match="prolog_enabled"):
        registry.load_builtin_tools()


def test_untrusted_repo_skill_roots_are_dropped_by_path(tmp_path):
    """Only roots inside the repository are untrusted (review r4847644968).

    Pure path selection: repo-content roots go, operator-owned roots
    (XDG global, installed prefix, configured search paths) survive. No
    directories are created - the gate works on the paths the wiring
    resolves.
    """

    from zara.agent.tools.registry import drop_untrusted_project_skill_roots

    repo = tmp_path / "repository"
    project_root = repo / ".zara" / "skills"
    bundled_root = repo / "skills" / "runtime"
    xdg_root = tmp_path / "xdg" / "zarathushtra" / "skills"
    prefix_root = tmp_path / "prefix" / "share" / "zarathushtra" / "skills"
    assert drop_untrusted_project_skill_roots(
        [project_root, bundled_root, xdg_root, prefix_root], repo
    ) == [xdg_root, prefix_root]


def test_unresolvable_skill_root_is_dropped_fail_closed(tmp_path):
    """A resolve failure counts as inside-repo, not trusted (review 21716).

    OSError during path resolution is unknown state; a security gate
    fails closed, so the root is dropped instead of kept.
    """

    from zara.agent.tools.registry import drop_untrusted_project_skill_roots

    class UnresolvableRoot:
        def resolve(self):
            raise OSError("resolve failed")

        def __str__(self):
            return "/unresolvable/skills"

    outside = tmp_path / "home" / "xdg" / "skills"
    repo = tmp_path / "repository"
    assert drop_untrusted_project_skill_roots(
        [UnresolvableRoot(), outside], repo
    ) == [outside]


def test_untrusted_bundled_runtime_skills_do_not_load(tmp_path, monkeypatch):
    """The repo-bundled runtime skills are repo content, so with the
    default config the real repository's skills/runtime never consults:
    no directives from repo content execute and nothing from it is
    listed."""

    config_path = tmp_path / "config.toml"
    config_path.write_text(DEFAULT_CONFIG_TOML)
    config = ZaraConfig(str(config_path))

    registry = make_registry(tmp_path, monkeypatch, config)
    registry.load_builtin_tools()

    result = registry.invoke_composed_tool(
        "skill_list", {"offset": 0, "limit": 100}
    )
    assert "word_count" not in result


def test_trusted_bundled_runtime_skills_load(tmp_path, monkeypatch):
    config_path = tmp_path / "config.toml"
    config_path.write_text(DEFAULT_CONFIG_TOML)
    config = ZaraConfig(str(config_path))
    config._config["skills"]["trust_project_skills"] = True

    registry = make_registry(tmp_path, monkeypatch, config)
    registry.load_builtin_tools()

    result = registry.invoke_composed_tool(
        "skill_list", {"offset": 0, "limit": 100}
    )
    assert "word_count" in result


def test_invalid_trust_project_skills_fail_closed(tmp_path, monkeypatch):
    config_path = tmp_path / "config.toml"
    config_path.write_text(DEFAULT_CONFIG_TOML)
    config = ZaraConfig(str(config_path))
    config._config["skills"]["trust_project_skills"] = "yes"

    registry = make_registry(tmp_path, monkeypatch, config)
    with pytest.raises(ValueError, match="trust_project_skills"):
        registry.load_builtin_tools()


def test_skill_tools_are_absent_without_an_engine(tmp_path, monkeypatch):
    config_path = tmp_path / "config.toml"
    config_path.write_text(DEFAULT_CONFIG_TOML)
    config = ZaraConfig(str(config_path))

    registry = ToolRegistry(config=config)
    registry.load_builtin_tools()

    assert {
        "skill_list",
        "skill_run",
    }.isdisjoint(registry.list_tools())
