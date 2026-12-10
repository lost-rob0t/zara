"""ZARA-SKILL/1 LangChain protocol tool tests (skill_list, skill_run)."""

from __future__ import annotations

import json
import pathlib

from zara.agent.skills import SkillDefinition, SkillRegistry
from zara.agent.tools.skill_tools import (
    SKILL_TOOL_NAMES,
    build_skill_tools,
)
from zara.prolog_skills import PrologSkillRegistry

from test_prolog_skills import ECHO_SKILL, get_engine, write_skill
from test_skill_registry import _write_skill

_ENGINE = None


def get_wired_registry(tmp_path: pathlib.Path) -> PrologSkillRegistry:
    global _ENGINE
    if _ENGINE is None:
        _ENGINE = get_engine()
    root = tmp_path / ".zara" / "skills"
    write_skill(root, "echo", ECHO_SKILL)
    registry = PrologSkillRegistry(_ENGINE, [root])
    registry.discover()
    return registry


class _ContextRegistry:
    def __init__(self, skills: tuple[SkillDefinition, ...] = ()):
        self.skills = skills


def _context_skill(name: str) -> SkillDefinition:
    return SkillDefinition(
        name=name,
        description="Context skill for tests.",
        body="Follow the workflow.",
        path=pathlib.Path(f"/skills/{name}/SKILL.md"),
    )


def test_tool_names_are_the_protocol_pair():
    assert SKILL_TOOL_NAMES == frozenset({"skill_list", "skill_run"})


def test_skill_list_projects_catalog_json(tmp_path):
    tools = {t.name: t for t in build_skill_tools(get_wired_registry(tmp_path))}

    rendered = json.loads(tools["skill_list"].invoke({"offset": 0, "limit": 32}))

    assert rendered["total"] == 1
    echo = rendered["skills"][0]
    assert echo["name"] == "echo"
    assert echo["description"] == "Echo the supplied text back."
    assert echo["side_effect"] == "pure"
    assert echo["args"][0] == {
        "name": "text",
        "type": "string",
        "required": True,
        "description": "Text to echo.",
    }


def test_skill_list_paginates(tmp_path):
    tools = {t.name: t for t in build_skill_tools(get_wired_registry(tmp_path))}

    page = json.loads(tools["skill_list"].invoke({"offset": 1, "limit": 32}))

    assert page["skills"] == []


def test_skill_run_invokes_the_registry(tmp_path):
    tools = {t.name: t for t in build_skill_tools(get_wired_registry(tmp_path))}

    result = tools["skill_run"].invoke(
        {"name": "echo", "args_json": json.dumps({"text": "hi", "prefix": "~ "})}
    )

    assert result == "~ hi"


def test_skill_run_maps_contract_errors_to_error_strings(tmp_path):
    tools = {t.name: t for t in build_skill_tools(get_wired_registry(tmp_path))}

    missing = tools["skill_run"].invoke({"name": "echo", "args_json": "{}"})
    assert missing == "Error: missing_arg: missing required argument: text"

    unknown = tools["skill_run"].invoke({"name": "nosuch", "args_json": "{}"})
    assert unknown == "Error: unknown_skill: no such skill"


def test_skill_run_rejects_unparseable_args_json(tmp_path):
    tools = {t.name: t for t in build_skill_tools(get_wired_registry(tmp_path))}

    result = tools["skill_run"].invoke(
        {"name": "echo", "args_json": "{not json"}
    )

    assert result.startswith("Error: invalid_input:")


def test_skill_run_rejects_non_object_args_json(tmp_path):
    tools = {t.name: t for t in build_skill_tools(get_wired_registry(tmp_path))}

    result = tools["skill_run"].invoke(
        {"name": "echo", "args_json": json.dumps(["not", "an", "object"])}
    )

    assert result.startswith("Error: invalid_input:")


def test_skill_run_rejects_excessive_nesting(tmp_path):
    tools = {t.name: t for t in build_skill_tools(get_wired_registry(tmp_path))}
    deep: dict = {"text": "x"}
    for _ in range(65):
        deep = {"nested": deep}  # type: ignore[assignment]

    result = tools["skill_run"].invoke(
        {"name": "echo", "args_json": json.dumps(deep)}
    )

    assert result.startswith("Error: invalid_input:")


def test_skill_list_reports_union_labeled_by_source(tmp_path):
    context = _ContextRegistry((_context_skill("pdf-helper"),))
    tools = {
        t.name: t
        for t in build_skill_tools(
            get_wired_registry(tmp_path), context_skills_provider=lambda: context
        )
    }

    rendered = json.loads(tools["skill_list"].invoke({"offset": 0, "limit": 32}))

    assert rendered["total"] == 2
    by_name = {entry["name"]: entry for entry in rendered["skills"]}
    assert set(by_name) == {"echo", "pdf-helper"}
    assert by_name["echo"]["source"] == "prolog"
    assert by_name["echo"]["invocable"] is True
    assert by_name["pdf-helper"]["source"] == "skill_md"
    assert by_name["pdf-helper"]["invocable"] is False
    assert by_name["pdf-helper"]["description"] == "Context skill for tests."
    assert by_name["pdf-helper"]["path"].endswith("pdf-helper/SKILL.md")


def test_skill_list_empty_when_both_registries_empty(tmp_path):
    empty_root = tmp_path / "empty-skills"
    empty_root.mkdir()
    empty_prolog = PrologSkillRegistry(get_engine(), [empty_root])
    context = _ContextRegistry()
    tools = {
        t.name: t
        for t in build_skill_tools(
            empty_prolog, context_skills_provider=lambda: context
        )
    }

    rendered = json.loads(tools["skill_list"].invoke({"offset": 0, "limit": 32}))

    assert rendered == {"total": 0, "skills": []}


def test_skill_list_without_context_provider_lists_prolog_only(tmp_path):
    tools = {t.name: t for t in build_skill_tools(get_wired_registry(tmp_path))}

    rendered = json.loads(tools["skill_list"].invoke({"offset": 0, "limit": 32}))

    assert rendered["total"] == 1
    assert rendered["skills"][0]["source"] == "prolog"


def test_selected_context_skills_appear_in_listing(tmp_path):
    skill_root = tmp_path / "context-skills"
    _write_skill(
        skill_root,
        "wiring-probe",
        description="Union wiring probe skill. Use for registry union checks.",
        metadata={
            "zara-schema": "1",
            "zara-selectors": "registryunionprobe",
        },
    )
    context = SkillRegistry([skill_root])
    context.discover()
    selection = context.select("registryunionprobe audit")
    assert selection.skills, "context must carry the selected skill text"
    tools = {
        t.name: t
        for t in build_skill_tools(
            get_wired_registry(tmp_path), context_skills_provider=lambda: context
        )
    }

    rendered = json.loads(tools["skill_list"].invoke({"offset": 0, "limit": 32}))

    listed = {entry["name"] for entry in rendered["skills"]}
    assert {skill.name for skill in selection.skills} <= listed
    probe = next(entry for entry in rendered["skills"] if entry["name"] == "wiring-probe")
    assert probe["source"] == "skill_md"


def test_skill_list_paginates_across_union_sources(tmp_path):
    context = _ContextRegistry(
        (_context_skill("aaa-context"), _context_skill("zzz-context"))
    )
    tools = {
        t.name: t
        for t in build_skill_tools(
            get_wired_registry(tmp_path), context_skills_provider=lambda: context
        )
    }

    page = json.loads(tools["skill_list"].invoke({"offset": 0, "limit": 2}))

    assert page["total"] == 3
    assert [entry["name"] for entry in page["skills"]] == ["aaa-context", "echo"]

    tail = json.loads(tools["skill_list"].invoke({"offset": 2, "limit": 2}))

    assert [entry["name"] for entry in tail["skills"]] == ["zzz-context"]


def test_skill_list_lists_both_entries_when_names_collide(tmp_path):
    context = _ContextRegistry((_context_skill("echo"),))
    tools = {
        t.name: t
        for t in build_skill_tools(
            get_wired_registry(tmp_path), context_skills_provider=lambda: context
        )
    }

    rendered = json.loads(tools["skill_list"].invoke({"offset": 0, "limit": 32}))

    echoes = [entry for entry in rendered["skills"] if entry["name"] == "echo"]
    assert [entry["source"] for entry in echoes] == ["prolog", "skill_md"]
