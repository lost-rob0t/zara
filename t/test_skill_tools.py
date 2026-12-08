"""ZARA-SKILL/1 LangChain protocol tool tests (skill_list, skill_run)."""

from __future__ import annotations

import json
import pathlib

from zara.agent.tools.skill_tools import (
    SKILL_TOOL_NAMES,
    build_skill_tools,
)
from zara.prolog_skills import PrologSkillRegistry

from test_prolog_skills import ECHO_SKILL, get_engine, write_skill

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
