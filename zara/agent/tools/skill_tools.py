"""Conversational ZARA-SKILL/1 protocol tools.

The only bridge between the conversational agent and the Prolog-native skill
registry in :mod:`zara.prolog_skills`. Skill logic never lives here: this
module projects the registry catalog as JSON and forwards invocations, so
the same contract serves the in-process engine today and the ZARA-RUNTIME/1
prolog-rlm sidecar when the runner binding migrates.

``skill_list`` reports the union of the Prolog-native registry and the
SKILL.md context registry (:mod:`zara.agent.skills`), labeled by ``source``,
so the agent's authoritative skill inventory never disagrees with the skill
texts its own context carries (issue 467). Only ``source: "prolog"`` skills
are invocable through ``skill_run``.
"""

from __future__ import annotations

import json
import logging
from typing import Any, Callable, List, Optional

from langchain_core.tools import StructuredTool
from pydantic import BaseModel, Field

from ...json_limits import require_bounded_json_nesting
from ...prolog_skills import PrologSkillRegistry, SkillInvokeError

logger = logging.getLogger(__name__)

SKILL_TOOL_NAMES = frozenset({"skill_list", "skill_run"})
_MAX_ARGS_JSON_CHARS = 65536


class SkillListArgs(BaseModel):
    offset: int = Field(0, description="Catalog offset.")
    limit: int = Field(32, description="Catalog page size.")


class SkillRunArgs(BaseModel):
    name: str = Field(..., description="Skill name from skill_list.")
    args_json: str = Field(
        "{}", description="JSON object of the declared skill arguments."
    )


def build_skill_tools(
    registry: PrologSkillRegistry,
    context_skills_provider: Optional[Callable[[], Any]] = None,
) -> List[StructuredTool]:
    """Build the skill_list/skill_run pair over one skill registry.

    ``context_skills_provider`` is a zero-arg callable returning the
    SKILL.md context registry (anything with a ``.skills`` tuple, e.g.
    :class:`zara.agent.skills.SkillRegistry`) or ``None``. It is resolved
    on every listing so the tool always reports the live inventory.
    """

    def _catalog() -> list[dict]:
        entries = [
            {
                "name": skill.name,
                "source": "prolog",
                "invocable": True,
                "description": skill.description,
                "side_effect": skill.side_effect,
                "scope": skill.scope,
                "args": [
                    {
                        "name": arg.name,
                        "type": arg.type,
                        "required": arg.required,
                        "description": arg.description,
                    }
                    for arg in skill.args
                ],
            }
            for skill in registry.catalog()
        ]
        if context_skills_provider is not None:
            context_registry = context_skills_provider()
            if context_registry is not None:
                entries.extend(
                    {
                        "name": skill.name,
                        "source": "skill_md",
                        "invocable": False,
                        "description": skill.description,
                        "path": str(skill.path),
                    }
                    for skill in context_registry.skills
                )
        entries.sort(key=lambda entry: (entry["name"], entry["source"]))
        return entries

    def skill_list(offset: int = 0, limit: int = 32) -> str:
        if offset < 0 or limit < 1:
            return "Error: invalid_input: offset must be >= 0 and limit >= 1"
        catalog = _catalog()
        page = catalog[offset : offset + limit]
        return json.dumps(
            {
                "total": len(catalog),
                "skills": page,
            }
        )

    def skill_run(name: str, args_json: str = "{}") -> str:
        if len(args_json) > _MAX_ARGS_JSON_CHARS:
            return "Error: invalid_input: args_json exceeds the size limit"
        try:
            require_bounded_json_nesting(args_json)
            args = json.loads(args_json) if args_json.strip() else {}
        except ValueError as error:
            return f"Error: invalid_input: args_json is not valid JSON: {error}"
        if not isinstance(args, dict):
            return "Error: invalid_input: args_json must encode a JSON object"
        try:
            return registry.invoke(name, args)
        except SkillInvokeError as error:
            return f"Error: {error.code}: {error.message}"
        except ValueError as error:
            return f"Error: invalid_input: {error}"

    return [
        StructuredTool.from_function(
            func=skill_list,
            name="skill_list",
            description=(
                "List available zara skills from every registry, labeled "
                "by source: \"prolog\" skills run via skill_run; "
                "\"skill_md\" skills are context skills selected into "
                "the prompt when relevant and cannot be run."
            ),
            args_schema=SkillListArgs,
        ),
        StructuredTool.from_function(
            func=skill_run,
            name="skill_run",
            description=(
                "Run one prolog-native skill by name with a JSON object of "
                "its declared arguments."
            ),
            args_schema=SkillRunArgs,
        ),
    ]
