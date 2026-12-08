"""Conversational ZARA-SKILL/1 protocol tools.

The only bridge between the conversational agent and the Prolog-native skill
registry in :mod:`zara.prolog_skills`. Skill logic never lives here: this
module projects the registry catalog as JSON and forwards invocations, so
the same contract serves the in-process engine today and the ZARA-RUNTIME/1
prolog-rlm sidecar when the runner binding migrates.
"""

from __future__ import annotations

import json
import logging
from typing import List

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


def build_skill_tools(registry: PrologSkillRegistry) -> List[StructuredTool]:
    """Build the skill_list/skill_run pair over one skill registry."""

    def skill_list(offset: int = 0, limit: int = 32) -> str:
        catalog = registry.catalog()
        if offset < 0 or limit < 1:
            return "Error: invalid_input: offset must be >= 0 and limit >= 1"
        page = catalog[offset : offset + limit]
        return json.dumps(
            {
                "total": len(catalog),
                "skills": [
                    {
                        "name": skill.name,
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
                    for skill in page
                ],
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
                "List prolog-native zara skills with descriptions, side "
                "effects and declared arguments."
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
