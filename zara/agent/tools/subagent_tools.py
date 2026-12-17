"""Bounded subagent tools bound to one subagent manager (#647)."""

from typing import List, Optional

from langchain_core.tools import StructuredTool, tool
from pydantic import BaseModel, Field

from zara.agent.subagents import (
    SUBAGENT_RESULT_MAX_CHARS,
    SUBAGENT_TASK_MAX_CHARS,
    SubagentLimitError,
    current_parent_turn_id,
)

SUBAGENT_TOOL_NAMES = ("spawn_subagent", "subagent_status", "subagent_cancel")


class SubagentSpawnArgs(BaseModel):
    task: str = Field(
        ...,
        description=(
            "Complete, self-contained task for one bounded subagent. It runs "
            "with its own context window and returns a short synthesized "
            "result to this conversation."
        ),
    )
    tools: Optional[List[str]] = Field(
        default=None,
        description=(
            "Optional tool names the subagent may use. Anything not listed "
            "is denied, and approval-requiring tools are always denied."
        ),
    )


class SubagentStatusArgs(BaseModel):
    run_id: str = Field(..., description="Subagent run identifier.")


def _bounded_task(task: str) -> str:
    if len(task) > SUBAGENT_TASK_MAX_CHARS:
        return task[:SUBAGENT_TASK_MAX_CHARS]
    return task


def build_subagent_tools(subagents) -> List[StructuredTool]:
    """Build the subagent tools for one bound subagent manager."""

    @tool("spawn_subagent", args_schema=SubagentSpawnArgs)
    async def spawn_subagent(task: str, tools: Optional[List[str]] = None) -> str:
        """Spawn a bounded subagent for a self-contained sub-task.

        The subagent runs in the background with its own context window and a
        restricted tool set; its bounded synthesized result is delivered back
        to this conversation when it finishes.
        """

        cleaned = " ".join(str(task or "").split())
        if not cleaned:
            return "Invalid task: a subagent task must not be empty."
        try:
            result = await subagents.spawn(
                _bounded_task(cleaned),
                parent_turn_id=current_parent_turn_id() or "unknown-turn",
                allowlist=tuple(tools) if tools else None,
            )
        except SubagentLimitError as error:
            return f"Subagent denied: {error}"
        except ValueError as error:
            return f"Invalid task: {error}"
        except Exception as error:
            return f"Subagent failed to start: {type(error).__name__}: {error}"
        if result.status == "completed":
            return (
                f"Subagent {result.run_id} completed: {result.result} "
                f"(result capped at {SUBAGENT_RESULT_MAX_CHARS} characters)"
            )
        return (
            f"Subagent {result.run_id} {result.status}: "
            f"{result.reason or 'no further detail'}"
        )

    @tool("subagent_status", args_schema=SubagentStatusArgs)
    async def subagent_status(run_id: str) -> str:
        """Report the state of one spawned subagent run."""

        for result in subagents.background_runs.snapshot():
            if result.run_id == run_id:
                return (
                    f"Subagent {run_id}: {result.status}"
                    + (f" — {result.reason}" if result.reason else "")
                )
        return f"No subagent run found for {run_id}."

    @tool("subagent_cancel", args_schema=SubagentStatusArgs)
    async def subagent_cancel(run_id: str) -> str:
        """Cancel one running subagent."""

        cancelled = await subagents.cancel(run_id, reason="cancelled by agent")
        if cancelled:
            return f"Subagent {run_id} cancelled."
        return f"Subagent {run_id} is not running (already settled or unknown)."

    return [spawn_subagent, subagent_status, subagent_cancel]
