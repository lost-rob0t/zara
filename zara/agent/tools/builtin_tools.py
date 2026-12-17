"""Built-in agent tools: composition root over the tool domain modules.

Tool builders live in domain modules (``core_tools``, ``memory_tools``,
``task_tools``, ``code_session_tools``, ``chat_tools``, ``web_tools``,
``search_tools``, ``file_tools``, ``expert_tools``, ``todo_tools``) and are
assembled here in :func:`get_builtin_tools`. The re-exports below keep the
historical import surface (``zara.agent.tools.builtin_tools``) working for
runtime wiring, plugins, and tests.
"""

from typing import Any, Dict, List, Optional

from langchain_core.tools import StructuredTool

from .chat_tools import CHAT_TOOL_NAMES, ChatHubError, build_chat_tools
from .code_session_tools import build_code_session_tools
from .core_tools import build_prolog_tool, calculator, get_current_time
from .expert_tools import build_expert_tools
from .file_tools import build_file_tools
from .memory_tools import (
    build_forget_tool,
    build_memory_list_tool,
    build_recall_tool,
    build_remember_tool,
)
from .search_tools import build_search_tools
from .shell_tools import build_shell_tools
from .subagent_tools import SUBAGENT_TOOL_NAMES, build_subagent_tools
from .task_tools import TASK_GOAL_MAX_CHARS, TASK_TOOL_NAMES, build_task_tools
from .todo_tools import build_todo_tools
from .web_tools import build_web_tools
from ...noaa import build_noaa_weather_tool

__all__ = [
    "CHAT_TOOL_NAMES",
    "ChatHubError",
    "SUBAGENT_TOOL_NAMES",
    "TASK_GOAL_MAX_CHARS",
    "TASK_TOOL_NAMES",
    "build_chat_tools",
    "build_code_session_tools",
    "build_expert_tools",
    "build_file_tools",
    "build_forget_tool",
    "build_memory_list_tool",
    "build_prolog_tool",
    "build_recall_tool",
    "build_remember_tool",
    "build_search_tools",
    "build_shell_tools",
    "build_subagent_tools",
    "build_task_tools",
    "build_todo_tools",
    "build_web_tools",
    "calculator",
    "get_builtin_tools",
    "get_current_time",
]


def get_builtin_tools(
    prolog_engine=None,
    memory_manager=None,
    file_tool_config: Optional[Dict[str, Any]] = None,
    file_access_policy=None,
    task_service=None,
    expert_config: Optional[Dict[str, Any]] = None,
    code_session_manager=None,
    skill_registry=None,
    context_skills_provider=None,
    web_config: Optional[Dict[str, Any]] = None,
    chat_hub=None,
    search_backend=None,
) -> List[StructuredTool]:
    tools: List[StructuredTool] = [calculator, get_current_time]

    tools.extend(build_shell_tools())

    if file_tool_config is not None:
        if file_access_policy is not None:
            file_tool_config = {
                **file_tool_config,
                "mode_provider": file_access_policy.scoped_mode,
            }
        tools.extend(build_file_tools(**file_tool_config))
    if expert_config is not None:
        tools.extend(build_expert_tools(**expert_config))
    if skill_registry is not None:
        from .skill_tools import build_skill_tools

        tools.extend(build_skill_tools(skill_registry, context_skills_provider))
    tools.extend(build_todo_tools())

    if task_service is not None:
        tools.extend(build_task_tools(task_service))

    if code_session_manager is not None:
        tools.extend(build_code_session_tools(code_session_manager))

    if web_config is not None:
        tools.extend(build_web_tools(web_config))

    tools.extend(build_chat_tools(chat_hub))
    tools.extend(build_search_tools(search_backend))

    remember_tool = build_remember_tool(memory_manager)
    if remember_tool is not None:
        tools.append(remember_tool)

    recall_tool = build_recall_tool(memory_manager)
    if recall_tool is not None:
        tools.append(recall_tool)

    memory_list_tool = build_memory_list_tool(memory_manager)
    if memory_list_tool is not None:
        tools.append(memory_list_tool)

    forget_tool = build_forget_tool(memory_manager)
    if forget_tool is not None:
        tools.append(forget_tool)

    if prolog_engine is not None:
        tools.append(build_prolog_tool(prolog_engine))

    noaa_tool = build_noaa_weather_tool()
    if noaa_tool is not None:
        tools.append(noaa_tool)

    return tools
