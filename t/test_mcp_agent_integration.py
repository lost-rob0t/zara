from __future__ import annotations

from importlib.metadata import version
from pathlib import Path
import sys

import mcp
import pytest

assert int(version("mcp").split(".", 1)[0]) >= 2

from langchain_core.messages import AIMessage, HumanMessage, ToolMessage

from zara.agent.graph import run_conversation_loop
from zara.agent.tools.registry import ToolRegistry
from zara.runtime import events


FIXTURE = Path(__file__).parent / "fixtures" / "mcp_test_server.py"


class FakeConfig:
    def __init__(self, root: Path):
        self.config_dir = root
        self._mcp = {
            "servers": {
                "fixture": {
                    "transport": "stdio",
                    "command": sys.executable,
                    "args": [str(FIXTURE)],
                    # Slow-runner headroom: spawning this fixture (fresh
                    # Python + imports) exceeds 5s on the 2-vCPU shared CI
                    # container under concurrent load.
                    "connect_timeout": 30.0,
                    "request_timeout": 10.0,
                }
            }
        }

    def get_section(self, name: str):
        return self._mcp if name == "mcp" else {}


class RoutingFakeLLM:
    """Deterministic LLM double proving the normal agent/tool path."""

    def __init__(self):
        self.bound_tools = []
        self.selected_tool = None

    def bind_tools(self, tools):
        self.bound_tools = list(tools)
        return self

    async def ainvoke(self, messages):
        last = messages[-1]
        if isinstance(last, ToolMessage):
            return AIMessage(content=f"MCP result received: {last.content}")

        user_messages = [message for message in messages if isinstance(message, HumanMessage)]
        assert user_messages
        assert "RETE" in str(user_messages[-1].content)
        tool = next(tool for tool in self.bound_tools if tool.name.startswith("mcp__fixture__echo"))
        self.selected_tool = tool.name
        return AIMessage(
            content="",
            tool_calls=[
                {
                    "name": tool.name,
                    "args": {"text": "RETE networks"},
                    "id": "call-mcp-1",
                    "type": "tool_call",
                }
            ],
        )


@pytest.mark.asyncio
async def test_natural_language_turn_selects_discovered_mcp_tool(tmp_path):
    registry = ToolRegistry(config=FakeConfig(tmp_path))
    llm = RoutingFakeLLM()
    state = {
        "messages": [HumanMessage(content="Zara search my documents for RETE networks")],
        "step_count": 0,
        "max_steps": 4,
        "tool_results": [],
    }

    try:
        result = await run_conversation_loop(llm, registry, state)
        assert llm.selected_tool is not None
        assert llm.selected_tool.startswith("mcp__fixture__echo")
        assert any(tool.name == llm.selected_tool for tool in llm.bound_tools)
        assert "RETE networks" in str(result["response"])
        assert result["tool_results"]
        assert result["tool_results"][0]["tool"] == llm.selected_tool
    finally:
        await registry.shutdown_async()


class FailingToolLLM:
    """Deterministic LLM double that calls one fixture tool and records the reply."""

    def __init__(self, tool_prefix: str = "mcp__fixture__fail"):
        self.tool_prefix = tool_prefix
        self.bound_tools = []
        self.saw_status = None
        self.saw_content = None

    def bind_tools(self, tools):
        self.bound_tools = list(tools)
        return self

    async def ainvoke(self, messages):
        last = messages[-1]
        if isinstance(last, ToolMessage):
            self.saw_status = last.status
            self.saw_content = str(last.content)
            return AIMessage(content="the tool failure reached me as an error")

        tool = next(tool for tool in self.bound_tools if tool.name.startswith(self.tool_prefix))
        return AIMessage(
            content="",
            tool_calls=[
                {
                    "name": tool.name,
                    "args": {},
                    "id": "call-mcp-fail-1",
                    "type": "tool_call",
                }
            ],
        )


@pytest.mark.asyncio
async def test_mcp_is_error_payload_surfaces_as_tool_failure(tmp_path):
    registry = ToolRegistry(config=FakeConfig(tmp_path))
    llm = FailingToolLLM()
    published = []
    state = {
        "messages": [HumanMessage(content="Zara ask the fixture tool to fail")],
        "step_count": 0,
        "max_steps": 4,
        "tool_results": [],
    }

    try:
        await run_conversation_loop(llm, registry, state, publisher=published.append)
        assert llm.saw_status == "error"
        assert "fixture tool failure" in llm.saw_content
        failures = [
            event
            for event in published
            if isinstance(event, events.ToolFailed)
            and event.tool_name.startswith("mcp__fixture__fail")
        ]
        assert len(failures) == 1
        completed = [
            event
            for event in published
            if isinstance(event, events.ToolCompleted)
            and event.tool_name.startswith("mcp__fixture__fail")
        ]
        assert completed == []
    finally:
        await registry.shutdown_async()


@pytest.mark.asyncio
async def test_mcp_error_reason_is_secret_free_and_bounded(tmp_path):
    registry = ToolRegistry(config=FakeConfig(tmp_path))
    llm = FailingToolLLM(tool_prefix="mcp__fixture__leak")
    published = []
    state = {
        "messages": [HumanMessage(content="Zara ask the leaky fixture tool")],
        "step_count": 0,
        "max_steps": 4,
        "tool_results": [],
    }

    try:
        await run_conversation_loop(llm, registry, state, publisher=published.append)
        failure = next(
            event
            for event in published
            if isinstance(event, events.ToolFailed)
            and event.tool_name.startswith("mcp__fixture__leak")
        )
        assert "sk-fixture-secret-000" not in failure.reason
        assert len(failure.reason) <= 400
    finally:
        await registry.shutdown_async()


class BatchLLM:
    """One assistant batch: a succeeding MCP tool beside an is_error one."""

    def __init__(self):
        self.leg_inputs = []

    def bind_tools(self, tools):
        self.bound_tools = list(tools)
        return self

    async def ainvoke(self, messages):
        self.leg_inputs.append(list(messages))
        if any(isinstance(message, ToolMessage) for message in messages):
            return AIMessage(content="batch observed")
        echo = next(tool for tool in self.bound_tools if tool.name.startswith("mcp__fixture__echo"))
        fail = next(tool for tool in self.bound_tools if tool.name.startswith("mcp__fixture__fail"))
        return AIMessage(
            content="",
            tool_calls=[
                {
                    "name": echo.name,
                    "args": {"text": "paired evidence"},
                    "id": "call-batch-1",
                    "type": "tool_call",
                },
                {
                    "name": fail.name,
                    "args": {},
                    "id": "call-batch-2",
                    "type": "tool_call",
                },
            ],
        )


@pytest.mark.asyncio
async def test_mcp_error_in_batch_continues_the_turn(tmp_path):
    registry = ToolRegistry(config=FakeConfig(tmp_path))
    llm = BatchLLM()
    published = []
    state = {
        "messages": [HumanMessage(content="Zara run both fixture tools")],
        "step_count": 0,
        "max_steps": 4,
        "tool_results": [],
    }

    try:
        result = await run_conversation_loop(llm, registry, state, publisher=published.append)
        assert len(llm.leg_inputs) == 2
        results = [
            message
            for message in llm.leg_inputs[1]
            if isinstance(message, ToolMessage)
        ]
        assert [message.tool_call_id for message in results] == ["call-batch-1", "call-batch-2"]
        assert results[0].status != "error"
        assert "paired evidence" in str(results[0].content)
        assert results[1].status == "error"
        completed = [
            event
            for event in published
            if isinstance(event, events.ToolCompleted)
        ]
        failed = [
            event
            for event in published
            if isinstance(event, events.ToolFailed)
        ]
        assert len(completed) == 1
        assert len(failed) == 1
        assert result["response"] == "batch observed"
    finally:
        await registry.shutdown_async()
