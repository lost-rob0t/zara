"""query_prolog approval gate: KB-classified, canonical lifecycle (slice 30)."""

import asyncio
from pathlib import Path

from langchain_core.messages import AIMessage, HumanMessage, ToolMessage
from langchain_core.tools import StructuredTool, tool

from zara.agent import AgentManager
from zara.agent.approval_policy import ChatApprovalPolicy
from zara.agent.tools.core_tools import build_prolog_tool
from zara.agent.tools.registry import ToolRegistry
from zara.prolog_engine import PrologEngine
from zara.runtime import bridge as runtime_bridge
from zara.runtime import events
from zara.runtime.backend import LangGraphRuntimeBackend
from zara.runtime.commands import ApproveTool, SubmitTurn
from zara.runtime.host import RuntimeHost, RuntimeHostState
from zara.server import PrincipalContext

REPO_ROOT = Path(__file__).resolve().parent.parent

EFFECT_QUERY = 'command_loop:handle_command("greet")'
READ_QUERY = "kb_intents:verb_intent(open, Intent, Args)"


class StubEngine:
    """Canned classifier engine: no Prolog, no execution."""

    def __init__(self, *, effectful: bool) -> None:
        self.effectful = effectful
        self.executed: list[str] = []

    def query_once(self, goal: str):
        if "query_touches_effects" in goal:
            return {} if self.effectful else None
        self.executed.append(goal)
        return {"Result": "stubbed"}


def test_build_prolog_tool_carries_kb_classifier_metadata():
    tool_def = build_prolog_tool(PrologEngine(REPO_ROOT / "main.pl"))
    classifier = (getattr(tool_def, "metadata", None) or {}).get(
        "zara_approval_classifier"
    )
    assert callable(classifier)
    assert classifier({"query": EFFECT_QUERY}) is True
    assert classifier({"query": READ_QUERY}) is False
    assert classifier({"query": "   "}) is False
    # Fail closed on non-dict args: an unclassifiable call cannot pass.
    assert classifier(None) is True


def test_registry_requires_approval_consults_classifier_args():
    registry = ToolRegistry()
    calls: list[dict] = []

    def classifier(args):
        calls.append(dict(args or {}))
        return bool(args and args.get("dangerous"))

    tool_def = StructuredTool.from_function(
        func=lambda value: value,
        name="classified_tool",
        description="classifier-driven tool",
        metadata={"zara_approval_classifier": classifier},
    )
    registry.register_tool(tool_def)

    assert not registry.requires_approval("classified_tool", "chat-1", {"dangerous": False})
    assert registry.requires_approval("classified_tool", "chat-1", {"dangerous": True})
    assert calls and calls[-1] == {"dangerous": True}
    # Fail-closed: no args means the classifier cannot answer.
    assert registry.requires_approval("classified_tool", "chat-1")
    # Tools without the classifier stay ungated.
    @tool("plain_read")
    def plain_read(value: str) -> str:
        """plain read"""

    registry.register_tool(plain_read)
    assert not registry.requires_approval("plain_read", "chat-1")


def test_classifier_failure_fails_closed():
    registry = ToolRegistry()

    def broken(_args):
        raise RuntimeError("classifier exploded")

    tool_def = StructuredTool.from_function(
        func=lambda value: value,
        name="broken_classifier_tool",
        description="broken classifier",
        metadata={"zara_approval_classifier": broken},
    )
    registry.register_tool(tool_def)
    assert registry.requires_approval("broken_classifier_tool", "chat-1", {"x": 1})


class QueryLLM:
    def __init__(self, query: str) -> None:
        self.query = query

    def bind_tools(self, _tools):
        return self

    async def ainvoke(self, messages):
        if isinstance(messages[-1], ToolMessage):
            return AIMessage(content=f"finished: {messages[-1].content}")
        assert isinstance(messages[-1], HumanMessage)
        return AIMessage(
            content="",
            tool_calls=[
                {
                    "name": "query_prolog",
                    "args": {"query": self.query},
                    "id": "query-call-1",
                    "type": "tool_call",
                }
            ],
        )


class EmptyMemory:
    def retrieve(self, _query, k=5):
        return []


class GateConfig:
    config_dir = Path("/nonexistent-zara-query-gate-config")

    def get_llm_config(self):
        return {}

    def get_section(self, name: str):
        sections = {
            "agent": {"conversation_timeout": 60, "max_steps": 4},
            "memory": {"max_chars": 1200, "top_k": 5},
            "tool_approval": {
                "required_tools": [],
                "timeout_seconds": 5.0,
                "max_pending": 4,
            },
        }
        return sections.get(name, {})

    def get_approval_policy_config(self):
        return {"approvals_enabled": True}

    def get_module_search_paths(self):
        return []

    def get_tool_config(self):
        return {"file_tools": False}

    def get_experts_config(self):
        return {"enabled": False, "extra_roots": []}

    def get_agent_system_prompt(self):
        return "Test assistant."


class EventRecorder:
    def __init__(self) -> None:
        self.bus = runtime_bridge.RuntimeEventBus()
        self.events: list[events.RuntimeEvent] = []
        self.waiting = asyncio.Event()

    def __call__(self, event: events.RuntimeEvent):
        self.events.append(event)
        if isinstance(event, events.ToolWaitingForUser):
            self.waiting.set()
        return self.bus.publish(event)


def stop_host(host: RuntimeHost) -> None:
    if host.state not in {
        RuntimeHostState.NEW,
        RuntimeHostState.STOPPED,
        RuntimeHostState.FAILED,
    }:
        host.shutdown("test cleanup").result(timeout=5)
    host.join(timeout=5)


def build_query_runtime(monkeypatch, *, query: str, effectful: bool):
    engine = StubEngine(effectful=effectful)
    monkeypatch.setattr(
        "zara.agent.tools.builtin_tools.get_builtin_tools",
        lambda *_args, **_kwargs: [],
    )
    llm = QueryLLM(query)
    monkeypatch.setattr(
        AgentManager,
        "_create_llm_client",
        lambda _self, _config: llm,
    )
    principal = PrincipalContext("test:query-gate", kind="test")
    manager = AgentManager(
        config=GateConfig(),
        memory_manager=EmptyMemory(),
        principal=principal,
    )
    manager.tool_registry.register_tool(build_prolog_tool(engine))
    recorder = EventRecorder()
    host = RuntimeHost(
        lambda: LangGraphRuntimeBackend(lambda: manager),
        publisher=recorder,
    )
    return host, recorder, engine, manager


def test_effectful_query_waits_for_approval_then_runs(monkeypatch):
    host, recorder, engine, _manager = build_query_runtime(
        monkeypatch, query=EFFECT_QUERY, effectful=True
    )
    try:
        host.start().result(timeout=5)
        host.submit(
            SubmitTurn(text="run the command", conversation_id="chat-1")
        ).result(timeout=5)
        deadline = __import__("time").monotonic() + 10
        while __import__("time").monotonic() < deadline and not any(
            isinstance(event, events.ToolWaitingForUser) for event in recorder.events
        ):
            __import__("time").sleep(0.01)
        assert any(
            isinstance(event, events.ToolWaitingForUser) for event in recorder.events
        ), recorder.events
        assert engine.executed == []

        approved = host.submit(ApproveTool(tool_run_id="query-call-1")).result(timeout=5)
        assert approved.detail == "tool approved"
        deadline = __import__("time").monotonic() + 5
        while __import__("time").monotonic() < deadline and not any(
            isinstance(event, events.OutputReady) for event in recorder.events
        ):
            __import__("time").sleep(0.01)
        assert engine.executed, "approved effectful query must execute"
    finally:
        stop_host(host)


def test_read_query_runs_without_approval(monkeypatch):
    host, recorder, engine, _manager = build_query_runtime(
        monkeypatch, query=READ_QUERY, effectful=False
    )
    try:
        host.start().result(timeout=5)
        host.submit(
            SubmitTurn(text="look it up", conversation_id="chat-2")
        ).result(timeout=5)
        deadline = __import__("time").monotonic() + 5
        while __import__("time").monotonic() < deadline and not any(
            isinstance(event, events.OutputReady) for event in recorder.events
        ):
            __import__("time").sleep(0.01)
        assert any(isinstance(event, events.OutputReady) for event in recorder.events)
        assert not any(
            isinstance(event, events.ToolWaitingForUser) for event in recorder.events
        )
        assert engine.executed, "read query executes directly"
    finally:
        stop_host(host)


def test_allow_all_chat_skips_the_query_gate(monkeypatch):
    host, recorder, engine, manager = build_query_runtime(
        monkeypatch, query=EFFECT_QUERY, effectful=True
    )
    try:
        policy = ChatApprovalPolicy(default_enabled=True)
        policy.set_policy("chat-3", "allow_all", actor="test")
        manager.tool_registry.attach_approval_policy(policy)
        host.start().result(timeout=5)
        host.submit(
            SubmitTurn(text="run the command", conversation_id="chat-3")
        ).result(timeout=5)
        deadline = __import__("time").monotonic() + 5
        while __import__("time").monotonic() < deadline and not any(
            isinstance(event, events.OutputReady) for event in recorder.events
        ):
            __import__("time").sleep(0.01)
        assert any(isinstance(event, events.OutputReady) for event in recorder.events)
        assert not any(
            isinstance(event, events.ToolWaitingForUser) for event in recorder.events
        )
        assert engine.executed, "allow_all chat executes the effectful query directly"
    finally:
        stop_host(host)
