import asyncio
from pathlib import Path
import threading
import time

import pytest

from langchain_core.messages import AIMessage, HumanMessage, ToolMessage
from langchain_core.tools import tool

from zara.agent import AgentManager
from zara.agent.approval import ApprovalRequest, ToolApprovalController, ToolApprovalError
from zara.agent.approval_policy import ChatApprovalPolicy
from zara.agent.tools.registry import ToolRegistry
from zara.runtime import bridge as runtime_bridge
from zara.runtime import events
from zara.runtime.backend import (
    AgentRuntimeBackend,
    LangGraphRuntimeBackend,
    RuntimeBackend,
    UnsupportedRuntimeCommand,
)
from zara.runtime.commands import (
    ApprovalInputsReceipt,
    ApprovalPolicyReceipt,
    ApproveTool,
    CancelTurn,
    ClearToolAlways,
    FetchApprovalInputs,
    FetchChatApprovalPolicy,
    AllowToolAlways,
    RejectTool,
    RestartRuntime,
    SetChatApprovalPolicy,
    SubmitTurn,
)
from zara.runtime.host import RuntimeHost, RuntimeHostState
from zara.server import PrincipalContext


class ApprovalConfig:
    """Test config whose policy stores live under the test's own tmp_path.

    ``config_dir`` must be the calling test's ``tmp_path`` directory: the
    agent attaches its ChatApprovalPolicy store under it, and a fixed or
    shared directory persists allow-always memory and allow_all policy
    across tests (writable on root-container CI runners), silently
    disabling the approval gate.
    """

    def __init__(
        self,
        config_dir: Path,
        *,
        required_tools=("approval_effect",),
        timeout_seconds=5.0,
        max_pending=4,
    ) -> None:
        self.config_dir = config_dir
        self.required_tools = list(required_tools)
        self.timeout_seconds = timeout_seconds
        self.max_pending = max_pending

    def get_llm_config(self):
        return {}

    def get_section(self, name: str):
        sections = {
            "agent": {"conversation_timeout": 60, "max_steps": 4},
            "memory": {"max_chars": 1200, "top_k": 5},
            "tool_approval": {
                "required_tools": self.required_tools,
                "timeout_seconds": self.timeout_seconds,
                "max_pending": self.max_pending,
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


class EmptyMemory:
    def retrieve(self, _query, k=5):
        return []


class ApprovalLLM:
    def __init__(self, secret: str) -> None:
        self.secret = secret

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
                    "name": "approval_effect",
                    "args": {"value": self.secret},
                    "id": "approval-call-1",
                    "type": "tool_call",
                }
            ],
        )


class MultipleApprovalLLM:
    def __init__(self, *, duplicate_ids=False) -> None:
        self.duplicate_ids = duplicate_ids

    def bind_tools(self, _tools):
        return self

    async def ainvoke(self, messages):
        if isinstance(messages[-1], ToolMessage):
            return AIMessage(content="all effects finished")
        second_id = "approval-call-1" if self.duplicate_ids else "approval-call-2"
        return AIMessage(
            content="",
            tool_calls=[
                {
                    "name": "approval_effect",
                    "args": {"value": "first"},
                    "id": "approval-call-1",
                    "type": "tool_call",
                },
                {
                    "name": "approval_effect",
                    "args": {"value": "second"},
                    "id": second_id,
                    "type": "tool_call",
                },
            ],
        )


class EventRecorder:
    def __init__(self) -> None:
        self.bus = runtime_bridge.RuntimeEventBus()
        self.events: list[events.RuntimeEvent] = []
        self.waiting = threading.Event()
        self.output_ready = threading.Event()

    def __call__(self, event: events.RuntimeEvent):
        self.events.append(event)
        if isinstance(event, events.ToolWaitingForUser):
            self.waiting.set()
        if isinstance(event, events.OutputReady):
            self.output_ready.set()
        return self.bus.publish(event)


def stop_host(host: RuntimeHost) -> None:
    if host.state not in {
        RuntimeHostState.NEW,
        RuntimeHostState.STOPPED,
        RuntimeHostState.FAILED,
    }:
        host.shutdown("test cleanup").result(timeout=5)
    host.join(timeout=5)


def build_runtime(
    monkeypatch,
    *,
    config_dir,
    secret="PRIVATE-TOOL-ARGUMENT",
    config=None,
    principal_id="test:approval-owner",
    llm=None,
    effect_error=None,
):
    """Build one runtime host whose approval store roots at ``config_dir``.

    ``config_dir`` must be the test's own ``tmp_path`` directory: the agent
    attaches its ChatApprovalPolicy store under it, and a fixed or shared
    directory persists allow-always memory and allow_all policy across
    tests (writable on root-container CI runners), silently disabling the
    approval gate.
    """
    effects: list[str] = []

    @tool("approval_effect")
    def approval_effect(value: str) -> str:
        """Record one deterministic approval-protected side effect."""
        if effect_error is not None:
            raise RuntimeError(effect_error)
        effects.append(value)
        return "effect complete"

    monkeypatch.setattr(
        "zara.agent.tools.builtin_tools.get_builtin_tools",
        lambda *_args, **_kwargs: [],
    )
    llm = llm or ApprovalLLM(secret)
    monkeypatch.setattr(
        AgentManager,
        "_create_llm_client",
        lambda _self, _config: llm,
    )
    principal = PrincipalContext(principal_id, kind="test")
    manager = AgentManager(
        config=config or ApprovalConfig(config_dir),
        memory_manager=EmptyMemory(),
        principal=principal,
    )
    manager.tool_registry.register_tool(approval_effect)
    recorder = EventRecorder()
    host = RuntimeHost(
        lambda: LangGraphRuntimeBackend(lambda: manager),
        publisher=recorder,
    )
    return host, recorder, manager, effects


def wait_for_tool_event(recorder, event_type, tool_run_id, timeout=3.0):
    deadline = time.monotonic() + timeout
    while time.monotonic() < deadline:
        if any(
            isinstance(event, event_type)
            and getattr(event, "tool_run_id", None) == tool_run_id
            for event in recorder.events
        ):
            return True
        time.sleep(0.01)
    return False


def _secret_preview_leaks(recorded, secret):
    """Return events whose repr carries the secret outside the sanctioned
    ToolStarted inputs preview (#643 narrowed the old blanket invariant)."""
    import dataclasses

    leaks = []
    for event in recorded:
        if secret not in repr(event):
            continue
        if isinstance(event, events.ToolStarted):
            stripped = dataclasses.replace(event, inputs="")
            if secret not in repr(stripped):
                continue
        leaks.append(type(event).__name__)
    return leaks


def test_required_tool_waits_for_runtime_approval_and_runs_once(monkeypatch, tmp_path):
    secret = "PRIVATE-TOOL-ARGUMENT"
    host, recorder, _manager, effects = build_runtime(
        monkeypatch,
        config_dir=tmp_path / "approval-config",
        secret=secret,
    )

    try:
        host.start().result(timeout=5)
        receipt = host.submit(
            SubmitTurn(text="perform the protected effect", conversation_id="conversation-1")
        ).result(timeout=5)

        assert receipt.turn_id is not None
        assert recorder.waiting.wait(timeout=3), recorder.events
        assert effects == []

        approved = host.submit(
            ApproveTool(tool_run_id="approval-call-1")
        ).result(timeout=5)
        assert approved.detail == "tool approved"
        assert recorder.output_ready.wait(timeout=5)
        assert effects == [secret]

        lifecycle = [
            type(event)
            for event in recorder.events
            if getattr(event, "tool_run_id", None) == "approval-call-1"
        ]
        assert lifecycle == [
            events.ToolQueued,
            events.ToolWaitingForUser,
            events.ToolStarted,
            events.ToolCompleted,
        ]
        assert _secret_preview_leaks(recorder.events, secret) == []
    finally:
        stop_host(host)


def test_reject_never_runs_tool_and_replay_fails_closed(monkeypatch, tmp_path):
    secret = "PRIVATE-REJECTION-ARGUMENT"
    rejection = "PRIVATE-REJECTION-REASON"
    host, recorder, _manager, effects = build_runtime(
        monkeypatch,
        config_dir=tmp_path / "approval-config",
        secret=secret,
    )

    try:
        host.start().result(timeout=5)
        host.submit(SubmitTurn(text="reject the effect")).result(timeout=5)
        assert recorder.waiting.wait(timeout=3), recorder.events

        rejected = host.submit(
            RejectTool(tool_run_id="approval-call-1", reason=rejection)
        ).result(timeout=5)
        assert rejected.detail == "tool rejected"
        assert recorder.output_ready.wait(timeout=5)
        assert effects == []
        assert any(
            isinstance(event, events.ToolCancelled)
            and event.tool_run_id == "approval-call-1"
            and event.reason == "tool rejected"
            for event in recorder.events
        )

        with pytest.raises(ToolApprovalError, match="not pending"):
            host.submit(ApproveTool(tool_run_id="approval-call-1")).result(timeout=5)
        rendered_events = repr(recorder.events)
        assert secret not in rendered_events
        assert rejection not in rendered_events
    finally:
        stop_host(host)


def test_wrong_id_does_not_release_pending_tool(monkeypatch, tmp_path):
    host, recorder, _manager, effects = build_runtime(
        monkeypatch,
        config_dir=tmp_path / "approval-config",
    )

    try:
        host.start().result(timeout=5)
        host.submit(SubmitTurn(text="keep waiting")).result(timeout=5)
        assert recorder.waiting.wait(timeout=3), recorder.events

        with pytest.raises(ToolApprovalError, match="not pending"):
            host.submit(ApproveTool(tool_run_id="wrong-id")).result(timeout=5)
        assert effects == []

        host.submit(ApproveTool(tool_run_id="approval-call-1")).result(timeout=5)
        assert recorder.output_ready.wait(timeout=5)
        assert len(effects) == 1
    finally:
        stop_host(host)


def test_cancelled_pending_turn_cannot_be_approved(monkeypatch, tmp_path):
    host, recorder, manager, effects = build_runtime(
        monkeypatch,
        config_dir=tmp_path / "approval-config",
    )

    try:
        host.start().result(timeout=5)
        receipt = host.submit(SubmitTurn(text="cancel before effect")).result(timeout=5)
        assert receipt.turn_id is not None
        assert recorder.waiting.wait(timeout=3), recorder.events

        cancelled = host.submit(CancelTurn(turn_id=receipt.turn_id)).result(timeout=5)
        assert cancelled.detail == "turn cancelled"
        with pytest.raises(ToolApprovalError, match="not pending"):
            host.submit(ApproveTool(tool_run_id="approval-call-1")).result(timeout=5)
        assert effects == []
        assert manager.approval_controller.pending_count == 0
        assert any(
            isinstance(event, events.ToolCancelled)
            and event.tool_run_id == "approval-call-1"
            for event in recorder.events
        )
    finally:
        stop_host(host)


def test_approval_timeout_rejects_without_side_effect(monkeypatch, tmp_path):
    config = ApprovalConfig(tmp_path / "approval-config", timeout_seconds=0.05)
    host, recorder, manager, effects = build_runtime(
        monkeypatch,
        config_dir=tmp_path / "approval-config",
        config=config,
    )

    try:
        host.start().result(timeout=5)
        host.submit(SubmitTurn(text="let approval expire")).result(timeout=5)
        assert recorder.waiting.wait(timeout=3), recorder.events
        assert recorder.output_ready.wait(timeout=5)
        assert effects == []
        assert manager.approval_controller.pending_count == 0
        assert any(
            isinstance(event, events.ToolCancelled)
            and event.reason == "approval timeout"
            for event in recorder.events
        )
    finally:
        stop_host(host)


def test_tool_without_approval_policy_preserves_direct_execution(monkeypatch, tmp_path):
    config = ApprovalConfig(tmp_path / "approval-config", required_tools=())
    host, recorder, _manager, effects = build_runtime(
        monkeypatch,
        config_dir=tmp_path / "approval-config",
        config=config,
    )

    try:
        host.start().result(timeout=5)
        host.submit(SubmitTurn(text="run directly")).result(timeout=5)
        assert recorder.output_ready.wait(timeout=5)
        assert len(effects) == 1
        assert not any(
            isinstance(event, events.ToolWaitingForUser)
            for event in recorder.events
        )
        lifecycle = [
            type(event)
            for event in recorder.events
            if getattr(event, "tool_run_id", None) == "approval-call-1"
        ]
        assert lifecycle == [
            events.ToolQueued,
            events.ToolStarted,
            events.ToolCompleted,
        ]
    finally:
        stop_host(host)


def test_all_approvals_are_collected_before_any_tool_runs(monkeypatch, tmp_path):
    host, recorder, _manager, effects = build_runtime(
        monkeypatch,
        config_dir=tmp_path / "approval-config",
        llm=MultipleApprovalLLM(),
    )

    try:
        host.start().result(timeout=5)
        host.submit(SubmitTurn(text="run both effects")).result(timeout=5)
        assert wait_for_tool_event(
            recorder, events.ToolWaitingForUser, "approval-call-1"
        )
        host.submit(ApproveTool(tool_run_id="approval-call-1")).result(timeout=5)
        assert wait_for_tool_event(
            recorder, events.ToolWaitingForUser, "approval-call-2"
        )
        assert effects == []

        host.submit(ApproveTool(tool_run_id="approval-call-2")).result(timeout=5)
        assert recorder.output_ready.wait(timeout=5)
        assert effects == ["first", "second"]
    finally:
        stop_host(host)


def test_duplicate_tool_call_ids_degrade_per_call_and_complete(monkeypatch, tmp_path):
    host, recorder, _manager, effects = build_runtime(
        monkeypatch,
        config_dir=tmp_path / "approval-config",
        llm=MultipleApprovalLLM(duplicate_ids=True),
    )

    try:
        host.start().result(timeout=5)
        receipt = host.submit(SubmitTurn(text="invalid duplicate calls")).result(timeout=5)
        assert receipt.turn_id is not None
        assert wait_for_tool_event(
            recorder, events.ToolWaitingForUser, "approval-call-1"
        )
        host.submit(ApproveTool(tool_run_id="approval-call-1")).result(timeout=5)
        assert recorder.output_ready.wait(timeout=5)
        assert effects == ["first"]
        assert not any(
            isinstance(event, events.AgentFailed) for event in recorder.events
        )
        assert not any(
            isinstance(event, events.ToolWaitingForUser)
            and event.tool_run_id != "approval-call-1"
            for event in recorder.events
        )
    finally:
        stop_host(host)


def test_removed_tool_cannot_run_after_approval(monkeypatch, tmp_path):
    host, recorder, manager, effects = build_runtime(
        monkeypatch,
        config_dir=tmp_path / "approval-config",
    )

    try:
        host.start().result(timeout=5)
        host.submit(SubmitTurn(text="remove before approval")).result(timeout=5)
        assert recorder.waiting.wait(timeout=3), recorder.events
        manager.tool_registry.unregister_tool("approval_effect")

        host.submit(ApproveTool(tool_run_id="approval-call-1")).result(timeout=5)
        assert recorder.output_ready.wait(timeout=5)
        assert effects == []
        assert any(
            isinstance(event, events.ToolFailed)
            and event.reason == "Tool approval_effect is no longer available."
            for event in recorder.events
        )
    finally:
        stop_host(host)


def test_tool_failure_reports_bounded_secret_free_error_and_completes_turn(monkeypatch, tmp_path):
    effect_error = "PRIVATE-PROVIDER-FAILURE api_key=sk-lease-secret"
    host, recorder, _manager, effects = build_runtime(
        monkeypatch,
        config_dir=tmp_path / "approval-config",
        effect_error=effect_error,
    )

    try:
        host.start().result(timeout=5)
        receipt = host.submit(SubmitTurn(text="failing approved effect")).result(timeout=5)
        assert receipt.turn_id is not None
        assert recorder.waiting.wait(timeout=3), recorder.events
        host.submit(ApproveTool(tool_run_id="approval-call-1")).result(timeout=5)
        assert wait_for_tool_event(recorder, events.ToolFailed, "approval-call-1")
        failed = next(
            event
            for event in recorder.events
            if isinstance(event, events.ToolFailed)
            and event.tool_run_id == "approval-call-1"
        )
        assert "PRIVATE-PROVIDER-FAILURE" in failed.reason
        assert len(failed.reason) <= 400
        assert "sk-lease-secret" not in repr(recorder.events)
        assert not any(
            isinstance(event, events.AgentFailed) for event in recorder.events
        )
        assert effects == []
        assert recorder.output_ready.wait(timeout=5)
    finally:
        stop_host(host)


def test_cancellation_after_tool_start_emits_tool_terminal(monkeypatch, tmp_path):
    host, recorder, manager, effects = build_runtime(
        monkeypatch,
        config_dir=tmp_path / "approval-config",
    )
    manager.tool_registry.unregister_tool("approval_effect")

    @tool("approval_effect")
    async def approval_effect(value: str) -> str:
        """Wait until the runtime cancels this approved invocation."""
        await asyncio.Event().wait()
        effects.append(value)
        return "unreachable"

    manager.tool_registry.register_tool(approval_effect)

    try:
        host.start().result(timeout=5)
        receipt = host.submit(SubmitTurn(text="cancel running tool")).result(timeout=5)
        assert receipt.turn_id is not None
        assert recorder.waiting.wait(timeout=3), recorder.events
        host.submit(ApproveTool(tool_run_id="approval-call-1")).result(timeout=5)
        assert wait_for_tool_event(recorder, events.ToolStarted, "approval-call-1")

        host.submit(CancelTurn(turn_id=receipt.turn_id)).result(timeout=5)
        assert wait_for_tool_event(recorder, events.ToolCancelled, "approval-call-1")
        assert effects == []
    finally:
        stop_host(host)


def test_restart_cancels_pending_approval_without_running_tool(monkeypatch, tmp_path):
    host, recorder, manager, effects = build_runtime(
        monkeypatch,
        config_dir=tmp_path / "approval-config",
    )

    try:
        host.start().result(timeout=5)
        host.submit(SubmitTurn(text="restart while waiting")).result(timeout=5)
        assert recorder.waiting.wait(timeout=3), recorder.events
        restarted = host.submit(RestartRuntime(reason="test restart")).result(timeout=5)
        assert restarted.detail == "runtime restarted"
        assert effects == []
        assert manager.approval_controller.pending_count == 0
        with pytest.raises(ToolApprovalError, match="not pending"):
            host.submit(ApproveTool(tool_run_id="approval-call-1")).result(timeout=5)
    finally:
        stop_host(host)


def test_principal_runtime_approval_state_is_isolated(monkeypatch, tmp_path):
    first_host, first_events, _first_manager, first_effects = build_runtime(
        monkeypatch,
        config_dir=tmp_path / "approval-config",
        principal_id="test:first-principal",
    )
    second_host, second_events, _second_manager, second_effects = build_runtime(
        monkeypatch,
        config_dir=tmp_path / "approval-config",
        principal_id="test:second-principal",
    )

    try:
        first_host.start().result(timeout=5)
        second_host.start().result(timeout=5)
        first_host.submit(SubmitTurn(text="first effect")).result(timeout=5)
        second_host.submit(SubmitTurn(text="second effect")).result(timeout=5)
        assert first_events.waiting.wait(timeout=3), first_events.events
        assert second_events.waiting.wait(timeout=3), second_events.events

        first_host.submit(ApproveTool(tool_run_id="approval-call-1")).result(timeout=5)
        assert first_events.output_ready.wait(timeout=5)
        assert len(first_effects) == 1
        assert second_effects == []

        second_host.submit(RejectTool(tool_run_id="approval-call-1")).result(timeout=5)
        assert second_events.output_ready.wait(timeout=5)
        assert second_effects == []
    finally:
        stop_host(first_host)
        stop_host(second_host)


@pytest.mark.asyncio
async def test_pending_approval_capacity_is_bounded():
    controller = ToolApprovalController(timeout_seconds=5.0, max_pending=1)
    first = asyncio.create_task(
        controller.wait_for_decision(
            ApprovalRequest("call-1", "tool", "turn-1")
        )
    )
    await asyncio.sleep(0)

    with pytest.raises(ToolApprovalError, match="capacity"):
        await controller.wait_for_decision(
            ApprovalRequest("call-2", "tool", "turn-2")
        )

    await controller.cancel_turn("turn-1")
    assert (await first).decision == "cancel"
    assert controller.pending_count == 0


@pytest.mark.asyncio
async def test_rejected_tool_result_is_reported_as_unsuccessful(monkeypatch, tmp_path):
    host, _recorder, manager, effects = build_runtime(
        monkeypatch,
        config_dir=tmp_path / "approval-config",
    )
    task = asyncio.create_task(
        manager.process_async(
            "reject direct manager turn",
            turn_id="turn-direct",
            conversation_id="conversation-direct",
        )
    )
    deadline = time.monotonic() + 3.0
    while manager.approval_controller.pending_count == 0:
        assert time.monotonic() < deadline
        await asyncio.sleep(0.01)

    await manager.reject_tool("approval-call-1")
    result = await asyncio.wait_for(task, timeout=5)

    assert effects == []
    assert result["tool_results"] == [
        {
            "tool": "approval_effect",
            "success": False,
            "result": "Tool approval_effect was not approved.",
        }
    ]
    await manager.shutdown_async()
    assert host.state is RuntimeHostState.NEW


def test_registry_rejects_unbounded_or_unsafe_tool_names():
    @tool("bad name")
    def invalid_tool() -> str:
        """Never register."""
        return "unreachable"

    with pytest.raises(ValueError, match="tool name is invalid"):
        ToolRegistry().register_tool(invalid_tool)


@pytest.mark.parametrize(
    ("approval_request", "message"),
    [
        (ApprovalRequest("call", "tool", ""), "active turn"),
        (ApprovalRequest("", "tool", "turn"), "identifier"),
        (ApprovalRequest("x" * 257, "tool", "turn"), "identifier"),
        (ApprovalRequest("call", "bad name", "turn"), "metadata"),
    ],
)
@pytest.mark.asyncio
async def test_invalid_approval_request_fails_before_publication(
    approval_request, message
):
    published = []
    controller = ToolApprovalController(publisher=published.append)

    with pytest.raises(ToolApprovalError, match=message):
        await controller.wait_for_decision(approval_request)

    assert published == []
    assert controller.pending_count == 0


@pytest.mark.asyncio
async def test_shutdown_cancels_pending_once_and_replay_fails_closed():
    published = []
    controller = ToolApprovalController(publisher=published.append)
    pending = asyncio.create_task(
        controller.wait_for_decision(ApprovalRequest("call", "tool", "turn"))
    )
    await asyncio.sleep(0)

    with pytest.raises(ToolApprovalError, match="already pending"):
        await controller.wait_for_decision(ApprovalRequest("call", "tool", "turn"))
    await controller.shutdown()

    assert (await pending).decision == "cancel"
    assert controller.pending_count == 0
    assert sum(isinstance(event, events.ToolCancelled) for event in published) == 1
    assert published[-1].reason == "runtime shutdown"
    with pytest.raises(ToolApprovalError, match="not pending"):
        await controller.approve("call")


@pytest.mark.asyncio
async def test_first_terminal_decision_fences_approve_cancel_race():
    approved_controller = ToolApprovalController()
    approved = asyncio.create_task(
        approved_controller.wait_for_decision(
            ApprovalRequest("approved", "tool", "turn-approved")
        )
    )
    await asyncio.sleep(0)
    await approved_controller.approve("approved")
    await approved_controller.cancel_turn("turn-approved")
    assert (await approved).decision == "approve"

    cancelled_controller = ToolApprovalController()
    cancelled = asyncio.create_task(
        cancelled_controller.wait_for_decision(
            ApprovalRequest("cancelled", "tool", "turn-cancelled")
        )
    )
    await asyncio.sleep(0)
    await cancelled_controller.cancel_turn("turn-cancelled")
    with pytest.raises(ToolApprovalError, match="not pending"):
        await cancelled_controller.approve("cancelled")
    assert (await cancelled).decision == "cancel"


# --- slice 22: per-chat approval decisions and input receipts --------------------


def test_allow_tool_always_approves_pending_run_and_records_memory(monkeypatch, tmp_path):
    host, recorder, manager, effects = build_runtime(
        monkeypatch,
        config_dir=tmp_path / "approval-config",
    )

    try:
        host.start().result(timeout=5)
        host.submit(
            SubmitTurn(text="always allow this effect", conversation_id="conversation-1")
        ).result(timeout=5)
        assert recorder.waiting.wait(timeout=3), recorder.events

        allowed = host.submit(
            AllowToolAlways(
                conversation_id="conversation-1",
                tool_name="approval_effect",
                tool_run_id="approval-call-1",
            )
        ).result(timeout=5)
        assert allowed.detail == "tool allowed always"
        assert recorder.output_ready.wait(timeout=5)
        assert len(effects) == 1

        policy = manager.tool_registry.approval_policy
        assert policy.allows_tool("conversation-1", "approval_effect") is True
        assert policy.allowed_tools("conversation-1") == ("approval_effect",)
        assert policy.policy_for("conversation-1") == "ask"
    finally:
        stop_host(host)


def test_allow_tool_always_without_run_id_records_memory_only(monkeypatch, tmp_path):
    host, recorder, manager, effects = build_runtime(
        monkeypatch,
        config_dir=tmp_path / "approval-config",
    )

    try:
        host.start().result(timeout=5)
        host.submit(
            SubmitTurn(text="record memory first", conversation_id="conversation-1")
        ).result(timeout=5)
        assert recorder.waiting.wait(timeout=3), recorder.events

        allowed = host.submit(
            AllowToolAlways(
                conversation_id="conversation-1",
                tool_name="approval_effect",
            )
        ).result(timeout=5)
        assert allowed.detail == "tool allowed always"
        assert manager.tool_registry.approval_policy.allows_tool(
            "conversation-1", "approval_effect"
        )
        assert effects == []

        host.submit(ApproveTool(tool_run_id="approval-call-1")).result(timeout=5)
        assert recorder.output_ready.wait(timeout=5)
        assert len(effects) == 1
    finally:
        stop_host(host)


def test_allow_tool_always_stale_run_fails_command_but_keeps_memory(monkeypatch, tmp_path):
    host, recorder, manager, effects = build_runtime(
        monkeypatch,
        config_dir=tmp_path / "approval-config",
    )

    try:
        host.start().result(timeout=5)
        host.submit(SubmitTurn(text="approve then go stale", conversation_id="c1")).result(
            timeout=5
        )
        assert recorder.waiting.wait(timeout=3), recorder.events
        host.submit(ApproveTool(tool_run_id="approval-call-1")).result(timeout=5)
        assert recorder.output_ready.wait(timeout=5)

        with pytest.raises(ToolApprovalError, match="not pending"):
            host.submit(
                AllowToolAlways(
                    conversation_id="c1",
                    tool_name="approval_effect",
                    tool_run_id="approval-call-1",
                )
            ).result(timeout=5)
        assert manager.tool_registry.approval_policy.allows_tool(
            "c1", "approval_effect"
        )
    finally:
        stop_host(host)


def test_allow_always_memory_bypasses_future_prompts_in_that_chat(monkeypatch, tmp_path):
    host, recorder, _manager, effects = build_runtime(
        monkeypatch,
        config_dir=tmp_path / "approval-config",
    )

    try:
        host.start().result(timeout=5)
        host.submit(
            SubmitTurn(text="first turn waits", conversation_id="conversation-1")
        ).result(timeout=5)
        assert recorder.waiting.wait(timeout=3), recorder.events
        host.submit(
            AllowToolAlways(
                conversation_id="conversation-1",
                tool_name="approval_effect",
                tool_run_id="approval-call-1",
            )
        ).result(timeout=5)
        assert recorder.output_ready.wait(timeout=5)

        recorder.events.clear()
        host.submit(
            SubmitTurn(text="second turn runs free", conversation_id="conversation-1")
        ).result(timeout=5)
        deadline = time.monotonic() + 5
        while len(effects) < 2 and time.monotonic() < deadline:
            time.sleep(0.01)
        assert len(effects) == 2
        assert not any(
            isinstance(event, events.ToolWaitingForUser) for event in recorder.events
        )
    finally:
        stop_host(host)


def test_allow_always_memory_is_scoped_to_one_chat(monkeypatch, tmp_path):
    host, recorder, _manager, effects = build_runtime(
        monkeypatch,
        config_dir=tmp_path / "approval-config",
    )

    try:
        host.start().result(timeout=5)
        host.submit(
            SubmitTurn(text="grant memory", conversation_id="conversation-1")
        ).result(timeout=5)
        assert recorder.waiting.wait(timeout=3), recorder.events
        host.submit(
            AllowToolAlways(
                conversation_id="conversation-1",
                tool_name="approval_effect",
                tool_run_id="approval-call-1",
            )
        ).result(timeout=5)
        assert recorder.output_ready.wait(timeout=5)

        recorder.events.clear()
        host.submit(
            SubmitTurn(text="other chat still waits", conversation_id="conversation-2")
        ).result(timeout=5)
        assert wait_for_tool_event(
            recorder, events.ToolWaitingForUser, "approval-call-1"
        )
        assert len(effects) == 1
    finally:
        stop_host(host)


def test_set_chat_approval_policy_allow_all_runs_without_prompt(monkeypatch, tmp_path):
    host, recorder, manager, effects = build_runtime(
        monkeypatch,
        config_dir=tmp_path / "approval-config",
    )

    try:
        host.start().result(timeout=5)
        receipt = host.submit(
            SetChatApprovalPolicy(conversation_id="conversation-1", policy="allow_all")
        ).result(timeout=5)
        assert receipt.detail == "approval policy set"
        assert receipt.policy == "allow_all"
        assert receipt.conversation_id == "conversation-1"

        host.submit(
            SubmitTurn(text="yolo turn", conversation_id="conversation-1")
        ).result(timeout=5)
        assert recorder.output_ready.wait(timeout=5)
        assert len(effects) == 1
        assert not any(
            isinstance(event, events.ToolWaitingForUser) for event in recorder.events
        )
        assert manager.approval_controller.pending_count == 0
    finally:
        stop_host(host)


def test_set_chat_approval_policy_command_validates_policy():
    with pytest.raises(ValueError, match="policy"):
        SetChatApprovalPolicy(conversation_id="c1", policy="yolo")
    with pytest.raises(ValueError, match="conversation_id"):
        SetChatApprovalPolicy(conversation_id="  ", policy="ask")
    with pytest.raises(ValueError, match="tool_name"):
        AllowToolAlways(conversation_id="c1", tool_name="")
    with pytest.raises(ValueError, match="conversation_id"):
        FetchChatApprovalPolicy(conversation_id="")


def test_clear_tool_always_command_validates_names():
    with pytest.raises(ValueError, match="conversation_id"):
        ClearToolAlways(conversation_id="", tool_name="bash")
    with pytest.raises(ValueError, match="tool_name"):
        ClearToolAlways(conversation_id="c1", tool_name="  ")
    command = ClearToolAlways(conversation_id="c1", tool_name="bash")
    assert command.conversation_id == "c1"
    assert command.tool_name == "bash"


def test_clear_tool_always_dispatch_revokes_and_reports_fresh_state(
    monkeypatch, tmp_path
):
    host, _recorder, manager, _effects = build_runtime(
        monkeypatch,
        config_dir=tmp_path / "clear-config",
    )

    try:
        host.start().result(timeout=5)
        host.submit(
            AllowToolAlways(
                conversation_id="conversation-1",
                tool_name="approval_effect",
            )
        ).result(timeout=5)

        receipt = host.submit(
            ClearToolAlways(conversation_id="conversation-1", tool_name="approval_effect")
        ).result(timeout=5)
        assert isinstance(receipt, ApprovalPolicyReceipt)
        assert receipt.revoked is True
        assert receipt.conversation_id == "conversation-1"
        assert receipt.policy == "ask"
        assert receipt.allowed_tools == ()

        again = host.submit(
            ClearToolAlways(conversation_id="conversation-1", tool_name="approval_effect")
        ).result(timeout=5)
        assert isinstance(again, ApprovalPolicyReceipt)
        assert again.revoked is False
        assert again.allowed_tools == ()
        assert manager.tool_registry.approval_policy.allows_tool(
            "conversation-1", "approval_effect"
        ) is False
    finally:
        stop_host(host)


def test_clear_tool_always_dispatch_without_bare_runtime_backend_fails_closed():
    host = RuntimeHost(lambda: RuntimeBackend(), publisher=lambda _event: None)

    try:
        host.start().result(timeout=5)
        with pytest.raises(UnsupportedRuntimeCommand):
            host.submit(
                ClearToolAlways(conversation_id="conversation-1", tool_name="bash")
            ).result(timeout=5)
    finally:
        stop_host(host)


def build_approval_backend(monkeypatch, config_dir):
    """Build one unstarted backend whose approval store roots at ``config_dir``."""
    monkeypatch.setattr(
        "zara.agent.tools.builtin_tools.get_builtin_tools",
        lambda *_args, **_kwargs: [],
    )
    monkeypatch.setattr(
        AgentManager,
        "_create_llm_client",
        lambda _self, _config: ApprovalLLM("PRIVATE-TOOL-ARGUMENT"),
    )
    manager = AgentManager(
        config=ApprovalConfig(config_dir),
        memory_manager=EmptyMemory(),
        principal=PrincipalContext("test:approval-owner", kind="test"),
    )
    backend = LangGraphRuntimeBackend(lambda: manager)
    return backend, manager


@pytest.mark.asyncio
async def test_backend_clear_tool_always_revokes_grant_and_returns_state(
    monkeypatch, tmp_path
):
    backend, manager = build_approval_backend(
        monkeypatch, tmp_path / "approval-config"
    )
    store = manager.tool_registry.approval_policy
    store.allow_tool_always("conversation-1", "bash", actor="desktop")

    await backend.start()
    await backend.allow_tool_always("conversation-1", "code_environment")
    assert store.allowed_tools("conversation-1") == ("bash", "code_environment")

    revoked, policy, allowed = backend.clear_tool_always(
        "conversation-1", "code_environment", actor="desktop"
    )

    assert revoked is True
    assert policy == "ask"
    assert allowed == ("bash",)
    assert store.allows_tool("conversation-1", "code_environment") is False

    store_path = tmp_path / "approval-config" / "approval_policies.json"
    reloaded = ChatApprovalPolicy(default_enabled=True, store_path=store_path)
    assert reloaded.allows_tool("conversation-1", "code_environment") is False
    assert reloaded.allowed_tools("conversation-1") == ("bash",)


@pytest.mark.asyncio
async def test_backend_clear_tool_always_missing_grant_is_clean_no_op(
    monkeypatch, tmp_path
):
    backend, manager = build_approval_backend(
        monkeypatch, tmp_path / "approval-config"
    )
    store = manager.tool_registry.approval_policy
    store.allow_tool_always("conversation-1", "bash", actor="desktop")

    await backend.start()
    revoked, policy, allowed = backend.clear_tool_always(
        "conversation-1", "web:fetch", actor="desktop"
    )

    assert revoked is False
    assert policy == "ask"
    assert allowed == ("bash",)
    assert store.allows_tool("conversation-1", "bash") is True


def test_bare_backend_clear_tool_always_is_unsupported():
    with pytest.raises(UnsupportedRuntimeCommand):
        RuntimeBackend().clear_tool_always("c1", "bash", actor="desktop")


@pytest.mark.asyncio
async def test_facade_clear_tool_always_forwards_to_delegate(monkeypatch, tmp_path):
    monkeypatch.setattr(
        "zara.agent.tools.builtin_tools.get_builtin_tools",
        lambda *_args, **_kwargs: [],
    )
    monkeypatch.setattr(
        AgentManager,
        "_create_llm_client",
        lambda _self, _config: ApprovalLLM("PRIVATE-TOOL-ARGUMENT"),
    )
    manager = AgentManager(
        config=ApprovalConfig(tmp_path / "approval-config"),
        memory_manager=EmptyMemory(),
        principal=PrincipalContext("test:approval-owner", kind="test"),
    )
    facade = AgentRuntimeBackend(lambda: manager)

    await facade.start()
    await facade.allow_tool_always("conversation-1", "bash")
    revoked, _policy, allowed = facade.clear_tool_always(
        "conversation-1", "bash", actor="desktop"
    )

    assert revoked is True
    assert allowed == ()


def test_fetch_chat_approval_policy_returns_state(monkeypatch, tmp_path):
    host, recorder, _manager, _effects = build_runtime(
        monkeypatch,
        config_dir=tmp_path / "approval-config",
    )

    try:
        host.start().result(timeout=5)
        initial = host.submit(
            FetchChatApprovalPolicy(conversation_id="conversation-1")
        ).result(timeout=5)
        assert isinstance(initial, ApprovalPolicyReceipt)
        assert initial.detail == "approval policy"
        assert initial.policy == "ask"
        assert initial.allowed_tools == ()
        assert initial.conversation_id == "conversation-1"

        host.submit(
            AllowToolAlways(
                conversation_id="conversation-1",
                tool_name="approval_effect",
            )
        ).result(timeout=5)

        updated = host.submit(
            FetchChatApprovalPolicy(conversation_id="conversation-1")
        ).result(timeout=5)
        assert updated.policy == "ask"
        assert updated.allowed_tools == ("approval_effect",)
    finally:
        stop_host(host)


def test_fetch_approval_inputs_returns_preview_and_events_stay_secret_free(
    monkeypatch,
    tmp_path,
):
    secret = "PRIVATE-TOOL-ARGUMENT"
    host, recorder, _manager, _effects = build_runtime(
        monkeypatch,
        config_dir=tmp_path / "approval-config",
        secret=secret,
    )

    try:
        host.start().result(timeout=5)
        host.submit(
            SubmitTurn(text="inspect inputs", conversation_id="conversation-1")
        ).result(timeout=5)
        assert recorder.waiting.wait(timeout=3), recorder.events

        receipt = host.submit(
            FetchApprovalInputs(tool_run_id="approval-call-1")
        ).result(timeout=5)
        assert isinstance(receipt, ApprovalInputsReceipt)
        assert receipt.tool_name == "approval_effect"
        assert "value" in receipt.inputs
        assert secret in receipt.inputs
        assert len(receipt.inputs) <= 400
        assert _secret_preview_leaks(recorder.events, secret) == []
    finally:
        stop_host(host)


def test_fetch_approval_inputs_unknown_or_resolved_run_fails_closed(monkeypatch, tmp_path):
    host, recorder, _manager, effects = build_runtime(
        monkeypatch,
        config_dir=tmp_path / "approval-config",
    )

    try:
        host.start().result(timeout=5)
        with pytest.raises(ToolApprovalError, match="not pending"):
            host.submit(FetchApprovalInputs(tool_run_id="never-created")).result(
                timeout=5
            )

        host.submit(SubmitTurn(text="resolve then query")).result(timeout=5)
        assert recorder.waiting.wait(timeout=3), recorder.events
        host.submit(ApproveTool(tool_run_id="approval-call-1")).result(timeout=5)
        assert recorder.output_ready.wait(timeout=5)

        with pytest.raises(ToolApprovalError, match="not pending"):
            host.submit(FetchApprovalInputs(tool_run_id="approval-call-1")).result(
                timeout=5
            )
        assert len(effects) == 1
    finally:
        stop_host(host)


@pytest.mark.asyncio
async def test_controller_pending_inputs_bound_and_scoped_to_pending_runs():
    published = []
    controller = ToolApprovalController(publisher=published.append)
    pending = asyncio.create_task(
        controller.wait_for_decision(
            ApprovalRequest("call", "tool", "turn"), inputs="value='secret-value'"
        )
    )
    await asyncio.sleep(0)

    assert controller.pending_inputs("call") == "value='secret-value'"
    assert controller.pending_tool_name("call") == "tool"
    assert controller.pending_inputs("missing") is None
    assert controller.pending_tool_name("missing") is None

    await controller.approve("call")
    assert (await pending).decision == "approve"
    assert controller.pending_inputs("call") is None
    assert controller.pending_tool_name("call") is None


@pytest.mark.asyncio
async def test_controller_clamps_oversized_inputs_records():
    published = []
    controller = ToolApprovalController(publisher=published.append)
    pending = asyncio.create_task(
        controller.wait_for_decision(
            ApprovalRequest("call", "tool", "turn"), inputs="x" * 5000
        )
    )
    await asyncio.sleep(0)

    assert controller.pending_inputs("call") is not None
    assert len(controller.pending_inputs("call")) <= 400
    await controller.reject("call")
    await pending


def test_approval_inputs_preview_bounds_and_sanitizes_args():
    from zara.agent.approval import approval_inputs_preview

    preview = approval_inputs_preview(
        {"value": "PRIVATE-ARG", "count": 2, "path": "/tmp/x"}
    )
    assert preview.startswith("value=")
    assert "PRIVATE-ARG" in preview
    assert "count=2" in preview
    assert "\n" not in preview
    assert "\x1b" not in preview
    assert approval_inputs_preview({}) == ""
    assert approval_inputs_preview("not-a-mapping") == ""
    assert approval_inputs_preview({"value": "x" * 2000}) == "value=" + "x" * 117 + "..."
    long_preview = approval_inputs_preview(
        {f"key{index}": "y" * 200 for index in range(40)}
    )
    assert len(long_preview) <= 400
    assert long_preview.endswith("...")
