from __future__ import annotations

import asyncio
import textwrap
import threading

import pytest
from langchain_core.tools import StructuredTool

from zara.agent.tools.registry import ToolRegistry
from zara.plugins import PluginManager, PluginState, RuntimeStatus
from zara.runtime.bridge import RuntimeEventBus
from zara.runtime.turn_context import TurnCapabilityLease, bind_turn_capability_lease


def _write_plugin(path, *, name: str, tool_name: str | None = None):
    tool_block = ""
    if tool_name is not None:
        tool_block = textwrap.dedent(
            f"""
            def read(value: str) -> str:
                return value

            def _tools():
                return [StructuredTool.from_function(
                    read,
                    name={tool_name!r},
                    description="composition authorization test tool",
                )]
            """
        )
    else:
        tool_block = "def _tools():\n    return []\n"

    path.write_text(
        textwrap.dedent(
            f"""
            from langchain_core.tools import StructuredTool
            from zara.plugins import PluginMetadata, ServicePlugin

            {textwrap.indent(tool_block, '            ').lstrip()}

            class Plugin(ServicePlugin):
                metadata = PluginMetadata(name={name!r}, version="1")

                def tools(self):
                    return _tools()

                def start(self, runtime):
                    pass

                def stop(self):
                    pass

            def create_plugin():
                return Plugin()
            """
        )
    )


def _write_cancellable_plugin(path, *, name: str, tool_name: str):
    path.write_text(
        textwrap.dedent(
            f"""
            from langchain_core.tools import StructuredTool
            from zara.plugins import (
                PluginMetadata,
                ServicePlugin,
                current_tool_cancellation,
            )

            def read(value: str) -> str:
                cancellation = current_tool_cancellation()
                return "cancelled" if cancellation.wait(timeout=0.5) else "missed"

            def _tools():
                return [StructuredTool.from_function(
                    read,
                    name={tool_name!r},
                    description="cancellable composition authorization test tool",
                    metadata={{"zara_supports_cancellation": True}},
                )]

            class Plugin(ServicePlugin):
                metadata = PluginMetadata(name={name!r}, version="1")

                def tools(self):
                    return _tools()

                def start(self, runtime):
                    pass

                def stop(self):
                    pass

            def create_plugin():
                return Plugin()
            """
        )
    )


def _manager(tmp_path, registry, *, allowed=(), invoker=None, lifecycle_timeout=1.0):
    bus = RuntimeEventBus()

    def configuration(plugin_name):
        if plugin_name == "consumer":
            return {"compose_capabilities": list(allowed)}
        return {}

    return PluginManager(
        (tmp_path,),
        configuration_provider=configuration,
        status_provider=lambda: RuntimeStatus("running", True, 1),
        dispatcher=lambda _command: None,
        subscriber=bus.subscribe,
        tool_registrar=registry.register_tools,
        tool_unregistrar=registry.unregister_tools,
        publisher=lambda _event: None,
        lifecycle_timeout=lifecycle_timeout,
        capability_approval_provider=lambda _name: False,
        capability_invoker=invoker or (lambda name, request: {"name": name, **request}),
    )


def _composition_manager(tmp_path, registry, *, allowed):
    """PluginManager wired like RuntimeHost._start_plugins (issue 483)."""
    bus = RuntimeEventBus()

    def configuration(plugin_name):
        if plugin_name == "consumer":
            return {"compose_capabilities": list(allowed)}
        return {}

    return PluginManager(
        (tmp_path,),
        configuration_provider=configuration,
        status_provider=lambda: RuntimeStatus("running", True, 1),
        dispatcher=lambda _command: None,
        subscriber=bus.subscribe,
        tool_registrar=registry.register_tools,
        tool_unregistrar=registry.unregister_tools,
        publisher=lambda _event: None,
        lifecycle_timeout=1.0,
        capability_approval_provider=registry.requires_approval,
        capability_invoker=lambda name, request: registry.invoke_composed_tool(
            name, request
        ),
    )


@pytest.mark.asyncio
async def test_capability_resolution_is_authorized_for_the_calling_plugin(tmp_path):
    _write_plugin(tmp_path / "consumer.py", name="consumer")
    _write_plugin(tmp_path / "provider.py", name="provider", tool_name="provider.read")
    registry = ToolRegistry()
    manager = _manager(tmp_path, registry, allowed=("provider.read",))
    await manager.start()

    handle = manager._resolve_capability("consumer", "provider.read")
    assert handle is not None
    assert handle.plugin_name == "provider"

    await manager.stop()


@pytest.mark.asyncio
async def test_unauthorized_caller_cannot_resolve_capability(tmp_path):
    _write_plugin(tmp_path / "consumer.py", name="consumer")
    _write_plugin(tmp_path / "provider.py", name="provider", tool_name="provider.read")
    registry = ToolRegistry()
    manager = _manager(tmp_path, registry, allowed=())
    await manager.start()

    with pytest.raises(PermissionError, match="not authorized"):
        manager._resolve_capability("consumer", "provider.read")

    await manager.stop()


@pytest.mark.asyncio
async def test_turn_cancellation_fences_inflight_composed_result(tmp_path):
    _write_plugin(tmp_path / "consumer.py", name="consumer")
    _write_plugin(tmp_path / "provider.py", name="provider", tool_name="provider.read")
    registry = ToolRegistry()
    invocation_started = threading.Event()
    release_invocation = threading.Event()

    def invoke(_name, _request):
        invocation_started.set()
        assert release_invocation.wait(timeout=1.0)
        return {"status": "stale"}

    manager = _manager(
        tmp_path,
        registry,
        allowed=("provider.read",),
        invoker=invoke,
    )
    await manager.start()
    handle = manager._resolve_capability("consumer", "provider.read")
    assert handle is not None
    lease = TurnCapabilityLease("turn-1")

    def invoke_bound():
        with bind_turn_capability_lease(lease):
            return manager._invoke_capability(
                "consumer",
                handle,
                {"value": "status"},
            )

    invocation = asyncio.create_task(asyncio.to_thread(invoke_bound))
    assert await asyncio.to_thread(invocation_started.wait, 1.0)

    lease.invalidate()
    release_invocation.set()

    with pytest.raises(RuntimeError, match="cancelled|stale"):
        await invocation

    await manager.stop()


@pytest.mark.asyncio
async def test_turn_cancellation_before_registration_fails_closed(tmp_path):
    _write_plugin(tmp_path / "consumer.py", name="consumer")
    _write_plugin(tmp_path / "provider.py", name="provider", tool_name="provider.read")
    registry = ToolRegistry()
    underlying_calls = 0

    def invoke(_name, _request):
        nonlocal underlying_calls
        underlying_calls += 1
        return {"status": "should-not-run"}

    manager = _manager(
        tmp_path,
        registry,
        allowed=("provider.read",),
        invoker=invoke,
    )
    await manager.start()
    handle = manager._resolve_capability("consumer", "provider.read")
    assert handle is not None
    lease = TurnCapabilityLease("turn-1")
    lease.invalidate()

    with bind_turn_capability_lease(lease):
        with pytest.raises(RuntimeError, match="cancelled|stale"):
            manager._invoke_capability(
                "consumer",
                handle,
                {"value": "status"},
            )

    assert underlying_calls == 0
    await manager.stop()


@pytest.mark.asyncio
async def test_turn_scoped_composition_fails_closed_when_plain_thread_loses_context(tmp_path):
    _write_plugin(tmp_path / "consumer.py", name="consumer")
    _write_plugin(tmp_path / "provider.py", name="provider", tool_name="provider.read")
    registry = ToolRegistry()
    underlying_calls = 0

    def invoke(_name, _request):
        nonlocal underlying_calls
        underlying_calls += 1
        return {"status": "escaped"}

    manager = _manager(
        tmp_path,
        registry,
        allowed=("provider.read",),
        invoker=invoke,
    )
    await manager.start()
    handle = manager._resolve_capability("consumer", "provider.read")
    assert handle is not None
    lease = TurnCapabilityLease("turn-1")
    outcome = []

    def invoke_without_propagated_context():
        try:
            manager._invoke_capability("consumer", handle, {"value": "status"})
        except Exception as error:
            outcome.append(error)

    with bind_turn_capability_lease(lease):
        worker = threading.Thread(target=invoke_without_propagated_context)
        worker.start()
        worker.join(timeout=1.0)

    assert not worker.is_alive()
    assert len(outcome) == 1
    assert isinstance(outcome[0], RuntimeError)
    assert "turn capability context" in str(outcome[0])
    assert underlying_calls == 0
    await manager.stop()


@pytest.mark.asyncio
async def test_stop_times_out_blocking_composed_invocation_and_fences_late_result(tmp_path):
    _write_plugin(tmp_path / "consumer.py", name="consumer")
    _write_plugin(tmp_path / "provider.py", name="provider", tool_name="provider.read")
    registry = ToolRegistry()
    invocation_started = threading.Event()
    release_invocation = threading.Event()

    def invoke(_name, _request):
        invocation_started.set()
        assert release_invocation.wait(timeout=2.0)
        return {"status": "late"}

    manager = _manager(
        tmp_path,
        registry,
        allowed=("provider.read",),
        invoker=invoke,
    )
    await manager.start()
    handle = manager._resolve_capability("consumer", "provider.read")
    assert handle is not None
    lease = TurnCapabilityLease("turn-1")

    def invoke_bound():
        with bind_turn_capability_lease(lease):
            return manager._invoke_capability(
                "consumer",
                handle,
                {"value": "status"},
            )

    invocation = asyncio.create_task(asyncio.to_thread(invoke_bound))
    assert await asyncio.to_thread(invocation_started.wait, 1.0)

    # Startup uses the normal lifecycle budget. This assertion targets only the
    # stop/drain deadline; shrinking the budget before start made plugin tool
    # registration scheduler-sensitive under the adversarial hash-seed jobs.
    manager._lifecycle_timeout = 0.1
    stop_task = asyncio.create_task(manager.stop())
    try:
        await asyncio.wait_for(asyncio.shield(stop_task), timeout=0.5)
    except asyncio.TimeoutError:
        release_invocation.set()
        await stop_task
        pytest.fail("plugin manager stop exceeded the configured lifecycle deadline")

    diagnostics = manager.diagnostics()
    assert any(
        item.state is PluginState.FAILED
        and "active capability invocations" in item.error
        for item in diagnostics
        if item.name in {"consumer", "provider"}
    )

    release_invocation.set()
    with pytest.raises(RuntimeError, match="cancelled|stale"):
        await invocation


@pytest.mark.asyncio
async def test_turn_cancellation_signals_cancellable_composed_tool_before_stale_fence(tmp_path):
    _write_plugin(tmp_path / "consumer.py", name="consumer")
    _write_cancellable_plugin(
        tmp_path / "provider.py",
        name="provider",
        tool_name="provider.read",
    )
    registry = ToolRegistry()
    observed_results = []

    def invoke(name, request):
        result = registry.invoke_composed_tool(name, request)
        observed_results.append(result)
        return result

    manager = _manager(
        tmp_path,
        registry,
        allowed=("provider.read",),
        invoker=invoke,
    )
    await manager.start()
    handle = manager._resolve_capability("consumer", "provider.read")
    assert handle is not None
    lease = TurnCapabilityLease("turn-1")

    def invoke_bound():
        with bind_turn_capability_lease(lease):
            return manager._invoke_capability(
                "consumer",
                handle,
                {"value": "status"},
            )

    invocation = asyncio.create_task(asyncio.to_thread(invoke_bound))

    def wait_for_registration():
        with manager._invocation_condition:
            return manager._invocation_condition.wait_for(
                lambda: bool(manager._active_capability_invocations),
                timeout=1.0,
            )

    assert await asyncio.to_thread(wait_for_registration)
    lease.invalidate()
    manager.cancel_capability_turn("turn-1")

    with pytest.raises(RuntimeError, match="cancelled|stale"):
        await asyncio.wait_for(invocation, timeout=1.0)

    assert observed_results == ["cancelled"]
    await manager.stop()


@pytest.mark.asyncio
async def test_capability_write_composition_refuses_without_conversation_scope(tmp_path):
    """Issue 483: the capability surface has no acting conversation, so a
    composed file write must refuse instead of inheriting the global default."""
    from zara.agent.tools.file_access import FileAccessPolicy

    _write_plugin(tmp_path / "consumer.py", name="consumer")
    _write_plugin(tmp_path / "provider.py", name="provider", tool_name="write_file")
    registry = ToolRegistry()
    registry.attach_file_access_policy(FileAccessPolicy(default_mode="sandbox"))
    manager = _composition_manager(tmp_path, registry, allowed=("write_file",))
    await manager.start()

    handle = manager._resolve_capability("consumer", "write_file")
    assert handle is not None
    lease = TurnCapabilityLease("turn-1")
    with pytest.raises(PermissionError):
        with bind_turn_capability_lease(lease):
            manager._invoke_capability("consumer", handle, {"path": "x.txt", "content": "y"})

    await manager.stop()


@pytest.mark.asyncio
async def test_capability_write_composition_refuses_under_bound_ask_scope(tmp_path):
    from zara.agent.tools.file_access import FileAccessPolicy, bind_file_access_scope

    _write_plugin(tmp_path / "consumer.py", name="consumer")
    _write_plugin(tmp_path / "provider.py", name="provider", tool_name="write_file")
    policy = FileAccessPolicy(default_mode="sandbox")
    policy.set_mode("c-ask", "ask", expected_revision=0, actor="test")
    registry = ToolRegistry()
    registry.attach_file_access_policy(policy)
    manager = _composition_manager(tmp_path, registry, allowed=("write_file",))
    await manager.start()

    lease = TurnCapabilityLease("turn-1")
    with bind_file_access_scope("c-ask"):
        handle = manager._resolve_capability("consumer", "write_file")
        assert handle is not None
        assert handle.requires_approval is True
        with bind_turn_capability_lease(lease):
            with pytest.raises(PermissionError):
                manager._invoke_capability(
                    "consumer", handle, {"path": "x.txt", "content": "y"}
                )

    await manager.stop()
