import asyncio

import pytest

from zara.agent.tools.builtin_tools import get_builtin_tools
from zara.agent.tools.chat_tools import (
    CHAT_MESSAGE_MAX_CHARS,
    CHAT_RESPONSIBILITY_MAX_CHARS,
    ChatHubError,
    build_chat_tools,
)


class FakeHub:
    def __init__(self) -> None:
        self.spawned: list[dict] = []
        self.sent: list[tuple[str, str]] = []
        self.acted: list[tuple[str, str, str | None]] = []
        self.reads: list[tuple[str, int]] = []
        self.spawn_error: Exception | None = None
        self.send_error: Exception | None = None
        self.chats: dict[str, dict] = {}

    async def spawn(self, name, responsibility):
        if self.spawn_error is not None:
            raise self.spawn_error
        self.spawned.append({"name": name, "responsibility": responsibility})
        chat_id = f"chat-{len(self.spawned):04d}"
        self.chats[chat_id] = {
            "chat_id": chat_id,
            "name": name,
            "responsibility": responsibility,
            "status": "running",
            "turns": 0,
        }
        return dict(self.chats[chat_id])

    async def send(self, chat_id, message):
        if self.send_error is not None:
            raise self.send_error
        self.sent.append((chat_id, message))
        self.chats[chat_id]["turns"] += 1
        return f"reply to: {message}"

    async def act(self, chat_id, action, value=None):
        if chat_id not in self.chats:
            raise ChatHubError(f"unknown chat '{chat_id}'")
        self.acted.append((chat_id, action, value))
        if action == "stop":
            self.chats[chat_id]["status"] = "stopped"
            return f"Chat {chat_id} stopped."
        if action == "steer":
            self.chats[chat_id]["responsibility"] = value
            return f"Chat {chat_id} redirected."
        return f"Chat {chat_id} {action} acknowledged."

    async def read(self, chat_id, lines=80):
        self.reads.append((chat_id, lines))
        return f"transcript of {chat_id}"

    async def status(self, chat_id):
        if chat_id not in self.chats:
            raise ChatHubError(f"unknown chat '{chat_id}'")
        return dict(self.chats[chat_id])

    async def list_chats(self):
        return list(self.chats.values())


@pytest.fixture
def hub():
    return FakeHub()


@pytest.fixture
def tools(hub):
    return build_chat_tools(hub)


def by_name(tools, name):
    return {tool.name: tool for tool in tools}[name]


def test_chat_tools_omitted_without_hub():
    assert build_chat_tools(None) == []


def test_chat_tools_registered_with_hub(hub):
    tools = get_builtin_tools(chat_hub=hub)
    names = {tool.name for tool in tools}
    assert {
        "chat_spawn",
        "chat_send",
        "chat_act",
        "chat_read",
        "chat_status",
        "chat_list",
    } <= names


def test_chat_spawn_reports_chat(hub, tools):
    result = asyncio.run(
        by_name(tools, "chat_spawn").ainvoke(
            {"name": "research", "responsibility": "Track agent updates."}
        )
    )
    assert "chat-0001" in result
    assert "research" in result
    assert hub.spawned == [
        {"name": "research", "responsibility": "Track agent updates."}
    ]


def test_chat_spawn_rejects_oversized_responsibility(hub, tools):
    result = asyncio.run(
        by_name(tools, "chat_spawn").ainvoke(
            {
                "name": "research",
                "responsibility": "x" * (CHAT_RESPONSIBILITY_MAX_CHARS + 1),
            }
        )
    )
    assert "responsibility" in result.lower()
    assert hub.spawned == []


def test_chat_spawn_rejects_empty_name(hub, tools):
    result = asyncio.run(
        by_name(tools, "chat_spawn").ainvoke(
            {"name": "   ", "responsibility": "Track things."}
        )
    )
    assert "name" in result.lower()
    assert hub.spawned == []


def test_chat_spawn_maps_hub_error(hub, tools):
    hub.spawn_error = ChatHubError("chat limit (8) reached")
    result = asyncio.run(
        by_name(tools, "chat_spawn").ainvoke(
            {"name": "research", "responsibility": "Track things."}
        )
    )
    assert "chat limit" in result


def test_chat_send_returns_reply(hub, tools):
    asyncio.run(by_name(tools, "chat_spawn").ainvoke({"name": "r", "responsibility": "x"}))
    result = asyncio.run(
        by_name(tools, "chat_send").ainvoke({"chat_id": "chat-0001", "message": "hello"})
    )
    assert result == "reply to: hello"
    assert hub.sent == [("chat-0001", "hello")]


def test_chat_send_rejects_oversized_message(hub, tools):
    result = asyncio.run(
        by_name(tools, "chat_send").ainvoke(
            {"chat_id": "chat-0001", "message": "x" * (CHAT_MESSAGE_MAX_CHARS + 1)}
        )
    )
    assert "message" in result.lower()
    assert hub.sent == []


def test_chat_send_maps_hub_error(hub, tools):
    hub.send_error = ChatHubError("unknown chat 'chat-nope'")
    result = asyncio.run(
        by_name(tools, "chat_send").ainvoke({"chat_id": "chat-nope", "message": "hi"})
    )
    assert "unknown chat" in result


def test_chat_act_stop(hub, tools):
    asyncio.run(by_name(tools, "chat_spawn").ainvoke({"name": "r", "responsibility": "x"}))
    result = asyncio.run(
        by_name(tools, "chat_act").ainvoke({"chat_id": "chat-0001", "action": "stop"})
    )
    assert "stopped" in result
    assert hub.acted == [("chat-0001", "stop", None)]


def test_chat_act_steer_requires_value(hub, tools):
    result = asyncio.run(
        by_name(tools, "chat_act").ainvoke({"chat_id": "chat-0001", "action": "steer"})
    )
    assert "value" in result.lower()
    assert hub.acted == []


def test_chat_act_steer_changes_direction(hub, tools):
    asyncio.run(by_name(tools, "chat_spawn").ainvoke({"name": "r", "responsibility": "old"}))
    result = asyncio.run(
        by_name(tools, "chat_act").ainvoke(
            {"chat_id": "chat-0001", "action": "steer", "value": "focus on CI"}
        )
    )
    assert "redirected" in result
    assert hub.acted == [("chat-0001", "steer", "focus on CI")]


def test_chat_act_interrupt_and_context(hub, tools):
    asyncio.run(by_name(tools, "chat_spawn").ainvoke({"name": "r", "responsibility": "x"}))
    interrupt = asyncio.run(
        by_name(tools, "chat_act").ainvoke({"chat_id": "chat-0001", "action": "interrupt"})
    )
    context = asyncio.run(
        by_name(tools, "chat_act").ainvoke(
            {"chat_id": "chat-0001", "action": "context", "value": "new material"}
        )
    )
    assert "interrupt" in interrupt
    assert "acknowledged" in context
    assert hub.acted == [
        ("chat-0001", "interrupt", None),
        ("chat-0001", "context", "new material"),
    ]


def test_chat_act_rejects_unknown_action(hub, tools):
    result = asyncio.run(
        by_name(tools, "chat_act").ainvoke({"chat_id": "chat-0001", "action": "explode"})
    )
    assert "explode" in result
    assert "steer" in result
    assert hub.acted == []


def test_chat_act_maps_unknown_chat(hub, tools):
    result = asyncio.run(
        by_name(tools, "chat_act").ainvoke({"chat_id": "chat-nope", "action": "stop"})
    )
    assert "unknown chat" in result


def test_chat_read_returns_transcript(hub, tools):
    result = asyncio.run(
        by_name(tools, "chat_read").ainvoke({"chat_id": "chat-0001", "lines": 40})
    )
    assert "transcript" in result
    assert hub.reads == [("chat-0001", 40)]


def test_chat_status_renders_fields(hub, tools):
    asyncio.run(
        by_name(tools, "chat_spawn").ainvoke(
            {"name": "research", "responsibility": "Track agent updates."}
        )
    )
    result = asyncio.run(by_name(tools, "chat_status").ainvoke({"chat_id": "chat-0001"}))
    assert "chat-0001" in result
    assert "running" in result
    assert "Track agent updates." in result


def test_chat_status_maps_unknown_chat(hub, tools):
    result = asyncio.run(by_name(tools, "chat_status").ainvoke({"chat_id": "chat-nope"}))
    assert "unknown chat" in result


def test_chat_list_formats_rows(hub, tools):
    asyncio.run(by_name(tools, "chat_spawn").ainvoke({"name": "research", "responsibility": "Track updates."}))
    result = asyncio.run(by_name(tools, "chat_list").ainvoke({}))
    assert "chat-0001" in result
    assert "research" in result
    assert "Track updates." in result


def test_chat_list_empty(hub, tools):
    result = asyncio.run(by_name(tools, "chat_list").ainvoke({}))
    assert "no chats" in result.lower()


def test_chat_state_changing_tools_require_approval(hub):
    tools = {tool.name: tool for tool in build_chat_tools(hub)}
    for name in ("chat_spawn", "chat_send", "chat_act"):
        assert tools[name].metadata.get("zara_requires_approval") is True


def test_chat_read_only_tools_stay_read_only(hub):
    tools = {tool.name: tool for tool in build_chat_tools(hub)}
    for name in ("chat_read", "chat_status", "chat_list"):
        assert (tools[name].metadata or {}).get("zara_requires_approval") is not True


def test_chat_act_interrupt_cancels_in_flight_send(hub):
    class _InFlightHub(FakeHub):
        def __init__(self):
            super().__init__()
            self.interrupted = False

        async def send(self, chat_id, message):
            self.sent.append((chat_id, message))
            for _ in range(200):
                if self.interrupted:
                    return f"turn interrupted: {message}"
                await asyncio.sleep(0.01)
            return "no interrupt arrived"

        async def act(self, chat_id, action, value=None):
            if action == "interrupt":
                self.interrupted = True
            return await super().act(chat_id, action, value=value)

    flight_hub = _InFlightHub()
    flight = build_chat_tools(flight_hub)
    flight_hub.chats["chat-0001"] = {"chat_id": "chat-0001"}

    async def scenario():
        send_task = asyncio.create_task(
            by_name(flight, "chat_send").ainvoke(
                {"chat_id": "chat-0001", "message": "long turn"}
            )
        )
        await asyncio.sleep(0.05)
        interrupt_result = await by_name(flight, "chat_act").ainvoke(
            {"chat_id": "chat-0001", "action": "interrupt"}
        )
        send_result = await send_task
        return interrupt_result, send_result

    interrupt_result, send_result = asyncio.run(scenario())
    assert ("chat-0001", "interrupt", None) in flight_hub.acted
    assert "interrupt" in interrupt_result.lower()
    assert "interrupted: long turn" in send_result
