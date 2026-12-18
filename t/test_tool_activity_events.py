"""#643: the tool-execution seam attaches bounded inputs and file-write diffs.

The tools node is the single emit site for tool runtime events: ToolStarted
carries an optional bounded inputs preview built from the tool-call args, and
ToolCompleted carries the optional bounded unified diff produced by the file
write tooling for write_file/edit_file. Nothing lands in logs or persistence.
"""

from __future__ import annotations

import asyncio
from unittest.mock import Mock

from langchain_core.messages import AIMessage
from langgraph.runtime import ExecutionInfo

from zara.agent.graph import create_tools_node
from zara.agent.tools.file_tools import build_file_tools
from zara.runtime import events


def _tool_node_config():
    runtime = Mock()
    runtime.store = None
    runtime.context = None
    runtime.stream_writer = lambda *args, **kwargs: None
    runtime.execution_info = ExecutionInfo(
        checkpoint_id="test-cp",
        checkpoint_ns="",
        task_id="test-task",
    )
    runtime.server_info = None
    return {"configurable": {"__pregel_runtime": runtime}}


def _state(tool_calls):
    return {
        "messages": [AIMessage(content="", tool_calls=tool_calls)],
        "turn_id": "turn-643",
        "conversation_id": "conversation-643",
        "tool_decisions": {},
    }


def _call(name, call_id, args=None):
    return {"name": name, "args": args or {}, "id": call_id, "type": "tool_call"}


class FileToolRegistry:
    def __init__(self, tools):
        self._tools = {tool.name: tool for tool in tools}

    def to_langchain_tools(self):
        return list(self._tools.values())

    def requires_approval(self, name, conversation_id=None, args=None):
        return False

    def get_tool(self, name):
        return self._tools.get(name)


def _published(published, event_type, tool_run_id):
    return [
        event
        for event in published
        if isinstance(event, event_type) and event.tool_run_id == tool_run_id
    ]


def test_edit_file_tool_events_carry_inputs_and_diff(tmp_path):
    (tmp_path / "notes.txt").write_text("alpha\nbravo\ncharlie\n")
    registry = FileToolRegistry(build_file_tools(base_dir=tmp_path))
    published = []
    node = create_tools_node(registry, publisher=published.append)

    asyncio.run(
        node(
            _state(
                [
                    _call(
                        "edit_file",
                        "call-edit-1",
                        {"path": "notes.txt", "old_text": "bravo", "new_text": "bravo-delta"},
                    )
                ]
            ),
            _tool_node_config(),
        )
    )

    started = _published(published, events.ToolStarted, "call-edit-1")
    assert len(started) == 1
    assert "path=notes.txt" in started[0].inputs
    assert "old_text=bravo" in started[0].inputs

    completed = _published(published, events.ToolCompleted, "call-edit-1")
    assert len(completed) == 1
    assert completed[0].diff.startswith("--- a/notes.txt")
    assert "-bravo" in completed[0].diff
    assert "+bravo-delta" in completed[0].diff


def test_write_file_overwrite_events_carry_inputs_and_diff(tmp_path):
    (tmp_path / "fresh.txt").write_text("created")
    registry = FileToolRegistry(build_file_tools(base_dir=tmp_path))
    published = []
    node = create_tools_node(registry, publisher=published.append)

    asyncio.run(
        node(
            _state(
                [
                    _call(
                        "write_file",
                        "call-write-1",
                        {"path": "fresh.txt", "content": "replaced", "allow_overwrite": True},
                    )
                ]
            ),
            _tool_node_config(),
        )
    )

    completed = _published(published, events.ToolCompleted, "call-write-1")
    assert len(completed) == 1
    assert "-created" in completed[0].diff
    assert "+replaced" in completed[0].diff


def test_write_file_of_a_new_file_carries_inputs_without_diff(tmp_path):
    registry = FileToolRegistry(build_file_tools(base_dir=tmp_path))
    published = []
    node = create_tools_node(registry, publisher=published.append)

    asyncio.run(
        node(
            _state([_call("write_file", "call-new-1", {"path": "new.txt", "content": "x"})]),
            _tool_node_config(),
        )
    )

    started = _published(published, events.ToolStarted, "call-new-1")
    assert len(started) == 1
    assert "path=new.txt" in started[0].inputs
    completed = _published(published, events.ToolCompleted, "call-new-1")
    assert len(completed) == 1
    assert completed[0].diff == ""


def test_writable_only_overwrite_events_carry_no_diff(tmp_path):
    # #659 MAJOR 1: in the writable-but-not-readable configuration the
    # pre-overwrite content is outside the read policy, so no diff may be
    # captured — the write succeeds unchanged without a diff section.
    base = tmp_path / "base"
    readable = tmp_path / "readable"
    writable = tmp_path / "writable"
    base.mkdir()
    readable.mkdir()
    writable.mkdir()
    (writable / "secret.txt").write_text("prior content")
    registry = FileToolRegistry(
        build_file_tools(
            base_dir=base, readable_roots=(readable,), writable_roots=(writable,)
        )
    )
    published = []
    node = create_tools_node(registry, publisher=published.append)

    asyncio.run(
        node(
            _state(
                [
                    _call(
                        "write_file",
                        "call-split-1",
                        {
                            "path": str(writable / "secret.txt"),
                            "content": "replaced",
                            "allow_overwrite": True,
                        },
                    )
                ]
            ),
            _tool_node_config(),
        )
    )

    completed = _published(published, events.ToolCompleted, "call-split-1")
    assert len(completed) == 1
    assert completed[0].diff == ""
    assert (writable / "secret.txt").read_text() == "replaced"


def test_read_tool_events_carry_inputs_without_diff(tmp_path):
    (tmp_path / "plain.txt").write_text("body")
    registry = FileToolRegistry(build_file_tools(base_dir=tmp_path))
    published = []
    node = create_tools_node(registry, publisher=published.append)

    asyncio.run(
        node(
            _state([_call("read_file", "call-read-1", {"path": "plain.txt"})]),
            _tool_node_config(),
        )
    )

    started = _published(published, events.ToolStarted, "call-read-1")
    assert len(started) == 1
    assert "path=plain.txt" in started[0].inputs
    completed = _published(published, events.ToolCompleted, "call-read-1")
    assert len(completed) == 1
    assert completed[0].diff == ""


def test_sibling_file_write_calls_pair_their_own_diffs(tmp_path):
    (tmp_path / "a.txt").write_text("alpha\n")
    (tmp_path / "b.txt").write_text("bravo\n")
    registry = FileToolRegistry(build_file_tools(base_dir=tmp_path))
    published = []
    node = create_tools_node(registry, publisher=published.append)

    asyncio.run(
        node(
            _state(
                [
                    _call("edit_file", "call-a", {"path": "a.txt", "old_text": "alpha", "new_text": "ALPHA"}),
                    _call("edit_file", "call-b", {"path": "b.txt", "old_text": "bravo", "new_text": "BRAVO"}),
                ]
            ),
            _tool_node_config(),
        )
    )

    completed_a = _published(published, events.ToolCompleted, "call-a")
    completed_b = _published(published, events.ToolCompleted, "call-b")
    assert len(completed_a) == 1 and len(completed_b) == 1
    assert "a/notes" not in completed_a[0].diff and "a.txt" in completed_a[0].diff
    assert "ALPHA" in completed_a[0].diff
    assert "BRAVO" in completed_b[0].diff
    assert "ALPHA" not in completed_b[0].diff


def test_failed_edit_reports_the_error_text_without_a_diff(tmp_path):
    (tmp_path / "notes.txt").write_text("alpha\n")
    registry = FileToolRegistry(build_file_tools(base_dir=tmp_path))
    published = []
    node = create_tools_node(registry, publisher=published.append)

    asyncio.run(
        node(
            _state(
                [
                    _call(
                        "edit_file",
                        "call-fail-1",
                        {"path": "notes.txt", "old_text": "missing", "new_text": "x"},
                    )
                ]
            ),
            _tool_node_config(),
        )
    )

    completed = _published(published, events.ToolCompleted, "call-fail-1")
    assert len(completed) == 1
    assert completed[0].diff == ""


def test_tool_inputs_preview_is_bounded(tmp_path):
    from zara.runtime.events import MAX_TOOL_INPUTS_CHARS

    registry = FileToolRegistry(build_file_tools(base_dir=tmp_path))
    published = []
    node = create_tools_node(registry, publisher=published.append)

    asyncio.run(
        node(
            _state(
                [
                    _call(
                        "write_file",
                        "call-big-1",
                        {"path": "big.txt", "content": "y" * (MAX_TOOL_INPUTS_CHARS * 4)},
                    )
                ]
            ),
            _tool_node_config(),
        )
    )

    started = _published(published, events.ToolStarted, "call-big-1")
    assert len(started) == 1
    assert started[0].inputs
    assert len(started[0].inputs) <= MAX_TOOL_INPUTS_CHARS
