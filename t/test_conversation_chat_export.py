"""Write-through chat export beside the ConversationStore (#486).

The SQLite store stays the runtime source of truth: exports fire on turn
completion (terminal message saves), never break a save, never touch the
read path, and carry every recorded turn including the symbolic projection.
"""

from __future__ import annotations

import json
import logging
from pathlib import Path

import pytest

from zara.chat_export import (
    ChatExportConfig,
    ChatExportStore,
    bind_live_chat_export,
    resolve_export_roots,
)
from zara.database import DatabaseManager
from zara.desktop.conversation import ConversationStore, MessageRecord
from zara.desktop.conversation.models import MessageRole, MessageStatus
from zara.desktop.conversation.symbolic_projection import (
    SymbolicConversationProjection,
)


def make_store(tmp_path: Path) -> ConversationStore:
    return ConversationStore(DatabaseManager(tmp_path / "zara.db"))


def add_terminal_message(
    store: ConversationStore,
    conversation_id: str,
    *,
    message_id: str,
    role: MessageRole = MessageRole.USER,
    content: str = "hello",
    status: MessageStatus = MessageStatus.COMPLETE,
    sequence: int | None = None,
) -> MessageRecord:
    message = MessageRecord(
        id=message_id,
        conversation_id=conversation_id,
        sequence=sequence or store.next_sequence(conversation_id),
        turn_id="turn-1",
        role=role,
        content=content,
        status=status,
        error="",
        tool_run_id=None,
        created_at="2026-12-14T10:00:00.000000",
        updated_at="2026-12-14T10:00:00.000000",
    )
    store.save_message(message)
    return message


def bind_enabled(
    store: ConversationStore,
    tmp_path: Path,
    *,
    mode: str = "org+json",
    scope: str = "project",
    project_root: Path | None = None,
) -> Path:
    config = ChatExportConfig(enabled=True, mode=mode, scope=scope)
    root = resolve_export_roots(
        config,
        project_root=project_root if project_root is not None else tmp_path,
        global_root=tmp_path / "global-chats",
    )[0]
    bind_live_chat_export(
        store,
        config,
        project_root=project_root if project_root is not None else tmp_path,
        global_root=tmp_path / "global-chats",
    )
    return root


class TestDisabledByDefault:
    def test_disabled_config_writes_zero_files(self, tmp_path):
        store = make_store(tmp_path)
        chats_root = tmp_path / ".zara" / "chats"
        config = ChatExportConfig.from_section({"enabled": False})
        bind_live_chat_export(
            store, config, project_root=tmp_path, global_root=tmp_path / "global"
        )

        conversation = store.create_conversation("Quiet chat")
        add_terminal_message(store, conversation.id, message_id="m1")

        assert not chats_root.exists()
        assert not (tmp_path / "global").exists()

    def test_disabled_config_binds_nothing(self, tmp_path):
        store = make_store(tmp_path)

        result = bind_live_chat_export(
            store,
            ChatExportConfig.from_section({"enabled": False}),
            project_root=tmp_path,
        )

        assert result is None
        assert store._chat_export is None


class TestWriteThrough:
    def test_turn_completion_exports_org_and_json(self, tmp_path):
        store = make_store(tmp_path)
        root = bind_enabled(store, tmp_path)

        conversation = store.create_conversation("Exported chat")
        add_terminal_message(store, conversation.id, message_id="m1")
        add_terminal_message(
            store,
            conversation.id,
            message_id="m2",
            role=MessageRole.ASSISTANT,
            content="world",
        )

        org = (root / f"{conversation.id}.org").read_text(encoding="utf-8")
        assert ":ID: " + conversation.id in org
        assert "hello" in org
        assert "world" in org
        payload = json.loads(
            (root / f"{conversation.id}.json").read_text(encoding="utf-8")
        )
        assert [message["id"] for message in payload["messages"]] == ["m1", "m2"]
        assert payload["conversation"]["title"] == "Exported chat"
        assert payload["conversation"]["principal_id"] == store.storage_principal_id

    def test_mode_org_writes_no_json_sidecar(self, tmp_path):
        store = make_store(tmp_path)
        root = bind_enabled(store, tmp_path, mode="org")

        conversation = store.create_conversation("Org only")
        add_terminal_message(store, conversation.id, message_id="m1")

        assert (root / f"{conversation.id}.org").is_file()
        assert not (root / f"{conversation.id}.json").exists()

    def test_mode_json_writes_no_org(self, tmp_path):
        store = make_store(tmp_path)
        root = bind_enabled(store, tmp_path, mode="json")

        conversation = store.create_conversation("Json only")
        add_terminal_message(store, conversation.id, message_id="m1")

        assert not (root / f"{conversation.id}.org").exists()
        assert (root / f"{conversation.id}.json").is_file()

    def test_scope_global_writes_under_the_global_root(self, tmp_path):
        store = make_store(tmp_path)
        config = ChatExportConfig(enabled=True, mode="org+json", scope="global")
        bind_live_chat_export(
            store, config, global_root=tmp_path / "global-chats"
        )

        conversation = store.create_conversation("Global chat")
        add_terminal_message(store, conversation.id, message_id="m1")

        assert (tmp_path / "global-chats" / f"{conversation.id}.json").is_file()
        assert not (tmp_path / ".zara" / "chats").exists()

    def test_scope_project_without_project_root_falls_back_to_global(self, tmp_path):
        store = make_store(tmp_path)
        config = ChatExportConfig(enabled=True, mode="org+json", scope="project")
        bind_live_chat_export(store, config, global_root=tmp_path / "global-chats")

        conversation = store.create_conversation("Fallback chat")
        add_terminal_message(store, conversation.id, message_id="m1")

        assert (tmp_path / "global-chats" / f"{conversation.id}.org").is_file()

    def test_streaming_saves_do_not_export_until_terminal(self, tmp_path):
        store = make_store(tmp_path)
        root = bind_enabled(store, tmp_path)

        conversation = store.create_conversation("Streaming chat")
        add_terminal_message(
            store,
            conversation.id,
            message_id="m1",
            role=MessageRole.ASSISTANT,
            content="partial",
            status=MessageStatus.STREAMING,
        )

        assert not (root / f"{conversation.id}.org").exists()

        message = store.load_messages(conversation.id)[0]
        message.content = "final answer"
        message.status = MessageStatus.COMPLETE
        store.save_message(message)

        org = (root / f"{conversation.id}.org").read_text(encoding="utf-8")
        assert "final answer" in org
        assert "partial" not in org

    def test_rename_is_exported(self, tmp_path):
        store = make_store(tmp_path)
        root = bind_enabled(store, tmp_path)

        conversation = store.create_conversation("Before")
        store.rename_conversation(conversation.id, "After")

        org = (root / f"{conversation.id}.org").read_text(encoding="utf-8")
        assert org.startswith("* After\n")


class TestReadPathParity:
    def test_load_results_are_identical_with_export_on_or_off(self, tmp_path):
        quiet = make_store(tmp_path / "quiet")
        loud = make_store(tmp_path / "loud")
        bind_enabled(loud, tmp_path / "loud-root")

        for store in (quiet, loud):
            conversation = store.create_conversation("Parity chat")
            add_terminal_message(store, conversation.id, message_id="m1")
            add_terminal_message(
                store,
                conversation.id,
                message_id="m2",
                role=MessageRole.TOOL,
                content="tool ran",
            )

        quiet_messages = quiet.load_messages(quiet.list_conversations()[0].id)
        loud_messages = loud.load_messages(loud.list_conversations()[0].id)
        assert [
            (
                message.sequence,
                message.role,
                message.content,
                message.status,
                message.error,
                message.turn_id,
                message.tool_run_id,
                message.created_at,
            )
            for message in quiet_messages
        ] == [
            (
                message.sequence,
                message.role,
                message.content,
                message.status,
                message.error,
                message.turn_id,
                message.tool_run_id,
                message.created_at,
            )
            for message in loud_messages
        ]
        assert [
            (record.title, record.provider, record.model)
            for record in quiet.list_conversations()
        ] == [
            (record.title, record.provider, record.model)
            for record in loud.list_conversations()
        ]


class TestSymbolicTurns:
    def test_symbolic_projection_is_exported(self, tmp_path):
        store = make_store(tmp_path)
        root = bind_enabled(store, tmp_path)

        conversation = store.create_conversation("Symbolic chat")
        add_terminal_message(store, conversation.id, message_id="m1")
        projection = SymbolicConversationProjection(
            conversation_id=conversation.id,
            projection_generation=1,
            runtime_generation=1,
            turn_id="turn-1",
            outcome="success",
            dialogue_act="respond",
            dialogue_state={"topic": "quasar"},
            renderer_provenance="symbolic-dcg/v1",
        )
        store.save_symbolic_projection(projection, expected_generation=0)

        org = (root / f"{conversation.id}.org").read_text(encoding="utf-8")
        assert "** Symbolic projection" in org
        assert ":DIALOGUE_ACT: respond" in org
        assert ":OUTCOME: success" in org
        payload = json.loads(
            (root / f"{conversation.id}.json").read_text(encoding="utf-8")
        )
        assert payload["symbolic"]["dialogue_act"] == "respond"
        assert payload["symbolic"]["outcome"] == "success"

    def test_projection_only_conversations_export_without_symbolic(self, tmp_path):
        store = make_store(tmp_path)
        root = bind_enabled(store, tmp_path)

        conversation = store.create_conversation("No projection")
        add_terminal_message(store, conversation.id, message_id="m1")

        payload = json.loads(
            (root / f"{conversation.id}.json").read_text(encoding="utf-8")
        )
        assert payload["symbolic"] is None


class TestFailureIsolation:
    def test_export_failure_never_breaks_saves_and_never_leaks_content(
        self, tmp_path, caplog
    ):
        store = make_store(tmp_path)
        root = bind_enabled(store, tmp_path)
        conversation = store.create_conversation("Resilient chat")
        add_terminal_message(store, conversation.id, message_id="m1")

        class ExplodingStore(ChatExportStore):
            def export(self, snapshot):
                raise RuntimeError("simulated export outage")

        store.bind_chat_export(
            ExplodingStore((root,), write_org=True, write_json=True)
        )
        with caplog.at_level(logging.WARNING, logger="zara.desktop.conversation.store"):
            message = add_terminal_message(
                store,
                conversation.id,
                message_id="m2",
                content="secret operator words",
            )

        assert message.id == "m2"
        assert store.load_messages(conversation.id)[1].content == "secret operator words"
        assert all(
            "secret operator words" not in record.getMessage() for record in caplog.records
        )


class TestBinding:
    def test_bind_returns_the_store_when_enabled(self, tmp_path):
        store = make_store(tmp_path)
        config = ChatExportConfig(enabled=True, mode="org+json", scope="global")

        result = bind_live_chat_export(
            store, config, global_root=tmp_path / "global-chats"
        )

        assert isinstance(result, ChatExportStore)
        assert store._chat_export is result

    def test_bind_survives_an_unusable_root(self, tmp_path):
        store = make_store(tmp_path)
        config = ChatExportConfig(enabled=True, mode="org+json", scope="project")
        blocked = tmp_path / "blocked"
        blocked.write_text("", encoding="utf-8")

        result = bind_live_chat_export(
            store, config, project_root=blocked / "as-root"
        )

        assert result is None
        assert store._chat_export is None
