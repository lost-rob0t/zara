"""File-backed chat export ([chats]): config, roots, rendering, atomic writes.

Issue #486: chats serialize to per-conversation org+json files in the
configured local data dir, write-through beside the SQLite store, which
stays the runtime source of truth. Disabled by default means zero file
writes and zero overhead.
"""

from __future__ import annotations

import json
import os
from pathlib import Path

import pytest

from zara.chat_export import (
    CHAT_EXPORT_SCHEMA,
    ChatExportConfig,
    ChatExportConversation,
    ChatExportStore,
    resolve_export_roots,
)


class TestChatExportConfig:
    def test_defaults_are_disabled_org_plus_json_project_scope(self):
        config = ChatExportConfig.from_section({})

        assert config.enabled is False
        assert config.mode == "org+json"
        assert config.scope == "project"

    def test_enabled_section_keeps_explicit_mode_and_scope(self):
        config = ChatExportConfig.from_section(
            {"enabled": True, "mode": "org", "scope": "both"}
        )

        assert config.enabled is True
        assert config.mode == "org"
        assert config.scope == "both"

    @pytest.mark.parametrize("mode", ["org+json", "org", "json"])
    def test_every_documented_mode_is_accepted_when_enabled(self, mode):
        config = ChatExportConfig.from_section({"enabled": True, "mode": mode})

        assert config.mode == mode

    @pytest.mark.parametrize("scope", ["project", "global", "both"])
    def test_every_documented_scope_is_accepted_when_enabled(self, scope):
        config = ChatExportConfig.from_section({"enabled": True, "scope": scope})

        assert config.scope == scope

    @pytest.mark.parametrize(
        "section",
        [
            {"enabled": True, "mode": "yaml"},
            {"enabled": True, "scope": "cloud"},
            {"enabled": True, "mode": 3},
            {"enabled": True, "scope": None},
            {"enabled": "yes"},
            {"enabled": False, "mode": "yaml"},
            {"mode": "yaml"},
        ],
    )
    def test_invalid_values_are_rejected_even_while_disabled(self, section):
        with pytest.raises(ValueError):
            ChatExportConfig.from_section(section)

    def test_section_must_be_a_mapping(self):
        with pytest.raises(ValueError):
            ChatExportConfig.from_section("enabled")

    def test_wants_org_and_wants_json_reflect_the_mode(self):
        assert ChatExportConfig.from_section({"enabled": True, "mode": "org+json"}).wants_org
        assert ChatExportConfig.from_section({"enabled": True, "mode": "org+json"}).wants_json
        assert ChatExportConfig.from_section({"enabled": True, "mode": "org"}).wants_org
        assert not ChatExportConfig.from_section({"enabled": True, "mode": "org"}).wants_json
        assert not ChatExportConfig.from_section({"enabled": True, "mode": "json"}).wants_org
        assert ChatExportConfig.from_section({"enabled": True, "mode": "json"}).wants_json


class TestExportRoots:
    def test_project_scope_uses_project_dot_zara_chats(self, tmp_path):
        config = ChatExportConfig(enabled=True, mode="org+json", scope="project")

        roots = resolve_export_roots(config, project_root=tmp_path)

        assert roots == (tmp_path / ".zara" / "chats",)

    def test_global_scope_uses_global_chats_root(self):
        config = ChatExportConfig(enabled=True, mode="org+json", scope="global")
        global_root = Path("/tmp/opencode/global-chats")

        roots = resolve_export_roots(config, global_root=global_root)

        assert roots == (global_root,)

    def test_both_scope_lists_project_then_global(self, tmp_path):
        config = ChatExportConfig(enabled=True, mode="org+json", scope="both")
        global_root = Path("/tmp/opencode/global-chats")

        roots = resolve_export_roots(
            config, project_root=tmp_path, global_root=global_root
        )

        assert roots == (tmp_path / ".zara" / "chats", global_root)

    def test_project_scope_without_project_root_falls_back_to_global(self):
        config = ChatExportConfig(enabled=True, mode="org+json", scope="project")
        global_root = Path("/tmp/opencode/global-chats")

        roots = resolve_export_roots(config, global_root=global_root)

        assert roots == (global_root,)

    def test_both_scope_without_project_root_falls_back_to_global_once(self):
        config = ChatExportConfig(enabled=True, mode="org+json", scope="both")
        global_root = Path("/tmp/opencode/global-chats")

        roots = resolve_export_roots(config, global_root=global_root)

        assert roots == (global_root,)

    def test_default_global_root_is_the_zarathushtra_data_dir(self):
        config = ChatExportConfig(enabled=True, mode="org+json", scope="global")

        roots = resolve_export_roots(config)

        assert roots == (Path.home() / ".zarathushtra" / "chats",)


def _conversation(conversation_id="conv-1", **overrides):
    conversation = {
        "id": conversation_id,
        "title": "Quasar notes",
        "created_at": "2026-12-14T10:00:00.000000",
        "updated_at": "2026-12-14T10:05:00.000000",
        "provider": "openrouter",
        "model": "glm-5.3-flash",
        "principal_id": "local",
    }
    values = {
        "conversation": conversation,
        "messages": (),
        "symbolic": None,
        "provenance": None,
        "gist": None,
    }
    conversation.update(overrides.pop("conversation", {}))
    values.update(overrides)
    return ChatExportConversation(**values)


class TestChatExportStore:
    def test_exports_one_org_and_json_file_per_conversation(self, tmp_path):
        root = tmp_path / "chats"
        store = ChatExportStore((root,), write_org=True, write_json=True)

        store.export(_conversation())

        assert (root / "conv-1.org").is_file()
        assert (root / "conv-1.json").is_file()

    def test_org_only_mode_writes_no_json(self, tmp_path):
        root = tmp_path / "chats"
        store = ChatExportStore((root,), write_org=True, write_json=False)

        store.export(_conversation())

        assert (root / "conv-1.org").is_file()
        assert not (root / "conv-1.json").exists()

    def test_json_only_mode_writes_no_org(self, tmp_path):
        root = tmp_path / "chats"
        store = ChatExportStore((root,), write_org=False, write_json=True)

        store.export(_conversation())

        assert not (root / "conv-1.org").exists()
        assert (root / "conv-1.json").is_file()

    def test_files_are_private(self, tmp_path):
        root = tmp_path / "chats"
        store = ChatExportStore((root,), write_org=True, write_json=True)

        store.export(_conversation())

        assert stat_mode(root) == 0o700
        assert stat_mode(root / "conv-1.org") == 0o600
        assert stat_mode(root / "conv-1.json") == 0o600

    def test_rewrite_is_atomic_and_leaves_no_temp_residue(self, tmp_path):
        root = tmp_path / "chats"
        store = ChatExportStore((root,), write_org=True, write_json=True)
        store.export(_conversation())
        before = (root / "conv-1.org").read_text(encoding="utf-8")

        original_replace = os.replace

        def exploding_replace(src, dst):
            raise OSError("simulated crash mid-rename")

        os.replace = exploding_replace
        try:
            with pytest.raises(OSError):
                store.export(_conversation(conversation={"title": "Different title after an edit"}))
        finally:
            os.replace = original_replace

        assert (root / "conv-1.org").read_text(encoding="utf-8") == before
        assert sorted(root.iterdir()) == [
            root / "conv-1.json",
            root / "conv-1.org",
        ]

    def test_unchanged_content_is_not_rewritten(self, tmp_path):
        root = tmp_path / "chats"
        store = ChatExportStore((root,), write_org=True, write_json=True)
        store.export(_conversation())
        first_inode = (root / "conv-1.org").stat().st_ino

        store.export(_conversation())

        assert (root / "conv-1.org").stat().st_ino == first_inode

    def test_very_long_conversations_roll_over_into_bounded_parts(self, tmp_path):
        from zara.chat_export import MAX_EXPORT_MESSAGES

        root = tmp_path / "chats"
        store = ChatExportStore((root,), write_org=True, write_json=True)
        total = MAX_EXPORT_MESSAGES * 2 + 40
        messages = tuple(
            {
                "id": f"m{sequence}",
                "conversation_id": "conv-1",
                "sequence": sequence,
                "turn_id": f"t{sequence}",
                "role": "user" if sequence % 2 else "assistant",
                "content": f"turn {sequence}",
                "status": "complete",
                "error": "",
                "tool_run_id": None,
                "created_at": "2026-12-14T10:00:00.000000",
                "updated_at": "2026-12-14T10:05:00.000000",
            }
            for sequence in range(1, total + 1)
        )

        store.export(_conversation(messages=messages))

        parts = sorted(root.glob("conv-1.part*.org"))
        assert [path.name for path in parts] == [
            "conv-1.part0000.org",
            "conv-1.part0001.org",
        ]
        active = json.loads(
            (root / "conv-1.json").read_text(encoding="utf-8")
        )
        assert len(active["messages"]) == 40
        assert active["messages"][0]["sequence"] == total - 39
        assert active["window"]["total_messages"] == total
        assert active["window"]["older_parts"] == 2
        part_zero = json.loads(
            (root / "conv-1.part0000.json").read_text(encoding="utf-8")
        )
        assert len(part_zero["messages"]) == MAX_EXPORT_MESSAGES
        assert part_zero["messages"][0]["sequence"] == 1

    def test_part_files_are_immutable_across_reexports(self, tmp_path):
        from zara.chat_export import MAX_EXPORT_MESSAGES

        root = tmp_path / "chats"
        store = ChatExportStore((root,), write_org=True, write_json=True)
        total = MAX_EXPORT_MESSAGES + 1
        messages = [
            {
                "id": f"m{sequence}",
                "conversation_id": "conv-1",
                "sequence": sequence,
                "turn_id": None,
                "role": "user",
                "content": f"turn {sequence}",
                "status": "complete",
                "error": "",
                "tool_run_id": None,
                "created_at": "2026-12-14T10:00:00.000000",
                "updated_at": "2026-12-14T10:05:00.000000",
            }
            for sequence in range(1, total + 1)
        ]
        store.export(_conversation(messages=tuple(messages)))
        part_before = (root / "conv-1.part0000.org").read_text(encoding="utf-8")

        messages.append(
            {
                "id": f"m{total + 1}",
                "conversation_id": "conv-1",
                "sequence": total + 1,
                "turn_id": None,
                "role": "assistant",
                "content": "a fresh turn",
                "status": "complete",
                "error": "",
                "tool_run_id": None,
                "created_at": "2026-12-14T10:06:00.000000",
                "updated_at": "2026-12-14T10:06:00.000000",
            }
        )
        store.export(_conversation(messages=tuple(messages)))

        assert (
            root / "conv-1.part0000.org"
        ).read_text(encoding="utf-8") == part_before
        active = json.loads(
            (root / "conv-1.json").read_text(encoding="utf-8")
        )
        assert [message["id"] for message in active["messages"]] == [
            f"m{total}",
            f"m{total + 1}",
        ]

    def test_org_notes_where_older_turns_live(self, tmp_path):
        from zara.chat_export import MAX_EXPORT_MESSAGES

        root = tmp_path / "chats"
        store = ChatExportStore((root,), write_org=True, write_json=True)
        total = MAX_EXPORT_MESSAGES + 2
        messages = tuple(
            {
                "id": f"m{sequence}",
                "conversation_id": "conv-1",
                "sequence": sequence,
                "turn_id": None,
                "role": "user",
                "content": f"turn {sequence}",
                "status": "complete",
                "error": "",
                "tool_run_id": None,
                "created_at": "2026-12-14T10:00:00.000000",
                "updated_at": "2026-12-14T10:05:00.000000",
            }
            for sequence in range(1, total + 1)
        )

        store.export(_conversation(messages=messages))

        active_org = (root / "conv-1.org").read_text(encoding="utf-8")
        assert "conv-1.part0000.org" in active_org


def stat_mode(path: Path) -> int:
    return os.stat(path).st_mode & 0o777


class TestOrgRendering:
    def test_properties_drawer_carries_conversation_identity(self, tmp_path):
        store = ChatExportStore((tmp_path,), write_org=True, write_json=False)

        store.export(_conversation())

        text = (tmp_path / "conv-1.org").read_text(encoding="utf-8")
        assert text.startswith("* Quasar notes\n")
        assert ":PROPERTIES:\n" in text
        assert ":ID: conv-1\n" in text
        assert ":STARTED: 2026-12-14T10:00:00.000000\n" in text
        assert ":UPDATED: 2026-12-14T10:05:00.000000\n" in text
        assert ":PRINCIPAL: local\n" in text
        assert ":PROVIDER: openrouter\n" in text
        assert ":MODEL: glm-5.3-flash\n" in text
        assert ":END:\n" in text

    def test_every_turn_gets_a_role_and_timestamp_heading_in_order(self, tmp_path):
        messages = (
            _message("m1", 1, "user", "open the pod bay doors"),
            _message("m2", 2, "assistant", "I am sorry, Dave"),
            _message("m3", 3, "tool", "hal9000: completed", tool_run_id="run-9"),
        )
        store = ChatExportStore((tmp_path,), write_org=True, write_json=False)

        store.export(_conversation(messages=messages))

        text = (tmp_path / "conv-1.org").read_text(encoding="utf-8")
        lines = text.splitlines()
        user_index = lines.index("** [2026-12-14T10:00:00.000000] user")
        assistant_index = lines.index("** [2026-12-14T10:00:00.000000] assistant")
        tool_index = lines.index("** [2026-12-14T10:00:00.000000] tool")
        assert user_index < assistant_index < tool_index
        assert "open the pod bay doors" in text
        assert "I am sorry, Dave" in text
        assert "hal9000: completed" in text

    def test_turn_properties_carry_lossless_message_detail(self, tmp_path):
        message = _message(
            "m2", 2, "tool", "running repo scan", tool_run_id="run-7"
        )
        store = ChatExportStore((tmp_path,), write_org=True, write_json=False)

        store.export(_conversation(messages=(message,)))

        text = (tmp_path / "conv-1.org").read_text(encoding="utf-8")
        assert ":MESSAGE_ID: m2\n" in text
        assert ":SEQUENCE: 2\n" in text
        assert ":TOOL_RUN_ID: run-7\n" in text
        assert ":STATUS: complete\n" in text

    def test_transcript_lines_cannot_inject_org_structure(self, tmp_path):
        hostile = "* not a heading\n# not a comment\n:END:\nplain line"
        store = ChatExportStore((tmp_path,), write_org=True, write_json=False)

        store.export(
            _conversation(messages=(_message("m1", 1, "user", hostile),))
        )

        text = (tmp_path / "conv-1.org").read_text(encoding="utf-8")
        body_lines = text.splitlines()
        assert " * not a heading" in body_lines
        assert " # not a comment" in body_lines
        assert " :END:" in body_lines
        assert body_lines.count("* not a heading") == 0
        assert text.count("** [") == 1

    def test_symbolic_projection_is_rendered_as_its_own_turn_record(self, tmp_path):
        symbolic = {
            "turn_id": "turn-9",
            "outcome": "success",
            "dialogue_act": "verified",
            "projection_generation": 4,
            "dialogue_state": {"topic": "quasar"},
        }
        store = ChatExportStore((tmp_path,), write_org=True, write_json=False)

        store.export(_conversation(symbolic=symbolic))

        text = (tmp_path / "conv-1.org").read_text(encoding="utf-8")
        assert "** Symbolic projection" in text
        assert ":DIALOGUE_ACT: verified\n" in text
        assert ":OUTCOME: success\n" in text
        assert ":PROJECTION_GENERATION: 4\n" in text

    def test_titles_are_flattened_and_never_break_the_drawer(self, tmp_path):
        store = ChatExportStore((tmp_path,), write_org=True, write_json=False)

        store.export(_conversation(conversation={"title": "multi\nline * title"}))

        text = (tmp_path / "conv-1.org").read_text(encoding="utf-8")
        assert text.startswith("* multi line * title\n")


class TestJsonRendering:
    def test_sidecar_is_lossless_against_the_persisted_shape(self, tmp_path):
        messages = (
            _message("m1", 1, "user", "hello", turn_id="turn-1"),
            _message(
                "m2",
                2,
                "tool",
                "scan failed",
                status="error",
                error="timeout",
                tool_run_id="run-3",
            ),
        )
        store = ChatExportStore((tmp_path,), write_org=False, write_json=True)

        store.export(_conversation(messages=messages))

        payload = json.loads(
            (tmp_path / "conv-1.json").read_text(encoding="utf-8")
        )
        assert payload["schema"] == CHAT_EXPORT_SCHEMA
        assert payload["conversation"] == {
            "id": "conv-1",
            "title": "Quasar notes",
            "created_at": "2026-12-14T10:00:00.000000",
            "updated_at": "2026-12-14T10:05:00.000000",
            "provider": "openrouter",
            "model": "glm-5.3-flash",
            "principal_id": "local",
        }
        assert payload["messages"] == [
            {
                "id": "m1",
                "conversation_id": "conv-1",
                "sequence": 1,
                "turn_id": "turn-1",
                "role": "user",
                "content": "hello",
                "status": "complete",
                "error": "",
                "tool_run_id": None,
                "created_at": "2026-12-14T10:00:00.000000",
                "updated_at": "2026-12-14T10:00:00.000000",
            },
            {
                "id": "m2",
                "conversation_id": "conv-1",
                "sequence": 2,
                "turn_id": None,
                "role": "tool",
                "content": "scan failed",
                "status": "error",
                "error": "timeout",
                "tool_run_id": "run-3",
                "created_at": "2026-12-14T10:00:00.000000",
                "updated_at": "2026-12-14T10:00:00.000000",
            },
        ]
        assert payload["symbolic"] is None
        assert payload["window"]["total_messages"] == 2
        assert payload["window"]["older_parts"] == 0
        assert payload["provenance"] is None

    def test_symbolic_payload_is_preserved_verbatim(self, tmp_path):
        symbolic = {
            "turn_id": "turn-9",
            "outcome": "success",
            "dialogue_act": "verified",
            "verified_outcome_refs": ["zara.verified-outcome/v2:1:effect:x"],
        }
        store = ChatExportStore((tmp_path,), write_org=False, write_json=True)

        store.export(_conversation(symbolic=symbolic))

        payload = json.loads(
            (tmp_path / "conv-1.json").read_text(encoding="utf-8")
        )
        assert payload["symbolic"] == symbolic


def _message(
    message_id,
    sequence,
    role,
    content,
    *,
    status="complete",
    error="",
    tool_run_id=None,
    turn_id=None,
):
    return {
        "id": message_id,
        "conversation_id": "conv-1",
        "sequence": sequence,
        "turn_id": turn_id,
        "role": role,
        "content": content,
        "status": status,
        "error": error,
        "tool_run_id": tool_run_id,
        "created_at": "2026-12-14T10:00:00.000000",
        "updated_at": "2026-12-14T10:00:00.000000",
    }
