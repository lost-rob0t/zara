"""Structural and privacy tests for the synthetic chat-import golden fixtures.

Fixtures live in t/fixtures/chat_import/ and mirror real ChatGPT export
shapes without carrying any real content: the 2024 monolithic
conversations.json (nodes with parent + children arrays) and the 2026
sharded layout (conversations-NNN.json with parent-only nodes,
conversation_summaries.json, user_settings.json).
"""

from __future__ import annotations

import json
import re
from pathlib import Path
from typing import Any, Dict, List

import pytest

FIXTURES_DIR = Path(__file__).parent / "fixtures" / "chat_import"
CHATGPT_2024_DIR = FIXTURES_DIR / "chatgpt_2024"
CHATGPT_2026_DIR = FIXTURES_DIR / "chatgpt_2026"

UUID_PATTERN = re.compile(
    r"^[0-9a-f]{8}-[0-9a-f]{4}-[0-9a-f]{4}-[0-9a-f]{4}-[0-9a-f]{12}$"
)
SUMMARY_KEY_PATTERN = re.compile(r"^[0-9a-f]{32}$")

EMAIL_PATTERN = re.compile(r"[A-Za-z0-9._%+-]+@[A-Za-z0-9.-]+\.[A-Za-z]{2,}")
E164_PHONE_PATTERN = re.compile(r"\+[0-9]{1,3}[0-9\s().-]{6,}[0-9]")
PAREN_PHONE_PATTERN = re.compile(r"\([0-9]{3}\)\s?[0-9]{3}[-.\s][0-9]{4}")
GROUPED_PHONE_PATTERN = re.compile(r"\b[0-9]{3}[-.][0-9]{3}[-.][0-9]{4}\b")


def load_json(path: Path) -> Any:
    with path.open(encoding="utf-8") as handle:
        return json.load(handle)


def conversations_2024() -> List[Dict[str, Any]]:
    return load_json(CHATGPT_2024_DIR / "conversations.json")


def conversations_2026() -> List[Dict[str, Any]]:
    conversations: List[Dict[str, Any]] = []
    for shard_name in ("conversations-000.json", "conversations-001.json"):
        conversations.extend(load_json(CHATGPT_2026_DIR / shard_name))
    return conversations


def messages_of(conversation: Dict[str, Any]) -> List[Dict[str, Any]]:
    return [
        node["message"]
        for node in conversation["mapping"].values()
        if node.get("message")
    ]


def current_message(conversation: Dict[str, Any]) -> Dict[str, Any] | None:
    current_node = conversation["mapping"][conversation["current_node"]]
    return current_node.get("message")


def test_fixture_inventory_is_present():
    expected_files = [
        CHATGPT_2024_DIR / "conversations.json",
        CHATGPT_2026_DIR / "conversations-000.json",
        CHATGPT_2026_DIR / "conversations-001.json",
        CHATGPT_2026_DIR / "conversation_summaries.json",
        CHATGPT_2026_DIR / "user_settings.json",
    ]
    for fixture_path in expected_files:
        assert fixture_path.is_file(), f"missing fixture: {fixture_path}"


def test_every_fixture_file_parses_as_json():
    fixture_files = sorted(FIXTURES_DIR.rglob("*.json"))
    assert len(fixture_files) >= 5
    for fixture_path in fixture_files:
        parsed = load_json(fixture_path)
        assert parsed is not None, f"unparseable fixture: {fixture_path}"


def test_no_user_json_anywhere_in_fixtures():
    user_json_files = [
        path.name.lower()
        for path in FIXTURES_DIR.rglob("*")
        if path.is_file() and path.name.lower() == "user.json"
    ]
    assert user_json_files == []


def test_chatgpt_2024_shape_is_faithful():
    conversations = conversations_2024()
    assert len(conversations) >= 6
    for conversation in conversations:
        assert isinstance(conversation["title"], str) and conversation["title"]
        assert isinstance(conversation["create_time"], float)
        assert isinstance(conversation["update_time"], float)
        assert conversation["update_time"] >= conversation["create_time"]
        assert UUID_PATTERN.match(conversation["conversation_id"])
        mapping = conversation["mapping"]
        assert isinstance(mapping, dict) and len(mapping) >= 1
        assert conversation["current_node"] in mapping
        for node_id, node in mapping.items():
            assert node["id"] == node_id
            assert node["parent"] is None or node["parent"] in mapping
            for child_id in node.get("children", []):
                assert child_id in mapping
            message = node.get("message")
            if message is not None:
                assert message["id"] == node_id
                assert message["author"]["role"] in ("user", "assistant", "tool")
                assert isinstance(message["create_time"], float)
                content = message["content"]
                assert isinstance(content["content_type"], str)
                assert isinstance(content["parts"], list)


def test_chatgpt_2024_edge_cases_present_and_exercisable():
    conversations = conversations_2024()

    normal = [
        conversation
        for conversation in conversations
        if messages_of(conversation)
        and current_message(conversation)["author"]["role"] == "assistant"
        and conversation.get("is_read_only") is False
    ]
    assert len(normal) >= 1
    roles = {message["author"]["role"] for message in messages_of(normal[0])}
    assert roles == {"user", "assistant"}

    empty = [
        conversation
        for conversation in conversations
        if not messages_of(conversation)
    ]
    assert len(empty) >= 1
    assert len(empty[0]["mapping"]) == 1

    dangling = [
        conversation
        for conversation in conversations
        if current_message(conversation) is not None
        and current_message(conversation)["author"]["role"] == "user"
        and conversation["mapping"][conversation["current_node"]]["children"] == []
    ]
    assert len(dangling) >= 1

    voice = [
        message
        for conversation in conversations
        for message in messages_of(conversation)
        if message["content"]["content_type"] == "real_time_user_audio_transcript"
    ]
    assert len(voice) >= 1
    assert isinstance(voice[0]["content"]["parts"][0], str)
    assert voice[0]["content"]["parts"][0].strip()

    read_only = [
        conversation
        for conversation in conversations
        if conversation.get("is_read_only") is True
    ]
    assert len(read_only) >= 1

    flagged = [
        conversation
        for conversation in conversations
        if conversation.get("is_do_not_remember") is True
        and isinstance(conversation.get("memory_scope"), str)
        and conversation["memory_scope"]
    ]
    assert len(flagged) >= 1


def test_chatgpt_2026_sharded_shape_is_faithful():
    for shard_name in ("conversations-000.json", "conversations-001.json"):
        shard = load_json(CHATGPT_2026_DIR / shard_name)
        assert isinstance(shard, list) and len(shard) >= 2
        for conversation in shard:
            assert UUID_PATTERN.match(conversation["conversation_id"])
            assert UUID_PATTERN.match(conversation["id"])
            assert conversation["conversation_id"] == conversation["id"]
            mapping = conversation["mapping"]
            assert conversation["current_node"] in mapping
            for node in mapping.values():
                assert set(node.keys()) == {"id", "message", "parent"}
                assert node["parent"] is None or node["parent"] in mapping

    conversations = conversations_2026()
    assert len(conversations) >= 4
    for conversation in conversations:
        mapping = conversation["mapping"]
        children: Dict[str, List[str]] = {
            node_id: [] for node_id in mapping
        }
        for node_id, node in mapping.items():
            if node["parent"] is not None:
                children[node["parent"]].append(node_id)
        assert any(children.values()) or len(mapping) == 1


def test_chatgpt_2026_edge_cases_present_and_exercisable():
    conversations = conversations_2026()

    undated = [
        conversation
        for conversation in conversations
        if conversation.get("create_time") is None
        and conversation.get("update_time") is None
        and all(message.get("create_time") is None for message in messages_of(conversation))
    ]
    assert len(undated) >= 1
    assert messages_of(undated[0])

    flagged = [
        conversation
        for conversation in conversations
        if conversation.get("is_do_not_remember") is True
        and isinstance(conversation.get("memory_scope"), str)
        and conversation["memory_scope"]
    ]
    assert len(flagged) >= 1

    summaries = load_json(CHATGPT_2026_DIR / "conversation_summaries.json")
    assert isinstance(summaries, list) and len(summaries) >= 1
    for summary_entry in summaries:
        assert isinstance(summary_entry, dict) and len(summary_entry) == 1
        summary_key = next(iter(summary_entry))
        assert SUMMARY_KEY_PATTERN.match(summary_key)
        assert isinstance(summary_entry[summary_key], str)
        assert summary_entry[summary_key].strip()

    settings = load_json(CHATGPT_2026_DIR / "user_settings.json")
    assert isinstance(settings, list) and len(settings) == 1
    assert isinstance(settings[0], dict)
    assert isinstance(settings[0].get("settings"), dict)
    assert isinstance(settings[0].get("announcements"), dict)


def test_fixture_conversation_ids_are_synthetic_uuid_shaped():
    conversations = conversations_2024() + conversations_2026()
    assert len(conversations) >= 10
    for conversation in conversations:
        identifier = conversation.get("conversation_id") or conversation.get("id")
        assert UUID_PATTERN.match(identifier)
        assert identifier.startswith("00000000-")


def test_fixtures_contain_no_personal_data():
    """Tripwire scan for email-like and phone-like strings.

    This is a regex tripwire over fixture bytes, not a semantic guarantee:
    it catches the realistic accident (a pasted email address or formatted
    phone number) while tolerating synthetic UUID-shaped ids, epoch
    floats, and hex digests that incidentally contain digit runs.
    """
    fixture_files = sorted(path for path in FIXTURES_DIR.rglob("*") if path.is_file())
    assert len(fixture_files) >= 5
    for fixture_path in fixture_files:
        text = fixture_path.read_text(encoding="utf-8")
        assert EMAIL_PATTERN.search(text) is None, fixture_path
        assert E164_PHONE_PATTERN.search(text) is None, fixture_path
        assert PAREN_PHONE_PATTERN.search(text) is None, fixture_path
        assert GROUPED_PHONE_PATTERN.search(text) is None, fixture_path


def test_fixture_content_is_synthetic():
    conversations = conversations_2024() + conversations_2026()
    for conversation in conversations:
        assert conversation["title"].startswith("Synthetic")
        for message in messages_of(conversation):
            for part in message["content"]["parts"]:
                if isinstance(part, str):
                    assert "placeholder" in part or part.startswith("Synthetic")
