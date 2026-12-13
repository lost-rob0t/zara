from __future__ import annotations

import re

from zara.agent import AgentManager
from zara.agent.tools.memory_tools import (
    build_memory_list_tool,
    build_recall_tool,
)
from zara.memory import MemoryManager


def local_manager():
    return MemoryManager()


def imported_record() -> dict:
    return {
        "id": "memory-2023",
        "text": "Imported conversation fact",
        "metadata": {
            "kind": "fact",
            "tags": ["import"],
            "created_at": "2023-05-01T10:30:00+00:00",
            "updated_at": "2024-01-15T08:05:00+00:00",
        },
    }


class ImportedMemoryProvider:
    current_session_id = None

    def retrieve(self, query, k=5):
        return [imported_record()]

    def list_memories(self, **kwargs):
        return [imported_record()]

    def start_session(self):
        return "session-1"

    def add_message(self, session, role, text):
        return None

    def summarise_session(self, session):
        return None


def bare_agent_manager(provider) -> AgentManager:
    manager = AgentManager.__new__(AgentManager)
    manager.memory_manager = provider
    manager.memory_top_k = 5
    manager.memory_context_limit = 1200
    return manager


def test_retrieval_results_expose_created_and_updated_timestamps():
    manager = local_manager()
    manager.remember_fact("My favorite color is blue")

    retrieved = manager.retrieve("favorite color")
    listed = manager.list_memories()

    assert retrieved and listed
    for entry in [*retrieved, *listed]:
        metadata = entry["metadata"]
        assert re.fullmatch(
            r"\d{4}-\d{2}-\d{2}T\d{2}:\d{2}:\d{2}(\.\d+)?\+00:00",
            metadata.get("created_at", ""),
        )
        assert re.fullmatch(
            r"\d{4}-\d{2}-\d{2}T\d{2}:\d{2}:\d{2}(\.\d+)?\+00:00",
            metadata.get("updated_at", ""),
        )
    assert retrieved[0]["metadata"]["updated_at"] >= retrieved[0]["metadata"]["created_at"]


def test_relevant_memories_context_cites_the_stored_time():
    manager = bare_agent_manager(local_manager())
    manager.memory_manager.remember_fact("My favorite color is blue")

    context = manager._build_memory_context("what is my favorite color")

    assert context is not None
    assert context.startswith("Relevant memories:")
    assert "- [fact] My favorite color is blue (stored " in context
    assert re.search(
        r"\(stored \d{4}-\d{2}-\d{2} \d{2}:\d{2} UTC\)", context
    )


def test_recall_tool_cites_the_stored_time():
    manager = local_manager()
    manager.remember_fact("My favorite color is blue")
    tool = build_recall_tool(manager)

    result = tool.invoke({"query": "favorite color"})

    assert "- (id: " in result
    assert "[fact] My favorite color is blue (stored " in result
    assert re.search(r"\(stored \d{4}-\d{2}-\d{2} \d{2}:\d{2} UTC\)", result)


def test_memory_list_tool_lists_timestamped_records():
    manager = local_manager()
    manager.remember_fact("My favorite color is blue")
    tool = build_memory_list_tool(manager)

    result = tool.invoke({"limit": 20})

    assert "- (id: " in result
    assert "[fact] My favorite color is blue (stored " in result
    assert re.search(r"\(stored \d{4}-\d{2}-\d{2} \d{2}:\d{2} UTC\)", result)


def test_updated_records_cite_the_update_time_in_chat_surfaces():
    tool = build_memory_list_tool(ImportedMemoryProvider())

    listing = tool.invoke({"limit": 20})

    assert "- (id: memory-2023) [fact] Imported conversation fact (updated 2024-01-15 08:05 UTC)" in listing

    recall = build_recall_tool(ImportedMemoryProvider()).invoke({"query": "imported"})

    assert "- (id: memory-2023) [fact] Imported conversation fact (updated 2024-01-15 08:05 UTC)" in recall

    context = bare_agent_manager(ImportedMemoryProvider())._build_memory_context("imported")

    assert "- [fact] Imported conversation fact (updated 2024-01-15 08:05 UTC)" in context


def test_undated_records_stay_readable_without_a_timestamp_marker():
    class UndatedProvider(ImportedMemoryProvider):
        def retrieve(self, query, k=5):
            return [
                {
                    "id": "legacy-1",
                    "text": "Legacy undated fact",
                    "metadata": {"kind": "fact"},
                }
            ]

        def list_memories(self, **kwargs):
            return [
                {
                    "id": "legacy-1",
                    "text": "Legacy undated fact",
                    "metadata": {"kind": "fact"},
                }
            ]

    listing = build_memory_list_tool(UndatedProvider()).invoke({"limit": 20})
    recall = build_recall_tool(UndatedProvider()).invoke({"query": "legacy"})
    context = bare_agent_manager(UndatedProvider())._build_memory_context("legacy")

    assert "- (id: legacy-1) [fact] Legacy undated fact" in listing
    assert "- (id: legacy-1) [fact] Legacy undated fact" in recall
    assert "- [fact] Legacy undated fact" in context
    assert "None" not in listing and "None" not in recall and "None" not in context
