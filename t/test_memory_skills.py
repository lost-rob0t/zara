"""Deterministic remember_fact python skill (intent misrouting regression).

``remember <fact>`` resolves to ``python(remember_fact)``; the skill must
store a durable fact through the memory manager and report the stored id.
"""

from __future__ import annotations

from zara.memory import MemoryManager
import zara.memory_skills as memory_skills
from zara.python_skills import python_skills


def _manager() -> MemoryManager:
    return MemoryManager(embedding_function=lambda texts: [[1.0] for _ in texts])


def test_remember_fact_skill_stores_and_reports(monkeypatch):
    manager = _manager()
    monkeypatch.setattr(memory_skills, "_manager", manager)

    reply = memory_skills.remember_fact(
        ["i", "mostly", "take", "2", "15", "minute", "breaks", "at", "work"]
    )

    assert reply.startswith("Stored memory (id: ")
    hits = manager.retrieve("15 minute breaks", k=5)
    assert any("15 minute breaks" in str(entry.get("text", "")) for entry in hits)


def test_remember_fact_skill_requires_content():
    assert memory_skills.remember_fact([]) == "No memory content provided."
    assert memory_skills.remember_fact([None, ""]) == "No memory content provided."


def test_registry_executes_remember_fact(monkeypatch):
    manager = _manager()
    monkeypatch.setattr(memory_skills, "_manager", manager)

    reply = python_skills.execute("remember_fact", ["standups", "start", "at", "nine"])

    assert reply.startswith("Stored memory (id: ")
