"""Python skills for durable memory writes resolved from Prolog intents.

``remember <fact>`` resolves to ``python(remember_fact)`` and stores a
durable fact through the memory manager (memory-operations doctrine:
store the smallest useful fact, never a whole conversation). Recall,
listing, and forgetting stay agent tools.
"""

from __future__ import annotations

from typing import Any, List, Optional

from .config import get_config
from .memory import build_memory_manager

_manager: Optional[Any] = None


def remember_fact(args: List[Any]) -> str:
    text = " ".join(str(arg) for arg in args if arg is not None).strip()
    if not text:
        return "No memory content provided."
    memory_id = _memory_manager().remember_fact(text=text, source="voice")
    if memory_id:
        return f"Stored memory (id: {memory_id})."
    return "No memory stored."


def _memory_manager() -> Any:
    global _manager
    if _manager is None:
        config = get_config().get_section("memory")
        if not bool(config.get("enabled", True)):
            raise NotImplementedError(
                "Python skill 'remember_fact' is disabled by memory.enabled=false"
            )
        _manager = build_memory_manager(config)
    return _manager
